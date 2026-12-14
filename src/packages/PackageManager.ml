(* PackageManager.ml - Hosted package resolution and persistent response cache.
   Resolves the same ProgramTypes package declarations exposed by Matter's
   package-manager HTTP API and renders them as compiler package source units. *)
[@@@warning "-4-30"]

type config = {
  server : string;
  cachePath : string option;
  readsPath : string option;
}
type resolvedSource = { name : string; source : string }

type itemKind =
  | PackageType
  | PackageValue
  | PackageFunction
  | PackageTrait
  | PackageImpl

type locatedEntity = {
  kind : itemKind;
  hash : string;
  location : string;
  json : string;
}

type fetchResult = Found of string | Missing

open StdlibConversions

let ( let* ) = Result.bind
let ( let+ ) result f = Result.map f result

let message = function
  | Failure text
  | Invalid_argument text
  | Yojson.Json_error text
  | Sqlite3.SqliteError text
  | Sqlite3.Error text ->
      text
  | Unix.Unix_error (error, _, _) -> Unix.error_message error
  | ex -> Printexc.to_string ex

(* Package expression trees have a finite nesting bound. The interpreter's
   parser caps expressions at depth 200 and each expression level costs
   several JSON levels ({"EApply":[..., [ ...), and a module inventory wraps
   bodies in a few more, so the bound must sit well above 4 * 200. Raw JSON
   keeps numeric literal spellings, including integers wider than OCaml's
   int. *)
let maxJsonDepth = 8192

let parse source =
  let depth = ref 0 and quoted = ref false and escaped = ref false in
  String.iter
    (fun c ->
      if !quoted then (
        if !escaped then escaped := false
        else if c = '\\' then escaped := true
        else if c = '"' then quoted := false)
      else
        match c with
        | '"' -> quoted := true
        | '[' | '{' ->
            incr depth;
            if !depth > maxJsonDepth then
              raise
                (Yojson.Json_error
                   ("Package JSON exceeds nesting depth "
                   ^ string_of_int maxJsonDepth))
        | ']' | '}' -> decr depth
        | _ -> ())
    source;
  let json = Yojson.Raw.from_string source in
  let rec validate = function
    | `Assoc fields -> List.iter (fun (_, value) -> validate value) fields
    | `List values -> List.iter validate values
    | `Floatlit ("NaN" | "Infinity" | "-Infinity") ->
        raise (Yojson.Json_error "Package JSON contains a non-finite number")
    | `Null | `Bool _ | `Intlit _ | `Floatlit _ | `Stringlit _ -> ()
  in
  validate json;
  json

(* Package answers persist in [cacheDirectory]/packages.sqlite3; with no
   directory they last only as long as the process. [readsPath] is appended
   every server path the compile reads, cached or not. *)
let config ?readsPath ~server ~cacheDirectory () =
  {
    server;
    cachePath =
      Option.map (fun directory -> Filename.concat directory "packages.sqlite3")
        cacheDirectory;
    readsPath;
  }

let kindPath = function
  | PackageType -> "type"
  | PackageValue -> "value"
  | PackageFunction -> "function"
  | PackageTrait -> "trait"
  | PackageImpl -> "impl"

let allKinds =
  [ PackageType; PackageValue; PackageFunction; PackageTrait; PackageImpl ]

let rec createDirectory path =
  if path <> "" && not (Sys.file_exists path) then (
    let parent = Filename.dirname path in
    if parent <> path then createDirectory parent;
    try Unix.mkdir path 0o777
    with Unix.Unix_error (Unix.EEXIST, _, _) when Sys.is_directory path -> ())

let withCache (config : config) none action =
  match config.cachePath with
  | None -> Ok none
  | Some cachePath -> (
      try
        let directory = Filename.dirname cachePath in
        if directory <> "" then createDirectory directory;
        action cachePath
      with ex ->
        Error ("Package cache '" ^ cachePath ^ "' failed: " ^ message ex))

let cacheRead config key =
  withCache config None (fun cachePath ->
      match PackageIO.cacheRead cachePath key with
      | None -> Ok None
      | Some (200, body) -> Ok (Some (Found body))
      | Some (404, _) -> Ok (Some Missing)
      | Some (status, _) ->
          Error
            ("Package cache contains unsupported HTTP status "
           ^ string_of_int status ^ " for " ^ key))

let cacheWrite config key result =
  withCache config () (fun cachePath ->
      let status, body =
        match result with Found body -> (200, body) | Missing -> (404, "")
      in
      PackageIO.cacheWrite cachePath key status body;
      Ok ())

(* Answers already read from the package server in this process, by URL. One
   process treats the server as unchanging, so `--check` over many names reads
   each module listing once rather than once per name; a module listing from an
   interpreter-sized store takes seconds. Failures are not kept. *)
let networkAnswers : (string, fetchResult) Hashtbl.t = Hashtbl.create 256

let requestNetwork client config path =
  let uri =
    Uri.to_string
      (Uri.resolve "http" (Uri.of_string config.server) (Uri.of_string path))
  in
  match Hashtbl.find_opt networkAnswers uri with
  | Some answer -> Ok answer
  | None -> (
      try
        let status, body = PackageIO.get client uri in
        let answer =
          if status >= 200 && status <= 299 then Ok (Found body)
          else if status = 404 then Ok Missing
          else
            Error
              ("Package server GET " ^ uri ^ " returned "
             ^ string_of_int status ^ ": " ^ body)
        in
        Result.iter (Hashtbl.replace networkAnswers uri) answer;
        answer
      with ex -> Error ("Package server GET " ^ uri ^ " failed: " ^ message ex))

(* `dark compile` serves each compile on a fresh port with a one-time password,
   so neither is part of the key. *)
let cacheKey config path =
  let server =
    Uri.to_string
      (Uri.with_port (Uri.with_userinfo (Uri.of_string config.server) None) None)
  in
  let rec trim index =
    if index > 0 && server.[index - 1] = '/' then trim (index - 1) else index
  in
  String.sub server 0 (trim (String.length server)) ^ path

(* A caller that keeps a build can ask the server these paths again later and
   reuse the build only while every answer is the same. *)
let recordRead config path =
  match config.readsPath with
  | None -> Ok ()
  | Some file -> (
      try
        let channel =
          open_out_gen [ Open_wronly; Open_append; Open_creat ] 0o644 file
        in
        Fun.protect
          ~finally:(fun () -> close_out channel)
          (fun () -> output_string channel (path ^ "\n"));
        Ok ()
      with ex -> Error ("Writing package reads to '" ^ file ^ "' failed: " ^ message ex))

let fetchByHash client config path =
  let* () = recordRead config path in
  let key = cacheKey config path in
  let* cached = cacheRead config key in
  match cached with
  | Some result -> Ok result
  | None ->
      let* result = requestNetwork client config path in
      let+ () = cacheWrite config key result in
      result

let findByName client config path =
  let* () = recordRead config path in
  let key = cacheKey config path in
  match requestNetwork client config path with
  | Ok result ->
      let+ () = cacheWrite config key result in
      result
  | Error networkError -> (
      match cacheRead config key with
      | Ok (Some result) -> Ok result
      | Ok None -> Error networkError
      | Error cacheError -> Error (networkError ^ "; " ^ cacheError))

let objectFields = function `Assoc fields -> fields | _ -> []
let tryField name element = List.assoc_opt name (objectFields element)
let arrayItems = function `List values -> values | _ -> []

let enumCase = function
  | `Assoc [ (name, `List fields) ] -> Ok (name, fields)
  | element ->
      Error ("Expected a package enum, got " ^ Yojson.Raw.to_string element)

let stringValue = function
  | `Stringlit literal -> (
      match Yojson.Basic.from_string literal with
      | `String value -> Ok value
      | _ -> Crash.crash "JSON string literal decoded as another kind")
  | element -> Error ("Expected a string, got " ^ Yojson.Raw.to_string element)

let booleanValue = function
  | `Bool value -> Ok value
  | element -> Error ("Expected a boolean, got " ^ Yojson.Raw.to_string element)

let numberText = function
  | `Intlit text | `Floatlit text -> Ok text
  | element -> Error ("Expected a number, got " ^ Yojson.Raw.to_string element)

(* A hosted item that uses a language feature this compiler has no lowering for
   is refused with a reason naming that feature, so a package audit can report
   "can't compile: uses X" instead of a decoding failure. *)
let unsupportedFeature feature =
  Error ("can't compile: uses " ^ feature ^ ", which this compiler does not support")

let argumentIndex = function
  | `Intlit text -> Option.map Int32.to_int (Int32.of_string_opt text)
  | _ -> None

let replace oldText newText text =
  let output = Buffer.create (String.length text) in
  let rec loop index =
    if index < String.length text then
      if
        index + String.length oldText <= String.length text
        && String.sub text index (String.length oldText) = oldText
      then (
        Buffer.add_string output newText;
        loop (index + String.length oldText))
      else (
        Buffer.add_char output text.[index];
        loop (index + 1))
  in
  loop 0;
  Buffer.contents output

let escapedStringContents text =
  text |> replace "\\" "\\\\" |> replace "\"" "\\\"" |> replace "\n" "\\n"
  |> replace "\r" "\\r" |> replace "\t" "\\t"

let quoted text = "\"" ^ escapedStringContents text ^ "\""

let charLiteral text =
  "'"
  ^ (text |> replace "\\" "\\\\" |> replace "'" "\\'" |> replace "\n" "\\n"
    |> replace "\r" "\\r" |> replace "\t" "\\t")
  ^ "'"

let parseHashJson json =
  try
    let* name, fields = enumCase (parse json) in
    match (name, fields) with
    | "Hash", [ value ] -> stringValue value
    | _ -> Error ("Package find returned an invalid hash: " ^ json)
  with ex -> Error ("Package find returned invalid JSON: " ^ message ex)

let locationName element =
  match
    ( tryField "owner" element,
      tryField "modules" element,
      tryField "name" element )
  with
  | Some owner, Some modules, Some name ->
      let* owner = stringValue owner in
      let* modules = ResultList.mapResults stringValue (arrayItems modules) in
      let+ leaf = stringValue name in
      String.concat "." ((owner :: modules) @ [ leaf ])
  | _ -> Error ("Invalid package location: " ^ Yojson.Raw.to_string element)

(* The interpreter's own `__` helpers (`Darklang.Stdlib.Url.__escapesOk`)
   arrive with the hosted code that calls them, but `__` names are refused
   in user code here, to keep it off the compiler's internal helpers. A
   hosted name's `__` segments are rendered as `pkg'__…` (or `Pkg'__…` for a
   type), which no written
   name can collide with, both where it is declared and where it is called. *)
let publicName name =
  String.split_on_char '.' name
  |> List.map (fun segment ->
      if String.length segment >= 2 && String.sub segment 0 2 = "__" then
        (* A type or module keeps its capital (`Pkg'__ChildBuffer`), so it
           still reads as one. *)
        let capital =
          String.length segment > 2
          && Char.uppercase_ascii segment.[2] = segment.[2]
          && Char.lowercase_ascii segment.[2] <> segment.[2]
        in
        (if capital then "Pkg'" else "pkg'") ^ segment
      else segment)
  |> String.concat "."

let hasInternalSegment name = publicName name <> name

(* The interpreter's name for a hosted `pkg'__` name. *)
let interpreterName name =
  String.split_on_char '.' name
  |> List.map (fun segment ->
      match String.index_opt segment '\'' with
      | Some index
        when (String.sub segment 0 index = "pkg" || String.sub segment 0 index = "Pkg")
             && String.length segment > index + 2
             && String.sub segment (index + 1) 2 = "__" ->
          String.sub segment (index + 1) (String.length segment - index - 1)
      | _ -> segment)
  |> String.concat "."

let rec resolvedName element =
  Result.map publicName (resolvedNameAsWritten element)

and resolvedNameAsWritten element =
  let writtenBuiltin =
    match Option.map arrayItems (tryField "originalName" element) with
    | Some [ owner; name ] -> (
        match (stringValue owner, stringValue name) with
        | Ok "Builtin", Ok name -> Some ("Builtin." ^ name)
        | _ -> None)
    | _ -> None
  in
  match (writtenBuiltin, tryField "resolved" element, tryField "originalName" element) with
  (* A call written `Builtin.negate` is the builtin, however it was saved: the
     interpreter can save it resolved to the trait method of the same name,
     with the calling impl fn itself as the chosen implementation. *)
  | Some builtin, _, _ -> Ok builtin
  | None, Some resolved, Some originalName -> (
      let* name, fields = enumCase resolved in
      match (name, fields) with
      | "Ok", [ value ] -> (
          (* A trait method call resolves to its trait's location; the call
             names the method under it, `Darklang.Stdlib.Display.display`,
             and the compiler dispatches it. *)
          let traitMethod =
            match Option.map enumCase (tryField "name" value) with
            | Some (Ok ("TraitMethod", [ method_ ])) -> (
                match Option.map stringValue (tryField "method_" method_) with
                | Some (Ok name) -> Some name
                | _ -> None)
            | _ -> None
          in
          let withMethod name =
            match traitMethod with
            | Some method_ -> name ^ "." ^ method_
            | None -> name
          in
          match tryField "location" value with
          | Some `Null | None ->
              let+ names =
                ResultList.mapResults stringValue (arrayItems originalName)
              in
              String.concat "." names
          | Some location -> Result.map withMethod (locationName location))
      | "Error", _ ->
          let+ names =
            ResultList.mapResults stringValue (arrayItems originalName)
          in
          String.concat "." names
      | _ ->
          Error ("Invalid package resolution: " ^ Yojson.Raw.to_string resolved)
      )
  | _ ->
      Error ("Invalid package name resolution: " ^ Yojson.Raw.to_string element)

let rec renderType element =
  let* name, fields = enumCase element in
  let unary label =
    match fields with
    | [ inner ] ->
        let+ typ = renderType inner in
        label ^ "<" ^ typ ^ ">"
    | _ -> Error ("Invalid " ^ name ^ " type")
  in
  match (name, fields) with
  (* Written with its quote, so a capitalized parameter (`'Ok` in
     `impl Display for Result<'Ok, 'Err>`) is not read as a type name. *)
  | "TVariable", [ value ] ->
      let+ name = stringValue value in
      if String.starts_with ~prefix:"'" name then name else "'" ^ name
  | ( ( "TUnit" | "TBool" | "TInt8" | "TUInt8" | "TInt16" | "TUInt16" | "TInt32"
      | "TUInt32" | "TInt64" | "TUInt64" | "TInt128" | "TUInt128" | "TInt"
      | "TChar" | "TString" | "TDateTime" | "TUuid" | "TBlob" ),
      [] ) ->
      Ok (String.sub name 1 (String.length name - 1))
  (* The interpreter renamed Int to BigInt and Blob to Bytes after the pinned
     revision; the compiler's written syntax keeps the pinned spellings. *)
  | "TBigInt", [] -> Ok "Int"
  | "TBytes", [] -> Ok "Blob"
  | "TFloat64", [] -> Ok "Float"
  | "TFloat32", [] -> Ok "Float32"
  | "TDecimal", [] -> Ok "Decimal"
  | "TStream", _ -> unary "Stream"
  | "TList", _ -> unary "List"
  | "TDB", _ -> unary "DB"
  | "TDict", [ key; value ] ->
      let* key = renderType key in
      let+ value = renderType value in
      "Dict<" ^ key ^ ", " ^ value ^ ">"
  | "TTuple", [ first; second; rest ] ->
      let+ values =
        ResultList.mapResults renderType (first :: second :: arrayItems rest)
      in
      "(" ^ String.concat " * " values ^ ")"
  | "TFn", [ parameters; result ] ->
      let* parameters =
        ResultList.mapResults renderType (arrayItems parameters)
      in
      let+ result = renderType result in
      "(" ^ String.concat " -> " (parameters @ [ result ]) ^ ")"
  | "TCustomType", [ name; typeArgs ] ->
      let* name = resolvedName name in
      let+ args = ResultList.mapResults renderType (arrayItems typeArgs) in
      name ^ if args = [] then "" else "<" ^ String.concat ", " args ^ ">"
  | _ -> unsupportedFeature ("the package type " ^ name)

let rec renderLetPattern element =
  let* name, fields = enumCase element in
  match (name, fields) with
  | "LPUnit", [ _ ] -> Ok "()"
  | "LPWildcard", [ _ ] -> Ok "_"
  | "LPVariable", [ _; name ] -> stringValue name
  | "LPTuple", [ _; first; second; rest ] ->
      let+ values =
        ResultList.mapResults renderLetPattern
          (first :: second :: arrayItems rest)
      in
      "(" ^ String.concat ", " values ^ ")"
  | _ -> unsupportedFeature ("the let pattern " ^ name)

let scalar suffix value =
  let+ number = numberText value in
  number ^ suffix

let floatText sign whole part =
  let* sign, _ = enumCase sign in
  let* whole = stringValue whole in
  let+ part = stringValue part in
  (if sign = "Negative" then "-" else "") ^ whole ^ "." ^ part

let rec renderMatchPattern element =
  let* name, fields = enumCase element in
  match (name, fields) with
  | "MPVariable", [ _; name ] -> stringValue name
  | "MPUnit", [ _ ] -> Ok "()"
  | "MPBool", [ _; value ] ->
      let+ value = booleanValue value in
      string_of_bool value
  | "MPInt8", [ _; value ] -> scalar "y" value
  | "MPUInt8", [ _; value ] -> scalar "uy" value
  | "MPInt16", [ _; value ] -> scalar "s16" value
  | "MPUInt16", [ _; value ] -> scalar "us" value
  | "MPInt32", [ _; value ] -> scalar "l" value
  | "MPUInt32", [ _; value ] -> scalar "ul" value
  | "MPInt64", [ _; value ] | "MPInt64Suffixed", [ _; value ] -> scalar "L" value
  | "MPUInt64", [ _; value ] -> scalar "UL" value
  | "MPInt128", [ _; value ] -> scalar "Q" value
  | "MPUInt128", [ _; value ] -> scalar "Z" value
  (* `z` keeps a BigInt a BigInt under either reading of a bare integer. *)
  | "MPInt", [ _; value ] | "MPBigInt", [ _; value ] -> scalar "z" value
  | "MPFloat64", [ _; sign; whole; part ]
  | "MPFloat64Suffixed", [ _; sign; whole; part ] ->
      floatText sign whole part
  | "MPFloat32", _ -> unsupportedFeature "a Float32 pattern"
  | "MPDecimal", _ -> unsupportedFeature "a Decimal pattern"
  | "MPAs", _ -> unsupportedFeature "an `as` pattern"
  | "MPRecord", _ -> unsupportedFeature "a record pattern"
  | "MPString", [ _; value ] ->
      let+ text = stringValue value in
      quoted text
  | "MPChar", [ _; value ] ->
      let+ text = stringValue value in
      charLiteral text
  | "MPList", [ _; values ] ->
      let+ values =
        ResultList.mapResults renderMatchPattern (arrayItems values)
      in
      "[" ^ String.concat ", " values ^ "]"
  | "MPListCons", [ _; head; tail ] ->
      let* head = renderMatchPattern head in
      let+ tail = renderMatchPattern tail in
      "(" ^ head ^ " :: " ^ tail ^ ")"
  | "MPTuple", [ _; first; second; rest ] ->
      let+ values =
        ResultList.mapResults renderMatchPattern
          (first :: second :: arrayItems rest)
      in
      "(" ^ String.concat ", " values ^ ")"
  | "MPEnum", [ _; name; values ] ->
      let* name = stringValue name in
      let+ values =
        ResultList.mapResults renderMatchPattern (arrayItems values)
      in
      name ^ if values = [] then "" else "(" ^ String.concat ", " values ^ ")"
  | "MPOr", [ _; values ] ->
      let+ values =
        ResultList.mapResults renderMatchPattern (arrayItems values)
      in
      String.concat " | " values
  | _ -> unsupportedFeature ("the match pattern " ^ name)

(* `P as n`, at any depth, matches as the variable `n`; P is matched against
   `n` in the arm's guard and again around its body, where P's variables are
   bound. [splitAs] replaces each `as` with its variable and lists (name, P),
   outermost first. *)
let rec splitAs element =
  match element with
  | `Assoc [ ("MPAs", `List [ id; inner; name ]) ] ->
      let inner, nested = splitAs inner in
      (`Assoc [ ("MPVariable", `List [ id; name ]) ], (name, inner) :: nested)
  | `Assoc [ (tag, `List fields) ] ->
      let fields, bindings = List.split (List.map splitAs fields) in
      (`Assoc [ (tag, `List fields) ], List.concat bindings)
  | `List items ->
      let items, bindings = List.split (List.map splitAs items) in
      (`List items, List.concat bindings)
  | other -> (other, [])

let rec irrefutablePattern element =
  match enumCase element with
  | Ok (("MPVariable" | "MPUnit"), _) -> true
  | Ok ("MPTuple", [ _; first; second; rest ]) ->
      List.for_all irrefutablePattern (first :: second :: arrayItems rest)
  | _ -> false

let rec containsOrWithAs element =
  match element with
  | `Assoc [ ("MPOr", `List fields) ] -> snd (splitAs (`List fields)) <> []
  | `Assoc [ (_, `List fields) ] | `List fields -> List.exists containsOrWithAs fields
  | _ -> false

let infixText element =
  let* name, fields = enumCase element in
  match (name, fields) with
  | "BinOp", [ operation ] -> (
      let* name, fields = enumCase operation in
      match (name, fields) with
      | "BinOpAnd", [] -> Ok "&&"
      | "BinOpOr", [] -> Ok "||"
      | _ -> unsupportedFeature ("the binary operation " ^ name))
  | "InfixFnCall", [ operation ] -> (
      let* name, _ = enumCase operation in
      match name with
      | "ArithmeticPlus" -> Ok "+"
      | "ArithmeticMinus" -> Ok "-"
      | "ArithmeticMultiply" -> Ok "*"
      | "ArithmeticDivide" -> Ok "/"
      | "ArithmeticModulo" -> Ok "%"
      | "ArithmeticPower" -> Ok "**"
      | "BitwiseAnd" -> Ok "&"
      | "BitwiseOr" -> Ok "|"
      | "BitwiseXor" -> Ok "^"
      | "ShiftLeft" -> Ok "<<"
      | "ShiftRight" -> Ok ">>"
      | "ComparisonGreaterThan" -> Ok ">"
      | "ComparisonGreaterThanOrEqual" -> Ok ">="
      | "ComparisonLessThan" -> Ok "<"
      | "ComparisonLessThanOrEqual" -> Ok "<="
      | "ComparisonEquals" -> Ok "=="
      | "ComparisonNotEquals" -> Ok "!="
      | "StringConcat" -> Ok "+"
      | _ -> unsupportedFeature ("the infix operator " ^ name))
  | _ -> unsupportedFeature ("the infix " ^ name)

(* Builtins whose pinned counterpart is a library fn of the same arity and
   meaning. Both hex encoders write uppercase (.NET's ToHexString and the
   compiler's "0123456789ABCDEF"), and both decoders report .NET's resource
   keys. *)
let renamedBuiltins =
  [
    ("dictContainsKey", "Stdlib.Dict.member");
    ("dictFromEntries", "Stdlib.Dict.fromList");
    ("dictToEntries", "Stdlib.Dict.toList");
    ("bytesConcat", "Stdlib.Blob.concat");
    ("base16Encode", "Stdlib.Blob.toHex");
    ("base16Decode", "Stdlib.Blob.fromHex");
    ("cryptoDigest", "Stdlib.Crypto.digest");
    ("toRepr", "Stdlib.inspect");
    ("dateTimeFromUnixTicks", "Stdlib.DateTime.fromUnixTicksBy");
  ]
  @ List.map
      (fun fn -> ("bigInt" ^ String.capitalize_ascii fn, "Stdlib.Int." ^ fn))
      [
        "fromInt8"; "fromUInt8"; "fromInt16"; "fromUInt16"; "fromInt32";
        "fromUInt32"; "fromInt64"; "fromUInt64"; "fromInt128"; "fromUInt128";
        "toInt8"; "toUInt8"; "toInt16"; "toUInt16"; "toInt32"; "toUInt32";
        "toInt64"; "toUInt64"; "toInt128"; "toUInt128"; "toFloat64";
        "fromFloat64"; "sqrt"; "absoluteValue";
      ]

(* Otherwise `Builtin.<module><Fn>` is the module's `fn`, as the
   interpreter's own wrappers spell it (`Builtin.stringTrim` is
   `Stdlib.String.trim`); a module the compiler lacks is reported by name. *)
let builtinModules =
  [
    ("string", "String"); ("char", "Char"); ("list", "List"); ("dict", "Dict");
    ("bool", "Bool"); ("uuid", "Uuid"); ("dateTime", "DateTime");
    ("codepoint", "Codepoint");
    ("bytes", "Blob"); ("float32", "Float32"); ("decimal", "Decimal");
    ("int8", "Int8"); ("uint8", "UInt8"); ("int16", "Int16");
    ("uint16", "UInt16"); ("int32", "Int32"); ("uint32", "UInt32");
    ("int64", "Int64"); ("uint64", "UInt64"); ("int128", "Int128");
    ("uint128", "UInt128"); ("float64", "Float64"); ("bigInt", "Int");
  ]

(* The polymorphic operator builtins (`Builtin.add`), which the trait impls
   over a type call for its own operator. `**` has no 128-bit lowering here,
   so `power` calls the compiler's Power implementations, which cover every
   integer width. *)
let polymorphicBinary =
  [
    ("add", "+"); ("subtract", "-"); ("multiply", "*"); ("divide", "/");
    ("modulo", "%"); ("equals", "=="); ("notEquals", "!=");
    ("lessThan", "<");
    ("lessThanOrEqualTo", "<="); ("greaterThan", ">");
    ("greaterThanOrEqualTo", ">="); ("bitwiseAnd", "&"); ("bitwiseOr", "|");
    ("bitwiseXor", "^"); ("shiftLeft", "<<"); ("shiftRight", ">>");
  ]

let polymorphicUnary = [ ("negate", "-"); ("bitwiseNot", "~") ]

(* How a hosted call to `Builtin.<name>` is compiled: as an operator, or as a
   call to the library fn of the same meaning. *)
let builtinOperator name =
  let byModule fn =
    List.find_map
      (fun (prefix, moduleName) ->
        let length = String.length prefix in
        if
          String.starts_with ~prefix fn
          && String.length fn > length
          && Char.uppercase_ascii fn.[length] = fn.[length]
        then
          Some
            (`Call
               ("Stdlib." ^ moduleName ^ "."
               ^ String.uncapitalize_ascii
                   (String.sub fn length (String.length fn - length))))
        else None)
      builtinModules
  in
  match String.split_on_char '.' name with
  | [ "Builtin"; fn ] when List.mem_assoc fn polymorphicBinary ->
      Some (`Binary (List.assoc fn polymorphicBinary))
  | [ "Builtin"; fn ] when List.mem_assoc fn polymorphicUnary ->
      Some (`Unary (List.assoc fn polymorphicUnary))
  | [ "Builtin"; "power" ] -> Some (`Call "Stdlib.Power.power")
  | [ "Builtin"; fn ] when List.mem_assoc fn renamedBuiltins ->
      Some (`Call (List.assoc fn renamedBuiltins))
  | [ "Builtin"; fn ] -> byModule fn
  | _ -> None

(* The interpreter's reserved words, as its lexer lists them, which it serves
   as `Builtin.parserKeywords`. *)
let parserKeywords =
  [
    "let"; "val"; "in"; "if"; "elif"; "then"; "else"; "type"; "trait"; "impl";
    "of"; "match"; "with"; "fun"; "when"; "true"; "false"; "_";
  ]

let hostedBuiltins definedNames =
  let definedNames =
    List.map
      (fun name ->
        if String.starts_with ~prefix:"Darklang." name then
          String.sub name 9 (String.length name - 9)
        else name)
      definedNames
  in
  let defined = StringOrder.Set.of_list definedNames in
  (* `__` names are the compiler's own helpers, not builtins *)
  let own =
    List.filter_map
      (fun name ->
        match String.split_on_char '.' name with
        | [ "Builtin"; fn ] when not (String.starts_with ~prefix:"__" fn) ->
            Some fn
        | _ -> None)
      definedNames
  in
  let fromModules =
    List.concat_map
      (fun name ->
        match String.split_on_char '.' name with
        | [ "Stdlib"; moduleName; fn ]
          when fn <> "" && fn.[0] >= 'a' && fn.[0] <= 'z' ->
            List.filter_map
              (fun (prefix, owner) ->
                if owner = moduleName then
                  Some (prefix ^ String.capitalize_ascii fn)
                else None)
              builtinModules
        | _ -> [])
      definedNames
  in
  let mapped =
    List.map fst polymorphicBinary
    @ List.map fst polymorphicUnary
    @ List.map fst renamedBuiltins
    @ [ "power"; "parserKeywords" ]
  in
  let compiles fn =
    StringOrder.Set.mem ("Builtin." ^ fn) defined
    || fn = "parserKeywords"
    ||
    match builtinOperator ("Builtin." ^ fn) with
    | Some (`Binary _ | `Unary _) -> true
    | Some (`Call target) -> StringOrder.Set.mem target defined
    | None -> false
  in
  List.sort_uniq compare (List.filter compiles (own @ fromModules @ mapped))

let rec convert conversion expression =
  match conversion with
  | Widen typ -> "(Stdlib.Int.from" ^ typ ^ " (" ^ expression ^ "))"
  | Narrow typ ->
      "(match Stdlib.Int.to" ^ typ ^ " (" ^ expression
      ^ ") with | Some n' -> n' | None -> Builtin.crash \"Int is out of range for "
      ^ typ ^ "\")"
  | OptionOf inner ->
      "(Stdlib.Option.map (" ^ expression ^ ") (fun v' -> "
      ^ convert inner "v'" ^ "))"
  | ResultOf inner ->
      "(Stdlib.Result.map (" ^ expression ^ ") (fun v' -> "
      ^ convert inner "v'" ^ "))"
  | ErrorOf inner ->
      "(Stdlib.Result.mapError (" ^ expression ^ ") (fun v' -> "
      ^ convert inner "v'" ^ "))"
  | Both (first, second) -> convert second (convert first expression)
  | ListOf inner ->
      "(Stdlib.List.map (" ^ expression ^ ") (fun v' -> "
      ^ convert inner "v'" ^ "))"
  | TupleOf parts ->
      let names = List.mapi (fun index _ -> "t" ^ string_of_int index ^ "'") parts in
      "(let (" ^ String.concat ", " names ^ ") = " ^ expression ^ " in ("
      ^ String.concat ", "
          (List.map2
             (fun name part ->
               match part with Some inner -> convert inner name | None -> name)
             names parts)
      ^ "))"

(* A record field named by a keyword (`type`) is written in backticks. *)
let fieldName name =
  NameSyntax.formatIdentifier (NameSyntax.identifierFromText name)

(* The field counts renderExpr reads for each expression case, so a case whose
   shape changed upstream is reported as that, not as an unknown expression. *)
let expressionFieldCounts =
  List.map (fun name -> (name, (2, 2)))
    [ "EBool"; "EInt8"; "EUInt8"; "EInt16"; "EUInt16"; "EInt32"; "EUInt32";
      "EInt64"; "EUInt64"; "EInt128"; "EUInt128"; "EInt"; "EBigInt";
      "EDecimal"; "EUnwrap"; "EChar"; "EString"; "EVariable"; "EArg";
      "EValue"; "EList"; "EDict" ]
  @ [ ("EUnit", (1, 1)); ("ESelf", (1, 1)); ("EFnName", (2, 4));
      ("EFloat64", (4, 4)); ("EFloat32", (4, 4)); ("ETuple", (4, 4));
      ("ELet", (4, 5)); ("EInfix", (4, 5)); ("EApply", (4, 4));
      ("ELambda", (3, 3)); ("ERecord", (4, 4)); ("ERecordFieldAccess", (3, 3));
      ("ERecordUpdate", (3, 3)); ("EEnum", (5, 5)); ("EMatch", (3, 3));
      ("EStatement", (3, 3)); ("EPipe", (3, 3)) ]

let unreadExpression name fields =
  match List.assoc_opt name expressionFieldCounts with
  | Some (low, high) ->
      Error
        (Printf.sprintf "can't compile: %s has %d fields; this compiler reads %s"
           name (List.length fields)
           (if low = high then string_of_int low
            else string_of_int low ^ "–" ^ string_of_int high))
  | None -> unsupportedFeature ("the expression " ^ name)

let rec renderExpr parameters selfName element =
  let recurse = renderExpr parameters selfName in
  let renderMany = ResultList.mapResults recurse in
  let rec application ?(offset = 0) name typeArgs args =
    let* args = renderMany (arrayItems args) in
    renderedApplication ~offset name typeArgs args
  and renderedApplication ?(offset = 0) name typeArgs args =
    let+ types = ResultList.mapResults renderType (arrayItems typeArgs) in
    let conversions = argumentConversions name in
    let args =
      List.mapi
        (fun index arg ->
          match List.assoc_opt (index + offset) conversions with
          | Some conversion -> convert conversion arg
          | None -> arg)
        args
    in
    let applied =
      if types = [] then name else name ^ "<" ^ String.concat ", " types ^ ">"
    in
    applied ^ " (" ^ String.concat ") (" args ^ ")"
  in
  let uncalled name =
    (* An uncalled builtin, as `val empty = Builtin.bytesEmpty` holds one,
       names the same library item a call to it would. *)
    let* name = resolvedName name in
    match (name, builtinOperator name) with
    | "Builtin.parserKeywords", _ ->
        Ok
          ("["
          ^ String.concat ", " (List.map (fun word -> "\"" ^ word ^ "\"") parserKeywords)
          ^ "]")
    | _, Some (`Call fn) -> Ok fn
    (* One whose arguments convert, passed as a value
       (`__sleepWith(Builtin.syscallNanosleep, ...)`), is wrapped in a
       lambda that converts them as a call would. *)
    | _ when argumentConversions name <> [] ->
        let arity =
          1 + List.fold_left (fun top (index, _) -> max top index) 0 (argumentConversions name)
        in
        let names = List.init arity (fun index -> "a" ^ string_of_int index ^ "'") in
        let+ call = renderedApplication name (`List []) names in
        let call =
          match resultConversion name with
          | Some conversion -> convert conversion call
          | None -> call
        in
        "(fun " ^ String.concat " " names ^ " -> " ^ call ^ ")"
    | _ -> Ok name
  in
  let* name, fields = enumCase element in
  match (name, fields) with
  | "EUnit", [ _ ] -> Ok "()"
  | "EBool", [ _; value ] ->
      let+ value = booleanValue value in
      string_of_bool value
  | "EInt8", [ _; value ] -> scalar "y" value
  | "EUInt8", [ _; value ] -> scalar "uy" value
  | "EInt16", [ _; value ] -> scalar "s16" value
  | "EUInt16", [ _; value ] -> scalar "us" value
  | "EInt32", [ _; value ] -> scalar "l" value
  | "EUInt32", [ _; value ] -> scalar "ul" value
  | "EInt64", [ _; value ] | "EInt64Suffixed", [ _; value ] -> scalar "L" value
  | "EUInt64", [ _; value ] -> scalar "UL" value
  | "EInt128", [ _; value ] -> scalar "Q" value
  | "EUInt128", [ _; value ] -> scalar "Z" value
  | "EInt", [ _; value ] | "EBigInt", [ _; value ] -> scalar "z" value
  | "EFloat64", [ _; sign; whole; part ]
  | "EFloat64Suffixed", [ _; sign; whole; part ] ->
      floatText sign whole part
  | "EFloat32", [ _; sign; whole; part ] ->
      let+ text = floatText sign whole part in
      "(" ^ text ^ "f32)"
  (* The value is the JSON number as .NET wrote it, at its scale: 1.10. *)
  | "EDecimal", [ _; value ] ->
      let+ text = numberText value in
      "(" ^ text ^ "dec)"
  | "EUnwrap", [ _; value ] ->
      let+ value = recurse value in
      "(" ^ value ^ ")?"
  | "EChar", [ _; value ] ->
      let+ text = stringValue value in
      charLiteral text
  | "EString", [ _; segments ] ->
      let segment element =
        let* name, fields = enumCase element in
        match (name, fields) with
        | "StringText", [ text ] ->
            let+ text = stringValue text in
            (* Strings render interpolated (`$"..."`), where a literal brace
               is written doubled. *)
            escapedStringContents text |> replace "{" "{{" |> replace "}" "}}"
        | "StringInterpolation", [ expr ] ->
            let+ text = recurse expr in
            "{" ^ text ^ "}"
        | _ -> unsupportedFeature ("the string segment " ^ name)
      in
      let+ segments = ResultList.mapResults segment (arrayItems segments) in
      "$\"" ^ String.concat "" segments ^ "\""
  | "EVariable", [ _; name ] -> stringValue name
  | "EArg", [ _; index ] -> (
      match argumentIndex index with
      | Some index ->
          if index >= 0 && index < List.length parameters then
            Ok (List.nth parameters index)
          else Error ("Invalid package argument index " ^ string_of_int index)
      | None -> Error "Invalid package argument index")
  | "ESelf", [ _ ] -> Ok (publicName selfName)
  | "EFnName", [ _; name ] | "EFnName", [ _; name; _ ] | "EValue", [ _; name ]
    ->
      uncalled name
  (* Since darklang/dark@b928144 an uncalled fn may carry type arguments,
     `Stdlib.List.map<Int64, Int64>`: the fn as a specialised value. *)
  | "EFnName", [ _; name; _; typeArgs ] when arrayItems typeArgs = [] ->
      uncalled name
  | "EFnName", [ _; name; _; typeArgs ] ->
      let* name = resolvedName name in
      let+ types = ResultList.mapResults renderType (arrayItems typeArgs) in
      if types = [] then name else name ^ "<" ^ String.concat ", " types ^ ">"
  | "EList", [ _; values ] ->
      let+ values = renderMany (arrayItems values) in
      "[" ^ String.concat ", " values ^ "]"
  | "ETuple", [ _; first; second; rest ] ->
      let+ values = renderMany (first :: second :: arrayItems rest) in
      "(" ^ String.concat ", " values ^ ")"
  | "EDict", [ _; entries ] ->
      let entry element =
        match arrayItems element with
        | [ key; value ] ->
            let* key = recurse key in
            let+ value = recurse value in
            key ^ ": " ^ value
        | _ -> Error "Invalid package dictionary entry"
      in
      let+ entries = ResultList.mapResults entry (arrayItems entries) in
      "Dict { " ^ String.concat ", " entries ^ " }"
  (* a let's type annotation (5 fields) checks nothing at run time *)
  | "ELet", ([ _; pattern; value; body ] | [ _; pattern; _; value; body ]) ->
      let* pattern = renderLetPattern pattern in
      let* value = recurse value in
      let+ body = recurse body in
      "(let " ^ pattern ^ " = " ^ value ^ " in " ^ body ^ ")"
  | "EIf", _ ->
      (* An else-if chain is written as one, not as nested parentheses, so
         a long chain (Posix.__fromErrno's) stays within the parser's
         nesting limit. *)
      let rec chain element =
        match enumCase element with
        | Ok ("EIf", [ _; condition; yes; no ]) -> (
            let* condition = recurse condition in
            let* yes = recurse yes in
            match no with
            | `Null -> Ok ("if " ^ condition ^ " then " ^ yes)
            | value ->
                let+ no = chain value in
                "if " ^ condition ^ " then " ^ yes ^ " else " ^ no)
        | _ -> recurse element
      in
      let+ text = chain element in
      "(" ^ text ^ ")"
  (* The trailing field is the saved trait-implementation choice. Operators on
     the compiler's own types resolve natively, so the choice is not needed. *)
  | "EInfix", [ _; infix; left; right ] | "EInfix", [ _; infix; left; right; _ ]
    ->
      let* op = infixText infix in
      let* left = recurse left in
      let+ right = recurse right in
      "(" ^ left ^ " " ^ op ^ " " ^ right ^ ")"
  | "EApply", [ _; fn; typeArgs; args ] -> (
      let* name, fields = enumCase fn in
      match (name, fields) with
      | "EFnName", [ _; name ] | "EFnName", [ _; name; _ ] | "EFnName", [ _; name; _; _ ] -> (
          let* name = resolvedName name in
          match (builtinOperator name, arrayItems args) with
          | Some (`Binary op), [ left; right ] ->
              let* left = recurse left in
              let+ right = recurse right in
              "(" ^ left ^ " " ^ op ^ " " ^ right ^ ")"
          | Some (`Unary op), [ value ] ->
              let+ value = recurse value in
              "(" ^ op ^ "(" ^ value ^ "))"
          | Some (`Call fn), _ -> (
              match resultConversion fn with
              | Some conversion ->
                  Result.map (convert conversion) (application fn typeArgs args)
              | None -> application fn typeArgs args)
          | _ -> (
              match resultConversion name with
              | Some conversion ->
                  Result.map (convert conversion) (application name typeArgs args)
              | None -> application name typeArgs args))
      | _ ->
          let* fn = recurse fn in
          application ("(" ^ fn ^ ")") typeArgs args)
  | "ELambda", [ _; patterns; body ] ->
      let* patterns =
        ResultList.mapResults renderLetPattern (arrayItems patterns)
      in
      let+ body = recurse body in
      "(fun " ^ String.concat " " patterns ^ " -> " ^ body ^ ")"
  | "ERecord", [ _; name; typeArgs; values ] ->
      let* name = resolvedName name in
      let* types = ResultList.mapResults renderType (arrayItems typeArgs) in
      let field element =
        match arrayItems element with
        | [ name; value ] ->
            let* name = stringValue name in
            let+ value = recurse value in
            fieldName name ^ " = " ^ value
        | _ -> Error "Invalid package record field"
      in
      let+ fields = ResultList.mapResults field (arrayItems values) in
      let name =
        if types = [] then name else name ^ "<" ^ String.concat ", " types ^ ">"
      in
      name ^ " { " ^ String.concat ", " fields ^ " }"
  | "ERecordFieldAccess", [ _; record; field ] ->
      let* record = recurse record in
      let+ field = stringValue field in
      "(" ^ record ^ ")." ^ fieldName field
  | "ERecordUpdate", [ _; record; updates ] ->
      let update element =
        match arrayItems element with
        | [ name; value ] ->
            let* name = stringValue name in
            let+ value = recurse value in
            fieldName name ^ " = " ^ value
        | _ -> Error "Invalid package record update"
      in
      let* record = recurse record in
      let+ updates = ResultList.mapResults update (arrayItems updates) in
      "{ " ^ record ^ " with " ^ String.concat ", " updates ^ " }"
  | "EEnum", [ _; name; _typeArgs; enumName; values ] ->
      let* name = resolvedName name in
      let* leaf = stringValue enumName in
      let+ values = renderMany (arrayItems values) in
      name ^ "." ^ leaf
      ^ if values = [] then "" else "(" ^ String.concat ", " values ^ ")"
  | "EMatch", [ _; argument; cases ] ->
      let case element =
        match
          ( tryField "pat" element,
            Option.value ~default:`Null (tryField "whenCondition" element),
            tryField "rhs" element )
        with
        | Some pattern, guard, Some body -> (
            let* () =
              if containsOrWithAs pattern then
                unsupportedFeature "an `as` pattern inside an or-pattern"
              else Ok ()
            in
            (* An `as` around the whole pattern is written as one, so the
               match stays checkable for exhaustiveness. *)
            let isOr element =
              match enumCase element with
              | Ok ("MPOr", _) -> true
              | _ -> false
            in
            let outer, (stripped, bindings) =
              match pattern with
              | `Assoc [ ("MPAs", `List [ _; inner; name ]) ]
                when not (isOr inner) ->
                  (Some name, splitAs inner)
              | _ -> (None, splitAs pattern)
            in
            let* pattern = renderMatchPattern stripped in
            let* pattern =
              match outer with
              | None -> Ok pattern
              | Some name ->
                  let+ name = stringValue name in
                  "(" ^ pattern ^ ") as " ^ name
            in
            let* bindings =
              ResultList.mapResults
                (fun (name, inner) ->
                  let* name = stringValue name in
                  let+ text = renderMatchPattern inner in
                  (name, text, irrefutablePattern inner))
                bindings
            in
            (* Matches each `as` pattern around <inner>, innermost last. *)
            let within inner fallback =
              List.fold_right
                (fun (name, text, irrefutable) inner ->
                  "(match " ^ name ^ " with | " ^ text ^ " -> " ^ inner
                  ^ (if irrefutable then "" else " | _ -> " ^ fallback)
                  ^ ")")
                bindings inner
            in
            let refutable =
              List.exists (fun (_, _, irrefutable) -> not irrefutable) bindings
            in
            let* guard =
              match guard with
              | `Null -> Ok None
              | condition -> Result.map Option.some (recurse condition)
            in
            let+ body = recurse body in
            let body =
              within body "Builtin.crash \"an as-pattern arm was taken without its pattern\""
            in
            match guard with
            | None when not refutable -> "| " ^ pattern ^ " -> " ^ body
            | None -> "| " ^ pattern ^ " when " ^ within "true" "false" ^ " -> " ^ body
            | Some guard ->
                "| " ^ pattern ^ " when " ^ within guard "false" ^ " -> " ^ body)
        | _ -> Error "Invalid package match case"
      in
      let* argument = recurse argument in
      let+ cases = ResultList.mapResults case (arrayItems cases) in
      "(match " ^ argument ^ " with " ^ String.concat " " cases ^ ")"
  (* `;` after a parenthesised let does not parse here; a discarded binding
     sequences the same way. *)
  | "EStatement", [ _; first; next ] ->
      let* first = recurse first in
      let+ next = recurse next in
      "(let _ = " ^ first ^ " in " ^ next ^ ")"
  | "EPipe", [ _; initial; parts ] ->
      let part element =
        let* name, fields = enumCase element in
        match (name, fields) with
        | "EPipeVariable", [ _; name; args ] ->
            let* name = stringValue name in
            let+ args = renderMany (arrayItems args) in
            name
            ^ if args = [] then "" else " (" ^ String.concat ") (" args ^ ")"
        | "EPipeLambda", [ _; patterns; body ] ->
            let* patterns =
              ResultList.mapResults renderLetPattern (arrayItems patterns)
            in
            let+ body = recurse body in
            "fun " ^ String.concat " " patterns ^ " -> " ^ body
        | "EPipeInfix", [ _; infix; argument ]
        | "EPipeInfix", [ _; infix; argument; _ ] ->
            let* op = infixText infix in
            let+ argument = recurse argument in
            "(" ^ op ^ ") (" ^ argument ^ ")"
        | "EPipeFnCall", [ _; name; typeArgs; args ]
        | "EPipeFnCall", [ _; name; typeArgs; args; _ ] ->
            let* name = resolvedName name in
            if arrayItems args <> [] then application ~offset:1 name typeArgs args
            else
              let+ types =
                ResultList.mapResults renderType (arrayItems typeArgs)
              in
              name
              ^ if types = [] then "" else "<" ^ String.concat ", " types ^ ">"
        | "EPipeEnum", [ _; name; caseName; values ] ->
            let* name = resolvedName name in
            let* leaf = stringValue caseName in
            let+ values = renderMany (arrayItems values) in
            name ^ "." ^ leaf
            ^
            if values = [] then "" else " (" ^ String.concat ") (" values ^ ")"
        | _ -> unsupportedFeature ("the pipe part " ^ name)
      in
      (* A call whose types differ between the two stdlibs takes the piped
         value as argument 0, bound to `piped'`, and converts both ways. *)
      let stage piped element =
        let converted =
          match enumCase element with
          | Ok
              ( ("EPipeFnCall" as _kind),
                ( [ _; name; typeArgs; args ] | [ _; name; typeArgs; args; _ ] ) )
            -> (
              match resolvedName name with
              | Ok name
                when argumentConversions name <> []
                     || Option.is_some (resultConversion name) ->
                  Some (name, typeArgs, args)
              | _ -> None)
          | _ -> None
        in
        match converted with
        | Some (name, typeArgs, args) ->
            let* args = renderMany (arrayItems args) in
            let+ call = renderedApplication name typeArgs ("piped'" :: args) in
            let call =
              match resultConversion name with
              | Some conversion -> convert conversion call
              | None -> call
            in
            "(let piped' = " ^ piped ^ " in " ^ call ^ ")"
        | None ->
            let+ part = part element in
            "(" ^ piped ^ " |> " ^ part ^ ")"
      in
      let* initial = recurse initial in
      List.fold_left
        (fun piped element -> Result.bind piped (fun piped -> stage piped element))
        (Ok initial) (arrayItems parts)
  | _ -> unreadExpression name fields

let parseLocatedEntity kind hash json =
  try
    let root = parse json in
    match (tryField "entity" root, tryField "location" root) with
    | Some _, Some location ->
        let+ location = locationName location in
        { kind; hash; location; json }
    | _ ->
        Error ("Package server returned an invalid located entity for " ^ hash)
  with ex ->
    Error
      ("Package server returned invalid JSON for " ^ hash ^ ": " ^ message ex)

let tryPackageHash element =
  match (tryField "name" element, tryField "location" element) with
  | Some name, Some location -> (
      match (enumCase name, location) with
      | Ok ("Package", [ hash ]), (`Assoc _ as location) -> (
          match (enumCase hash, locationName location) with
          | Ok ("Hash", [ hash ]), Ok name ->
              Option.map
                (fun hash -> (hash, name))
                (Result.to_option (stringValue hash))
          | _ -> None)
      | _ -> None)
  | _ -> None

let distinct values =
  let rec loop found = function
    | [] -> List.rev found
    | value :: rest ->
        if List.mem value found then loop found rest
        else loop (value :: found) rest
  in
  loop [] values

let dependencyRefs json =
  try
    let rec collect element =
      let own = Option.to_list (tryPackageHash element) in
      match element with
      | `Assoc fields ->
          own @ List.concat_map (fun (_, value) -> collect value) fields
      | `List values -> own @ List.concat_map collect values
      | _ -> own
    in
    Ok (distinct (collect (parse json)))
  with ex -> Error ("Could not inspect package dependencies: " ^ message ex)

let renderTraitRef value =
  match (tryField "trait_" value, tryField "typeArgs" value) with
  | Some trait_, Some args ->
      let* name = resolvedName trait_ in
      let+ args = ResultList.mapResults renderType (arrayItems args) in
      name ^ if args = [] then "" else "<" ^ String.concat ", " args ^ ">"
  | _ -> Error "Invalid package trait reference"

let renderTypeParameters types bounds =
  let* types = ResultList.mapResults stringValue (arrayItems types) in
  let* bounds =
    ResultList.mapResults
      (fun bound ->
        match (tryField "param" bound, tryField "trait_" bound) with
        | Some param, Some trait_ ->
            let* param = stringValue param in
            let+ trait_ = renderTraitRef trait_ in
            (param, trait_)
        | _ -> Error "Invalid package trait bound")
      (Option.fold ~none:[] ~some:arrayItems bounds)
  in
  if List.exists (fun (param, _) -> not (List.mem param types)) bounds then
    Error "Package bound refers to an undeclared type parameter"
  else
    Ok
      (if types = [] then ""
       else
         "<"
         ^ String.concat ", "
             (List.map
                (fun param ->
                  let constraints =
                    List.filter_map
                      (fun (name, trait_) ->
                        if name = param then Some trait_ else None)
                      bounds
                  in
                  "'" ^ param
                  ^
                  if constraints = [] then ""
                  else ": " ^ String.concat " + " constraints)
                types)
         ^ ">")

let renderParameters parameters =
  ResultList.mapResults
    (fun element ->
      match (tryField "name" element, tryField "typ" element) with
      | Some name, Some typ ->
          let* name = stringValue name in
          let name =
            NameSyntax.formatIdentifier (NameSyntax.identifierFromText name)
          in
          let+ typ = renderType typ in
          (name, "(" ^ name ^ ": " ^ typ ^ ")")
      | _ -> Error "Invalid package function parameter")
    (arrayItems parameters)

(* Ceilings are trait identity data. Preserve them without enforcing a ceiling
   against implementation effects, which remains outside this compiler scope. *)
let renderTraitCeiling method_ =
  match tryField "permissionCeiling" method_ with
  | None -> Ok ""
  | Some ceiling -> (
      match ceiling with
      | `Null -> Ok ""
      | `List _ as effects ->
          let+ effects =
            ResultList.mapResults
              (fun effect_ ->
                let* name, fields = enumCase effect_ in
                if fields = [] then Ok name
                else Error "Invalid package trait effect")
              (arrayItems effects)
          in
          "{" ^ String.concat ", " effects ^ "} "
      | _ -> Error "Invalid package trait method ceiling")

let renderEntity entity =
  try
    let root = parse entity.json in
    match tryField "entity" root with
    | None -> Error ("Missing package entity " ^ entity.hash)
    | Some value -> (
        let parts = String.split_on_char '.' entity.location in
        match List.rev parts with
        | [] | [ _ ] -> Error ("Invalid package location " ^ entity.location)
        | leaf :: reversedModule -> (
            let leaf = publicName leaf in
            let moduleName = publicName (String.concat "." (List.rev reversedModule)) in
            let prefix body =
              {
                name = "package:" ^ entity.location ^ "@" ^ entity.hash;
                source = "module " ^ moduleName ^ "\n" ^ body;
              }
            in
            match entity.kind with
            | PackageTrait -> (
                match
                  (tryField "typeParams" value, tryField "methods" value)
                with
                | Some types, Some methods ->
                    let* types =
                      renderTypeParameters types (tryField "bounds" value)
                    in
                    let* methods =
                      ResultList.mapResults
                        (fun method_ ->
                          match
                            ( tryField "name" method_,
                              tryField "typeParams" method_,
                              tryField "parameters" method_,
                              tryField "returnType" method_ )
                          with
                          | Some name, Some types, Some parameters, Some result
                            ->
                              let* name = stringValue name in
                              let* types =
                                renderTypeParameters types
                                  (tryField "bounds" method_)
                              in
                              let* parameters = renderParameters parameters in
                              let* ceiling = renderTraitCeiling method_ in
                              let+ result = renderType result in
                              "  let " ^ name ^ types ^ " "
                              ^ String.concat " " (List.map snd parameters)
                              ^ " : " ^ ceiling ^ result
                          | _ -> Error "Invalid package trait method")
                        (arrayItems methods)
                    in
                    Ok
                      (prefix
                         ("trait " ^ leaf ^ types ^ " =\n"
                        ^ String.concat "\n" methods))
                | _ -> Error ("Invalid package trait " ^ entity.location))
            | PackageImpl -> (
                match
                  ( tryField "trait_" value,
                    tryField "traitTypeArgs" value,
                    tryField "self" value,
                    tryField "typeParams" value,
                    tryField "methods" value )
                with
                | Some trait_, Some args, Some self, Some types, Some methods ->
                    let* trait_ = resolvedName trait_ in
                    let* args =
                      ResultList.mapResults renderType (arrayItems args)
                    in
                    let* self = renderType self in
                    let* types =
                      renderTypeParameters types (tryField "bounds" value)
                    in
                    let+ methods =
                      ResultList.mapResults
                        (fun method_ ->
                          match arrayItems method_ with
                          | [ name; target ] ->
                              let* name = stringValue name in
                              let+ target = resolvedName target in
                              "  let " ^ name ^ " = " ^ target
                          | _ -> Error "Invalid package implementation method")
                        (arrayItems methods)
                    in
                    prefix
                      ("impl" ^ types ^ " " ^ trait_
                      ^ (if args = [] then ""
                         else "<" ^ String.concat ", " args ^ ">")
                      ^ " for (" ^ self ^ ") =\n" ^ String.concat "\n" methods)
                | _ ->
                    Error ("Invalid package implementation " ^ entity.location))
            | PackageFunction -> (
                match
                  ( tryField "parameters" value,
                    tryField "typeParams" value,
                    tryField "returnType" value,
                    tryField "body" value )
                with
                | Some parameters, Some typeParams, Some returnType, Some body
                  ->
                    let parameter element =
                      match
                        (tryField "name" element, tryField "typ" element)
                      with
                      | Some name, Some typ ->
                          let* name = stringValue name in
                          let sourceName =
                            NameSyntax.formatIdentifier
                              (NameSyntax.identifierFromText name)
                          in
                          let+ typ = renderType typ in
                          (sourceName, "(" ^ sourceName ^ ": " ^ typ ^ ")")
                      | _ -> Error "Invalid package function parameter"
                    in
                    let* parameters =
                      ResultList.mapResults parameter (arrayItems parameters)
                    in
                    let* types =
                      renderTypeParameters typeParams (tryField "bounds" value)
                    in
                    let* result = renderType returnType in
                    let+ body =
                      renderExpr (List.map fst parameters) entity.location body
                    in
                    prefix
                      ("let " ^ leaf ^ types ^ " "
                      ^ String.concat " " (List.map snd parameters)
                      ^ " : " ^ result ^ " = " ^ body)
                | _ -> Error ("Invalid package function " ^ entity.location))
            | PackageValue -> (
                match tryField "body" value with
                | Some body ->
                    let+ body = renderExpr [] entity.location body in
                    prefix ("val " ^ leaf ^ " = " ^ body)
                | None -> Error ("Invalid package value " ^ entity.location))
            | PackageType -> (
                match tryField "declaration" value with
                | None -> Error ("Invalid package type " ^ entity.location)
                | Some declaration -> (
                    match
                      ( tryField "typeParams" declaration,
                        tryField "definition" declaration )
                    with
                    | Some typeParams, Some definition -> (
                        let* types =
                          renderTypeParameters typeParams
                            (tryField "bounds" declaration)
                        in
                        let* name, fields = enumCase definition in
                        let head = "type " ^ leaf ^ types ^ " = " in
                        match (name, fields) with
                        | "Alias", [ target ] ->
                            let+ typ = renderType target in
                            prefix (head ^ typ)
                        | "Record", [ fields ] ->
                            let field element =
                              match
                                (tryField "name" element, tryField "typ" element)
                              with
                              | Some name, Some typ ->
                                  let* name = stringValue name in
                                  let+ typ = renderType typ in
                                  fieldName name ^ ": " ^ typ
                              | _ -> Error "Invalid package record field"
                            in
                            let+ fields =
                              ResultList.mapResults field (arrayItems fields)
                            in
                            prefix
                              (head ^ "{ " ^ String.concat ", " fields ^ " }")
                        | "Enum", [ cases ] ->
                            let case element =
                              match
                                ( tryField "name" element,
                                  tryField "fields" element )
                              with
                              | Some name, Some fields ->
                                  let* name = stringValue name in
                                  let field element =
                                    match tryField "typ" element with
                                    | Some typ -> renderType typ
                                    | None -> Error "Invalid package enum field"
                                  in
                                  let+ fields =
                                    ResultList.mapResults field
                                      (arrayItems fields)
                                  in
                                  name
                                  ^
                                  if fields = [] then ""
                                  else " of " ^ String.concat " * " fields
                              | _ -> Error "Invalid package enum case"
                            in
                            let+ cases =
                              ResultList.mapResults case (arrayItems cases)
                            in
                            (* The leading bar keeps `type Overflow = | Overflow`
                               an enum; without it a case named like its type
                               reads as an alias of itself. *)
                            prefix (head ^ "| " ^ String.concat " | " cases)
                        | _ ->
                            unsupportedFeature ("the type definition " ^ name)
                        )
                    | _ ->
                        Error
                          ("Invalid package type declaration " ^ entity.location)
                    ))))
  with ex ->
    Error ("Could not render package " ^ entity.location ^ ": " ^ message ex)

let candidatePrefixes isKnownName names =
  names
  |> List.filter (fun name -> not (isKnownName name))
  |> List.concat_map (fun name ->
      let parts = String.split_on_char '.' name in
      List.init
        (max 0 (List.length parts - 1))
        (fun index ->
          String.concat "."
            (List.filteri (fun i _ -> i < List.length parts - index) parts)))
  |> distinct

(* Browsing descends this many module levels below a module it was asked
   about: enough for WrittenTypes.implMemberPath, which places an
   implementation at <module>[.<Type>].<Trait>, without walking a whole
   package tree for every name. *)
let browseDepth = 2

(* Where a written name's declaration can live: the name itself (a leaf, or
   a module) and its parent (the module of a function, or the type or trait
   of a case or method). Browsing a leaf, or a listing with nothing in it,
   continues at its parent, which is how a method's trait module is reached.
   Owners and other distant prefixes are never browsed for their own sake:
   their subtrees hold the whole package tree. *)
let nearbyModules isKnownName names =
  names
  |> List.filter (fun name -> not (isKnownName name))
  |> List.concat_map (fun name ->
      let parts = String.split_on_char '.' name in
      let count = List.length parts in
      List.filter_map
        (fun drop ->
          if count - drop < 1 then None
          else Some (String.concat "." (List.take (count - drop) parts), 0))
        [ 0; 1 ])
  |> List.filter (fun (name, _) -> not (isKnownName name))
  |> distinct

let escapeDataString text =
  let escaped = Buffer.create (String.length text) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~' ->
          Buffer.add_char escaped c
      | _ -> Buffer.add_string escaped (Printf.sprintf "%%%02X" (Char.code c)))
    text;
  Buffer.contents escaped

(* The upstream /:location module browser returns complete LocatedItems and
   direct child modules, including traits and impls. Keep non-trait items in
   the hash index for dependency loading, without importing unrelated bodies. *)
let parseModuleInventory moduleName json =
  try
    let root = parse json in
    match tryField "submodules" root with
    | None -> Ok None
    | Some modules ->
        let* modules =
          ResultList.mapResults
            (fun parts ->
              let* parts =
                ResultList.mapResults stringValue (arrayItems parts)
              in
              let name = String.concat "." parts in
              (* The interpreter resolves `Stdlib.X` inside its own owner, so
                 the children of a module asked for without the owner come
                 back owner-qualified: `Darklang.Stdlib.X.Tests`. *)
              let ownerQualified =
                match parts with
                | _owner :: rest ->
                    String.starts_with ~prefix:(moduleName ^ ".")
                      (String.concat "." rest)
                | [] -> false
              in
              if
                String.starts_with ~prefix:(moduleName ^ ".") name
                || ownerQualified
              then Ok name
              else Error ("Invalid package child module '" ^ name ^ "'"))
            (arrayItems modules)
        in
        let* entities =
          ResultList.collectResults
            (fun (field, kind) ->
              ResultList.mapResults
                (fun item ->
                  match
                    Option.bind (tryField "entity" item) (tryField "hash")
                  with
                  | None -> Error "Package inventory item is missing its hash"
                  | Some hash ->
                      let* hash = parseHashJson (Yojson.Raw.to_string hash) in
                      parseLocatedEntity kind hash (Yojson.Raw.to_string item))
                (Option.fold ~none:[] ~some:arrayItems (tryField field root)))
            [
              ("types", PackageType);
              ("values", PackageValue);
              ("fns", PackageFunction);
              ("traits", PackageTrait);
              ("impls", PackageImpl);
            ]
        in
        Ok (Some (entities, modules))
  with ex -> Error ("Invalid package module inventory: " ^ message ex)

(* A browser leaf may shadow a module. Trait/impl leaves still carry their
   complete body; the route itself supplies the canonical location. *)
let parseBrowserTraitLeaf location json =
  try
    let root = parse json in
    let kind =
      if
        Option.is_some (tryField "trait_" root)
        && Option.is_some (tryField "self" root)
      then Some PackageImpl
      else if Option.is_some (tryField "methods" root) then Some PackageTrait
      else None
    in
    match kind with
    | None -> Ok []
    | Some kind ->
        let* hash =
          match tryField "hash" root with
          | None -> Error "Package browser trait item is missing its hash"
          | Some hash -> parseHashJson (Yojson.Raw.to_string hash)
        in
        let parts = String.split_on_char '.' location in
        let owner = List.hd parts in
        let name = List.hd (List.rev parts) in
        let modules = List.tl parts |> List.rev |> List.tl |> List.rev in
        let located =
          Yojson.Safe.to_string
            (`Assoc
               [
                 ("owner", `String owner);
                 ("modules", `List (List.map (fun name -> `String name) modules));
                 ("name", `String name);
               ])
        in
        let+ entity =
          parseLocatedEntity kind hash
            ("{\"entity\":" ^ json ^ ",\"location\":" ^ located ^ "}")
        in
        [ entity ]
  with ex -> Error ("Invalid package browser trait item: " ^ message ex)

(* The module that holds an item: its location without the leaf. *)
let packageModule location =
  let parts = String.split_on_char '.' location in
  String.concat "." (List.take (max 1 (List.length parts - 1)) parts)

let resolveNames config resolutionEnv knownTraits names =
  (* NameResolution reads `Stdlib.X` as `Darklang.Stdlib.X`, as the
     interpreter does; look the owner-qualified name up too, so a Stdlib item
     the compiler does not embed is fetched under its package location. *)
  let names =
    distinct
      (names
      @ List.filter_map
          (fun name ->
            if String.starts_with ~prefix:"Stdlib." name then
              Some ("Darklang." ^ name)
            else None)
          names
      (* A `pkg'__` name (a --check of an interpreter helper) is fetched
         under the interpreter's `__` name. *)
      @ List.filter_map
          (fun name ->
            let original = interpreterName name in
            if original <> name then Some original else None)
          names)
  in
  let client = PackageIO.create () in
  Fun.protect
    ~finally:(fun () -> PackageIO.dispose client)
    (fun () ->
      let isKnownName name =
        List.mem name knownTraits
        || List.exists
             (fun context ->
               Result.is_ok (NameResolution.resolve context name resolutionEnv))
             [
               NameResolution.Type;
               NameResolution.Callable;
               NameResolution.Value;
             ]
      in
      let fetchLocated kind hash =
        let path =
          "/" ^ kindPath kind ^ "/get/with-location/" ^ escapeDataString hash
        in
        let* result = fetchByHash client config path in
        match result with
        | Missing -> Ok None
        | Found json ->
            let+ entity = parseLocatedEntity kind hash json in
            Some entity
      in
      let shadowedModules = ref StringOrder.Set.empty in
      let rec browse modules visited inventory =
        let below depth names =
          if depth >= browseDepth then []
          else List.map (fun name -> (name, depth + 1)) names
        in
        match modules with
        | [] ->
            (* WrittenTypes.implMemberPath fixes impl locations as
               <module>[.<Type>].<Trait>. Alias-only impls have no child
               method module, so search's module list cannot reveal them. *)
            let traitNames =
              StringOrder.Map.bindings inventory
              |> List.filter_map (fun (_, entity) ->
                  if entity.kind = PackageTrait then Some entity.location
                  else None)
            in
            let probes =
              StringOrder.Set.elements !shadowedModules
              |> List.concat_map (fun location ->
                  List.map
                    (fun trait ->
                      let leaf =
                        List.hd (List.rev (String.split_on_char '.' trait))
                      in
                      location ^ "." ^ leaf)
                    (traitNames @ knownTraits))
              |> distinct
              |> List.filter (fun name ->
                  not (StringOrder.Set.mem name visited))
            in
            if probes = [] then Ok (visited, inventory)
            else
              browse (List.map (fun name -> (name, 0)) probes) visited inventory
        | (name, _) :: rest when StringOrder.Set.mem name visited ->
            browse rest visited inventory
        | (name, depth) :: rest -> (
            let visited = StringOrder.Set.add name visited in
            match findByName client config ("/" ^ escapeDataString name) with
            | Error _ | Ok Missing -> browse rest visited inventory
            | Ok (Found json) ->
                let* parsed = parseModuleInventory name json in
                let* entities, children =
                  match parsed with
                  | Some ([], []) ->
                      (* An empty listing names no module: what the name means
                         lives in its parent, as for a leaf. *)
                      let parent =
                        String.split_on_char '.' name
                        |> List.rev |> List.tl |> List.rev |> String.concat "."
                      in
                      Ok ([], if parent = "" then [] else [ (parent, depth) ])
                  | Some (entities, children) -> Ok (entities, below depth children)
                  | None ->
                      let* entities = parseBrowserTraitLeaf name json in
                      if entities = [] then
                        shadowedModules :=
                          StringOrder.Set.add name !shadowedModules;
                      let path =
                        "/search?modules=" ^ escapeDataString name
                        ^ "&searchDepth=direct&entityTypes=module"
                      in
                      let* children =
                        match findByName client config path with
                        | Error _ | Ok Missing -> Ok []
                        | Ok (Found json) -> (
                            let+ inventory = parseModuleInventory name json in
                            match inventory with
                            | None -> []
                            | Some (_, children) -> children)
                      in
                      let parent =
                        String.split_on_char '.' name
                        |> List.rev |> List.tl |> List.rev |> String.concat "."
                      in
                      (* A leaf's siblings sit at the leaf's own depth. *)
                      Ok
                        ( entities,
                          below depth children
                          @ if parent = "" then [] else [ (parent, depth) ] )
                in
                let* inventory =
                  List.fold_left
                    (fun result entity ->
                      let* inventory = result in
                      match StringOrder.Map.find_opt entity.hash inventory with
                      | Some previous when previous.kind <> entity.kind ->
                          Error
                            ("Package hash has conflicting item kinds: "
                           ^ entity.hash)
                      | Some _ -> Ok inventory
                      | None ->
                          Ok (StringOrder.Map.add entity.hash entity inventory))
                    (Ok inventory) entities
                in
                browse (children @ rest) visited inventory)
      in
      let findRoots () =
        let attempts =
          List.concat_map
            (fun name ->
              List.map
                (fun kind ->
                  let path =
                    "/" ^ kindPath kind ^ "/find/" ^ escapeDataString name
                  in
                  let* result = findByName client config path in
                  match result with
                  | Missing -> Ok []
                  | Found json ->
                      let+ hash = parseHashJson json in
                      [ (kind, hash, name) ])
                allKinds)
            (List.filter
               (fun name -> not (isKnownName name))
               (candidatePrefixes isKnownName names))
        in
        let roots =
          List.concat_map
            (function Ok values -> values | Error _ -> [])
            attempts
        in
        if roots <> [] || List.for_all Result.is_ok attempts then
          Ok (distinct roots)
        else
          match List.find_opt Result.is_error attempts with
          | Some (Error error) -> Error error
          | _ -> Ok []
      in
      let rec load pending visited queued browsed inventory loaded =
        match pending with
        | [] -> Ok (List.rev loaded)
        | (_, hash, _) :: rest when StringOrder.Set.mem hash visited ->
            load rest visited queued browsed inventory loaded
        | (kind, hash, name) :: rest -> (
            let* browsed, inventory =
              match name with
              | Some name when not (StringOrder.Map.mem hash inventory) ->
                  browse [ (packageModule name, 0) ] browsed inventory
              | _ -> Ok (browsed, inventory)
            in
            let* entity =
              match StringOrder.Map.find_opt hash inventory with
              | Some entity -> Ok (Some entity)
              | None -> (
                  match kind with
                  | Some kind -> fetchLocated kind hash
                  | None ->
                      (* Each kind is asked in turn until one has the hash;
                         against the interpreter every miss costs a request. *)
                      Ok
                        (List.find_map
                           (fun kind ->
                             match fetchLocated kind hash with
                             | Ok (Some entity) -> Some entity
                             | _ -> None)
                           [ PackageFunction; PackageType; PackageValue;
                             PackageImpl; PackageTrait ]))
            in
            match entity with
            | None -> Error ("Package dependency " ^ hash ^ " was not found")
            | Some entity ->
                let* dependencies = dependencyRefs entity.json in
                let next =
                  List.filter_map
                    (fun (hash, name) ->
                      (* A hosted `__` helper is fetched even when the
                         compiler has one of the same name: it is rendered
                         under its `pkg'` name. *)
                      if isKnownName name && not (hasInternalSegment name) then None
                      else Some (None, hash, Some name))
                    dependencies
                in
                (* A trait or impl already pending stays where it is. *)
                let discovered =
                  StringOrder.Map.bindings inventory
                  |> List.filter_map (fun (hash, entity) ->
                      if
                        (entity.kind = PackageTrait || entity.kind = PackageImpl)
                        && (not (StringOrder.Set.mem hash visited))
                        && not (StringOrder.Set.mem hash queued)
                      then Some (Some entity.kind, hash, Some entity.location)
                      else None)
                in
                let queued =
                  List.fold_left
                    (fun queued (_, hash, _) -> StringOrder.Set.add hash queued)
                    queued discovered
                in
                load
                  (next @ rest @ discovered)
                  (StringOrder.Set.add hash visited)
                  queued browsed inventory (entity :: loaded))
      in
      let candidates =
        candidatePrefixes isKnownName names
        |> List.filter (fun name -> not (isKnownName name))
      in
      let* browsed, inventory =
        browse
          (nearbyModules isKnownName names)
          StringOrder.Set.empty StringOrder.Map.empty
      in
      let* namedRoots = findRoots () in
      let roots = List.map (fun (kind, hash, _) -> (kind, hash)) namedRoots in
      let inventoryRoots =
        StringOrder.Map.bindings inventory
        |> List.filter_map (fun (hash, entity) ->
            if List.mem entity.location candidates then Some (entity.kind, hash)
            else None)
      in
      let roots = distinct (roots @ inventoryRoots) in
      let* rootEntities =
        ResultList.mapResults
          (fun (kind, hash) ->
            let* entity =
              match StringOrder.Map.find_opt hash inventory with
              | Some entity -> Ok (Some entity)
              | None -> fetchLocated kind hash
            in
            match entity with
            | Some entity -> Ok entity
            | None -> Error ("Package root was not found: " ^ hash))
          roots
      in
      let modules =
        List.map (fun entity -> packageModule entity.location) rootEntities
        |> distinct
      in
      let* browsed, inventory =
        browse (List.map (fun name -> (name, 0)) modules) browsed inventory
      in
      let inventory =
        List.fold_left
          (fun inventory entity ->
            StringOrder.Map.add entity.hash entity inventory)
          inventory rootEntities
      in
      let discovered =
        StringOrder.Map.bindings inventory
        |> List.filter_map (fun (hash, entity) ->
            if entity.kind = PackageTrait || entity.kind = PackageImpl then
              Some (Some entity.kind, hash, Some entity.location)
            else None)
      in
      let* entities =
        load
          (List.map
             (fun entity ->
               (Some entity.kind, entity.hash, Some entity.location))
             rootEntities
          @ discovered)
          StringOrder.Set.empty StringOrder.Set.empty browsed inventory []
      in
      (* Trait implementations are loaded by discovery, beside whatever the
         roots need; one of them over a type this compiler lacks (an impl for
         Decimal, say) must not fail a program that never uses it. What the
         roots reach by reference still fails with its reason. *)
      let byHash =
        List.fold_left
          (fun map entity -> StringOrder.Map.add entity.hash entity map)
          StringOrder.Map.empty entities
      in
      let rec reach seen = function
        | [] -> seen
        | hash :: rest when StringOrder.Set.mem hash seen -> reach seen rest
        | hash :: rest -> (
            let seen = StringOrder.Set.add hash seen in
            match StringOrder.Map.find_opt hash byHash with
            | None -> reach seen rest
            | Some entity ->
                let next =
                  match dependencyRefs entity.json with
                  | Ok refs -> List.map fst refs
                  | Error _ -> []
                in
                reach seen (next @ rest))
      in
      let needed =
        reach StringOrder.Set.empty
          (List.map (fun entity -> entity.hash) rootEntities)
      in
      (* A discovered implementation of a trait the compiler already has, for
         a type it already has, duplicates the compiler's own: the
         interpreter's `Int64.Display` beside the embedded one makes every
         Display call on Int64 ambiguous. Those are left out. *)
      (* Checking `Decimal.Add.add` makes the impl around it a root too; it
         still duplicates the compiler's, and its methods compile as fns. *)
      let referenced =
        reach StringOrder.Set.empty
          (List.filter_map
             (fun entity ->
               if entity.kind = PackageImpl then None else Some entity.hash)
             rootEntities)
      in
      let duplicatesEmbedded entity =
        (* A trait the compiler declares under the same name (the
           interpreter's own Darklang.Stdlib.BitwiseXor, listed beside a
           Darklang.Stdlib fn) is the compiler's: a second declaration
           would clash, and calls name it either way. *)
        (entity.kind = PackageTrait && isKnownName entity.location)
        || entity.kind = PackageImpl
        && (not (StringOrder.Set.mem entity.hash referenced))
        &&
        match tryField "entity" (parse entity.json) with
        | None -> false
        | Some value -> (
            match (tryField "trait_" value, tryField "self" value) with
            | Some trait_, Some self -> (
                match (resolvedName trait_, renderType self) with
                | Ok trait_, Ok self ->
                    let base =
                      match String.index_opt self '<' with
                      | Some index -> String.sub self 0 index
                      | None -> self
                    in
                    isKnownName trait_
                    && (not (String.contains base '.') || isKnownName base)
                | _ -> false)
            | _ -> false)
      in
      let entities =
        List.filter (fun entity -> not (duplicatesEmbedded entity)) entities
      in
      (* The method fns of an implementation left out above went with it:
         a fn stays only when the roots or a kept trait or impl reach it. *)
      let reachable =
        reach StringOrder.Set.empty
          (List.map (fun entity -> entity.hash) rootEntities
          @ List.filter_map
              (fun entity ->
                if entity.kind = PackageImpl || entity.kind = PackageTrait then
                  Some entity.hash
                else None)
              entities)
      in
      let entities =
        List.filter
          (fun entity ->
            entity.kind <> PackageFunction
            || StringOrder.Set.mem entity.hash reachable)
          entities
      in
      let* rendered =
        ResultList.mapResults
          (fun entity ->
            match renderEntity entity with
            | Ok source -> Ok (Some source)
            | Error _ when not (StringOrder.Set.mem entity.hash needed) ->
                Ok None
            | Error message -> Error message)
          entities
      in
      (* Equal type declarations share a hash, so one hash can have several
         names: ProgramTypes.TypeDeclaration.RecordField and
         ProgramTypes.PackageFn.Parameter are one record. The entity arrives
         under one of them; every other name the code uses is declared as an
         alias of it. Equal fns share a hash too, and one is written again
         under each other name, a root's name included. Equal vals do as well,
         and each other name is a val that reads the one that arrived. *)
      let declared =
        List.fold_left
          (fun names entity -> StringOrder.Set.add entity.location names)
          StringOrder.Set.empty entities
      in
      let aliases =
        List.concat_map
          (fun entity ->
            match dependencyRefs entity.json with Ok refs -> refs | Error _ -> [])
          entities
        @ List.map (fun (_, hash, name) -> (hash, name)) namedRoots
        |> List.filter_map (fun (hash, name) ->
            match StringOrder.Map.find_opt hash byHash with
            | Some target
              when (target.kind = PackageType || target.kind = PackageFunction
                    || target.kind = PackageValue)
                   && (not (StringOrder.Set.mem name declared))
                   && (not (isKnownName name))
                   && List.length (String.split_on_char '.' name) > 1 ->
                Some (name, target)
            | _ -> None)
        |> List.sort_uniq (fun (a, _) (b, _) -> String.compare a b)
      in
      let* aliasSources =
        ResultList.mapResults
          (fun (name, target) ->
            let parts = String.split_on_char '.' name in
            let leaf = publicName (List.hd (List.rev parts)) in
            let moduleName =
              publicName (String.concat "." (List.rev (List.tl (List.rev parts))))
            in
            if target.kind = PackageFunction then
              renderEntity { target with location = name }
            else if target.kind = PackageValue then
              Ok
                {
                  name = "package:" ^ name ^ "@" ^ target.hash;
                  source =
                    "module " ^ moduleName ^ "\nval " ^ leaf ^ " = "
                    ^ publicName target.location;
                }
            else
            let* types =
              match
                Option.bind (tryField "entity" (parse target.json)) (fun value ->
                    tryField "declaration" value)
              with
              | Some declaration -> (
                  match tryField "typeParams" declaration with
                  | Some params -> renderTypeParameters params None
                  | None -> Ok "")
              | None -> Ok ""
            in
            Ok
              {
                name = "package:" ^ name ^ "@" ^ target.hash;
                source =
                  "module " ^ moduleName ^ "\ntype " ^ leaf ^ types ^ " = "
                  ^ publicName target.location ^ types;
              })
          aliases
      in
      Ok (List.filter_map Fun.id rendered @ aliasSources))

let resolveWritten ?(knownTraits = []) config resolutionEnv units =
  let* names = WrittenSource.qualifiedNames units in
  resolveNames config resolutionEnv knownTraits names

let withClient f =
  let client = PackageIO.create () in
  Fun.protect ~finally:(fun () -> PackageIO.dispose client) (fun () -> f client)

let locatedByHash client config kind hash =
  let path = "/" ^ kindPath kind ^ "/get/with-location/" ^ escapeDataString hash in
  let* result = fetchByHash client config path in
  match result with
  | Missing -> Ok None
  | Found json -> Result.map Option.some (parseLocatedEntity kind hash json)

(* The fn [hash] names, as an executable's entry calls it, with its
   parameter and return types as written. *)
let entryFunction config hash =
  withClient (fun client ->
      let* entity = locatedByHash client config PackageFunction hash in
      match entity with
      | None -> Ok None
      | Some entity -> (
          try
            match tryField "entity" (parse entity.json) with
            | None -> Error ("Package server returned no fn for " ^ hash)
            | Some fn ->
                let parameterType parameter =
                  match tryField "typ" parameter with
                  | Some typ -> renderType typ
                  | None -> Error ("Invalid fn parameter for " ^ hash)
                in
                let* parameters =
                  ResultList.mapResults parameterType
                    (Option.fold ~none:[] ~some:arrayItems
                       (tryField "parameters" fn))
                in
                let* returnType =
                  match tryField "returnType" fn with
                  | Some typ -> renderType typ
                  | None -> Error ("Invalid fn return type for " ^ hash)
                in
                Ok (Some (publicName entity.location, parameters, returnType))
          with ex -> Error ("Invalid package fn " ^ hash ^ ": " ^ message ex)))

type root = Hash of string | Name of string

(* Spelled as the checker spells an item, with `Stdlib.` under its owner. *)
let canonicalName name =
  let name = publicName name in
  if String.starts_with ~prefix:"Stdlib." name then "Darklang." ^ name
  else name

(* The items from [root] to [target], with their hashes, following package
   references breadth first. Like resolution, it skips what the compiler defines itself, so it
   reads only answers the compile already fetched. *)
let callPath config resolutionEnv root target =
  let known name =
    (not (hasInternalSegment name))
    && List.exists
         (fun context ->
           Result.is_ok (NameResolution.resolve context name resolutionEnv))
         [ NameResolution.Type; NameResolution.Callable; NameResolution.Value ]
  in
  let target = canonicalName target in
  withClient (fun client ->
      let located hash =
        List.find_map
          (fun kind ->
            match locatedByHash client config kind hash with
            | Ok entity -> entity
            | Error _ -> None)
          [ PackageFunction; PackageValue; PackageType; PackageImpl; PackageTrait ]
      in
      let rootHash =
        match root with
        | Hash hash -> Some hash
        | Name name ->
            List.find_map
              (fun (kind, name) ->
                match
                  findByName client config
                    ("/" ^ kindPath kind ^ "/find/" ^ escapeDataString name)
                with
                | Ok (Found json) -> Result.to_option (parseHashJson json)
                | _ -> None)
              (List.concat_map
                 (fun kind -> [ (kind, interpreterName name); (kind, canonicalName (interpreterName name)) ])
                 [ PackageFunction; PackageValue ])
      in
      let rec walk budget visited = function
        | [] -> None
        | _ when budget = 0 -> None
        | (hash, _) :: rest when StringOrder.Set.mem hash visited ->
            walk budget visited rest
        | (hash, reversed) :: rest -> (
            let visited = StringOrder.Set.add hash visited in
            match located hash with
            | None -> walk (budget - 1) visited rest
            | Some entity ->
                let reversed = (publicName entity.location, hash) :: reversed in
                if canonicalName entity.location = target then
                  Some (List.rev reversed)
                else
                  let next =
                    match dependencyRefs entity.json with
                    | Ok refs ->
                        List.filter_map
                          (fun (hash, name) ->
                            if known name then None else Some (hash, reversed))
                          refs
                    | Error _ -> []
                  in
                  walk (budget - 1) visited (rest @ next))
      in
      Option.bind rootHash (fun hash -> walk 2000 StringOrder.Set.empty [ (hash, []) ]))
