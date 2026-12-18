(* ParserSupport.ml - Preserve the parser's explicit state and scoped restoration. *)
open Tokenizer
open Lexer
module WT = WrittenTypes

(*
   Stable diagnostic codes — documented in GRAMMAR.md; editors/tests key on
   these, never on the message text.
   expected X, found Y
   missing closing delimiter (opener in `related`)
   invalid escape/codepoint in a literal
   integer literal out of range
   nesting beyond the recursion cap
   stray token inside a construct
   pipe RHS isn't a valid segment
   invalid match pattern shape
   unknown effect name in a `:{…}` row
   malformed interpolation body/braces
   parser step budget exhausted (parser bug)
   tokenizer-level recovery (unterminated literal, …)
*)
type diagnosticSeverity = DiagError | DiagWarning

module DiagnosticCode = struct
  let expected = "PARSE-EXPECTED"
  let bound = "PARSE-BOUND"
  let unclosed = "PARSE-UNCLOSED"
  let escape = "PARSE-ESCAPE"
  let intRange = "PARSE-INT-RANGE"
  let tooDeep = "PARSE-TOO-DEEP"
  let unexpected = "PARSE-UNEXPECTED"
  let pipeSegment = "PARSE-PIPE-SEGMENT"
  let pattern = "PARSE-PATTERN"
  let effect_ = "PARSE-EFFECT"
  let interpolation = "PARSE-INTERPOLATION"
  let internalLoop = "PARSE-INTERNAL-LOOP"
  let lex = "LEX"
end

(*
   one of DiagnosticCode — stable across releases
   secondary locations, e.g. the opening delimiter of an unclosed pair
*)
type diagnostic = {
  code : string;
  severity : diagnosticSeverity;
  range : tokenRange;
  message : string;
  related : (tokenRange * string) list;
  hint : string option;
}

type parseResult = {
  parsed : WT.parsedFile option;
  diagnostics : diagnostic list;
}

(*
   One offside scope: the current statement's anchor column (`stmtCol`; -1 = none)
   and `stmtExact`, a flag marking a parenthesized body — there the closing `)`
   is the real delimiter, so only a token at EXACTLY the anchor column starts a
   new statement; dedented continuations (`|> (fn\n  args-below-callee)`) stay
   part of the current one. Constructs enter scopes only through the `with*`
   helpers in `parseTokens`, so prior state is restored by construction.
*)
type offsideScope = { mutable stmtCol : int; mutable stmtExact : bool }

(*
   All parser state, threaded explicitly through every parse function (no
   closure): the token stream, the diagnostics sink, and the offside/recovery
   registers. One value per parse; `parseTokens` constructs it.
   the token stream being parsed
   = toks.Length, cached (read on every bounds check)
   parse errors collected during recovery
   offside anchor stack (a frame per let/if/match/paren body)
   `|` is both bitwise-or and the match-arm separator. Each anchor records an
   enclosing match's arm row and column so `barStartsArm` leaves arm-position
   bars for `parseMatch`. Regions where an arm cannot start clear the anchors.
   Closing a nested generic like `Dict<List<Int>>` ends in `>>`, which the
   lexer produces as ONE token but which must close TWO levels. Closing the
   inner `List<Int>` uses only the first `>`, so the second is "left over"
   for the outer `Dict<…>` to close. `pendingGt` counts those left-over `>`s;
   `pendingGtRange` is the source range of the next one to spend.
   start column of the declaration being parsed (-1 = none); a token at-or-left ends the construct
   current recursion depth — stack-overflow guard (see `maxDepth`)
   a guard aborted the parse; silences the unwind's cascade of secondary diagnostics
   parseExpr/pattern/type entry count — the no-progress backstop (see
   `outOfFuel`); any runaway loop exhausts it and abandons with a
   diagnostic instead of hanging
   How deeply string interpolations are nested. Each `{expr}` body is parsed
   by a FRESH recursive `parseTokens`, whose own `depth` guard restarts at 0 —
   so `depth` can't see an interpolation bomb like `$"{$"{$"…"}"}"`, where the
   nesting is in the chain of recursive parses, not one deep expression.
   Threaded as parent + 1 and capped at `maxInterpNesting` to stay stack-safe.
*)
type parserState = {
  toks : spannedToken array;
  tokenCount : int;
  diagnostics : diagnostic list ref;
  scopes : offsideScope Stack.t;
  mutable matchArms : (int * int) list;
  mutable pendingGt : int;
  mutable pendingGtRange : tokenRange;
  mutable declAnchor : int;
  mutable depth : int;
  mutable abandoned : bool;
  mutable steps : int;
  interpDepth : int;
}

module ItemScope = struct
  type t = Script | Module
end

let makeState interpDepth toks =
  let scopes = Stack.create () in
  Stack.push { stmtCol = -1; stmtExact = false } scopes;
  {
    toks;
    tokenCount = Array.length toks;
    diagnostics = ref [];
    scopes;
    matchArms = [];
    pendingGt = 0;
    pendingGtRange = WT.synthRange;
    declAnchor = -1;
    depth = 0;
    abandoned = false;
    steps = 0;
    interpDepth;
  }

let diagnosticOfValidationIssue (issue : Validation.issue) =
  {
    code = Validation.IssueCode.toString issue.Validation.code;
    severity = DiagError;
    range = issue.Validation.range;
    message = issue.Validation.message;
    related = issue.Validation.related;
    hint = issue.Validation.hint;
  }

let infixOf = function
  | TPlus -> Some (WT.InfixFnCall WT.ArithmeticPlus)
  | TMinus -> Some (WT.InfixFnCall WT.ArithmeticMinus)
  | TStar -> Some (WT.InfixFnCall WT.ArithmeticMultiply)
  | TSlash -> Some (WT.InfixFnCall WT.ArithmeticDivide)
  | TPercent -> Some (WT.InfixFnCall WT.ArithmeticModulo)
  | TEqEq -> Some (WT.InfixFnCall WT.ComparisonEquals)
  | TNeq -> Some (WT.InfixFnCall WT.ComparisonNotEquals)
  | TLt -> Some (WT.InfixFnCall WT.ComparisonLessThan)
  | TGt -> Some (WT.InfixFnCall WT.ComparisonGreaterThan)
  | TLte -> Some (WT.InfixFnCall WT.ComparisonLessThanOrEqual)
  | TGte -> Some (WT.InfixFnCall WT.ComparisonGreaterThanOrEqual)
  | TAnd -> Some (WT.BinOp WT.BinOpAnd)
  | TOr -> Some (WT.BinOp WT.BinOpOr)
  | TStarStar -> Some (WT.InfixFnCall WT.ArithmeticPower)
  | TBitAnd -> Some (WT.InfixFnCall WT.BitwiseAnd)
  | TBar -> Some (WT.InfixFnCall WT.BitwiseOr)
  | TBitXor -> Some (WT.InfixFnCall WT.BitwiseXor)
  | TShl -> Some (WT.InfixFnCall WT.ShiftLeft)
  | TShr -> Some (WT.InfixFnCall WT.ShiftRight)
  | _ -> None
[@@warning "-4"]

(*
   The one definition of "an integer-literal token" — `canStartAtom` and
   `canStartPattern` both build on it so the lists can't drift from each other.
   Matched EXHAUSTIVELY (no `_`): a new `Token` case won't compile until it's
   classified here, so a new integer type can't silently fall through to `false`
   — the drift that once made `| Ok 5y ->` unparseable while `Ok 5y` worked.
*)
let isIntLit = function
  | TInt _ | TInt64 _ | TInt8 _ | TUInt8 _ | TInt16 _ | TUInt16 _ | TInt32 _
  | TUInt32 _ | TUInt64 _ | TInt128 _ | TUInt128 _ ->
      true
  | TFloat _ | TFloat32 _ | TDecimal _ | TStringLit _ | TCharLit _
  | TInterpString | TTrue | TFalse
  | TPlus | TPlusPlus | TMinus | TStar | TStarStar | TSlash | TLParen | TRParen
  | TLet | TVal | TIn | TIf | TElif | TThen | TElse | TType | TTrait | TImpl
  | TCons | TColon | TComma | TSemicolon | TDot | TLBrace | TRBrace | TBar | TOf
  | TMatch | TWith | TFun | TArrow | TUnderscore | TWhen | TLBracket | TRBracket
  | TEquals | TEqEq | TNeq | TLt | TGt | TLte | TGte | TAnd | TOr | TQuestion
  | TNot | TPipe | TDotDotDot | TPercent | TShl | TShr | TBitAnd | TBitXor
  | TBitNot | TAt | TIdent _ | TEOF ->
      false

(*
   a record/anonymous-record/update `{ … }` can be a function argument, e.g.
   `parseArgs tail { acc with port = p }`
   prefix `!`/`~`: `f !x` is `f (!x)`. Unambiguous — neither token has an
   infix reading, and `!=` lexes as one token, so `a != b` is untouched.
*)
let canStartAtom token =
  isIntLit token
  || List.mem token
       [
         TTrue;
         TFalse;
         TInterpString;
         TLParen;
         TLBracket;
         TLBrace;
         TNot;
         TBitNot;
       ]
  ||
  match token with
  | TFloat _ | TFloat32 _ | TDecimal _ | TCharLit _ | TStringLit _ | TIdent _
    ->
      true
  | _ -> false
[@@warning "-4"]

(*
   `TMinus` is included so a negative-literal enum-pattern field (`| Ok -4y ->`)
   parses; parsePatternBase's TMinus case handles it.
*)
let canStartPattern token =
  isIntLit token
  || List.mem token [ TUnderscore; TMinus; TTrue; TFalse; TLParen; TLBracket ]
  ||
  match token with
  | TFloat _ | TCharLit _ | TStringLit _ | TIdent _ -> true
  | _ -> false
[@@warning "-4"]

(*
   tokens that close/separate a block — another statement can't start with these
*)
let closesOrSeparates token =
  List.mem token
    [
      TRParen;
      TRBracket;
      TRBrace;
      TSemicolon;
      TComma;
      TIn;
      TThen;
      TElse;
      TWith;
      TArrow;
      TEOF;
    ]

(*
   tokens hole-recovery must never consume: closing/separating tokens (the enclosing
   construct needs them to close cleanly) and declaration starters (the next
   declaration must survive a broken one before it)
*)
let isRecoveryBarrier token =
  closesOrSeparates token || List.mem token [ TLet; TType; TTrait; TImpl; TVal ]

let maxDepth = 200

let tok state index =
  if index < state.tokenCount then state.toks.(index).token else TEOF

let rng state index =
  if index < state.tokenCount then state.toks.(index).range
  else state.toks.(state.tokenCount - 1).range

(*
   raw source text of the token (e.g. a type variable `'a` lexes to an
   ident "a" but its text keeps the leading tick)
*)
let txt state index =
  if index < state.tokenCount then state.toks.(index).text else ""

(* A record field may be named by a keyword (`r.type`, `{ type = 1 }`). *)
let fieldTok state index =
  let text = txt state index in
  if
    text <> ""
    && text.[0] >= 'a' && text.[0] <= 'z'
    && String.for_all
         (fun c ->
           (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
           || (c >= '0' && c <= '9') || c = '_')
         text
  then TIdent text
  else tok state index

(*
   `///` doc comment attached to the token at `i` (a declaration keyword), if any
*)
let docOf state index =
  if index < state.tokenCount then
    Option.value ~default:"" state.toks.(index).docComment
  else ""

(*
   Zero-width range at `r`'s end: the range for a synthetic/missing node (an
   absent `>`, a bare tuple's missing parens, an unsplit int suffix) — points at
   "where it should be" without claiming any real source characters.
*)
let zeroWidthAtEnd range = { start = range.end_; end_ = range.end_ }
let span first last = { start = first.start; end_ = last.end_ }

let advancePos position text count =
  let chars = Text.scalars text in
  let current = ref position in
  for index = 0 to min count (Array.length chars) - 1 do
    current :=
      if chars.(index) = 10 then { row = !current.row + 1; column = 0 }
      else { !current with column = !current.column + 1 }
  done;
  !current

let splitTrailingRange state index trailingLength =
  let whole = rng state index and text = txt state index in
  let boundary =
    advancePos whole.start text (max 0 (Text.length text - trailingLength))
  in
  ( { start = whole.start; end_ = boundary },
    { start = boundary; end_ = whole.end_ } )

(* a bare number has an empty suffix: it takes its type from where it stands *)
let int64Ranges state index =
  let whole = rng state index and text = txt state index in
  let last = if text = "" then '_' else text.[String.length text - 1] in
  if last >= '0' && last <= '9' then
    (whole, { start = whole.end_; end_ = whole.end_ })
  else splitTrailingRange state index 1

let literalTextRanges state index delimiter =
  let whole = rng state index and text = txt state index in
  let length = Text.length text and delimiterLength = Text.length delimiter in
  let hasClose =
    length >= delimiterLength * 2 && String.ends_with ~suffix:delimiter text
  in
  let openEnd = advancePos whole.start text (min delimiterLength length) in
  let contentEnd =
    advancePos whole.start text
      (if hasClose then length - delimiterLength else length)
  in
  let closeEnd = if hasClose then whole.end_ else contentEnd in
  ( { start = whole.start; end_ = openEnd },
    { start = openEnd; end_ = contentEnd },
    { start = contentEnd; end_ = closeEnd } )

(*
   set when a guard abandons the parse: suppresses the cascade of secondary
   diagnostics from the unwinding frames
*)
let errFull state code index message related hint =
  if not state.abandoned then
    state.diagnostics :=
      {
        code;
        severity = DiagError;
        range = rng state index;
        message;
        related;
        hint;
      }
      :: !(state.diagnostics)

let err state code index message = errFull state code index message [] None

(*
   what the parser is looking at, for "expected X, found Y" messages
*)
let foundDesc state index =
  if index >= state.tokenCount || tok state index = TEOF then "end of file"
  else
    let text =
      String.concat "\\n" (String.split_on_char '\n' (txt state index))
    in
    let chars = Text.scalars text in
    if Array.length chars > 24 then
      "'" ^ Text.ofScalars (Array.sub chars 0 24) ^ "…'"
    else "'" ^ text ^ "'"

let errExpected state index expected =
  err state DiagnosticCode.expected index
    ("expected " ^ expected ^ ", found " ^ foundDesc state index)

(*
   a missing closing delimiter: point back at its opener
*)
let errUnclosed state index closing opening openRange =
  errFull state DiagnosticCode.unclosed index
    (Printf.sprintf "expected '%s' to close the '%s' at line %d:%d, found %s"
       closing opening (openRange.start.row + 1)
       (openRange.start.column + 1)
       (foundDesc state index))
    [ (openRange, "the '" ^ opening ^ "' opened here") ]
    None

(*
   --- recursion-depth guard ---
   parseExpr/parseTypeRef/parsePatternBase recurse per nesting level, so a
   pathological `((((…` can overflow the stack before diagnostics are returned.
   At the cap we diagnose once and skip to
   EOF. Generated E2E batches can contain several hundred nested `let`
   bindings, so the cap must permit those while still guarding against a
   runaway recursive parse.
   No-progress backstop: each parseExpr/parsePatternBase/parseTypeRef entry
   spends one step. A real parse of n tokens uses ≪ 300·n (corpus-measured); a
   loop that stops consuming tokens spends them forever — so exhaustion means a
   parser bug, and we abandon with a diagnostic instead of hanging the host.
*)
let outOfFuel state index =
  state.steps <- state.steps + 1;
  if state.steps <= 4000 + (state.tokenCount * 300) then false
  else begin
    errFull state DiagnosticCode.internalLoop index
      "internal parser error: step budget exhausted (parser loop?); parsing \
       abandoned"
      []
      (Some
         "please report this — it indicates a parser bug, not a problem with \
          your code");
    state.abandoned <- true;
    true
  end

let tooDeep state index =
  if state.depth < maxDepth then false
  else begin
    errFull state DiagnosticCode.tooDeep index
      (Printf.sprintf "nesting too deep (over %d levels); parsing abandoned"
         maxDepth)
      [] (Some "split the expression with intermediate `let` bindings");
    state.abandoned <- true;
    true
  end

(*
   A sized-int literal whose magnitude is the type's |MinValue| lexes to
   MinValue (so the NEGATED literal can exist: `-128y`); consumed WITHOUT the
   minus, the written magnitude is out of range — diagnose instead of silently
   wrapping (`128y` is NOT -128). Only the negating TMinus branches consume
   these tokens without passing through here.
*)
let checkBareMinMagnitude state index =
  let minimum =
    match tok state index with
    | TInt8 value -> value = -128
    | TInt16 value -> value = -32768
    | TInt32 value -> value = Int32.min_int
    | TInt64 value -> value = Int64.min_int
    | TInt128 value -> Z.equal value (Z.neg (Z.shift_left Z.one 127))
    | _ -> false
  in
  if minimum then
    let text = txt state index in
    errFull state DiagnosticCode.intRange index
      ("integer literal " ^ text
     ^ " is out of range (this magnitude is only valid negated: -" ^ text ^ ")"
      )
      []
      (Some ("write it negated: -" ^ text))
[@@warning "-4"]

(* Validate the source's decimal precision before constructing written digits.
   Both expressions and patterns use this path; formatting never determines
   literal acceptance or the decimal representation used during lowering. *)
let floatParts state index value =
  let text = txt state index in
  (* `1.5f64` is a Float spelled with its width. *)
  let text =
    if String.ends_with ~suffix:"f64" text then
      String.sub text 0 (String.length text - 3)
    else text
  in
  match FloatLiteral.parse text value with
  | Ok parts -> parts
  | Error error ->
      let code, message = FloatLiteral.diagnostic error in
      err state code index message;
      ("0", "0")

(* The exact decimal digits of a finite float, as (whole, fraction). *)
let exactFloatParts value =
  let bits = Int64.bits_of_float (Float.abs value) in
  let exponent = Int64.to_int (Int64.shift_right_logical bits 52) land 0x7ff in
  let mantissa = Z.of_int64 (Int64.logand bits 0xFFFFFFFFFFFFFL) in
  let significand, power =
    if exponent = 0 then (mantissa, -1074)
    else (Z.add mantissa (Z.shift_left Z.one 52), exponent - 1075)
  in
  if power >= 0 then (Z.to_string (Z.shift_left significand power), "0")
  else
    let places = -power in
    let digits = Z.to_string (Z.mul significand (Z.pow (Z.of_int 5) places)) in
    let padding = max 0 (places + 1 - String.length digits) in
    let padded = String.make padding '0' ^ digits in
    let cut = String.length padded - places in
    let rec trim fraction =
      let length = String.length fraction in
      if length > 1 && fraction.[length - 1] = '0' then
        trim (String.sub fraction 0 (length - 1))
      else fraction
    in
    (String.sub padded 0 cut, trim (String.sub padded cut places))

(* A Float32 or Decimal literal is a value of the root sum that holds it:
   `1.5f32` is `FLOAT32(1.5)`, the binary32 nearest the digits held as the
   Float of exactly that value, and `1.10dec` is `DECIMAL(110, 2)`. *)
let rootCase range typeName caseName fields =
  WT.EEnum
    ( range,
      {
        WT.range;
        modules = [];
        typ = { WT.range; name = typeName };
        typeArgs = [];
      },
      (range, caseName),
      fields,
      range )

let float32Parts state index text =
  let nearest =
    Int32.float_of_bits
      (Int32.bits_of_float (Option.value (float_of_string_opt text) ~default:0.))
  in
  if Float.is_finite nearest then exactFloatParts nearest
  else (
    err state "PARSE-FLOAT-RANGE" index
      ("Float32 literal out of range: " ^ text ^ "f32");
    ("0", "0"))

let float32Literal state index negative range text =
  let whole, fraction = float32Parts state index text in
  rootCase range "Float32" "FLOAT32" [ WT.EFloat (range, negative, whole, fraction) ]

let decimalParts state index text =
  let whole, fraction =
    match String.index_opt text '.' with
    | Some point ->
        ( String.sub text 0 point,
          String.sub text (point + 1) (String.length text - point - 1) )
    | None -> (text, "")
  in
  let unscaled = Z.of_string (whole ^ fraction) in
  let scale = String.length fraction in
  if scale > 28 || Z.geq unscaled (Z.shift_left Z.one 96) then (
    err state "PARSE-DECIMAL-RANGE" index
      ("Decimal literal out of range: " ^ text ^ "dec");
    (Z.zero, 0))
  else (unscaled, scale)

let decimalLiteral state index negative range text =
  let unscaled, scale = decimalParts state index text in
  rootCase range "Decimal" "DECIMAL"
    [
      WT.EInt (range, (range, if negative then Z.neg unscaled else unscaled));
      WT.EInt64 (range, (range, Int64.of_int scale), range);
    ]

(*
   Reject invalid escapes / codepoints in string, char, and interpolated-string
   literals (triple-quoted forms are raw, so skipped). A diagnostic here becomes a
   `ParseError.Message` — the escape is otherwise silently error-recovered.
*)
let stripDelims raw lead close =
  let start =
    if String.starts_with ~prefix:lead raw then String.length lead else 0
  in
  let stop =
    if String.length raw > start && String.ends_with ~suffix:close raw then
      String.length raw - String.length close
    else String.length raw
  in
  if stop > start then String.sub raw start (stop - start) else ""

let validateLiterals state =
  for index = 0 to state.tokenCount - 1 do
    let text = txt state index in
    match state.toks.(index).token with
    | TStringLit _ when not (String.starts_with ~prefix:"\"\"\"" text) ->
        if Lexer.hasInvalidEscape (stripDelims text "\"" "\"") then
          err state DiagnosticCode.escape index
            "Invalid escape sequence or codepoint in string literal"
    | TCharLit value ->
        if Lexer.hasInvalidEscape (stripDelims text "'" "'") then
          err state DiagnosticCode.escape index
            "Invalid escape sequence or codepoint in character literal";
        if List.length (Text.graphemeClusters value) <> 1 then
          err state DiagnosticCode.escape index
            "Character literal must contain exactly one grapheme"
    | TInterpString when not (String.starts_with ~prefix:"$\"\"\"" text) ->
        let inner = stripDelims text "$\"" "\"" in
        if Lexer.hasInvalidEscapeInterp inner then
          err state DiagnosticCode.escape index
            "Invalid escape sequence or codepoint in interpolated string";
        if Lexer.hasSingleCloseBraceInterp inner false then
          err state DiagnosticCode.interpolation index
            "Single '}' in interpolated string text; use '}}' or '\\}' for a \
             literal brace"
    | TInterpString ->
        let inner = stripDelims text "$\"\"\"" "\"\"\"" in
        if Lexer.hasSingleCloseBraceInterp inner true then
          err state DiagnosticCode.interpolation index
            "Single '}' in raw interpolated string text; use '}}' for a \
             literal brace"
    | _ -> ()
  done
[@@warning "-4"]

(*
   qualified name: ident (. ident)*  → (modules, finalIdent, nextIndex)
   only step into `.seg` as a module path when the CURRENT segment is
   uppercase (a module); a lowercase ident's `.field` is postfix access,
   left for parsePostfix to handle.
   previous segment becomes a module, with the dot range
   Matches a written type name against the primitive types.
*)
let parseQualified state index =
  let first : WT.identifier =
    match tok state index with
    | TIdent name -> { WT.range = rng state index; name }
    | _ ->
        errExpected state index "an identifier";
        { WT.range = rng state index; name = "_" }
  in
  let rec scan reversed (current : WT.identifier) next =
    let upper = NameSyntax.isUpperIdentifier current.WT.name in
    match (tok state next, tok state (next + 1)) with
    | TDot, TIdent name when upper ->
        scan
          ((current, rng state next) :: reversed)
          { WT.range = rng state (next + 1); name }
          (next + 2)
    | _ -> (List.rev reversed, current, next)
  in
  scan [] first (index + 1)
[@@warning "-4"]

(*
   `>>` lexes as one TShr token but closes two generic levels. `state.pendingGt`
   carries the leftover `>` to the enclosing type so `List<List<T>>` parses.
   Close one generic level (`>`), splitting a `>>` (TShr) into one consumed `>`
   and one pending. Returns (close-`>` range, next index).
*)
let expectGt state index =
  if state.pendingGt > 0 then begin
    state.pendingGt <- state.pendingGt - 1;
    (state.pendingGtRange, index)
  end
  else if tok state index = TGt then (rng state index, index + 1)
  else if tok state index = TShr then begin
    let range = rng state index in
    let middle = { row = range.start.row; column = range.start.column + 1 } in
    state.pendingGtRange <- { start = middle; end_ = range.end_ };
    state.pendingGt <- state.pendingGt + 1;
    ({ start = range.start; end_ = middle }, index + 1)
  end
  else begin
    errExpected state index "'>'";
    (zeroWidthAtEnd (rng state index), index)
  end

(*
   Skip a `< … >` type-argument list (not modelled yet); a trailing `>>` leaves
   one `>` pending for the enclosing generic.
   declaration type parameters `<'a, 'b>` — collect the (tick-stripped) names
   so generic types/fns keep their params (needed for runtime type unification).
*)
(*
   --- offside scope stack ---
   One scope = `stmtCol` (the current statement's anchor column; -1 = none) +
   `stmtExact` (a parenthesized body: only a token at EXACTLY the anchor column
   starts a new statement — the `)` is the real delimiter). let/if/match push a
   fresh scope so their sub-expressions keep normal offside (a let value must
   not swallow the next statement). All state transitions go through the
   `with*` helpers below, which restore the prior scope by construction — a
   leftover flag can't leak into what follows.
   anchor the current scope's statement column (per statement / element)
*)
let setStmtCol state column = (Stack.top state.scopes).stmtCol <- column

(*
   fresh sub-statement scope, statement anchored at `col`
*)
let withStmtScope state column run =
  Stack.push { stmtCol = column; stmtExact = false } state.scopes;
  Fun.protect run ~finally:(fun () -> ignore (Stack.pop state.scopes))

(*
   Would a `|` at `i` start a match arm rather than continue an expression?
   True when it sits on the arm row or at the arm column of ANY enclosing
   match -- a `|` less indented than the innermost match belongs to an outer
   one, and must not be eaten as an operator either.
*)
let barStartsArm state index =
  match state.matchArms with
  | [] -> false
  | arms ->
      let range = rng state index in
      List.exists
        (fun (row, column) ->
          range.start.row = row || range.start.column = column)
        arms

(*
   Run `f` without enclosing match-arm anchors, where `|` can only be an operator.
*)
let withoutMatchArms state run =
  let saved = state.matchArms in
  state.matchArms <- [];
  Fun.protect run ~finally:(fun () -> state.matchArms <- saved)

(*
   fresh scope; statement anchor inherited (managed per-element by `f`)
*)
let withElementScope state run =
  Stack.push
    { stmtCol = (Stack.top state.scopes).stmtCol; stmtExact = false }
    state.scopes;
  Fun.protect
    (fun () -> withoutMatchArms state run)
    ~finally:(fun () -> ignore (Stack.pop state.scopes))

(*
   re-anchor the statement column within the CURRENT scope as a
   parenthesized (exact-column) anchor, restoring both after
*)
let withStmtColExact state column run =
  let scope = Stack.top state.scopes in
  let savedColumn = scope.stmtCol and savedExact = scope.stmtExact in
  scope.stmtCol <- column;
  scope.stmtExact <- true;
  Fun.protect
    (fun () -> withoutMatchArms state run)
    ~finally:(fun () ->
      scope.stmtCol <- savedColumn;
      scope.stmtExact <- savedExact)

(*
   Column of the DECLARATION currently being parsed (set per item by
   parseItems), or -1. Recovery only: a decl-start keyword at or left of this
   column can never belong to a construct inside the declaration, so an
   unclosed delimiter above must stop instead of swallowing the next
   declaration (`let broken = [1L;` must not eat the `let fine …` below it).
*)
let declBarrier state index =
  List.mem (tok state index) [ TLet; TType; TTrait; TImpl; TVal ]
  && state.declAnchor >= 0
  && (rng state index).start.column <= state.declAnchor

(*
   Offside: a trailing operand (application arg, enum-constructor/pattern field)
   at `k` continues the construct started at `headIdx` only if it's on the same
   line as the head, or indented further (or we're inside parens). A token on a
   new line at the same-or-lower indent starts a new statement.
*)
let offsideContinues state head index =
  let scope = Stack.top state.scopes in
  (rng state index).start.row = (rng state head).start.row
  || (rng state index).start.column > (rng state head).start.column
  || scope.stmtCol >= 0
     &&
     if scope.stmtExact then (rng state index).start.column <> scope.stmtCol
     else (rng state index).start.column > scope.stmtCol

(*
   A `-` GLUED to a following number, with a space before it, is a negative-literal
   ARGUMENT (`f a -1`), not subtraction (`f a - 1` = `(f a) - 1`). The application
   arg loop accepts it so `Float.multiply a -1.0` / `add 5L -1L` parse correctly
   (application binds more tightly than infix operations).
   no space after `-`
   space before `-`
*)
let isNegLitArg state index =
  let signed =
    match tok state (index + 1) with
    | TInt _ | TInt64 _ | TInt8 _ | TInt16 _ | TInt32 _ | TInt128 _ | TFloat _
    | TFloat32 _ | TDecimal _ ->
        true
    | _ -> false
  in
  tok state index = TMinus
  && signed
  && (rng state (index + 1)).start.row = (rng state index).end_.row
  && (rng state (index + 1)).start.column = (rng state index).end_.column
  && (index = 0
     || (rng state index).start.row <> (rng state (index - 1)).end_.row
     || (rng state index).start.column > (rng state (index - 1)).end_.column)
[@@warning "-4"]

(* Report a collection semicolon precisely and recover at the next element. *)
let errCollectionSemicolon state index what =
  errFull state DiagnosticCode.expected index
    ("expected ',' between " ^ what ^ ", found ';'")
    [] (Some "use ',' instead")

let requireElementSeparator state previousRange next expected =
  if
    tok state next <> TEOF
    && (rng state next).start.row <= previousRange.end_.row
  then errExpected state next expected

(*
   The effect names a `:{…}` row may use: the `Effects.Effect` case names.
*)
let effectCaseNames =
  List.map LibExecution_Effects.caseName LibExecution_Effects.all
