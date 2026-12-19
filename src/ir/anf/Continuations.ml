(* Continuations.ml - Substitute ANF return continuations without changing lexical joins. *)
[@@@warning "-4"]

let isSupportedJoinArgumentType = function
  | AST.TInt8 | AST.TInt16 | AST.TInt32 | AST.TInt64 | AST.TUInt8 | AST.TUInt16
  | AST.TUInt32 | AST.TUInt64 | AST.TBool | AST.TDateTime | AST.TUnit
  | AST.TInternalRawPtr | AST.TString | AST.TSum _ | AST.TTuple _
  | AST.TRecord _ | AST.TInt | AST.TInt128 | AST.TUInt128 | AST.TFloat64
  | AST.TChar | AST.TBlob | AST.TList _ | AST.TDict _ | AST.TFunction _ ->
      true
  | _ -> false

let rec bindReturns expr continuation =
  match expr with
  | ANF.Jump _ -> expr
  | ANF.Join (parameter, rest, entry) ->
      let rest = bindReturns rest continuation in
      let entry = bindReturns entry continuation in
      ANF.Join (parameter, rest, entry)
  | ANF.Return atom -> continuation atom
  | ANF.Let (_, ANF.RuntimeError _, _) -> expr
  | ANF.Let (id, expression, rest) ->
      ANF.Let (id, expression, bindReturns rest continuation)
  | ANF.If (condition, yes, no) ->
      let yes = bindReturns yes continuation in
      let no = bindReturns no continuation in
      ANF.If (condition, yes, no)

let wrapBindings bindings expression =
  List.fold_right
    (fun (id, value) rest -> ANF.Let (id, value, rest))
    bindings expression

let rec returnsToTypedJumps target typ expr gen =
  match expr with
  | ANF.Return atom ->
      let typed, gen = ANF.freshVar gen in
      ( ANF.Let
          (typed, ANF.TypedAtom (atom, typ), ANF.Jump (target, ANF.Var typed)),
        gen )
  | ANF.Jump _ -> (expr, gen)
  | ANF.Join (parameter, continuation, entry) ->
      let continuation, gen = returnsToTypedJumps target typ continuation gen in
      let entry, gen = returnsToTypedJumps target typ entry gen in
      (ANF.Join (parameter, continuation, entry), gen)
  | ANF.Let (id, cexpr, rest) ->
      let rest, gen = returnsToTypedJumps target typ rest gen in
      (ANF.Let (id, cexpr, rest), gen)
  | ANF.If (condition, yes, no) ->
      let yes, gen = returnsToTypedJumps target typ yes gen in
      let no, gen = returnsToTypedJumps target typ no gen in
      (ANF.If (condition, yes, no), gen)

let rec jumpsTo target = function
  | ANF.Jump (id, _) -> if id = target then 1 else 0
  | ANF.Return _ -> 0
  | ANF.Let (_, _, rest) -> jumpsTo target rest
  | ANF.If (_, yes, no) | ANF.Join (_, yes, no) ->
      jumpsTo target yes + jumpsTo target no

let rec replaceJumps target replacement expr =
  match expr with
  | ANF.Jump (id, _) when id = target -> replacement
  | ANF.Jump _ | ANF.Return _ -> expr
  | ANF.Let (id, cexpr, rest) ->
      ANF.Let (id, cexpr, replaceJumps target replacement rest)
  | ANF.If (condition, yes, no) ->
      ANF.If
        ( condition,
          replaceJumps target replacement yes,
          replaceJumps target replacement no )
  | ANF.Join (parameter, continuation, entry) ->
      ANF.Join
        ( parameter,
          replaceJumps target replacement continuation,
          replaceJumps target replacement entry )

let isSmall limit expr =
  let rec remaining budget = function
    | _ when budget <= 0 -> 0
    | ANF.Jump _ | ANF.Return _ -> budget - 1
    | ANF.Let (_, _, rest) -> remaining (budget - 1) rest
    | ANF.If (_, yes, no) | ANF.Join (_, yes, no) ->
        remaining (remaining (budget - 1) yes) no
  in
  remaining limit expr > 0
