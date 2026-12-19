(*
   EqualityHelpers.ml - Generate structural equality source expressions.
*)
(* EqualityHelpers.ml - Generate structural equality source expressions. *)
open! AST
module M = StringOrder.Map

type eqHelperExprMode = ExpandCurrent | UseHelperCall

let makeSimpleMatchCase pattern body : AST.matchCase =
  { patterns = NonEmptyList.singleton pattern; guard = None; body }

(*
   Lambda lifting stores semantic identity and a capture-aware comparator
   after the operational code pointer. The comparator is fixed during
   specialization, so generic function equality requires no type dispatch.
*)
let rec buildEqHelperExpr ?(key = false) aliases registry lookup sums mode typ
    left right =
  let helperName =
    if key then ComparisonPlanning.keyEqHelperName
    else ComparisonPlanning.eqHelperName
  in
  let resolved =
    ComparisonPlanning.canonicalEqualityType lookup
      (Types.resolveType aliases typ)
  in
  let call name args = AST.applyNamed name (NonEmptyList.fromList args) in
  let recurse typ left right =
    buildEqHelperExpr ~key aliases registry lookup sums UseHelperCall typ left
      right
  in
  let chain = ComparisonPlanning.chainAndExpr in
  (match (mode, resolved) with
  | UseHelperCall, typ
    when ComparisonPlanning.needsEqHelperForResolvedType lookup typ ->
      call (helperName typ) [ left; right ]
  | ExpandCurrent, TFunction _ ->
      let leftName = "__dark_eq_helper_fn_left"
      and rightName = "__dark_eq_helper_fn_right" in
      Let
        ( LPVariable leftName,
          left,
          Let
            ( LPVariable rightName,
              right,
              If
                ( BinOp
                    ( Eq,
                      TupleAccess (Var leftName, 1),
                      TupleAccess (Var rightName, 1) ),
                  IndirectApply
                    ( TupleAccess (Var leftName, 1),
                      NonEmptyList.fromList [ Var leftName; Var rightName ] ),
                  BoolLiteral false ) ) )
  | ExpandCurrent, TList inner ->
      let inner = Types.resolveType aliases inner in
      let leftHead = "__dark_eq_helper_list_left_head"
      and leftTail = "__dark_eq_helper_list_left_tail" in
      let rightHead = "__dark_eq_helper_list_right_head"
      and rightTail = "__dark_eq_helper_list_right_tail" in
      let heads = recurse inner (Var leftHead) (Var rightHead) in
      let tails = call (helperName resolved) [ Var leftTail; Var rightTail ] in
      let empty =
        makeSimpleMatchCase (PTuple [ PList []; PList [] ]) (BoolLiteral true)
      in
      let nonEmpty =
        makeSimpleMatchCase
          (PTuple
             [
               PListCons ([ PVar leftHead ], PVar leftTail);
               PListCons ([ PVar rightHead ], PVar rightTail);
             ])
          (BinOp (And, heads, tails))
      in
      Match
        ( TupleLiteral [ left; right ],
          [ empty; nonEmpty; makeSimpleMatchCase PWildcard (BoolLiteral false) ]
        )
  | UseHelperCall, TList inner ->
      call
        (helperName (TList (Types.resolveType aliases inner)))
        [ left; right ]
  | _, TString -> BinOp (Eq, left, right)
  | _, TFloat64 when key ->
      AST.applyNamedWithTypes "__key_eq" [ TFloat64 ]
        (NonEmptyList.fromList [ left; right ])
  | _, TInt -> call "Darklang.Stdlib.Int.__equals" [ left; right ]
  | _, TBlob -> call "Darklang.Stdlib.Blob.__equals" [ left; right ]
  | ExpandCurrent, TDict (keyType, value) ->
      AST.applyNamedWithTypes
        (if key then "Darklang.Stdlib.Dict.__keyEquals"
         else "Darklang.Stdlib.Dict.__equals")
        [ keyType; value ]
        (NonEmptyList.fromList [ left; right ])
  | ExpandCurrent, TTuple args ->
      let leftName = "__dark_eq_helper_tuple_left"
      and rightName = "__dark_eq_helper_tuple_right" in
      let comparisons =
        List.mapi
          (fun index typ ->
            recurse typ
              (TupleAccess (Var leftName, index))
              (TupleAccess (Var rightName, index)))
          args
      in
      Let
        ( LPVariable leftName,
          left,
          Let (LPVariable rightName, right, chain comparisons) )
  | ExpandCurrent, TRecord (name, args) -> (
      match M.find_opt name registry with
      | None -> BinOp (Eq, left, right)
      | Some (info : Types.recordTypeInfo) ->
          let subst =
            Types.buildRecordFieldSubstitutionFromParams info.Types.typeParams
              args
          in
          let fields =
            List.mapi
              (fun index (name, typ) ->
                let typ =
                  match subst with
                  | Ok subst -> Types.applyTypeArguments subst typ
                  | Error _ -> typ
                in
                (index, name, Types.resolveType aliases typ))
              info.Types.fields
          in
          let leftName = "__dark_eq_helper_record_left"
          and rightName = "__dark_eq_helper_record_right" in
          let comparisons =
            List.map
              (fun (index, fieldName, typ) ->
                let field =
                  AST.resolvedRecordFieldReference name fieldName index
                in
                recurse typ
                  (RecordAccess (Var leftName, field))
                  (RecordAccess (Var rightName, field)))
              fields
          in
          Let
            ( LPVariable leftName,
              left,
              Let (LPVariable rightName, right, chain comparisons) ))
  (* 1.10dec == 1.1dec: Decimal equality compares the numbers, not the scales. *)
  | ExpandCurrent, TSum ("Decimal", []) ->
      call "Darklang.Stdlib.Decimal.__equals" [ left; right ]
  | ExpandCurrent, TSum (name, args) ->
      if not (ComparisonPlanning.sumTypeHasPayload lookup name) then
        BinOp (Eq, left, right)
      else
        let variants =
          match M.find_opt name sums with
          | None -> []
          | Some (info : Types.sumTypeInfo) ->
              List.map
                (fun (variant : Types.sumVariantInfo) ->
                  let subst =
                    if List.length info.Types.typeParams = List.length args then
                      M.of_list (List.combine info.Types.typeParams args)
                    else M.empty
                  in
                  ( variant.Types.name,
                    variant.Types.tag,
                    List.map
                      (fun typ ->
                        Types.resolveType aliases (Types.applySubst subst typ))
                      variant.Types.fields ))
                info.Types.variants
        in
        (* One match on each side, nested: a match on the pair would make the
           pattern compiler weigh every left case against every right one. *)
        let leftName = "__dark_eq_helper_sum_left"
        and rightName = "__dark_eq_helper_sum_right" in
        let cases =
          List.map
            (fun (variant, tag, fields) ->
              let constructor fields =
                PResolvedConstructor (name, variant, tag, fields)
              in
              let names side =
                List.mapi
                  (fun index _ ->
                    Printf.sprintf "__dark_eq_helper_%s_field_%d_%d" side tag
                      index)
                  fields
              in
              let leftFields = names "left" and rightFields = names "right" in
              let comparisons =
                match fields with
                | [] -> BoolLiteral true
                | _ :: _ ->
                    List.map2
                      (fun (typ, left) right -> recurse typ (Var left) (Var right))
                      (List.combine fields leftFields)
                      rightFields
                    |> chain
              in
              makeSimpleMatchCase
                (constructor (List.map (fun name -> PVar name) leftFields))
                (Match
                   ( Var rightName,
                     [
                       makeSimpleMatchCase
                         (constructor
                            (List.map (fun name -> PVar name) rightFields))
                         comparisons;
                       makeSimpleMatchCase PWildcard (BoolLiteral false);
                     ] )))
            variants
        in
        Let
          ( LPVariable leftName,
            left,
            Let (LPVariable rightName, right, Match (Var leftName, cases)) )
  | _, _ -> BinOp (Eq, left, right))
  [@warning "-4"]
