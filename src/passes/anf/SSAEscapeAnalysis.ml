(* SSAEscapeAnalysis.ml - Scalar replacement and unique fixed-block reuse on SSA ANF. *)
[@@@warning "-4"]

module A = ANF
module S = SSAANF
module M = RcTypeFacts.TempMap
module Set = ANFEffects.TempSet
module E = EscapeAnalysisFacts

type aggregate = { fields : A.atom list }

let atomUses id atom = ANFEffects.atomsUseTemp id [ atom ]
let operationUses = ANFEffects.cexprUsesTemp

let terminatorUses id = function
  | S.Return atom -> atomUses id atom
  | S.Jump (_, args) -> ANFEffects.atomsUseTemp id args
  | S.Branch (condition, _, _) -> atomUses id condition

let allOperations (func : S.functionDef) =
  S.LabelMap.bindings func.S.blocks
  |> List.concat_map (fun (_, block) -> block.S.operations)

let scalarAtom types = function
  | A.UnitLiteral | A.IntLiteral _ | A.BoolLiteral _ | A.FloatLiteral _ -> true
  | A.Var id ->
      Option.fold ~none:false ~some:E.isScalarType (M.find_opt id types)
  | A.StringLiteral _ | A.FuncRef _ -> false

(* A sum's managed payload may be read straight from its source instead:
   dropping the box only moves that value's release, which nothing can
   observe. *)
let replaceableAtom typeReg sumReg types atom =
  scalarAtom types atom
  ||
  match atom with
  | A.Var id ->
      Option.fold ~none:false
        ~some:(E.hasNonObservableDestruction typeReg sumReg true)
        (M.find_opt id types)
  | _ -> false

let scalarAggregate typeReg sumReg types = function
  | A.TupleAlloc fields when List.for_all (scalarAtom types) fields ->
      Some { fields }
  | A.RecordAlloc ({ A.valueType = AST.TSum _; _ } as descriptor, fields)
    when List.length descriptor.A.fields = List.length fields
         && List.for_all (replaceableAtom typeReg sumReg types) fields ->
      Some { fields }
  | (A.RecordAlloc (descriptor, fields) | A.RecordClone (descriptor, _, fields))
    when List.length descriptor.A.fields = List.length fields
         && List.for_all
              (fun (_, typ) -> E.isScalarType typ)
              descriptor.A.fields
         && List.for_all (scalarAtom types) fields ->
      Some { fields }
  | _ -> None

(* Which temps each temp is copied to, which operations read it, and which
   temps the terminators read, built once per function: an aggregate's checks
   then visit its own uses instead of every operation. *)
type uses = {
  copies : A.tempId list M.t;
  users : (A.tempId * A.cExpr) list M.t;
  inTerminators : Set.t;
}

let push key value map =
  M.update key (fun known -> Some (value :: Option.value ~default:[] known)) map

let indexUses (func : S.functionDef) operations =
  List.fold_left
    (fun index ((id, operation) as entry) ->
      let copies =
        match operation with
        | A.Atom (A.Var origin) | A.TypedAtom (A.Var origin, _) ->
            push origin id index.copies
        | _ -> index.copies
      in
      let users =
        Set.fold
          (fun used users -> push used entry users)
          (ANFEffects.cexprTempUses operation)
          index.users
      in
      { index with copies; users })
    {
      copies = M.empty;
      users = M.empty;
      inTerminators =
        S.LabelMap.fold
          (fun _ block temps ->
            match block.S.terminator with
            | S.Return atom | S.Branch (atom, _, _) ->
                ANFEffects.addAtomUse atom temps
            | S.Jump (_, args) -> List.fold_right ANFEffects.addAtomUse args temps)
          func.S.blocks Set.empty;
    }
    operations

let aliasesOf index source =
  let rec collect known = function
    | [] -> known
    | id :: rest when Set.mem id known -> collect known rest
    | id :: rest ->
        collect (Set.add id known)
          (Option.value ~default:[] (M.find_opt id index.copies) @ rest)
  in
  collect Set.empty [ source ]

let aggregateHasOnlyLocalUses index source =
  let tracked = aliasesOf index source in
  let valid (id, operation) =
    if
      id = source
      || not (Set.exists (fun id -> operationUses id operation) tracked)
    then true
    else
      match operation with
      | (A.Atom (A.Var origin) | A.TypedAtom (A.Var origin, _))
        when Set.mem origin tracked ->
          true
      | (A.TupleGet (A.Var origin, _) | A.RecordGet (_, A.Var origin, _))
        when Set.mem origin tracked ->
          true
      | A.RecordClone (_, A.Var origin, fields) when Set.mem origin tracked ->
          not (Set.exists (fun id -> ANFEffects.atomsUseTemp id fields) tracked)
      | _ -> false
  in
  Set.for_all
    (fun id ->
      List.for_all valid (Option.value ~default:[] (M.find_opt id index.users)))
    tracked
  && not (Set.exists (fun id -> Set.mem id index.inTerminators) tracked)

let tryField index aggregate =
  match if index < 0 then None else List.nth_opt aggregate.fields index with
  | Some field -> field
  | None ->
      Crash.crash
        ("SSA escape analysis: projection index " ^ string_of_int index
       ^ " is out of bounds")

let replaceScalars typeReg sumReg (func : S.functionDef) =
  let operations = allOperations func in
  let index = indexUses func operations in
  let aggregates =
    List.filter_map
      (fun (id, operation) ->
        Option.bind
          (scalarAggregate typeReg sumReg func.S.freshValueTypes operation)
          (fun aggregate ->
            if aggregateHasOnlyLocalUses index id then
              Some (id, aggregate)
            else None))
      operations
    |> M.of_list
  in
  let aliases =
    M.fold
      (fun source aggregate known ->
        Set.fold
          (fun id current -> M.add id aggregate current)
          (aliasesOf index source)
          known)
      aggregates M.empty
  in
  let rewrite (id, operation) =
    if M.mem id aliases then None
    else
      let replacement =
        match operation with
        | A.TupleGet (A.Var source, index) | A.RecordGet (_, A.Var source, index)
          ->
            Option.map
              (fun aggregate -> A.Atom (tryField index aggregate))
              (M.find_opt source aliases)
        | A.RecordClone (descriptor, A.Var source, fields)
          when M.mem source aliases ->
            Some (A.RecordAlloc (descriptor, fields))
        | _ -> None
      in
      Some (id, Option.value ~default:operation replacement)
  in
  {
    func with
    S.blocks =
      S.LabelMap.map
        (fun block ->
          {
            block with
            S.operations = List.filter_map rewrite block.S.operations;
          })
        func.S.blocks;
  }

let usesAny ids operation =
  Set.exists (fun id -> operationUses id operation) ids

let increment value = Int32.to_int (Int32.add (Int32.of_int value) 1l)

(*
   The ANF reuse rule stops at a branch or join. The matching SSA scope is
   one block, with a whole-function use check to rule out escaping aliases.
*)
let reusesInBlock typeReg sumReg (func : S.functionDef) (block : S.block) =
  let rec visit processed = function
    | [] -> List.rev processed
    | (sourceId, sourceOperation) :: tail ->
        let descriptor =
          match sourceOperation with
          | A.RecordAlloc (descriptor, _)
          | A.RecordClone (descriptor, _, _)
          | A.RecordReuse (_, descriptor, _, _) ->
              Some descriptor
          | _ -> None
        in
        let replacement =
          Option.bind descriptor (fun sourceDescriptor ->
              if
                not
                  (E.descriptorHasNonObservableDestruction typeReg sumReg
                     sourceDescriptor)
              then None
              else
                let isSum =
                  match sourceDescriptor.A.valueType with
                  | AST.TSum _ -> true
                  | _ -> false
                in
                let rec scan index tracked projections = function
                  | [] -> None
                  | (candidateId, candidate) :: later -> (
                      let target =
                        match candidate with
                        | A.RecordClone (target, A.Var origin, fields)
                          when (not isSum) && target = sourceDescriptor
                               && Set.mem origin tracked
                               && not
                                    (Set.exists
                                       (fun id ->
                                         ANFEffects.atomsUseTemp id fields)
                                       tracked) ->
                            Some (target, A.Var origin, fields)
                        | A.RecordAlloc (target, fields)
                          when isSum
                               && target.A.valueType
                                  = sourceDescriptor.A.valueType
                               && List.length target.A.fields
                                  = List.length sourceDescriptor.A.fields
                               && List.for_all
                                    (fun (_, typ) ->
                                      E.hasNonObservableDestruction typeReg
                                        sumReg true typ)
                                    target.A.fields
                               && not (usesAny tracked candidate) ->
                            Some (target, A.Var sourceId, fields)
                        | _ -> None
                      in
                      match target with
                      | Some (target, origin, fields) ->
                          let ids = Set.union tracked projections in
                          let escaped =
                            S.LabelMap.exists
                              (fun label other ->
                                label <> block.S.label
                                && (List.exists
                                      (fun (_, operation) ->
                                        usesAny ids operation)
                                      other.S.operations
                                   || Set.exists
                                        (fun id ->
                                          terminatorUses id other.S.terminator)
                                        ids))
                              func.S.blocks
                          in
                          let live =
                            List.exists
                              (fun (_, operation) -> usesAny tracked operation)
                              later
                            || List.exists
                                 (fun (_, operation) ->
                                   usesAny projections operation)
                                 later
                            || Set.exists
                                 (fun id ->
                                   terminatorUses id block.S.terminator)
                                 ids
                            || escaped
                          in
                          if live then None
                          else
                            Some
                              ( index,
                                A.RecordReuse
                                  (sourceDescriptor, target, origin, fields) )
                      | None -> (
                          match candidate with
                          | A.Atom (A.Var origin)
                          | A.TypedAtom (A.Var origin, _)
                            when Set.mem origin tracked ->
                              scan (increment index)
                                (Set.add candidateId tracked)
                                projections later
                          | A.Atom (A.Var origin)
                          | A.TypedAtom (A.Var origin, _)
                            when Set.mem origin projections ->
                              scan (increment index) tracked
                                (Set.add candidateId projections)
                                later
                          | A.TupleGet (A.Var origin, _)
                          | A.RecordGet (_, A.Var origin, _)
                            when Set.mem origin tracked ->
                              scan (increment index) tracked
                                (Set.add candidateId projections)
                                later
                          | _ when not (usesAny tracked candidate) ->
                              scan (increment index) tracked projections later
                          | _ -> None))
                in
                scan 0 (Set.singleton sourceId) Set.empty tail)
        in
        let tail =
          match replacement with
          | None -> tail
          | Some (target, operation) ->
              List.mapi
                (fun index (id, current) ->
                  (id, if index = target then operation else current))
                tail
        in
        visit ((sourceId, sourceOperation) :: processed) tail
  in
  { block with S.operations = visit [] block.S.operations }

let optimizeFunction typeReg sumReg func =
  let replaced = replaceScalars typeReg sumReg func in
  {
    replaced with
    S.blocks =
      S.LabelMap.map (reusesInBlock typeReg sumReg replaced) replaced.S.blocks;
  }
