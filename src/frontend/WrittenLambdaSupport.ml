(* Contextual lambda inference from WrittenLambdaSupport.ml. *)
open WrittenTypeSupport
module WT = WrittenTypes
module C = CheckedAST
module M = StringOrder.Map

type expressionChecker =
  globals ->
  locals ->
  WrittenCheckingState.t ->
  AST.semanticType option ->
  WT.expr ->
  (checkedExpression, string) result

let[@warning "-4"] check checkExpression (globals : globals) locals symbols
    expected (range : WT.range) patterns body keywordFun symbolArrow =
  let check symbols expected expr =
    checkExpression globals locals symbols expected expr
  in
  if
    List.exists (function WT.LPVariable (_, "") -> true | _ -> false) patterns
  then
    let patterns =
      List.filter
        (function WT.LPVariable (_, "") -> false | _ -> true)
        patterns
    in
    match patterns with
    | [] -> check symbols expected body
    | _ ->
        check symbols expected
          (WT.ELambda (range, patterns, body, keywordFun, symbolArrow))
  else
    match expected with
    | Some (AST.TFunction (argumentTypes, _))
      when globals.checked && argumentTypes <> []
           && List.length argumentTypes < List.length patterns ->
        Error
          (tooFewArgumentsForLambda (List.length patterns)
             (List.length argumentTypes))
    | Some (AST.TFunction (argumentTypes, _))
      when argumentTypes <> []
           && List.length argumentTypes < List.length patterns ->
        let outer =
          List.filteri
            (fun index _ -> index < List.length argumentTypes)
            patterns
        and inner =
          List.filteri
            (fun index _ -> index >= List.length argumentTypes)
            patterns
        in
        (* Called with fewer arguments than it takes, it raises. The rest
           are still checked, so the lambda's type is what it was written as. *)
        Result.map
          (function
            | ( (AST.TFunction (_, inner) as typ),
                C.Lambda (parameters, returnType, _),
                symbols ) ->
                ( typ,
                  C.Lambda
                    ( parameters,
                      returnType,
                      raiseAsFunction
                        (tooFewArgumentsForLambda (List.length patterns)
                           (List.length argumentTypes))
                        inner ),
                  symbols )
            | _ -> Crash.crash "A checked lambda is not a lambda")
          (check symbols expected
             (WT.ELambda
                ( range,
                  outer,
                  WT.ELambda (range, inner, body, keywordFun, symbolArrow),
                  keywordFun,
                  symbolArrow )))
    | _ -> (
        let lambdaExpected =
          match expected with
          | Some (AST.TVar _ | AST.TInferenceVar _) -> None
          | other -> other
        in
        let lambdaExpected =
          match lambdaExpected with
          | Some _ -> lambdaExpected
          | None ->
              let args =
                List.mapi
                  (fun index _ ->
                    let name = "t$anonymous_argument_" ^ string_of_int index in
                    AST.TInferenceVar (name, name))
                  patterns
              in
              Some
                (AST.TFunction
                   ( args,
                     AST.TInferenceVar
                       ("t$anonymous_return", "t$anonymous_return") ))
        in
        let lambdaExpected, symbols =
          match lambdaExpected with
          | Some typ ->
              let typ, symbols =
                WrittenCheckingState.freshenType globals.typeParams typ symbols
              in
              (Some typ, symbols)
          | None -> (None, symbols)
        in
        match lambdaExpected with
        | Some (AST.TFunction (argumentTypes, returnType))
          when List.length patterns = List.length argumentTypes ->
            let result =
              List.fold_left
                (fun result (pattern, typ) ->
                  Result.bind result (fun (reversed, capturedLocals, symbols) ->
                      Result.bind
                        (WrittenPatternSupport.checkLetPattern pattern typ
                           symbols) (fun (pattern, bindings, symbols) ->
                          Result.map
                            (fun merged ->
                              let param : C.lambdaParameter =
                                { C.pattern; typ = C.checkedType typ }
                              in
                              (param :: reversed, merged, symbols))
                            (WrittenPatternSupport.mergePatternBindings
                               capturedLocals bindings))))
                (Ok ([], M.empty, symbols))
                (List.combine patterns argumentTypes)
            in
            Result.bind result (fun (reversed, parameters, symbols) ->
                match NonEmptyList.tryFromList (List.rev reversed) with
                | None -> Error "Lambda requires at least one parameter"
                | Some parametersChecked ->
                    let bodyLocals = M.fold M.add parameters locals in
                    let returnTarget, symbols =
                      WrittenCheckingState.allocateBinding "?return" symbols
                    in
                    let bodyGlobals =
                      {
                        globals with
                        returnBoundary = Some (returnTarget, returnType);
                        lambdaParameter = None;
                      }
                    in
                    let bodyExpected =
                      match (returnType, body) with
                      | AST.TInferenceVar _, _ -> Some returnType
                      | _, WT.EIf (_, _, _, Some _, _, _, _)
                        when Unification.containsTVar returnType ->
                          None
                      | _ -> Some returnType
                    in
                    let checkedBody =
                      match
                        checkExpression bodyGlobals bodyLocals symbols
                          bodyExpected body
                      with
                      | Ok _ as result -> result
                      | Error _ as original -> (
                          match
                            ( WrittenCheckingState.resolve symbols returnType,
                              WrittenUnwrapSupport.returnHint globals body )
                          with
                          | AST.TInferenceVar _, Some hint ->
                              let hint, symbols =
                                WrittenCheckingState.freshenType
                                  globals.typeParams hint symbols
                              in
                              Result.bind
                                (WrittenCheckingState.constrain returnType hint
                                   symbols) (fun symbols ->
                                  checkExpression bodyGlobals bodyLocals symbols
                                    (Some hint) body)
                          | _ -> original)
                    in
                    (* the interpreter checks what a lambda passed to a fn
                       returns against that fn's parameter *)
                    let checkedBody =
                      match globals.lambdaParameter with
                      | Some (fnName, index, parameter) ->
                          defer globals
                            (checkExpression bodyGlobals bodyLocals)
                            symbols returnType body checkedBody
                            (fun actual value symbols ->
                              showing
                                (fnName ^ "'s " ^ ordinal (index + 1)
                               ^ " parameter `" ^ parameter ^ "` returned "
                               ^ typeText actual ^ " (")
                                actual value
                                ("), but should return "
                                ^ typeText
                                    (WrittenCheckingState.resolve symbols
                                       returnType))
                                symbols)
                      | None -> checkedBody
                    in
                    Result.map
                      (fun (bodyType, body, symbols) ->
                        let argumentTypes =
                          List.map
                            (WrittenCheckingState.resolve symbols)
                            argumentTypes
                        in
                        let parametersChecked =
                          NonEmptyList.map
                            (fun (parameter : C.lambdaParameter) ->
                              {
                                parameter with
                                C.typ =
                                  C.checkedType
                                    (WrittenCheckingState.resolve symbols
                                       (C.semanticType parameter.C.typ));
                              })
                            parametersChecked
                        in
                        let body =
                          WrittenCheckingState.returnScope returnTarget
                            returnType body symbols
                        in
                        let body =
                          WrittenCheckingState.resolveExpression symbols body
                        in
                        let bodyType =
                          WrittenCheckingState.resolve symbols bodyType
                        in
                        let returnType =
                          WrittenCheckingState.resolve symbols returnType
                        in
                        let inferredReturn =
                          if Unification.containsTVar returnType then bodyType
                          else returnType
                        in
                        ( AST.TFunction (argumentTypes, inferredReturn),
                          C.Lambda
                            ( parametersChecked,
                              Some (C.checkedType inferredReturn),
                              body ),
                          symbols ))
                      checkedBody)
        | Some (AST.TFunction _) -> Error "Lambda parameter count mismatch"
        | _ -> Error "Lambda requires an expected function type")
