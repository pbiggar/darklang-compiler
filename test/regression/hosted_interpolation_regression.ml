(* hosted_interpolation_regression.ml - A saved `$"{value}"` shows the value as interpolation does. *)
open Dark_compiler

let text value = `Stringlit ("\"" ^ value ^ "\"")
let name parts = `Assoc [ ("originalName", `List (List.map text parts)) ]

let interpolated callee =
  `Assoc
    [
      ( "EString",
        `List
          [
            `Null;
            `List
              [
                `Assoc [ ("StringText", `List [ text "<" ]) ];
                `Assoc
                  [
                    ( "StringInterpolation",
                      `List
                        [
                          `Assoc
                            [
                              ( "EApply",
                                `List
                                  [
                                    `Null;
                                    `Assoc [ ("EFnName", `List [ `Null; name callee ]) ];
                                    `List [];
                                    `List [ `Assoc [ ("EVariable", `List [ `Null; text "value" ]) ] ];
                                  ] );
                            ];
                        ] );
                  ];
                `Assoc [ ("StringText", `List [ text ">" ]) ];
              ];
          ] );
    ]

let expect callee expected =
  match PackageManager.renderExpr [] "interpolation" (interpolated callee) with
  | Ok source when source = expected -> ()
  | Ok source -> Crash.crash ("Rendered as " ^ source ^ ", expected " ^ expected)
  | Error error -> Crash.crash ("Not rendered: " ^ error)

let () =
  (* the parser's own call: Display when the type has one, otherwise inspect *)
  expect [ "Darklang"; "Stdlib"; "Display"; "display" ] "$\"<{value}>\"";
  (* a call someone wrote stays the call *)
  expect [ "Builtin"; "display" ] "$\"<{Builtin.display (value)}>\"";
  print_endline "A saved interpolation renders as interpolation"
