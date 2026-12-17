# Current compiler port status

[How to read and update this ledger](../README.md).

Interpreter revision: `0277fad65669df4a3782cbafc0649074b78869ca`.

The complete corpus contains 568 source files. Items are counted from the parsed sources and [their annotations](../../../porting/upstream-annotations.tsv).

A run disposition means selected, not a passing execution receipt. Replacement contracts are checked independently.

| Area | Source dispositions |
| --- | --- |
| packages | 2,659 blocked, 5 excluded, 36 replace, 2,212 run |
| stdlib | 679 blocked, 387 replace, 1,741 run |
| tests | 29 blocked, 1,846 run, 1,686 xfail |

## Expected test failures

Verified AOT rejection contracts cover programs rejected under the compiler’s static rules; they are not unfinished support.
Missing support includes compiler bugs, unavailable dependencies and test-runner gaps. Counts describe source contracts; execution receipts remain separate.

Upstream bugs record interpreter behavior or test expectations that the compiler deliberately rejects as incorrect; they are separate from missing support.

| Class | Compile | Runtime | Total |
| --- | ---: | ---: | ---: |
| `aot-rejection` | 185 | 0 | 185 |
| `missing-support` | 1,422 | 66 | 1,488 |
| `upstream-bug` | 0 | 13 | 13 |

| Class | Reason | Tests |
| --- | --- | ---: |
| `aot-rejection` | `aot-arity-error` | 11 |
| `aot-rejection` | `aot-invalid-field` | 5 |
| `aot-rejection` | `aot-invalid-key` | 6 |
| `aot-rejection` | `aot-match-error` | 25 |
| `aot-rejection` | `aot-name-error` | 8 |
| `aot-rejection` | `aot-type-error` | 130 |
| `missing-support` | `compiler-gap` | 182 |
| `missing-support` | `interpreter-fixture` | 1 |
| `missing-support` | `test-counter` | 7 |
| `missing-support` | `upstream-dependency` | 1,298 |
| `upstream-bug` | `upstream-bug` | 13 |

### Remaining support by source

A named test remains one case even when it contains several assertions.

| Source | Tests |
| --- | ---: |
| [packages/darklang/tests/cli/authoring.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/authoring.dark) | 2 |
| [packages/darklang/tests/cli/bashrc.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/bashrc.dark) | 2 |
| [packages/darklang/tests/cli/builtinGroups.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/builtinGroups.dark) | 4 |
| [packages/darklang/tests/cli/commandCompletions.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/commandCompletions.dark) | 9 |
| [packages/darklang/tests/cli/commandGroups.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/commandGroups.dark) | 3 |
| [packages/darklang/tests/cli/commandHelp.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/commandHelp.dark) | 3 |
| [packages/darklang/tests/cli/commandSweeps.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/commandSweeps.dark) | 9 |
| [packages/darklang/tests/cli/config.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/config.dark) | 2 |
| [packages/darklang/tests/cli/configList.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/configList.dark) | 2 |
| [packages/darklang/tests/cli/dashDash.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/dashDash.dark) | 3 |
| [packages/darklang/tests/cli/deleteModule.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/deleteModule.dark) | 13 |
| [packages/darklang/tests/cli/deprecate.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/deprecate.dark) | 6 |
| [packages/darklang/tests/cli/deprecateShortNames.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/deprecateShortNames.dark) | 2 |
| [packages/darklang/tests/cli/deprecationKinds.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/deprecationKinds.dark) | 4 |
| [packages/darklang/tests/cli/descriptionFlag.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/descriptionFlag.dark) | 5 |
| [packages/darklang/tests/cli/didYouMean.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/didYouMean.dark) | 11 |
| [packages/darklang/tests/cli/docs.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/docs.dark) | 2 |
| [packages/darklang/tests/cli/docsExamples.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/docsExamples.dark) | 2 |
| [packages/darklang/tests/cli/docsForAI.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/docsForAI.dark) | 8 |
| [packages/darklang/tests/cli/edit.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/edit.dark) | 9 |
| [packages/darklang/tests/cli/editCommand.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/editCommand.dark) | 4 |
| [packages/darklang/tests/cli/effectsAtSave.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/effectsAtSave.dark) | 7 |
| [packages/darklang/tests/cli/evalAndRun.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/evalAndRun.dark) | 25 |
| [packages/darklang/tests/cli/exitCodes.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/exitCodes.dark) | 3 |
| [packages/darklang/tests/cli/flags.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/flags.dark) | 3 |
| [packages/darklang/tests/cli/fnSaveIssues.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/fnSaveIssues.dark) | 1 |
| [packages/darklang/tests/cli/fnSaveLines.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/fnSaveLines.dark) | 3 |
| [packages/darklang/tests/cli/format.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/format.dark) | 6 |
| [packages/darklang/tests/cli/globalFlags.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/globalFlags.dark) | 1 |
| [packages/darklang/tests/cli/golden.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/golden.dark) | 2 |
| [packages/darklang/tests/cli/importParseErrors.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/importParseErrors.dark) | 11 |
| [packages/darklang/tests/cli/importSaveLines.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/importSaveLines.dark) | 7 |
| [packages/darklang/tests/cli/importScript.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/importScript.dark) | 5 |
| [packages/darklang/tests/cli/instanceTests.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/instanceTests.dark) | 5 |
| [packages/darklang/tests/cli/interactiveTests.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/interactiveTests.dark) | 4 |
| [packages/darklang/tests/cli/isolation.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/isolation.dark) | 12 |
| [packages/darklang/tests/cli/jsonShapes.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/jsonShapes.dark) | 15 |
| [packages/darklang/tests/cli/listing.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/listing.dark) | 6 |
| [packages/darklang/tests/cli/nearbyNames.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/nearbyNames.dark) | 1 |
| [packages/darklang/tests/cli/permissionsDisplay.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/permissionsDisplay.dark) | 3 |
| [packages/darklang/tests/cli/permissionsGrammar.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/permissionsGrammar.dark) | 27 |
| [packages/darklang/tests/cli/plainOutput.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/plainOutput.dark) | 4 |
| [packages/darklang/tests/cli/propagate.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/propagate.dark) | 2 |
| [packages/darklang/tests/cli/refusals.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/refusals.dark) | 5 |
| [packages/darklang/tests/cli/releaseAssets.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/releaseAssets.dark) | 3 |
| [packages/darklang/tests/cli/request.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/request.dark) | 4 |
| [packages/darklang/tests/cli/save.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/save.dark) | 9 |
| [packages/darklang/tests/cli/saveReformatted.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/saveReformatted.dark) | 3 |
| [packages/darklang/tests/cli/scripts.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/scripts.dark) | 16 |
| [packages/darklang/tests/cli/search.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/search.dark) | 8 |
| [packages/darklang/tests/cli/searchExactSeveral.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/searchExactSeveral.dark) | 1 |
| [packages/darklang/tests/cli/searchLimits.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/searchLimits.dark) | 2 |
| [packages/darklang/tests/cli/searchRanking.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/searchRanking.dark) | 13 |
| [packages/darklang/tests/cli/searchShallow.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/searchShallow.dark) | 2 |
| [packages/darklang/tests/cli/signaturesSeveral.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/signaturesSeveral.dark) | 4 |
| [packages/darklang/tests/cli/signaturesTraitCalls.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/signaturesTraitCalls.dark) | 2 |
| [packages/darklang/tests/cli/stdlibTypoRefused.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/stdlibTypoRefused.dark) | 2 |
| [packages/darklang/tests/cli/streams.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/streams.dark) | 4 |
| [packages/darklang/tests/cli/telemetry.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/telemetry.dark) | 2 |
| [packages/darklang/tests/cli/terminalEscapes.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/terminalEscapes.dark) | 4 |
| [packages/darklang/tests/cli/testCount.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/testCount.dark) | 5 |
| [packages/darklang/tests/cli/testRunEnvironment.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/testRunEnvironment.dark) | 1 |
| [packages/darklang/tests/cli/testSelection.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/testSelection.dark) | 2 |
| [packages/darklang/tests/cli/traceVerbs.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/traceVerbs.dark) | 20 |
| [packages/darklang/tests/cli/traces.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/traces.dark) | 32 |
| [packages/darklang/tests/cli/tracesRendering.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/tracesRendering.dark) | 12 |
| [packages/darklang/tests/cli/unknownCommand.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/unknownCommand.dark) | 5 |
| [packages/darklang/tests/cli/view.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/view.dark) | 15 |
| [packages/darklang/tests/cli/viewRawModule.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/viewRawModule.dark) | 6 |
| [packages/darklang/tests/cli/viewSeveral.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/viewSeveral.dark) | 3 |
| [packages/darklang/tests/cli/workbench.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/workbench.dark) | 33 |
| [packages/darklang/tests/cli/workbenchRepl.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/workbenchRepl.dark) | 1 |
| [packages/darklang/tests/cli/zshrc.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/cli/zshrc.dark) | 2 |
| [packages/darklang/tests/compiler/compile.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/compiler/compile.dark) | 31 |
| [packages/darklang/tests/compiler/packageServer.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/compiler/packageServer.dark) | 8 |
| [packages/darklang/tests/language/aliases.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/aliases.dark) | 2 |
| [packages/darklang/tests/language/apply.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/apply.dark) | 7 |
| [packages/darklang/tests/language/basic.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/basic.dark) | 9 |
| [packages/darklang/tests/language/collections.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/collections.dark) | 5 |
| [packages/darklang/tests/language/conditionals.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/conditionals.dark) | 3 |
| [packages/darklang/tests/language/enums.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/enums.dark) | 2 |
| [packages/darklang/tests/language/equality.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/equality.dark) | 2 |
| [packages/darklang/tests/language/errorPropagation.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/errorPropagation.dark) | 7 |
| [packages/darklang/tests/language/errorTypeNames.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/errorTypeNames.dark) | 11 |
| [packages/darklang/tests/language/eself.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/eself.dark) | 2 |
| [packages/darklang/tests/language/fastOps.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/fastOps.dark) | 3 |
| [packages/darklang/tests/language/lambdas.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/lambdas.dark) | 7 |
| [packages/darklang/tests/language/letBindings.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/letBindings.dark) | 1 |
| [packages/darklang/tests/language/matchExpressions.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/matchExpressions.dark) | 10 |
| [packages/darklang/tests/language/nestedFunctions.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/nestedFunctions.dark) | 2 |
| [packages/darklang/tests/language/operators.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/operators.dark) | 2 |
| [packages/darklang/tests/language/pipe.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/pipe.dark) | 1 |
| [packages/darklang/tests/language/records.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/records.dark) | 14 |
| [packages/darklang/tests/language/runtimeToProgramTypes.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/runtimeToProgramTypes.dark) | 6 |
| [packages/darklang/tests/language/signatureAliases.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/signatureAliases.dark) | 3 |
| [packages/darklang/tests/language/stringInterpolation.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/stringInterpolation.dark) | 1 |
| [packages/darklang/tests/language/tailCalls.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/tailCalls.dark) | 2 |
| [packages/darklang/tests/language/traits.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/traits.dark) | 9 |
| [packages/darklang/tests/language/tupleLiterals.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/tupleLiterals.dark) | 8 |
| [packages/darklang/tests/language/unwrap.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/language/unwrap.dark) | 6 |
| [packages/darklang/tests/languageTools/atRestTypeChecker/basics.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/atRestTypeChecker/basics.dark) | 34 |
| [packages/darklang/tests/languageTools/atRestTypeChecker/batches.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/atRestTypeChecker/batches.dark) | 30 |
| [packages/darklang/tests/languageTools/atRestTypeChecker/declarations.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/atRestTypeChecker/declarations.dark) | 14 |
| [packages/darklang/tests/languageTools/atRestTypeChecker/dictKeys.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/atRestTypeChecker/dictKeys.dark) | 12 |
| [packages/darklang/tests/languageTools/atRestTypeChecker/lets.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/atRestTypeChecker/lets.dark) | 26 |
| [packages/darklang/tests/languageTools/atRestTypeChecker/namesAndPatterns.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/atRestTypeChecker/namesAndPatterns.dark) | 32 |
| [packages/darklang/tests/languageTools/atRestTypeChecker/operators.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/atRestTypeChecker/operators.dark) | 23 |
| [packages/darklang/tests/languageTools/atRestTypeChecker/packageTests.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/atRestTypeChecker/packageTests.dark) | 12 |
| [packages/darklang/tests/languageTools/atRestTypeChecker/unwrapAndTuples.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/atRestTypeChecker/unwrapAndTuples.dark) | 27 |
| [packages/darklang/tests/languageTools/builtinIntrospection.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/builtinIntrospection.dark) | 4 |
| [packages/darklang/tests/languageTools/formatter.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/formatter.dark) | 32 |
| [packages/darklang/tests/languageTools/live.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/live.dark) | 9 |
| [packages/darklang/tests/languageTools/opWalks.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/opWalks.dark) | 4 |
| [packages/darklang/tests/languageTools/parsedFileShape.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/parsedFileShape.dark) | 4 |
| [packages/darklang/tests/languageTools/parser/diagnostics.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/parser/diagnostics.dark) | 25 |
| [packages/darklang/tests/languageTools/parser/trees.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/parser/trees.dark) | 22 |
| [packages/darklang/tests/languageTools/perf.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/perf.dark) | 7 |
| [packages/darklang/tests/languageTools/pickLocation.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/pickLocation.dark) | 8 |
| [packages/darklang/tests/languageTools/roundTrip/roundTripExprs.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/roundTrip/roundTripExprs.dark) | 31 |
| [packages/darklang/tests/languageTools/roundTrip/roundTripFunctionDeclarations.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/roundTrip/roundTripFunctionDeclarations.dark) | 1 |
| [packages/darklang/tests/languageTools/roundTrip/roundTripModuleDeclarations.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/roundTrip/roundTripModuleDeclarations.dark) | 1 |
| [packages/darklang/tests/languageTools/roundTrip/roundTripSourceFiles.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/roundTrip/roundTripSourceFiles.dark) | 1 |
| [packages/darklang/tests/languageTools/roundTrip/roundTripTestDeclarations.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/roundTrip/roundTripTestDeclarations.dark) | 1 |
| [packages/darklang/tests/languageTools/roundTrip/roundTripTypeDeclarations.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/roundTrip/roundTripTypeDeclarations.dark) | 2 |
| [packages/darklang/tests/languageTools/roundTrip/roundTripTypeReferences.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/roundTrip/roundTripTypeReferences.dark) | 3 |
| [packages/darklang/tests/languageTools/roundTrip/roundTripValueDeclarations.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/roundTrip/roundTripValueDeclarations.dark) | 3 |
| [packages/darklang/tests/languageTools/semanticTokenization.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/semanticTokenization.dark) | 9 |
| [packages/darklang/tests/languageTools/valueSearch.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/languageTools/valueSearch.dark) | 1 |
| [packages/darklang/tests/prettyPrinter/runtimeTypes.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/prettyPrinter/runtimeTypes.dark) | 15 |
| [packages/darklang/tests/scm/branchIdentity.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/scm/branchIdentity.dark) | 4 |
| [packages/darklang/tests/scm/branches.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/scm/branches.dark) | 11 |
| [packages/darklang/tests/scm/cli/branch.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/scm/cli/branch.dark) | 20 |
| [packages/darklang/tests/scm/cli/commit.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/scm/cli/commit.dark) | 12 |
| [packages/darklang/tests/scm/cli/conflicts.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/scm/cli/conflicts.dark) | 13 |
| [packages/darklang/tests/scm/cli/discard.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/scm/cli/discard.dark) | 8 |
| [packages/darklang/tests/scm/cli/history.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/scm/cli/history.dark) | 6 |
| [packages/darklang/tests/scm/cli/include.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/scm/cli/include.dark) | 8 |
| [packages/darklang/tests/scm/cli/merge.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/scm/cli/merge.dark) | 13 |
| [packages/darklang/tests/scm/cli/propagation.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/scm/cli/propagation.dark) | 13 |
| [packages/darklang/tests/scm/cli/rebase.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/scm/cli/rebase.dark) | 7 |
| [packages/darklang/tests/scm/cli/rename.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/scm/cli/rename.dark) | 22 |
| [packages/darklang/tests/scm/cli/undo.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/scm/cli/undo.dark) | 9 |
| [packages/darklang/tests/scm/conflicts.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/scm/conflicts.dark) | 21 |
| [packages/darklang/tests/scm/draft.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/scm/draft.dark) | 6 |
| [packages/darklang/tests/scm/lww.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/scm/lww.dark) | 6 |
| [packages/darklang/tests/scm/propagation.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/scm/propagation.dark) | 17 |
| [packages/darklang/tests/scm/referenceNames.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/scm/referenceNames.dark) | 2 |
| [packages/darklang/tests/scm/removalConflicts.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/scm/removalConflicts.dark) | 5 |
| [packages/darklang/tests/stdlib/altJson.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/altJson.dark) | 7 |
| [packages/darklang/tests/stdlib/bytes.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/bytes.dark) | 19 |
| [packages/darklang/tests/stdlib/char.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/char.dark) | 1 |
| [packages/darklang/tests/stdlib/cli/dir.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/cli/dir.dark) | 1 |
| [packages/darklang/tests/stdlib/cli/file.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/cli/file.dark) | 4 |
| [packages/darklang/tests/stdlib/cli/posix.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/cli/posix.dark) | 1 |
| [packages/darklang/tests/stdlib/cli/process.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/cli/process.dark) | 9 |
| [packages/darklang/tests/stdlib/cli/widgets.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/cli/widgets.dark) | 6 |
| [packages/darklang/tests/stdlib/crypto.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/crypto.dark) | 5 |
| [packages/darklang/tests/stdlib/dateTime.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/dateTime.dark) | 32 |
| [packages/darklang/tests/stdlib/decimal.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/decimal.dark) | 3 |
| [packages/darklang/tests/stdlib/dict.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/dict.dark) | 32 |
| [packages/darklang/tests/stdlib/exec.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/exec.dark) | 6 |
| [packages/darklang/tests/stdlib/float32.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/float32.dark) | 5 |
| [packages/darklang/tests/stdlib/float64.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/float64.dark) | 13 |
| [packages/darklang/tests/stdlib/http.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/http.dark) | 4 |
| [packages/darklang/tests/stdlib/httpclient.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/httpclient.dark) | 2 |
| [packages/darklang/tests/stdlib/httpserver.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/httpserver.dark) | 1 |
| [packages/darklang/tests/stdlib/ints/bigInt.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/ints/bigInt.dark) | 5 |
| [packages/darklang/tests/stdlib/ints/int128.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/ints/int128.dark) | 1 |
| [packages/darklang/tests/stdlib/ints/int64.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/ints/int64.dark) | 2 |
| [packages/darklang/tests/stdlib/ints/uint128.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/ints/uint128.dark) | 1 |
| [packages/darklang/tests/stdlib/ints/uint8.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/ints/uint8.dark) | 1 |
| [packages/darklang/tests/stdlib/json.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/json.dark) | 7 |
| [packages/darklang/tests/stdlib/json/collections.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/json/collections.dark) | 3 |
| [packages/darklang/tests/stdlib/json/userTypes.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/json/userTypes.dark) | 12 |
| [packages/darklang/tests/stdlib/list.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/list.dark) | 16 |
| [packages/darklang/tests/stdlib/math.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/math.dark) | 3 |
| [packages/darklang/tests/stdlib/net.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/net.dark) | 2 |
| [packages/darklang/tests/stdlib/regex.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/regex.dark) | 6 |
| [packages/darklang/tests/stdlib/result.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/result.dark) | 1 |
| [packages/darklang/tests/stdlib/sse.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/sse.dark) | 10 |
| [packages/darklang/tests/stdlib/stream.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/stream.dark) | 7 |
| [packages/darklang/tests/stdlib/string.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/string.dark) | 2 |
| [packages/darklang/tests/stdlib/test.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/test.dark) | 6 |
| [packages/darklang/tests/stdlib/url.dark](https://github.com/darklang/dark/blob/0277fad65669df4a3782cbafc0649074b78869ca/packages/darklang/tests/stdlib/url.dark) | 13 |

| Kind | Items |
| --- | --- |
| function | 6,002 |
| implementation | 272 |
| named-test | 3,561 |
| trait | 24 |
| trait-method | 28 |
| type | 945 |
| val | 448 |

## Reasons

Tags are defined in [the glossary](../../../porting/compiler-reasons.json).

| Area | Tag | Items |
| --- | --- | --- |
| packages | `aot-type-error` | 10 |
| packages | `compiler-contract` | 14 |
| packages | `compiler-gap` | 27 |
| packages | `compiler-implementation` | 35 |
| packages | `constructor-identity` | 18 |
| packages | `container-adaptation` | 3 |
| packages | `runtime-reflection` | 5 |
| packages | `test-counter` | 1 |
| packages | `test-diagnostics` | 1 |
| packages | `upstream-dependency` | 2,586 |
| stdlib | `builtin` | 195 |
| stdlib | `compiler-contract` | 10 |
| stdlib | `compiler-gap` | 13 |
| stdlib | `compiler-timeout` | 1 |
| stdlib | `constructor-identity` | 2 |
| stdlib | `container-adaptation` | 490 |
| stdlib | `perf` | 148 |
| stdlib | `representation` | 25 |
| stdlib | `test-counter` | 2 |
| stdlib | `test-diagnostics` | 2 |
| stdlib | `upstream-dependency` | 171 |
| stdlib | `upstream-newer` | 7 |
| tests | `aot-arity-error` | 11 |
| tests | `aot-invalid-field` | 5 |
| tests | `aot-invalid-key` | 6 |
| tests | `aot-match-error` | 25 |
| tests | `aot-name-error` | 8 |
| tests | `aot-type-error` | 130 |
| tests | `compiler-crash` | 3 |
| tests | `compiler-gap` | 187 |
| tests | `compiler-leak` | 2 |
| tests | `compiler-timeout` | 1 |
| tests | `diagnostic-difference` | 15 |
| tests | `interpreter-fixture` | 3 |
| tests | `test-counter` | 7 |
| tests | `upstream-bug` | 22 |
| tests | `upstream-dependency` | 1,304 |
| tests | `upstream-newer` | 1 |

## Separate capability assessments

| Area | Assessments |
| --- | --- |
| features | 6 excluded, 9 missing, 1 partial, 199 supported |
| parser | 1 partial, 30 supported |
| builtins | 88 missing, 52 present, 233 unassessed |
