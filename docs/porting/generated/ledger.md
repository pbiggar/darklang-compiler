# Current compiler port status

[How to read and update this ledger](../README.md).

Interpreter revision: `52ab43ea84dca3b17ad2b5ac465de5c9de20d796`.

The complete corpus contains 638 source files. Items are counted from the parsed sources and [their annotations](../../../porting/upstream-annotations.tsv).

A run disposition means selected, not a passing execution receipt. Replacement contracts are checked independently.

| Area | Source dispositions |
| --- | --- |
| packages | 3,238 blocked, 5 excluded, 36 replace, 2,824 run |
| stdlib | 741 blocked, 383 replace, 2,003 run |
| tests | 20 blocked, 1,949 run, 2,082 xfail |

## Expected test failures

Verified AOT rejection contracts cover programs rejected under the compiler’s static rules; they are not unfinished support.
Missing support includes compiler bugs, unavailable dependencies and test-runner gaps. Counts describe source contracts; execution receipts remain separate.

Upstream bugs record interpreter behavior or test expectations that the compiler deliberately rejects as incorrect; they are separate from missing support.

| Class | Compile | Runtime | Total |
| --- | ---: | ---: | ---: |
| `aot-rejection` | 183 | 0 | 183 |
| `missing-support` | 1,826 | 73 | 1,899 |

| Class | Reason | Tests |
| --- | --- | ---: |
| `aot-rejection` | `aot-arity-error` | 11 |
| `aot-rejection` | `aot-invalid-field` | 5 |
| `aot-rejection` | `aot-invalid-key` | 6 |
| `aot-rejection` | `aot-match-error` | 25 |
| `aot-rejection` | `aot-name-error` | 8 |
| `aot-rejection` | `aot-type-error` | 128 |
| `missing-support` | `compiler-gap` | 240 |
| `missing-support` | `interpreter-fixture` | 1 |
| `missing-support` | `test-counter` | 6 |
| `missing-support` | `upstream-dependency` | 1,652 |

### Remaining support by source

A named test remains one case even when it contains several assertions.

| Source | Tests |
| --- | ---: |
| [packages/darklang/tests/cli/aliases.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/aliases.dark) | 13 |
| [packages/darklang/tests/cli/authoring.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/authoring.dark) | 8 |
| [packages/darklang/tests/cli/bashrc.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/bashrc.dark) | 2 |
| [packages/darklang/tests/cli/bindingDocs.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/bindingDocs.dark) | 3 |
| [packages/darklang/tests/cli/builtinGroups.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/builtinGroups.dark) | 6 |
| [packages/darklang/tests/cli/changeLines.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/changeLines.dark) | 2 |
| [packages/darklang/tests/cli/commandCompletions.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/commandCompletions.dark) | 9 |
| [packages/darklang/tests/cli/commandGroups.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/commandGroups.dark) | 3 |
| [packages/darklang/tests/cli/commandHelp.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/commandHelp.dark) | 6 |
| [packages/darklang/tests/cli/commandSweeps.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/commandSweeps.dark) | 9 |
| [packages/darklang/tests/cli/config.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/config.dark) | 2 |
| [packages/darklang/tests/cli/configList.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/configList.dark) | 2 |
| [packages/darklang/tests/cli/dashDash.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/dashDash.dark) | 3 |
| [packages/darklang/tests/cli/deleteModule.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/deleteModule.dark) | 13 |
| [packages/darklang/tests/cli/deprecate.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/deprecate.dark) | 6 |
| [packages/darklang/tests/cli/deprecateShortNames.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/deprecateShortNames.dark) | 2 |
| [packages/darklang/tests/cli/deprecationKinds.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/deprecationKinds.dark) | 4 |
| [packages/darklang/tests/cli/descriptionFlag.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/descriptionFlag.dark) | 5 |
| [packages/darklang/tests/cli/didYouMean.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/didYouMean.dark) | 13 |
| [packages/darklang/tests/cli/docs.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/docs.dark) | 7 |
| [packages/darklang/tests/cli/docsExamples.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/docsExamples.dark) | 2 |
| [packages/darklang/tests/cli/docsForAI.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/docsForAI.dark) | 8 |
| [packages/darklang/tests/cli/docsText.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/docsText.dark) | 27 |
| [packages/darklang/tests/cli/edit.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/edit.dark) | 19 |
| [packages/darklang/tests/cli/editCommand.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/editCommand.dark) | 4 |
| [packages/darklang/tests/cli/effectsAtSave.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/effectsAtSave.dark) | 8 |
| [packages/darklang/tests/cli/effectsRaise.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/effectsRaise.dark) | 3 |
| [packages/darklang/tests/cli/evalAndRun.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/evalAndRun.dark) | 36 |
| [packages/darklang/tests/cli/exitCodes.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/exitCodes.dark) | 3 |
| [packages/darklang/tests/cli/experiment.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/experiment.dark) | 16 |
| [packages/darklang/tests/cli/flags.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/flags.dark) | 3 |
| [packages/darklang/tests/cli/fnSaveIssues.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/fnSaveIssues.dark) | 3 |
| [packages/darklang/tests/cli/fnSaveLines.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/fnSaveLines.dark) | 4 |
| [packages/darklang/tests/cli/format.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/format.dark) | 6 |
| [packages/darklang/tests/cli/globalFlags.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/globalFlags.dark) | 1 |
| [packages/darklang/tests/cli/grantSets.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/grantSets.dark) | 14 |
| [packages/darklang/tests/cli/grants.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/grants.dark) | 3 |
| [packages/darklang/tests/cli/grep.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/grep.dark) | 5 |
| [packages/darklang/tests/cli/guessedCommands.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/guessedCommands.dark) | 1 |
| [packages/darklang/tests/cli/importParseErrors.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/importParseErrors.dark) | 11 |
| [packages/darklang/tests/cli/importSaveLines.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/importSaveLines.dark) | 10 |
| [packages/darklang/tests/cli/importScript.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/importScript.dark) | 4 |
| [packages/darklang/tests/cli/instanceTests.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/instanceTests.dark) | 7 |
| [packages/darklang/tests/cli/interactiveTests.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/interactiveTests.dark) | 4 |
| [packages/darklang/tests/cli/isolation.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/isolation.dark) | 12 |
| [packages/darklang/tests/cli/jsonShapes.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/jsonShapes.dark) | 15 |
| [packages/darklang/tests/cli/listing.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/listing.dark) | 6 |
| [packages/darklang/tests/cli/moduleNames.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/moduleNames.dark) | 3 |
| [packages/darklang/tests/cli/nearbyNames.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/nearbyNames.dark) | 1 |
| [packages/darklang/tests/cli/params.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/params.dark) | 3 |
| [packages/darklang/tests/cli/permissionsDisplay.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/permissionsDisplay.dark) | 8 |
| [packages/darklang/tests/cli/permissionsGrammar.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/permissionsGrammar.dark) | 27 |
| [packages/darklang/tests/cli/plainOutput.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/plainOutput.dark) | 5 |
| [packages/darklang/tests/cli/profileSummary.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/profileSummary.dark) | 3 |
| [packages/darklang/tests/cli/propagate.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/propagate.dark) | 2 |
| [packages/darklang/tests/cli/refusals.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/refusals.dark) | 5 |
| [packages/darklang/tests/cli/releaseAssets.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/releaseAssets.dark) | 3 |
| [packages/darklang/tests/cli/renameMember.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/renameMember.dark) | 3 |
| [packages/darklang/tests/cli/repl.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/repl.dark) | 1 |
| [packages/darklang/tests/cli/request.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/request.dark) | 6 |
| [packages/darklang/tests/cli/review.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/review.dark) | 10 |
| [packages/darklang/tests/cli/save.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/save.dark) | 9 |
| [packages/darklang/tests/cli/saveReformatted.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/saveReformatted.dark) | 3 |
| [packages/darklang/tests/cli/scripts.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/scripts.dark) | 17 |
| [packages/darklang/tests/cli/search.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/search.dark) | 10 |
| [packages/darklang/tests/cli/searchExactSeveral.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/searchExactSeveral.dark) | 2 |
| [packages/darklang/tests/cli/searchLimits.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/searchLimits.dark) | 2 |
| [packages/darklang/tests/cli/searchRanking.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/searchRanking.dark) | 13 |
| [packages/darklang/tests/cli/searchShallow.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/searchShallow.dark) | 2 |
| [packages/darklang/tests/cli/secrets.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/secrets.dark) | 17 |
| [packages/darklang/tests/cli/signaturesSeveral.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/signaturesSeveral.dark) | 8 |
| [packages/darklang/tests/cli/signaturesTraitCalls.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/signaturesTraitCalls.dark) | 2 |
| [packages/darklang/tests/cli/startupMessages.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/startupMessages.dark) | 2 |
| [packages/darklang/tests/cli/stdlibTypoRefused.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/stdlibTypoRefused.dark) | 3 |
| [packages/darklang/tests/cli/streams.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/streams.dark) | 4 |
| [packages/darklang/tests/cli/telemetry.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/telemetry.dark) | 6 |
| [packages/darklang/tests/cli/terminalEscapes.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/terminalEscapes.dark) | 7 |
| [packages/darklang/tests/cli/testCount.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/testCount.dark) | 5 |
| [packages/darklang/tests/cli/testRunEnvironment.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/testRunEnvironment.dark) | 2 |
| [packages/darklang/tests/cli/testSelection.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/testSelection.dark) | 2 |
| [packages/darklang/tests/cli/traceVerbs.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/traceVerbs.dark) | 20 |
| [packages/darklang/tests/cli/traces.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/traces.dark) | 57 |
| [packages/darklang/tests/cli/tracesRendering.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/tracesRendering.dark) | 12 |
| [packages/darklang/tests/cli/unknownCommand.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/unknownCommand.dark) | 6 |
| [packages/darklang/tests/cli/view.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/view.dark) | 16 |
| [packages/darklang/tests/cli/viewRawModule.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/viewRawModule.dark) | 7 |
| [packages/darklang/tests/cli/viewSeveral.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/viewSeveral.dark) | 3 |
| [packages/darklang/tests/cli/workspace.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/workspace.dark) | 56 |
| [packages/darklang/tests/cli/workspaceBorderKeys.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/workspaceBorderKeys.dark) | 1 |
| [packages/darklang/tests/cli/workspacePaneSizes.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/workspacePaneSizes.dark) | 2 |
| [packages/darklang/tests/cli/zshrc.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/cli/zshrc.dark) | 2 |
| [packages/darklang/tests/compiler/compile.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/compiler/compile.dark) | 46 |
| [packages/darklang/tests/compiler/packageServer.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/compiler/packageServer.dark) | 9 |
| [packages/darklang/tests/language/aliases.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/aliases.dark) | 2 |
| [packages/darklang/tests/language/apply.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/apply.dark) | 8 |
| [packages/darklang/tests/language/basic.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/basic.dark) | 9 |
| [packages/darklang/tests/language/collections.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/collections.dark) | 5 |
| [packages/darklang/tests/language/conditionals.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/conditionals.dark) | 3 |
| [packages/darklang/tests/language/enums.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/enums.dark) | 2 |
| [packages/darklang/tests/language/equality.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/equality.dark) | 10 |
| [packages/darklang/tests/language/errorPropagation.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/errorPropagation.dark) | 7 |
| [packages/darklang/tests/language/errorTypeNames.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/errorTypeNames.dark) | 11 |
| [packages/darklang/tests/language/eself.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/eself.dark) | 2 |
| [packages/darklang/tests/language/fastOps.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/fastOps.dark) | 3 |
| [packages/darklang/tests/language/lambdas.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/lambdas.dark) | 11 |
| [packages/darklang/tests/language/letBindings.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/letBindings.dark) | 1 |
| [packages/darklang/tests/language/matchExpressions.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/matchExpressions.dark) | 10 |
| [packages/darklang/tests/language/nestedFunctions.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/nestedFunctions.dark) | 2 |
| [packages/darklang/tests/language/operators.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/operators.dark) | 3 |
| [packages/darklang/tests/language/pipe.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/pipe.dark) | 1 |
| [packages/darklang/tests/language/records.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/records.dark) | 17 |
| [packages/darklang/tests/language/runtimeToProgramTypes.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/runtimeToProgramTypes.dark) | 6 |
| [packages/darklang/tests/language/signatureAliases.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/signatureAliases.dark) | 3 |
| [packages/darklang/tests/language/stringInterpolation.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/stringInterpolation.dark) | 1 |
| [packages/darklang/tests/language/tailCalls.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/tailCalls.dark) | 2 |
| [packages/darklang/tests/language/traits.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/traits.dark) | 9 |
| [packages/darklang/tests/language/tupleLiterals.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/tupleLiterals.dark) | 8 |
| [packages/darklang/tests/language/unwrap.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/language/unwrap.dark) | 6 |
| [packages/darklang/tests/languageTools/atRestTypeChecker/basics.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/atRestTypeChecker/basics.dark) | 34 |
| [packages/darklang/tests/languageTools/atRestTypeChecker/batches.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/atRestTypeChecker/batches.dark) | 30 |
| [packages/darklang/tests/languageTools/atRestTypeChecker/declarations.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/atRestTypeChecker/declarations.dark) | 14 |
| [packages/darklang/tests/languageTools/atRestTypeChecker/dictKeys.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/atRestTypeChecker/dictKeys.dark) | 12 |
| [packages/darklang/tests/languageTools/atRestTypeChecker/lets.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/atRestTypeChecker/lets.dark) | 32 |
| [packages/darklang/tests/languageTools/atRestTypeChecker/namesAndPatterns.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/atRestTypeChecker/namesAndPatterns.dark) | 32 |
| [packages/darklang/tests/languageTools/atRestTypeChecker/operators.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/atRestTypeChecker/operators.dark) | 24 |
| [packages/darklang/tests/languageTools/atRestTypeChecker/packageTests.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/atRestTypeChecker/packageTests.dark) | 12 |
| [packages/darklang/tests/languageTools/atRestTypeChecker/unwrapAndTuples.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/atRestTypeChecker/unwrapAndTuples.dark) | 30 |
| [packages/darklang/tests/languageTools/builtinIntrospection.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/builtinIntrospection.dark) | 4 |
| [packages/darklang/tests/languageTools/formatter.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/formatter.dark) | 35 |
| [packages/darklang/tests/languageTools/live.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/live.dark) | 9 |
| [packages/darklang/tests/languageTools/nameResolver.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/nameResolver.dark) | 3 |
| [packages/darklang/tests/languageTools/opWalks.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/opWalks.dark) | 4 |
| [packages/darklang/tests/languageTools/parsedFileShape.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/parsedFileShape.dark) | 4 |
| [packages/darklang/tests/languageTools/parser/diagnostics.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/parser/diagnostics.dark) | 26 |
| [packages/darklang/tests/languageTools/parser/trees.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/parser/trees.dark) | 22 |
| [packages/darklang/tests/languageTools/perf.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/perf.dark) | 4 |
| [packages/darklang/tests/languageTools/pickLocation.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/pickLocation.dark) | 13 |
| [packages/darklang/tests/languageTools/roundTrip/roundTripExprs.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/roundTrip/roundTripExprs.dark) | 29 |
| [packages/darklang/tests/languageTools/roundTrip/roundTripFunctionDeclarations.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/roundTrip/roundTripFunctionDeclarations.dark) | 2 |
| [packages/darklang/tests/languageTools/roundTrip/roundTripModuleDeclarations.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/roundTrip/roundTripModuleDeclarations.dark) | 1 |
| [packages/darklang/tests/languageTools/roundTrip/roundTripSourceFiles.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/roundTrip/roundTripSourceFiles.dark) | 1 |
| [packages/darklang/tests/languageTools/roundTrip/roundTripTestDeclarations.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/roundTrip/roundTripTestDeclarations.dark) | 1 |
| [packages/darklang/tests/languageTools/roundTrip/roundTripTypeDeclarations.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/roundTrip/roundTripTypeDeclarations.dark) | 2 |
| [packages/darklang/tests/languageTools/roundTrip/roundTripTypeReferences.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/roundTrip/roundTripTypeReferences.dark) | 3 |
| [packages/darklang/tests/languageTools/roundTrip/roundTripValueDeclarations.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/roundTrip/roundTripValueDeclarations.dark) | 3 |
| [packages/darklang/tests/languageTools/search.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/search.dark) | 1 |
| [packages/darklang/tests/languageTools/semanticTokenization.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/semanticTokenization.dark) | 10 |
| [packages/darklang/tests/languageTools/valueSearch.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/languageTools/valueSearch.dark) | 1 |
| [packages/darklang/tests/prettyPrinter/permissionDenied.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/prettyPrinter/permissionDenied.dark) | 1 |
| [packages/darklang/tests/prettyPrinter/runtimeTypes.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/prettyPrinter/runtimeTypes.dark) | 15 |
| [packages/darklang/tests/scm/branchIdentity.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/branchIdentity.dark) | 4 |
| [packages/darklang/tests/scm/branches.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/branches.dark) | 11 |
| [packages/darklang/tests/scm/cli/branch.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/cli/branch.dark) | 21 |
| [packages/darklang/tests/scm/cli/commit.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/cli/commit.dark) | 12 |
| [packages/darklang/tests/scm/cli/conflicts.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/cli/conflicts.dark) | 12 |
| [packages/darklang/tests/scm/cli/discard.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/cli/discard.dark) | 9 |
| [packages/darklang/tests/scm/cli/history.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/cli/history.dark) | 7 |
| [packages/darklang/tests/scm/cli/include.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/cli/include.dark) | 8 |
| [packages/darklang/tests/scm/cli/merge.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/cli/merge.dark) | 16 |
| [packages/darklang/tests/scm/cli/propagation.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/cli/propagation.dark) | 14 |
| [packages/darklang/tests/scm/cli/rebase.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/cli/rebase.dark) | 10 |
| [packages/darklang/tests/scm/cli/rename.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/cli/rename.dark) | 22 |
| [packages/darklang/tests/scm/cli/revert.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/cli/revert.dark) | 2 |
| [packages/darklang/tests/scm/cli/undo.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/cli/undo.dark) | 10 |
| [packages/darklang/tests/scm/conflicts.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/conflicts.dark) | 21 |
| [packages/darklang/tests/scm/draft.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/draft.dark) | 6 |
| [packages/darklang/tests/scm/lww.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/lww.dark) | 6 |
| [packages/darklang/tests/scm/moduleNames.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/moduleNames.dark) | 3 |
| [packages/darklang/tests/scm/propagation.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/propagation.dark) | 17 |
| [packages/darklang/tests/scm/referenceNames.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/referenceNames.dark) | 2 |
| [packages/darklang/tests/scm/removalConflicts.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/scm/removalConflicts.dark) | 5 |
| [packages/darklang/tests/stdlib/altJson.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/altJson.dark) | 8 |
| [packages/darklang/tests/stdlib/bits.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/bits.dark) | 19 |
| [packages/darklang/tests/stdlib/bytes.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/bytes.dark) | 19 |
| [packages/darklang/tests/stdlib/char.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/char.dark) | 1 |
| [packages/darklang/tests/stdlib/cli/dir.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/cli/dir.dark) | 1 |
| [packages/darklang/tests/stdlib/cli/file.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/cli/file.dark) | 4 |
| [packages/darklang/tests/stdlib/cli/posix.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/cli/posix.dark) | 1 |
| [packages/darklang/tests/stdlib/cli/process.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/cli/process.dark) | 9 |
| [packages/darklang/tests/stdlib/cli/stdin.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/cli/stdin.dark) | 6 |
| [packages/darklang/tests/stdlib/cli/uiStyles.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/cli/uiStyles.dark) | 3 |
| [packages/darklang/tests/stdlib/cli/widgets.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/cli/widgets.dark) | 8 |
| [packages/darklang/tests/stdlib/compression.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/compression.dark) | 4 |
| [packages/darklang/tests/stdlib/crypto.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/crypto.dark) | 6 |
| [packages/darklang/tests/stdlib/dateTime.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/dateTime.dark) | 32 |
| [packages/darklang/tests/stdlib/decimal.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/decimal.dark) | 8 |
| [packages/darklang/tests/stdlib/dict.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/dict.dark) | 32 |
| [packages/darklang/tests/stdlib/exec.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/exec.dark) | 7 |
| [packages/darklang/tests/stdlib/float32.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/float32.dark) | 9 |
| [packages/darklang/tests/stdlib/float64.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/float64.dark) | 16 |
| [packages/darklang/tests/stdlib/http.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/http.dark) | 5 |
| [packages/darklang/tests/stdlib/httpclient.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/httpclient.dark) | 2 |
| [packages/darklang/tests/stdlib/httpserver.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/httpserver.dark) | 1 |
| [packages/darklang/tests/stdlib/ints/bigInt.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/ints/bigInt.dark) | 12 |
| [packages/darklang/tests/stdlib/ints/int128.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/ints/int128.dark) | 4 |
| [packages/darklang/tests/stdlib/ints/int64.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/ints/int64.dark) | 2 |
| [packages/darklang/tests/stdlib/ints/uint128.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/ints/uint128.dark) | 4 |
| [packages/darklang/tests/stdlib/ints/uint64.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/ints/uint64.dark) | 2 |
| [packages/darklang/tests/stdlib/ints/uint8.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/ints/uint8.dark) | 1 |
| [packages/darklang/tests/stdlib/json.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/json.dark) | 7 |
| [packages/darklang/tests/stdlib/json/collections.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/json/collections.dark) | 3 |
| [packages/darklang/tests/stdlib/json/signedInts.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/json/signedInts.dark) | 10 |
| [packages/darklang/tests/stdlib/json/unsignedInts.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/json/unsignedInts.dark) | 9 |
| [packages/darklang/tests/stdlib/json/userTypes.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/json/userTypes.dark) | 13 |
| [packages/darklang/tests/stdlib/list.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/list.dark) | 17 |
| [packages/darklang/tests/stdlib/math.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/math.dark) | 6 |
| [packages/darklang/tests/stdlib/net.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/net.dark) | 2 |
| [packages/darklang/tests/stdlib/regex.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/regex.dark) | 7 |
| [packages/darklang/tests/stdlib/result.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/result.dark) | 1 |
| [packages/darklang/tests/stdlib/sse.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/sse.dark) | 10 |
| [packages/darklang/tests/stdlib/stream.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/stream.dark) | 7 |
| [packages/darklang/tests/stdlib/string.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/string.dark) | 2 |
| [packages/darklang/tests/stdlib/test.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/test.dark) | 6 |
| [packages/darklang/tests/stdlib/url.dark](https://github.com/darklang/dark/blob/52ab43ea84dca3b17ad2b5ac465de5c9de20d796/packages/darklang/tests/stdlib/url.dark) | 13 |

| Kind | Items |
| --- | --- |
| function | 7,188 |
| implementation | 303 |
| named-test | 4,051 |
| trait | 24 |
| trait-method | 28 |
| type | 1,073 |
| val | 614 |

## Reasons

Tags are defined in [the glossary](../../../porting/compiler-reasons.json).

| Area | Tag | Items |
| --- | --- | --- |
| packages | `aot-type-error` | 10 |
| packages | `compiler-contract` | 13 |
| packages | `compiler-gap` | 41 |
| packages | `compiler-implementation` | 35 |
| packages | `constructor-identity` | 16 |
| packages | `container-adaptation` | 3 |
| packages | `runtime-reflection` | 5 |
| packages | `test-counter` | 1 |
| packages | `test-diagnostics` | 1 |
| packages | `upstream-dependency` | 3,154 |
| stdlib | `builtin` | 193 |
| stdlib | `compiler-contract` | 10 |
| stdlib | `compiler-gap` | 41 |
| stdlib | `compiler-timeout` | 1 |
| stdlib | `constructor-identity` | 2 |
| stdlib | `container-adaptation` | 490 |
| stdlib | `perf` | 153 |
| stdlib | `representation` | 25 |
| stdlib | `test-counter` | 2 |
| stdlib | `test-diagnostics` | 2 |
| stdlib | `upstream-dependency` | 205 |
| tests | `aot-arity-error` | 11 |
| tests | `aot-invalid-field` | 5 |
| tests | `aot-invalid-key` | 6 |
| tests | `aot-match-error` | 25 |
| tests | `aot-name-error` | 8 |
| tests | `aot-type-error` | 128 |
| tests | `compiler-crash` | 4 |
| tests | `compiler-gap` | 245 |
| tests | `compiler-leak` | 2 |
| tests | `compiler-timeout` | 1 |
| tests | `diagnostic-difference` | 15 |
| tests | `interpreter-fixture` | 3 |
| tests | `test-counter` | 6 |
| tests | `upstream-dependency` | 1,658 |

## Separate capability assessments

| Area | Assessments |
| --- | --- |
| features | 6 excluded, 9 missing, 1 partial, 199 supported |
| parser | 1 partial, 30 supported |
| builtins | 88 missing, 52 present, 233 unassessed |
