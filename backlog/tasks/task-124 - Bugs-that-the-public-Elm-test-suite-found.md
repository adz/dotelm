---
id: TASK-124
title: Bugs that the public Elm test suite found
status: Done
assignee:
  - X13
created_date: '2026-12-31T00:22:34Z'
updated_date: '2026-12-31T07:59:45Z'
field_updated_at:
  status: '2026-12-31T02:34:20.083Z'
  content: '2026-12-31T02:34:20.083Z'
  assignee: '2026-12-31T07:59:45.608Z'
labels:
  - compiler
  - elm
dependencies: []
priority: high
ordinal: 124000
workflow_history:
  - at: '2026-12-31T00:22:34Z'
    status: To Do
  - at: '2026-12-31T01:22:42Z'
    from: To Do
    status: In Progress
  - at: '2026-12-31T02:34:20Z'
    from: In Progress
    status: Done
    checked: {ac: [1]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
The [Elm test suite](https://github.com/eco-lang/elm-test-suite) has 1,547 programs. dotelm 0.2.0 handles 1,407 as the suite expects. Most of the other 140 are ports and `Browser`, deliberate differences such as a fault for a number out of range, or bugs of Elm 0.19.1 that dotelm shares. These are bugs or gaps of dotelm:

| What | Suite's programs |
|---|---|
| The record pattern `{}` is a syntax error | `StandardEmptyRecordPattern…`, 6 |
| `Bytes.Decode.string` accepts invalid UTF-8: the bytes `C0 00` become `"\0"` | `BytesIssue20InvalidUtf8StringTest` |
| A fault in a value that is not used disappears: `let _ = Debug.todo "x" in 1` is 1 | `StandardLetStrictTest` |
| `Debug.log` shows `999` for `LambdaId 999`, a type with one constructor and one value, when a function without annotations gets it out of a record in a record. The value itself is right | `RecordNarrow08NoDestructureTest` |
| A port and a value may have the same name | `TopLevelPortAndValueSameNameTest` |
| `Char.toUpper 'ſ'` stays `'ſ'`, and is `'S'` in Elm; more letters differ | `CharCaseOrdinaryTest`, `CharCaseFullRangeTest` |
| `Json.Encode.string` writes a lone low surrogate as `�`, but a lone high one as `\ud83d` | `JsonEncodeLoneSurrogateTest` |
| The compiler needs over 1 GB for a record of 600 fields or a decoder of 300, and stops | `WideRecord600Test`, `WideRecordDecoder300Test` |
| `Process.kill` straight after `Process.spawn` can come after the process has already run | `ProcessKillRunnableTest` |
| `Time.every` at one interval calls the subscriptions in reverse order | `TimeEveryDuplicateIntervalTest` |
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 Each row is fixed with a test that failed first, or is described in the documentation as a deliberate difference
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Fixed on 31 Dec: the pattern `{}`, invalid UTF-8 in `Bytes.Decode.string` on .NET and in C, and a port and a value with one name. Seen beside it and not changed: text of files and web answers in `elm/file` and `elm/http`, the output of other programs and terminal input also let invalid UTF-8 through.

Fixed on 31 Dec too: work that can fail, run forever or log is done even when nobody uses its result, on .NET, in C and with `--release` (this reverses what `docs/language.md` said); `Debug.log` shows a constructor that has no use at run time, and `==` on such a value holding NaN follows Elm. The programs of `DotElm.Speed` are byte for byte the same as before.

Fixed on 31 Dec as well: letters change case by one table of dotelm's own, for characters and texts, on .NET and in C, so the computer's language data no longer matters; `Time.every` keeps the order of one interval; a record of 600 fields and a decoder of 300 compile in about 0.5 GB each. Deliberate, and in `docs/language.md`: `Process.spawn` may run the child before its parent waits, and `Char.fromCode` gives `�` for half of a pair, which is what the JSON row was about. Open: a decoder of 600 fields still needs too much memory.
<!-- SECTION:NOTES:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
The whole suite was run again with a release build on 31 Dec: 1,428 of 1,547 programs do what it expects, 21 more than before (1,407), and none got worse. The rows are fixed or described in docs/language.md. Most of what is left is ports, Browser and deliberate differences.
<!-- SECTION:FINAL_SUMMARY:END -->
