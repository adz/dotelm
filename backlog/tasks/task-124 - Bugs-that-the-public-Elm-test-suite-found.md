---
id: TASK-124
title: Bugs that the public Elm test suite found
status: To Do
assignee: []
created_date: '2026-12-31T00:22:34Z'
labels:
  - compiler
  - elm
dependencies: []
priority: high
ordinal: 124000
workflow_history:
  - at: '2026-12-31T00:22:34Z'
    status: To Do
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
- [ ] #1 Each row is fixed with a test that failed first, or is described in the documentation as a deliberate difference
<!-- AC:END -->
