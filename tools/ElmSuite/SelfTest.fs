/// The parts that judge, on small examples. What runs programs is tried by the suite itself.
module ElmSuite.SelfTest

open ElmSuite.Expected
open ElmSuite.Dotelm
open ElmSuite.Differences

let private check (what: string) isTrue = if not isTrue then failwith $"The self-test failed: {what}"

let private patterns () =
    let meets source output = (missing source output).IsNone
    check "a pattern is found anywhere" (meets "-- CHECK: b: 2" "a: 1\nb: 2\n")
    check "a pattern that is not there is missing" (not (meets "-- CHECK: b: 3" "a: 1\nb: 2\n"))
    check "a pattern stands for itself" (not (meets "-- CHECK: a.c" "abc"))
    check "braces hold a regular expression" (meets "-- CHECK: [{{[0-9]+}}]" "x [42]")
    check "what must not be there" (not (meets "-- CHECK-NOT: b" "abc") && meets "-- CHECK-NOT: d" "abc")
    let next = "-- CHECK: a\n-- CHECK-NEXT: b"
    check "the next line is the next one" (meets next "a\nx\na\nb" && not (meets next "a\nx\nb"))
    let same = "-- CHECK: a\n-- CHECK-SAME: b"
    check "the same line goes on" (meets same "b a b" && not (meets same "b a\nb"))
    check "the kinds of another harness are left out" (meets "-- CHECK-MLIR: z" "abc")

let private tests () =
    check "a helper is no test" (Expected.read "elm/Helper" "module Helper exposing (x)\nx = 1").IsNone
    let wanted source = (Expected.read "elm/Test" source).Value.Wanted
    check "a program" (wanted "main = 1" = Runs true)
    check "a program that crashes" (wanted "-- EXIT: 1\nmain = 1" = Runs false)
    let refused = "-- COMPILE-ERROR: it\n-- CHECK: -- TYPE MISMATCH -\nx = 1"
    check "a program that is refused, without a main" (wanted refused = Refused "TYPE MISMATCH")
    check "any error will do" (wanted "-- COMPILE-ERROR: it\n-- CHECK: {{-- [A-Z ]+ -}}\nmain = 1" = Refused "")

let private judging () =
    let judged source answer = judge (Expected.read "elm/Test" source).Value answer
    let prints = "-- CHECK: a: 1\nmain = 1"
    check "it does what it has to" (judged prints (Ended(0, "a: 1\n")) = AsExpected)
    check "other output" (judged prints (Ended(0, "a: 2")) = Differs("other output", "no: a: 1\na: 2"))
    check "a fault" (judged prints (Ended(3, "x: F002: no")) = Differs("stops with F002", "x: F002: no"))
    check "ports" (judged prints (NotMade([], "No library provides port:send.")) = NeedsHost "ports")
    let refused = "-- COMPILE-ERROR: it\n-- CHECK: -- TYPE MISMATCH -\nmain = 1"
    check "refused" (judged refused (NotMade([ "T001" ], "")) = AsExpected)
    check "refused for something else" (judged refused (NotMade([ "P001" ], "")) = Differs("refused with P001", ""))
    check "not refused" (judged refused (Ended(0, "")) = Differs("not refused", ""))
    check "ports are no reason to refuse" (judged refused (NotMade([], "No library provides port:a.")) <> AsExpected)

let private listing () =
    let listed = Differences.read "# About it\n== Why\nelm/A: other output\nelm/B: stops with F001\n"
    check "the reason goes with each" (listed |> List.forall (fun one -> one.Reason = "Why") && listed.Length = 2)
    let all = [ "elm/A"; "elm/B"; "elm/C" ]
    let problems found = wrong listed all found |> List.length
    let as' what = Differs(what, "")
    check "the list is right" (problems [ "elm/A", as' "other output"; "elm/C", AsExpected ] = 0)
    check "a new difference" (problems [ "elm/C", as' "other output" ] = 1)
    check "one that is gone" (problems [ "elm/A", AsExpected ] = 1)
    check "one that became another" (problems [ "elm/A", as' "stops with F001" ] = 1)
    check "one that the suite no longer has" ((wrong listed [ "elm/A" ] []).Length = 1)

let run () =
    patterns ()
    tests ()
    judging ()
    listing ()
