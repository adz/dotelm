# Diagnostic repair experiment

`bench.py` runs a bounded repair agent against 42 deterministic Elm 0.19.1 projects, each containing 4–10 modules.
This is an optional, networked experiment, not a compiler acceptance test. It requires the already installed official
Elm at `/tmp/termacy-review-3-7/oracle/node_modules/.bin/elm`, its populated cache at
`/tmp/termacy-compare/elm-home`, and `pi` credentials for `deepseek/deepseek-flash`. It downloads no Elm packages.
Build this worktree's test project first, using `/home/adam/projects/scratch/axial-coord/limits/bin/dotnet`.

```sh
python3 -m unittest discover -s experiments/messages
python3 experiments/messages/prove_tests.py
python3 experiments/messages/bench.py prepare
python3 experiments/messages/bench.py run --reps 3 --out train
python3 experiments/messages/bench.py run --variants names,type_path,argument,limit,cases,replacement --reps 3 --out candidates
python3 experiments/messages/score.py report train candidates
# Freeze the candidates selected by the training gate before this command:
python3 experiments/messages/bench.py run --split holdout --reps 3 --out holdout
python3 experiments/messages/score.py report train candidates holdout
```

## Corpus and oracle

Fourteen error families each have two training projects and one held-out project (28/14). The seed changes numeric
rules and relay depth; these are templates, not 42 independently authored real-world bugs. Families include a wrong
annotation in another file, partial field/constructor migrations, nested large records, similar names, swapped arguments,
missing top-level/nested cases, bad import aliases, wrong defining modules, independent simultaneous errors, a blocked
export, and one renamed binder with six failing uses. The relays make the API transitively depend on the faulty module.
All repairs must follow existing code and comments, rather than recover an arbitrary saved literal.

`prepare` proves both compilers accept each original and reject each mutant. An inaccessible `Harness` worker exercises
`Api.run` at ten inputs, including every phase, negatives, zero, and larger values. Official Elm compiles it to JavaScript;
Node collects the port's strings. Expected results come from running the original, not from comparing source text.
A well-typed constant implementation is also tested and must fail the behaviour comparison. Compile failures cannot pass.
A repair that compiles is scored immediately; hidden test failures never become repair feedback. Equivalent repairs count.

## Agent protocol and accounting

Each repair begins with only the file list and diagnostics. JSON actions request visible files or replace complete files.
A write triggers a compiler check; at most four such checks and twelve actions are allowed. Paths are an allowlist: no
reading/writing the hidden worker, dependency manifests, or other projects. Successful compilation ends the repair.
All three variants receive identical protocol instructions. Rechecks use that variant's renderer; official Elm is the
independent final behavioural authority. At most six repair agents run concurrently. Elm calls are serialised against a
private package-cache copy; .NET calls use the shared wrapper, one at a time. No persistent compiler process is started.

Each action uses `pi --no-session --no-tools --thinking off` with the complete logical transcript. Thus the agent retains
its observations, but each provider request is fresh; this measures a bounded read/edit/check protocol, not unrestricted
shell-tool performance. Extensions, context files, skills and MCP are disabled. A failed/aborted attempt's artifacts remain
in its own numbered directory. A restart resumes completed result cells and retains interrupted attempts separately.
Scores include failures. Provider-reported input plus cached-input tokens are summed over every request, including repeated
history and system instructions. Output tokens are not counted as tokens read. No word-count proxy is used.

Artifacts live under `/tmp/termacy-messages`: `corpus/*/task.json` contains originals, mutants, oracle proofs and baseline
diagnostics; `runs/*/attempt-*` contains prompts, raw Pi events, extracted answers, edited files and final oracle results;
JSONL score files preserve per-project/per-repeat outcomes. The worktree's small harness and results are committed; raw
provider events stay outside Git. There are no detached compiler services. Python reaps all child processes it launches.

## Isolated prototypes and retention gate

`variants.py` prototypes additions to **our JSON**, separately: nearest visible names, structural type-difference paths,
argument position plus signature/origin, cause-first ordering, three-error cap with omitted count, complete visible nullary
case witnesses, and a unique one-edit name replacement. These are corpus-oriented rendering prototypes, not production
compiler changes. In particular, a nearest one-edit name is not a general proof of programmer intent. Cause ordering is a
no-op when the checker has already suppressed dependent errors; identical inputs need no new model trial. No prototype
uses the saved original, hidden input vector, expected values, or official diagnostics to construct its hints.

Select on training only. For each metric, noise is the larger min-to-max span of repetition means of baseline and candidate.
A candidate qualifies if behaviour improves by more than that span; or behaviour does not regress and checks decrease by
more than their span; or neither behaviour nor check count regresses and input tokens decrease by more than their span.
Strict inequality is required. Confirm any qualifying candidate unchanged on the held-out third, using the same gate.
Only then consider porting it into the compiler with failing F# regressions and speed acceptance. A saturated corpus cannot
justify claiming equal diagnostic quality: report that limitation and retain no compiler change without evidence.

`score.py rescore train candidates` can strengthen hidden input coverage without rerunning or revealing anything to the
agent. It writes separate `*-rescored.jsonl` files and retains the original scores and additional oracle outputs.
`score.py recover NAME` can resume an observation interrupted by a harness error: saved provider responses are replayed only
while their prompts match byte for byte, then the agent receives the missing compiler feedback and continues within its
original action/check budget. Pi's successful automatic retries supersede preceding connection-error events. Recovery writes
separate `*-recovered.jsonl` files; it does not replace any raw observation or selectively rerun behavioural failures.
