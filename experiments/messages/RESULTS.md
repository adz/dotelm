| Variant | Split | Behaviour right | Mean checks | Mean input tokens | Paired W/L vs JSON | Repeat span: pp / tokens |
|---|---|---:|---:|---:|---:|---:|
| Our text | train | 84/84 | 1.048 | 2869 | 1/0 | 0 / 396 |
| Our JSON | train | 83/84 | 1.024 | 3084 | — | 3.6 / 57 |
| Official Elm text | train | 83/84 | 1.036 | 2935 | 1/1 | 3.6 / 343 |
| Nearest names | train | 82/84 | 1.048 | 3218 | 1/2 | 7.1 / 461 |
| Type-difference paths | train | 83/84 | 1.024 | 2990 | 1/1 | 3.6 / 278 |
| Argument/signature/origin | train | 81/84 | 1.012 | 3271 | 1/3 | 7.1 / 493 |
| Three-error cap | train | 84/84 | 1.012 | 2867 | 1/0 | 0 / 272 |
| Complete missing cases | train | 82/84 | 1.024 | 3063 | 1/2 | 3.6 / 166 |
| Unique one-edit replacement | train | 81/84 | 1.048 | 2931 | 1/3 | 7.1 / 646 |
| Our text | held out | 42/42 | 1.024 | 2760 | 2/0 | 0 / 322 |
| Our JSON | held out | 40/42 | 1.071 | 3390 | — | 14.3 / 1102 |
| Official Elm text | held out | 41/42 | 1.000 | 2968 | 2/1 | 7.1 / 272 |

42 projects, 4–10 modules each; 28 train, 14 held out; three repeats per project/variant; 882 scored repairs.
Each original passes both compilers and ten hidden runtime probes; every mutant fails both compilers.
The independent official-Elm/Node oracle rejects a deliberately wrong, well-typed constant repair. Equivalent fixes count.
Model: deepseek/deepseek-flash through Pi, thinking off, fresh requests retaining the logical transcript, at most six agents.
Agents initially see only files' names and diagnostics; allowlisted reads/edits permit four checks and twelve actions.
Tokens are provider-reported input plus cached input across every request, including repeated history, not words.

Paired differences and spread: W/L counts project-repeat cells improved/worsened against JSON; spans are max minus min
of three repeat means. Held-out text is +4.8 pp and official text +2.4 pp, both below JSON's 14.3 pp repeat span.
On training, the cap's +1.2 pp and 217-token saving fall below the respective 3.6 pp and 272-token spans.
The gate uses the larger baseline/candidate repeat span: improve behaviour, or reduce checks without worse behaviour,
or reduce input tokens without worse behaviour/checks. No prototype qualifies. No compiler change is retained.
Cause-first ordering produces byte-identical inputs on all training projects: existing recovery already suppresses cascades;
rejected without extra model calls. Six other prototypes ran separately on JSON. None qualified for held-out testing;
the third remained untouched until selection was frozen, then only the three baselines were run there.

Kept: the executable corpus, behavioural oracle, bounded agent harness, token accounting, isolated prototypes and evidence.
Rejected: exact-original scoring, word-count tokens, unrestricted tools, and shipping unproved rendering changes.
Limits: highly repairable templates and thin relay modules saturate accuracy; this does NOT establish diagnostic equivalence.
A failing regression exposed two untested phases: expanded eight inputs to ten and rescored 756 saved repairs; no score changed.
Two import-cycle feedback errors and three misread successful Pi retries were recovered by replaying identical saved prompts,
then continuing within the original budgets; original events remain. Final observations contain no infrastructure errors.
Tests: 10 Python tests pass; each fails under its own deliberate guard mutation. Full F# project: 479 passed, none skipped.
Raw prompts/answers, projects, per-cell scores and oracle outputs: /tmp/termacy-messages/; committed scores.json has aggregates.
