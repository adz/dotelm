# Third-party notices

`vendor/elm-*` holds unmodified copies of the elm/\* packages: core, json, time, random, bytes, url, file and http.
Copyright Evan Czaplicki, BSD-3-Clause. Each folder has its LICENSE, and SOURCE.txt with its origin and commit.

The check solver uses the Z3 theorem prover, MIT licence, downloaded pinned to 4.16.0 by `scripts/restore-z3.sh`
(kept out of git). See https://github.com/Z3Prover/z3 .

The compiler accepts a language based on Elm 0.19. It is not affiliated with or endorsed by the Elm project.

Elm code is formatted by elm-format, BSD-3-Clause licence, downloaded pinned to 0.8.8 by `scripts/restore-elm-format.sh`
(kept out of git). See https://github.com/avh4/elm-format .
