# Prover

How rules get their answers. What the answers mean, and the limits, is in [checks.md](../docs/checks.md).

## A conversation

The prover is Elm, in `src/DotElm.InElm/src/Proof`, and part of the compiler's program. It decides everything: what to
ask, what an answer means, and what is said of a rule. It has no way to start a solver or run a program, so it asks:

| Question | Answered with |
| --- | --- |
| `solve` a script within a time | what z3 says |
| `load` a program, `run` a rule of it on these cases | how many cases ran, and the first that failed |
| what `tests` say of a changed program | the first test that fails and did not before |
| how much time has passed | milliseconds |

`Asking` is a value that says what to ask next and what to do with the answers. All questions that can be asked at once
are asked at once, and `Proving.fs` answers them side by side. A test of the prover answers them with a function,
without a solver.

An answer of z3 depends on nothing but the question. So `Proving.Known` keeps each by a hash of its question, and
`dotelm check` keeps those in `obj/`. A rule has other questions only when something it can get to has changed. The
effort is counted in steps of z3 and not in time, so that a slow or busy computer gives the same answers. An answer that
ran out of time is not kept.

A process that runs rules goes on with the next program, as starting it takes longer than most rules do (`Workers` in
`RuleRuns.fs`). When a rule stops one that had other programs before, it runs once more in a new one: what those left
behind may be the cause. `Proving.Helpers` has these processes and the solvers. Many checks can share one, as the tests
do.

## The order of work

1. **Promises:** `requires`, `ensures` and `invariant` become ordinary rules (`Contracts`, `Rules`), and a call becomes
   a rule that its `requires` is met (`Promises`, `Duties`). An `invariant` of a record becomes a `requires` or `ensures`
   for each place where a signature says its name (`RecordRules`).
2. **Opening calls** (`Opened`), in a full check only. This proves most of them.
3. **One question** for each rule that is left (`Solver`, `Translate`): the rule is written out in place, and z3 looks
   for values for which it is false. When slow operations are in it, as a product of two unknown numbers, a second
   question goes with it. That one has any number in place of each such result, of which only some facts are known. A
   proof there is a proof.
4. **Samples** (`Sampling`), for what is still open, and for rules that assume something: they show whether that ever
   holds. The samples run in the compiled program, in another process when they might not end. Values of a type with
   hidden constructors come from calls of its module's functions. A call that breaks a `requires` ends with a fault of
   its own (`keeping`), and its case does not count.
5. **One item** (`Items`), for rules about whole lists: see below.
6. **Induction** (`Induction`), for other rules about lists and types that contain themselves.
7. **Lemmas** (`Lemmas`): what is open is tried again with the rules that were proved.
8. **Named payloads** (`Kept`): where a result's type hides part of the value, follow its rules through the code that
   makes it. Free type variables carry rules from what a call gives to what it takes. Check the rules of a definition
   together: a callback can use the rules of the values it receives, and the other parts must establish those rules.
   Open a written constructor to check the rules of its case. Ask for opaque argument rules at written calls,
   including calls outside the path to a ruled result, with the caller's received rules. Reuse an ordinary named
   result proof only after asking for the rules of the arguments; do not use a bounded proof. Where a value without
   arguments is used in itself, what is being shown of it holds there too: that part was finished before. In
   `\next -> next line` the function itself gives `next` its argument, so each call of `next` is asked about (`handingOn`).
   A check about data of any size, such as a list or a type that contains itself, is answered by opening calls.
   `CallbackInputs` guesses what a callback has to be given: for `\payment -> Split 1 payment` that the payment keeps the
   rules inside. The guess is asked of the other arguments, so a wrong one refuses and never proves.

A rule from a signature that `Contracts` left open is tried once more by `lookAgain` in `Kept`, for a result and for what
a call asks. Then the rule is not asked of what `Json.read` gives, of which nothing is known, but followed to where the
value is made (`Way`). A name from a pattern leads to the value that was matched, and an argument of
`\line -> amount line` to what `List.map` is given (`Origin`). Tests on the way are left out, which can only lose a proof.
The answer names the whole call, such as `lines |> List.map amount`, so every use of `amount` inside that place has to be
proved. For a result, `Faultless` has to show without a solver that nothing it reaches can fault. The list of library
functions there is trusted: read a function before it is added.

`Tested` proves a condition that the code tests itself, before z3 is asked. It writes both in one form, without names
and places, and compares them as text. What it says holds only for functions that give the same result each time, so
one that is written in .NET and not reviewed is never compared.

`Handed` finds functions that are given to a library inside a value that a proof can't look into, as `orderFrom` in
`Decode.map2 orderFrom Decode.int lineFromJson`. A function that works for every type can't make a value of one, so the
types say which arguments the `Line` for `orderFrom` can come from, and those owe its rule. A type can also take values:
with `type Codec item = Codec (Decoder item) (item -> Value)`, whoever writes with a codec that holds `lineToJson` owes
the rule too (`Taking` in `RulePlaces`). `Contracts` leaves out exactly the uses that `Handed` can follow to the end, and
`Kept` asks what is owed for them. Anything else stays with `Contracts`. It asks for every value, or for the items when
the function that is called gives nothing but the items of a list, or the keys and values of a `Dict` (`eachItem`).

A definition that gives such a codec to others owes nothing by itself. `Handed` follows the codec through names, records,
`let`, `case` and calls of functions in Elm (`inValue`), and `Kept` asks at each call that ends in the writer. A function
that does more with an argument than that is remembered with the argument's number (`unkept`), and every definition that
hands it a codec is refused. So a use that can't be followed is told where the codec is given away, not where it is made.

A running program gives `update` and `view` only what its other functions made. When the signature of the program names
the type, `Kept` asks where that is made, and `Contracts` asks nothing more of the function (`collectHandedUses`).
Otherwise it asks for every value, and always for the flags. The type of the function that makes the program, such as
`Platform.worker`, says which arguments are flags, model and messages.

A counterexample is only told after the compiled program failed with those very values. When it does not fail, the
answer is unknown and says that the prover is wrong. A rule that relies on what untested .NET code returns is refused
without running it. `ForeignModel` reads the solver's inputs and results that the violation depends on, omitting calls
outside the chosen path. It shows up to three calls and leaves unknown parts marked as such.

`Explained` keeps what was tried, only for the definition that `prove --why` names. It sits around the two places that
ask z3, `Solver.solve` and `Opened.askGoals`, writes each condition as Elm (`Readable`), and tells it to the tool as a
question without an answer (`Asking.Tell`). `Why.fs` puts together what is about one condition. The steps of an
induction are left out.

### Opening calls

- Z3 gets the program's types as datatypes, and whole numbers with a limit instead of 64 bits.
- A call of a function that calls itself becomes an uninterpreted function of its arguments. A function given as an
  argument becomes a part of the name, with the values it holds as further arguments. One that is written in place, such
  as `\item -> item.count >= least`, is named by what it is made of (`Placed`). What a function requires is named by what
  it says, so that it is the same as the rule of the type. Such a function is opened only when it
  calls itself on a part of one argument, because an equation such as `f x = 1 + f x` proves anything. Others are written
  out in place, which gives an answer only when it ends on every path.
- For each such function a second one, `_ends`, says whether the call ends without a fault. Every number that a term can
  have fits an Int, also where working it out is a fault: there it is 0. Two false proofs came from saying that a number
  fits while its sum did not.
- All questions of a round go to z3 in a few scripts, with a check after each step. Promises come first, in rounds, and
  a promise is used only after an earlier round has proved it. Then come the rules, and by induction those still open.
  What a call requires is a rule too, and so is that a `requires` never faults.
- While a promise is proved, it is taken for granted for the calls that the function makes on a part of its argument. That
  is said together with the tests on the way to such a call (`smallerWhen`). Without them it is also said of the rest of
  an empty list, which is any value, and a promise that holds for nothing proves itself.
- `Dict`, `Set` and `Array` are the trees that elm/core has for them (`World.listed`). So what comes out of
  `Dict.values` is known by the rule that was asked of `Dict.values`. Their `==` is left out: it compares the items, and
  two trees with the same items can differ.
- `List.append`, `List.foldr` and `List.take` are read from `PlainLists`: one item, and then the rest. elm/core has them
  four items at a time and with a counter, for speed, and no induction goes through that. `++` between lists is
  `List.append`. `PlainListsTests` compares what a proof reads with what runs.
- It only proves. The other steps find what is wrong.

`ChecksOpenedTests` holds rules that are false on purpose. A change to the translation needs more of them.

The method is that of Liquid Haskell (opening where the case is known) and Inox (a check after each step), without what
they need for values that change or functions as unknowns.

### One item for a whole list

`List.all right (List.map f accounts)` is true when `right (f account)` is, for any one account of which `right account`
is known. `Items` turns a rule about whole lists into such rules without lists, and z3 answers each of them.

- It walks through what makes the list: `[..]`, `::`, `++`, `if`, `case`, the functions of elm/core that keep or change
  items, and functions that are written out in place. Each item keeps what holds around it, such as the test of a
  `filter`.
- Of a list that nothing makes, an item is a new unknown. `List.all p` of exactly that list gives `p` of the item. Any
  other condition about lists is left out, which can only make the rule harder to prove.
- Working out the list must not fault either, also for items that a later step drops. That gives rules of their own.
- It only proves. A list may be empty, so nothing here ever says that an item exists.

A function that calls itself on the rest of a list is written out once (`Walks`). What the inner call gives is any value
that keeps the promise. The rule is tried once for each list argument, and only calls that make that very argument shorter
are trusted. A promise is used no further out than the branch with its call: elsewhere the call may lack what it requires,
and then its promise could be impossible, from which anything follows.

A `List.foldl` or `List.foldr` with the type of the result becomes `if owed then any else fold`: `owed` says that the
start keeps the promise and that a step does from any value that does, and `any` is a value of which only the promise is
known. The promise is said inside that branch alone, so that it can't help to show what is owed.

In `ItemProofTests`, the false rules need a list of more than 50 items to fail. A shorter list is found as an example
before the proof is tried, and then the test says nothing about the proof.

### Texts

Nothing is known of what an unknown text has in it. Whether it is a given text is an unknown `Bool`, the same one each
time. Whether two unknown texts are equal is such a `Bool` too. That is enough for a proof, and an example found this way
is doubted until the compiled program fails with it.

## The same rules in Dafny

The compiler can write the rules of a project out as a program for [Dafny](https://dafny.org), which has a prover of its
own. No command does this yet. `tools/TwoProvers` asks both provers about a project and writes what each says of every
rule. `DafnyTests` has what Dafny has to prove and to refuse. So it is a second opinion on the prover, and it shows how
far Dafny gets.

- `Proof.Dafny` starts from Core, after the same checks. Of what the prover here works out it uses which argument gets
  smaller, and the list of library functions that never fault (`Faultless`). A function keeps its parameters, its body
  and its conditions, each `ensures` and `requires` beside its own number. A rule in `checks` becomes a function and a
  lemma that it gives `True`.
- An `Int` is a `newtype` with the limits of 64 bits, so Dafny itself asks whether a result fits. Its division is not that
  of Elm: the prelude has `Divide`, `ModBy` and `RemainderBy`, and says when each of them faults.
- `{:fuel}` says how often Dafny opens a function that calls itself. It is twice for what the conditions call, and once
  more than a written list has items where a call requires something of that list.
- Dafny goes through a list by itself (`{:induction}`) for a rule in `checks`, also where a fold does the work. It needs a
  lemma by hand where the rule has to be made more general first, as for the value that `foldl` begins with. A lemma is
  an Elm function that is called where it is needed, as in `examples/duplicates`.
- `(first >> second) value` is written as `second (first value)`, so what each of them requires can be shown.
- Each definition has a line in front of it with its name, how many rules it has and what it calls. A rule is proved when
  its function and all that it calls are. `// left out` names what can't be written, with the reason, and what needs it.
- Dafny doesn't say that a rule holds only because nothing meets what it requires. The prover here does (`halves` in
  the fixture `attacks3`).

`Asking` in `tools/TwoProvers` asks again until it is clear what Dafny has against each function, and the wish says what
to write otherwise:

- A function that may fault, such as one that adds two numbers, is refused by Dafny although it is right. It has no rule
  of its own, so its name goes after the wish. Then it has a second function, `_ends`, which says when it doesn't fault,
  and each call has to show that. One of a library that `Faultless` lists has no body then.
- A promise that Dafny doesn't prove is taken out (`List_reverse/2`), because Dafny uses it for other proofs.
- What Dafny can't read, as it doesn't find out the type of something, is left out (`List_reverse/0`).
- An error in a function without rules is an answer too. There a value is handed on without the rules that the other place
  counts on, and the prover here may tell it at the other end.

### Types for Dafny

- What Dafny is told of a type has to be true in Elm. One of .NET or the compiler, such as `Decoder`, is a type of which
  Dafny knows nothing (`isHidden` in `Proof.Dafny.Types`). Were it one of Dafny's with a single value, all its values
  would be equal, and a rule about that is a false proof. The same goes for whether a type with a `Line` in it is also
  one with any record: that is only so when it gives values and never takes them, as `Program` does with its flags.
- `==` is Dafny's own only where it means the same value. For a `Float`, a `Dict` or a hidden type it is `Same`, of which
  nothing is known. A rule about `==` for any type is left out, as it is wrong for a `Float` that is no number.
- A record is one of Dafny's `datatype`s with a parameter for the type of each field. A text is a sequence of numbers of
  16 bits, and the kernel's functions for it are ones of which Dafny only knows that they give the same each time.
- A type with an `invariant` is written twice: `Even'` with every value, and `Even` with those that keep the rule. The
  name of a record with an `invariant` is a type like the second. The rule itself is in the type, because Dafny doesn't
  look into a function there for an argument (`testsIn`). Dafny itself follows these through lists, decoders
  and functions. What the prover here does in `Kept`, `Handed`, `Contracts` and `RulePlaces` has no part in it.
- A function of any type is called with types, and Core doesn't say that a `List { name : String, count : Int }` is one
  of `Line`s. `Held` finds out which types Dafny can be told. A wrong guess there loses a proof and never makes one.
- In what an `invariant` uses, its type is the one with every value, as Dafny has no type that depends on itself.
- A decoder that uses itself is another function there, of which Dafny knows the type: each value that it gives was made
  in fewer steps. Dafny would ask what gets smaller, and nothing does.
- A function that is given to another one never faults, to Dafny. It can't see one inside a decoder, so a rule of a
  function that takes a decoder is left out.
- Not written out: functions for every record with some fields, functions in a `let` that call themselves, and rules for
  every comparable value.

## Missing rules

`Changes` lists small changes to the code, and `Missing` finds out which of them nothing notices: it proves the changed
program and runs its tests. Only rules that can get to the change are asked again. For a change that everything passes,
`Differing` looks for a value for which both programs differ. It runs them on many values, with the numbers of the
program and their neighbours in any mix with `Bool`s and constructors. When all of those agree it asks z3 for a value,
and runs that too. A value for which the original faults has no result to compare, and is left out. A test gets ten
times what the slowest one needed on the unchanged code, at least one second and at most the usual limit, because a
changed program may loop for ever.

## z3

The program is used, pinned to 5.5.0, and not the Microsoft.Z3 package: that one has no library for Linux. The
`scripts/restore-z3.sh` script gets the official release and checks its SHA-256 sum. It is MIT-licensed, starts in about
9 ms, and a killed process really stops. Each question has a process of its own, with a limit for time and memory.
