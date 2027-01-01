# Codes

Every code the compiler or its generated code reports, and its one meaning. A test fails if a code is missing here, has
two meanings here, or appears in the sources but not here.

The messages are plain text on purpose. In a trial of 882 repairs by a language model on 42 projects, this text did as
well as JSON and the official Elm compiler's text, or better; none of the eight variants tried (an error cap, nearest
names, fuller missing cases and others) improved on it, so none was kept.

| First letter | From | The table says |
| --- | --- | --- |
| P, R, T, E, C, G, K | the compiler: the code is not right yet | what to do |
| L | `dotelm check`: a line is missing, and the program means the same without it | what to do |
| F | a program that cannot go on | what was expected and not there |
| B | a host that starts a program | what was expected and not there |
| Q | a rule | the answer |
| V | a test | the result |
| N | the compiler: a notice, nothing is wrong | what to do |
| S | a running compiler, about a request | what is wrong |

| Code | Meaning |
|------|---------|
| P001 | The source does not parse. |
| R001 | Define the name or import it explicitly. |
| R002 | Expose the member from its defining module, or use its public API. |
| R003 | Qualify this name with its module. |
| R004 | Rename or remove the duplicate binding. |
| R005 | Supply the declared number of type arguments. |
| R006 | Use a custom type to break the alias cycle. |
| R007 | Put the annotation immediately before its matching definition. |
| R008 | Match every constructor argument. |
| R009 | Add parentheses to choose the grouping. |
| R010 | Move this declaration to an authorised library. |
| R011 | Use a supported port shape with a closed serialisable payload. |
| R012 | Use a record pattern instead. |
| R013 | Expose the alias name without (..). |
| R014 | Use a record for more than three values. |
| R015 | Remove the type variable, or use it in the alias. |
| R016 | Give only a type's name or a signature here, with records only as whole arguments. Elm code goes in an ordinary module beside this one. |
| R017 | Add the body after the conditions, or define this name as an ordinary Elm function. |
| R018 | Place needs, requires and ensures before the body of a top-level definition; place invariant right below the = of its type, which is an alias or an opaque custom type. |
| R019 | Use result only inside ensures, not in requires. |
| R020 | Keep what dotelm bind writes unexposed; expose your own module, such as a record of functions a test can replace. |
| R021 | Put it in a custom type of your own whose constructor is not exposed. |
| R022 | Name the type in one import, and write the other with its module's name. See language.md for a warning instead. |
| T001 | Change this expression to match the expected type. |
| T002 | Break the self-application or use a custom recursive type. |
| T003 | Add the field or correct its name. |
| T004 | Use a smaller whole number, or a Float. |
| T005 | Turn this value into a String with a function of your own. |
| T006 | Write a value of this type for the _. |
| T007 | Use a type whose module has andThen, or say the type of the definition. |
| E001 | Add the effect to the line that begins with needs. |
| E002 | Remove the effect from the line that begins with needs. |
| L001 | Add the signature above the definition, or let dotelm check --fix do it. |
| L002 | Add the line that begins with needs, or let dotelm check --fix do it. |
| C001 | Add a branch for the missing pattern. |
| C002 | Remove this branch or make its pattern more specific. |
| G001 | Remove an import to break the module cycle. |
| G002 | Delay the recursive reference inside a function. |
| G003 | Rename the module, or move its file. |
| D001 | Look at what derive of this module takes, or remove the module from the line. |
| K001 | Add a reviewed signature for this authorised kernel reference. |
| K002 | Correct what the package says of itself: its signatures or its elm.json. |
| F001 | an Int between -9223372036854775808 and 9223372036854775807 |
| F002 | a divisor other than 0 |
| F003 | an Int to a power of 0 or more |
| F004 | a Float that fits in an Int |
| F005 | values that (==) can compare |
| F006 | finished code |
| F007 | calls that end |
| F008 | a value that can be worked out |
| F009 | a value from Elm or a library that describes its types |
| F010 | a condition or invariant that holds |
| B001 | a service of the type the host needs |
| B002 | a pure function without effects, or a task that works only when it runs |
| B003 | a pure function whose compiled code shows that it is, or a reason behind `pure` |
| Q001 | Proved |
| Q002 | Fails |
| Q003 | Prover bug |
| Q004 | Tested, not proved |
| Q006 | Not checked; an error if a named type rule could not be checked |
| Q007 | Proved, but it does not depend on the code |
| V001 | Executed unit passed or approved snapshot matched |
| V002 | Expectation failed |
| V003 | Compiled test crashed |
| V004 | Compiled test timed out or exhausted a resource limit |
| V005 | Test was not run |
| V006 | Test was explicitly skipped or focused out |
| V007 | Snapshot baseline is absent |
| V008 | Snapshot baseline changed |
| V009 | Final replay is inconsistent |
| V010 | Approval request is invalid or stale |
| V011 | Suite or persistence is invalid |
| V012 | Verification infrastructure failed |
| N001 | Commented proof conditions are not checked; convert them with dotelm convert --from-comments FILE. |
| N002 | One type is named in two imports and the last one counts; leave out the other. |
| S001 | Invalid JSON. |
| S002 | Unsupported protocol version. |
| S003 | Stale version. |
| S004 | A library does not load, the project as a whole is wrong, or the compiler itself failed. The message says which. |
| S005 | The project's files cannot be read, or it has none. |

Q007 marks a proof that would hold whatever the code did: a check in `checks/` that uses no function from `src/`, or an
`ensures` that never mentions `result`. It is still proved; it only says nothing about your code.
