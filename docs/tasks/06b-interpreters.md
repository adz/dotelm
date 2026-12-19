# 06b. Library interpreters and three independent proofs

**Needs:** 06a. **Read:** `AGENTS.md`, `docs/boundary.md`, `docs/plan.md`, `docs/kernel-types.md`; vendored core effect
wrappers/managers. **Own:** library/sample projects, real/simulated services, compatibility adapters and public-boundary tests.
No changes to compiler algorithms or runtime protocol to recognise a family. Start failing; check before every commit.

Implement the Flow/Clock/RandomSource library and examples in `boundary.md`, including typed success/error/bind plans, an
iterative task runner and actual asynchronous deferred work. Add an operation from another library, then add a wholly new
family. Supply the legacy core scheduler/process/bag/router and program compatibility bindings through library metadata;
compile the vendored wrappers unchanged. Check each fixed view against its generated interface. Other packages remain
milestone 6; pin their required adapter/seed conventions now, without placeholder implementations.

Build separate Task/clock/random, message-program and fixed-cycle proof projects. Each references only public generated
contracts/runtime/library APIs; compiling fixtures may use the public compiler tool. No source/internal checker references
in proof applications. Implement the library-owned generic runner interfaces and the common host handoff, not host-written
program loops. Supply explicit per-run clocks, seeded random services, ordered event queues, cancellation and disposal.

**Tests first / done**

- One description interpreted with two contexts uses the correct clock/seed each time, not construction-time or static state.
  Real wall-clock adapter and scripted clock both execute; random streams repeat from explicit seeds. Independent runs and
  deterministic child streams cannot affect each other through asynchronous completion order.
- Chaining at distinct generic types, error short circuit/recovery, 100,000 binds and callback-created requests. An added
  operation's handler is reached without changing the task interpreter. Omit it from a later callback: preflight fails
  before the first clock draw. Native undeclared dependencies give a contract fault, not supported late registration.
- Program initialisation once, messages emitted during it, nonempty commands, subscription changes/cancellation and fault
  handling. A fixed-cycle controller has no messages and computes expected states at scripted ticks. Use distinct root
  families; neither an alias nor a wrapper around the first program shape counts.
- Stop each run during pending work; resources and subscriptions dispose, no callbacks escape to a later image. Repeat all
  three roots from identical input scripts; compare complete event/result reports. Search compiler implementation and
  generated execution paths for special names/reflection. Adding libraries must leave compiler/runtime source unchanged.
