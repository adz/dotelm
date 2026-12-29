---
id: decision-2
title: >-
  A platform beside the runtime: named connections, saved events, reload without
  migration
date: '2026-12-29T22:01:27Z'
status: proposed
---
## Context

<!-- SECTION:CONTEXT:BEGIN -->
An app can be built for .NET or as a native program and use the effects of the computer directly. Some needs go further: which database, socket or file an app gets, enforcement that can be trusted, and upgrades without dropped connections. Put into the runtime, these would burden every small program.

What outlives a version of the app belongs to the platform. What one version needs in order to run belongs to the runtime.

| Layer | Owns | Changes |
| --- | --- | --- |
| App | decisions, its state, and the names of what it needs | often |
| Runtime | running one version: tasks, clock, cancelling, faults | with the app |
| Effect packs | one kind of connection each: database, sockets, files | seldom, and then they reconnect |
| Platform | which app gets which connection, starting packs, switching versions, recording | rarely, server by server |

The runtime already asks for services such as the network and the disk, and the simulator supplies pretend ones. Missing are names for connections, and services that live longer than the app.
<!-- SECTION:CONTEXT:END -->

## Decision

<!-- SECTION:DECISION:BEGIN -->
Proposed, not agreed:

1. **An app declares what it needs and does not supply it.** It says a name, a kind and rights, such as `orders`, a database, read only. Addresses and passwords are known to the platform alone, and assignment may change while the app runs.
2. **The same app runs in three ways,** without a change: with the effects built in, under the platform, and in the simulator. Nobody has to have a platform.
3. **An app under the platform has no .NET or C code of its own.** Only packs have, and those are reviewed. The platform builds the app from source, or checks who built it.
4. **Saved events are what counts.** The state in memory is a copy that is worked out from them.
5. **Reload, without migration.** The new version starts beside the old one and works out its state from the same events. When it has caught up, the platform switches, and the old one finishes what it began. When it fails, nothing has been switched. An upgrade, a crash and a move to another server are the same thing.
6. **Only one version writes at a time.** The switch passes that right on.
7. **Open connections stay with the pack** while the app is replaced. No handle to one is kept in the state of an app.
<!-- SECTION:DECISION:END -->

## Consequences

<!-- SECTION:CONSEQUENCES:BEGIN -->
- **Trust comes in steps:** the platform refuses apps with code of their own; packs run in processes of their own; and where much is at stake, file rights, firewalls and database logins hold even against a mistake of the platform.
- **Old events have to stay readable.** The compiler compares the type of the events with the last version, and refuses a change that cannot read old ones.
- **Starting takes longer with many events.** A saved copy of the state helps, and is used only when its type is unchanged.
- **What nobody saved is lost,** such as a form that is half filled in.
- **An app without saved events** keeps its state in a database, or starts afresh.
- **A pack in another process costs time in each call.** A control loop can have it built in.
- **An upgrade of a pack reconnects.** One of the platform without a pause needs two servers.
- **Saved events say why something was decided,** and not that a program is slow or a device answers late. That needs measurements beside them.
<!-- SECTION:CONSEQUENCES:END -->

## Alternatives

<!-- SECTION:ALTERNATIVES:BEGIN -->
- **A function from the old state to the new one.** Somebody has to write it for each change, and it is tried only on the day of an upgrade.
- **State in memory that moves when its type is unchanged.** A second way beside starting after a crash.
- **Everything in the runtime.** Every small program would carry it.
- **Clustering first.** Needed only for several servers. Behind the functions for saved events, a file can do the work first and a log on several servers later.
<!-- SECTION:ALTERNATIVES:END -->

