# FSharp.Wasm.Actors

Processes the way Erlang/OTP has them, as pure state machines. Dated 2026-11-24 (supervisor, pool) and 2026-12-04 (engine, kernel); what was run is said as measured.

A supervisor, a pool of workers, an actor engine and a kernel of isolated processes are **functions of an event and a state** that give a new state and **commands** (or, for an actor, a new behaviour
and **effects**). The world carries them out (a Web Worker, a thread, a test's scheduler) and tells the state machine what happened. Nothing in the library starts a process or waits for one, so it runs
under .NET and as WebAssembly GC, and a whole run can be replayed from its inputs.

## The pieces

- **`Supervisor`**: children, a strategy (`OneForOne`: only the one that died is started again; `OneForAll`: the others are stopped and all are started), and OTP's *restart intensity*: more
  than `MaxRestarts` restarts within `WindowMs` and the supervisor gives up (`GiveUp`, the children are stopped, the failure goes up). `Supervisor.exited now id sup` says what to start and stop.
- **`Pool`**: workers under a supervisor, a queue, a mailbox per worker (`Prefetch` jobs in flight), results.
  - `Submit` puts jobs in the queue, a job id that is known already (done, waiting, in a mailbox, or repeated in the list) is not a new job.
  - `Started` makes a worker `Ready`; the queue is handed out to the worker with room and the shortest mailbox.
  - `Replied` ends a job. The **first answer counts**; a later one (from a worker that was thought dead) changes nothing, and the job is not sent again. At-least-once delivery, an idempotent end.
  - `Exited` is a crash: the mailbox is lost, its jobs go back to the *front* of the queue in the order they were sent, the supervisor decides about the restart.
  - Commands: `StartWorker`, `StopWorker`, `Dispatch(worker, job, payload)`, `GaveUp`.

- **`Engine`**: the actors themselves. An actor is a **behaviour**: `Receive: Cx -> 'Msg -> Step`, where a `Step` is the behaviour from now on and a list of **effects as data**. The engine holds the actors, their
  mailboxes, their supervisors and the timers, and runs them one message at a time and fairly, without a thread. What an actor sends to `Engine.world` is the engine's output (`Engine.drain`); what the world has to say is
  a message sent in (`Engine.send`). The rules:
  - nothing is shared (the state is in the behaviour, the only way to reach another actor is a message), nothing blocks (`Send` puts a message in a mailbox and goes on; an answer is a message too: `Reply`),
    one message at a time in the order of arrival, and a round of `Engine.run` gives every actor with mail one message, in the order of the pids. `run` has **fuel**: two actors that answer each other end
    the run by running out of it, and the next `run` goes on.
  - **Effects**: `Send`, `SendNamed` (a name nobody has is a dead letter), `Reply`, `Spawn` (a child below this actor; the parent may be told its number), `Stop` (itself or its own child, no other), `StopSelf`,
    `SetTimer` / `CancelTimer` (a timer with the same key is replaced; `Engine.advance` delivers what is due), `Monitor` (be told with a message when another actor ends, and why: `Normal`, `Crashed text`,
    `GivenUp`, `NoSuchActor`). What an actor asks for after it has ended itself is not done.
  - **Supervision tree**: every actor has the supervisor of its parent (`Supervise` in the props says how its own children are supervised: strategy, restart intensity). A handler that raises, or a start that
    raises, is a failure: the message that was being handled is **dropped** (it is the suspect), the mail that waits is **kept**, the actor starts again in its place with its pid and its name, without its children
    and timers (it spawns them anew). `Restart.Temporary` is never started again and its monitors hear the reason. More restarts within the window than allowed and the supervisor gives up: its children end
    (`GivenUp`) and the failure is the parent's; at the top, `Engine.Failed`.
  - **State and checkpoints**: `Actor.props` takes a `Persist` (a version, an encoder, a decoder that gets the version it reads). `CheckpointEvery n` keeps the snapshot after every n messages; a restart
    starts from it, **unless it has failed the actor twice in a row** (a state that kills its owner is not restored a third time: the actor starts from its `init`). An encoder that raises keeps the checkpoint before.
  - **Hot upgrade** (`Engine.upgrade`): the program of an actor is replaced between two messages, without losing its pid, its mail or its children. The new version starts with `Boot.Upgraded snapshot` and reads the
    old state with its own `Persist`, which is where an older layout is migrated; a snapshot it cannot read is not used.
  - A **mailbox limit** pushes out the oldest message and counts it (`Overflowed`). Every message that was sent to an actor is handled, dropped as a suspect, pushed out, or waiting: it is counted.
  - A handler cannot be interrupted here (it is the engine's own thread). What may take long is a task for another instance, and the one who watches those is the kernel.
- **`Kernel`**: processes that are modules with an instance of their own (a Web Worker, an iframe, a task): the actors of the shell's operating system. `Kernel.update now event kernel` gives the new kernel and the
  commands for the host (`StartProc`, `StopProc`, `Deliver`, `AskSnapshot`, `Notify`). Messages are handed out **one at a time** and numbered, and the process answers with the number (an answer to a message of an earlier
  life, or a second answer, does nothing); a handler has a **time budget**, and `Tick` is the **watchdog**: a process that holds a message, an upgrade or its own start longer is killed, and its supervisor
  decides (the same restart policy as above: suspect dropped, mail kept, state from the last snapshot it handed over unless that has failed it twice in a row, give up after the intensity). The shell can also end a process **from outside** (`Kill`, a task manager's "restart"): that is a failure like any other (`Notice.Killed`), the supervisor decides, and a process that is given up or not there is not ended again. An **upgrade** drains the message
  that is being handled, asks for the state, swaps the instance and lets the mail wait for the new one. The kernel is what a host that can **terminate** an instance from outside needs: a cooperative
  scheduler cannot kill a handler that does not return, a worker can be. Where the engine runs the actors *inside* an instance, the kernel supervises the instances.

## What the tests check

`tests/FSharp.Wasm.Libs.Tests/ActorsTests.fs` simulates the world with a seeded generator: time, answers that take their time and arrive out of order, workers that crash with some probability
(a worker that died never delivers what it had on its way, as the message of a dead process does not). 120 seeds each:

- without trouble: every job has its result, once, from its own job; every worker is up and every mailbox empty; the workers' counts add up to the jobs;
- with 15 % of the dispatches ending in a crash, `OneForOne` and `OneForAll` (10 %): every job still has its result exactly once, nothing is left in a queue or a mailbox, every worker is up again, the pool did not give up;
- the restarts the supervisor made are the crashes that were delivered;
- every dispatch crashing, `MaxRestarts` 4: the pool gives up, is not done, and the simulation ends by itself (no endless restart loop);
- a second answer, a job submitted twice, the jobs of a dead worker going to the others, and a late answer of a worker thought dead.

The engine and the kernel are checked by examples of their rules (24 and 16 tests) and by a seeded world each:

- **Engine**: a counter that answers the one who asked; a round gives each actor with mail one message in the order of the pids; two actors that answer each other end the run by running out of fuel, and the
  next run goes on; names (taken once, dead letters for a name nobody has or an actor that is gone); a crash drops the suspect and keeps the mail; a restart from the checkpoint, from the start when there is none, and
  not from a checkpoint that has failed it twice; a start that raises; `OneForOne` and `OneForAll` with the state of a brother kept by its checkpoint; the intensity that is exceeded, the children that end and the failure that goes to the parent;
  `Temporary` and the monitors; ending oneself, ending a child, ending no other; timers (due, replaced by key, cancelled, gone with the actor); the mailbox limit; hot upgrade with a migrated state, and an upgrade of a parent that
  keeps its children; an encoder that raises. The seeded world has actors that crash, queue up and overflow: every message sent is handled, dropped as the suspect, pushed out or waiting, and the same seed gives the same run.
- **Kernel**: one message at a time and in order, the answer that belongs to the message (an answer of an earlier life, or a second one, does nothing); the watchdog for a handler, for a start and for an upgrade; the restart
  from the last state handed over, and the run of failures that a message handled in between ends; the intensity that is exceeded, and what waited is counted as discarded; the mailbox limit; the upgrade of an idle process, of a busy one, one that takes too long, one that is refused; a closed process; an end from outside, which the supervisor counts as a failure (and gives up on after the intensity). The seeded world has processes that crash,
  answer late, are upgraded, ended from outside and killed by the watchdog: every message is counted and the rules of the states hold.

53 tests for this library (the 203 of the whole suite of core, `bash build/test.sh dotnet` and `bash build/test.sh wasm`), 2026-12-04: 203 of 203 passed under .NET and as WebAssembly GC; the compiler needed four fixes for it, found by this code
(an option, a tuple and a record or class field that carry `unit`, and a curried function with a `unit` parameter called through a generic function; each has a test of its own in the compiler's QuickTest that fails without the fix).

## What it is not, yet

- The workers and the results are **lists**, where `Map` would be the natural thing: `Map<'K,'V>` as a record field is not compiled for WebAssembly GC yet (fsharp-wasm#33), and a tuple key of `List.minBy` stops
  the compiler (fsharp-wasm#34; the test simulation takes the head of a sort). An answer is found among the results in O(results): fine for the hundreds of jobs a few workers have in flight, not for a hundred thousand.
  The library goes back to `Map` when the compiler does it.
- The engine keeps its actors, timers and names in **lists** too, for the same reason: it finds an actor in O(actors). That is right for the dozens of processes of a shell and the hundreds of a simulation, not for a
  hundred thousand; the library goes to `Map` when the compiler compiles it.
- **No links**: a monitor tells one actor that another has ended, and not the other way round. Two actors that must end together are children of one supervisor with `OneForAll`.
- **No selective receive**: an actor takes its messages in the order of arrival, as one function of a message type. What a `receive` that skips messages does in Erlang is a state of the behaviour here.
- **No distribution**: the engine is one process. Several instances are the kernel's business, which hands messages across; a name is not found on another instance.
- **No preemption in the engine**: a handler that does not return holds the engine. What may take long runs in an instance of its own, under the kernel, which can terminate it.
- What is kept of an actor is what its `Persist` writes: a function in the state is not a snapshot.
