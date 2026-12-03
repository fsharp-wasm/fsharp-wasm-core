# FSharp.Wasm.Plc

A soft PLC for IEC 61131-3 Structured Text, the language of CODESYS and of the programmable controllers of the trade. Dated 2026-12-03; what was run that day is said as measured.

A program is written as text, read, checked against the types of the standard and compiled to closures. A **resource** runs it in scan cycles of cyclic tasks on a **clock the caller gives**, so a run is
the same run on every machine and can be replayed. The cyclic tasks are processes under the supervisor of `FSharp.Wasm.Actors`, as they would be under OTP: a task that faults is started again with a
fresh state, the others run on, and a task that keeps faulting makes the supervisor give up. It depends on `Core`, `Data` (the numbers) and `Actors` only, and runs under .NET and as WebAssembly GC.

## The text

```st
VAR_GLOBAL
    start AT %IX0.0 : BOOL;
    level AT %IW1   : INT;
    pump  AT %QX0.0 : BOOL;
END_VAR

FUNCTION_BLOCK Hysteresis
VAR_INPUT  x, low, high : INT; END_VAR
VAR_OUTPUT on : BOOL; END_VAR
    IF x <= low THEN on := TRUE; ELSIF x >= high THEN on := FALSE; END_IF;
END_FUNCTION_BLOCK

PROGRAM Main
VAR delay : TON; band : Hysteresis; END_VAR
    band(x := level, low := 200, high := 800);
    delay(IN := start AND band.on, PT := T#2s);
    pump := delay.Q;
END_PROGRAM

TASK Fast (INTERVAL := T#10ms, PRIORITY := 1);
PROGRAM Inst WITH Fast : Main;
```

What the language has: `PROGRAM`, `FUNCTION_BLOCK` (instances keep their state between scans) and `FUNCTION` (named arguments, outputs, in-outs, `RETURN`, a call inside an expression); `VAR`, `VAR_INPUT`,
`VAR_OUTPUT`, `VAR_IN_OUT`, `VAR_GLOBAL`, `VAR_TEMP`, `CONSTANT` and `RETAIN`; `STRUCT`, enumerations, aliases, arrays with bounds (also two-dimensional) and `STRING(n)`; `IF`, `CASE` (lists and ranges),
`FOR … BY`, `WHILE`, `REPEAT`, `EXIT`, `CONTINUE`; `TASK` with interval and priority and `PROGRAM Instance WITH Task : Program`. Names do not care about case, comments nest, a number can be written `16#FF`,
`2#1010`, `1_000`, `1.5E3`, a duration `T#1h2m3s4ms`.

**The types are the standard's.** `SINT`…`LINT` and `USINT`…`ULINT` wrap at their width the way a register does, `INT` and `UINT` do not mix, `BOOL` is not an `INT`, a `REAL` is not turned into an `INT` by
itself (`REAL_TO_INT` rounds to the nearest, a tie to the even one; `TRUNC` cuts), and a literal that does not fit is a mistake of the text. `MOD` has the sign of the dividend and `MOD` by zero is zero; an integer
division by zero, an index out of range and a scan that does not end (the watchdog) are **faults of the task**, not crashes of the host.

**Mistakes have places.** The lexer and the parser report `line:column` and read on to the next statement, the checker reports every mistake of a project in one go, and a download with mistakes is refused with
their places and changes nothing: what an editor underlines is `Diagnostic { Pos; Message }`.

Standard functions: `ABS`, `SQRT`, `LN`, `LOG`, `EXP`, `EXPT`, `SIN`, `COS`, `TAN`, `ASIN`, `ACOS`, `ATAN`, `ATAN2`, `TRUNC`, `MIN`, `MAX`, `LIMIT`, `MOD`, `SEL`, `MUX`, `SHL`, `SHR`, `ROL`, `ROR`, and for
strings `LEN`, `LEFT`, `RIGHT`, `MID`, `CONCAT`, `INSERT`, `DELETE`, `REPLACE`, `FIND`. Standard function blocks: `TON`, `TOF`, `TP`, `R_TRIG`, `F_TRIG`, `SR`, `RS`, `CTU`, `CTD`, `CTUD` and `PID`
(proportional, integral and derivative, limits with anti-wind-up, a manual mode).

## Running it

```fsharp
open FSharp.Wasm.Plc

let plc = SoftPlc()                         // the controller: a resource, a supervisor, a log
match plc.Download(text, 0L) with           // Error carries every mistake with its place
| Error problems -> printfn "%A" problems
| Ok () ->
    plc.Run 0L                              // RUN
    for now in 0L .. 10L .. 1000L do plc.Tick now   // runs the tasks that are due at `now` (ms)
```

- **The scan.** Per task: the inputs of the process image are read at its start, the program runs, the outputs are written at its end. `Resource.Advance now` runs every task that is due, in the order of its
  priority, and counts the scans it could not keep.
- **The process image.** `AT %IX0.0`, `%QW2`, … declare where a variable lives; an address says its size and is used once. `SetInput`/`SetInputText` write what the field reports, `Output` reads what
  the program set; a value of the wrong type or an address that does not exist is refused.
- **Watching and writing.** `Read`/`Text` and `Write`/`WriteText` take a path (`Inst.delay.ET`, `Inst.buffer[3]`, `Inst.pos.x`); `Tags` lists what there is, with type, value, address and whether it is forced.
- **Forcing.** `Force` holds an input, an output or a variable at a value over the program, `Unforce` and `UnforceAll` let go: what an operator does at a commissioning.
- **Online change.** `Download` while RUN is a change of the program that keeps what is still there (same path, same type) and starts what is new; a `TON` that was counting keeps counting. A download while
  stopped starts from the declared values.
- **Starts.** `Reset` is a cold start (every variable as declared); `WarmStart` keeps the `RETAIN` variables.

## The orchestration

`Controller` is a function from a state and an event to a new state and commands: `Stopped`, `Running` and `Failed` are the modes, the children of the supervisor are the tasks. `Controller.faults` takes
what the tasks reported at `now`: a fault is a child that died, `OneForOne` (the default) starts that task again with a fresh state and leaves the others, `OneForAll` starts all of them again, and more than
`MaxRestarts` in `WindowMs` (3 in 10 s by default) is `GiveUp`: the outputs go to their safe state, the mode is `Failed` and it stays so until an operator resets it. The commands are `RestartTask`, `HaltTask`,
`SafeOutputs` and `Announce` (a line of the log); `SoftPlc` is the only part that carries them out. It is the same state machine as the pool of workers has, so what is tested there holds here.

## What the tests check

`tests/FSharp.Wasm.Libs.Tests/PlcTests.fs`, 58 cases in seven lists, written with Wasmecto: reading (durations, based numbers, nested comments, mistakes with places), types (wrapping, division, conversions,
strings, time), checking (what is refused and with which message), running (every statement, functions, blocks, arrays, structures, tasks and priorities), the standard blocks against waveforms (`TON`, `TOF`,
`TP`, the edges, `SR`/`RS`, the counters, `PID`), operating (process image, forcing, writing, online change, warm and cold start) and the controller (restarts, giving up, the strategy, the pure function).

Measured 2026-12-03: all 234 tests of the libraries pass under .NET and compiled by fsharp-wasm to WebAssembly GC and run in Node (`bash build/test.sh dotnet`, `bash build/test.sh wasm`), the PLC's 58 among them.
Compiling this library found ten faults of the compiler, which were fixed there and not worked around here (docs/STATUS.md of fsharp-wasm, closed on 2026-12-03).

## What it is not

Only Structured Text: no Sequential Function Chart, Ladder, Function Block Diagram or Instruction List (they are drawings, or an assembler, of the same semantics, and would be a front end each); no pointers,
references or object orientation (`METHOD`, `INTERFACE`) of the third edition; `REAL` and `LREAL` are both a 64-bit float; the arguments of the standard functions are positional. The clock is the caller's: this
is a simulation and an engineering tool, not a real-time controller, and it makes no claim about jitter or about a fieldbus (`Telemetry` has the alarms, the field adapters are the caller's).
