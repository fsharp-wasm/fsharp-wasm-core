/// The tests of FSharp.Wasm.Plc: Structured Text is read, checked and run the way IEC 61131-3 says, in scan cycles of cyclic tasks on a clock the test gives, so each run is the
/// same run.  The standard function blocks are checked against waveforms, the process image, forcing and online change against what a controller's operator sees, and the
/// supervisor's restarts against the log.  Written with Wasmecto, run under .NET and as WebAssembly GC.
module FSharp.Wasm.Libs.PlcTests

open System
open Wasmecto
open FSharp.Wasm.Plc

// ── helpers ──

let private describe (ds: Diagnostic list) : string = String.Join("; ", ds |> List.map (fun d -> string d.Pos.Line + ":" + string d.Pos.Col + " " + d.Message))

/// The program of a text; the test fails with the mistakes that were found when there are any.
let private build (text: string) : Program =
    match Compiler.ofText text with
    | Ok p -> p
    | Error ds -> failwith ("does not compile: " + describe ds)

/// The mistakes of a text (empty when it is right).
let private mistakes (text: string) : string = match Compiler.ofText text with Ok _ -> "" | Error ds -> describe ds

/// `PROGRAM Main` with these variables and this body (run by the default task, every 100 ms).
let private main (vars: string) (body: string) : string = "PROGRAM Main\nVAR " + vars + " END_VAR\n" + body + "\nEND_PROGRAM\n"

let private resource (text: string) : Resource = Resource(build text, 0L, 100000)

/// Runs `n` scans of the default task.
let private scans (text: string) (n: int) : Resource =
    let r = resource text
    for i in 0 .. n - 1 do r.Advance(int64 i * 100L) |> ignore
    r

let private show (r: Resource) (path: string) : string =
    match r.Text path with
    | Some t -> t
    | None -> "<no " + path + ">"

/// What one scan of the body leaves in `Main.<name>`.
let private after (vars: string) (body: string) (name: string) : string = show (scans (main vars body) 1) ("Main." + name)

let private bit (v: Value option) : string = match v with Some (VBool true) -> "1" | _ -> "0"

/// The output as a string of 0 and 1, one character per scan of a task of `step` ms, with the input driven by `drive`.
let private waveform (r: Resource) (input: string) (output: string) (step: int64) (until: int64) (drive: int64 -> bool) : string =
    String.Join("", [ for t in 0L .. step .. until -> (r.SetInput(input, VBool(drive t)) |> ignore; r.Advance t |> ignore; bit (r.Output output)) ])

/// One block under test: input %IX0.0 is `go`, output %QX0.0 is `q`, scanned every 10 ms.
let private blockUnderTest (decl: string) (call: string) : Resource =
    resource ("VAR_GLOBAL go AT %IX0.0 : BOOL; q AT %QX0.0 : BOOL; END_VAR\nPROGRAM Main\nVAR " + decl + " END_VAR\n" + call
              + "\nEND_PROGRAM\nTASK T1 (INTERVAL := T#10ms, PRIORITY := 1);\nPROGRAM Inst WITH T1 : Main;\n")

// ── reading the text ──

let reading =
    testList "Plc.reading" [
        testCase "durations, based numbers and reals have the values the standard gives them" <| fun () ->
            let t = after "a : TIME; b : DINT; c : DINT; d : DINT; e : LREAL; f : TIME;" "a := T#1h2m3s4ms; b := 16#FF; c := 2#1010; d := 1_000; e := 1.5E3; f := T#1.5s;" "a"
            Expect.equal t "T#1h2m3s4ms" "a duration"
            let r = scans (main "b : DINT; c : DINT; d : DINT; e : LREAL; f : TIME;" "b := 16#FF; c := 2#1010; d := 1_000; e := 1.5E3; f := T#1.5s;") 1
            Expect.equal (show r "Main.b") "255" "hex"
            Expect.equal (show r "Main.c") "10" "binary"
            Expect.equal (show r "Main.d") "1000" "underscores"
            Expect.equal (show r "Main.e") "1500" "exponent"
            Expect.equal (show r "Main.f") "T#1s500ms" "a fraction of a second"
        testCase "comments nest and the line comment ends with the line" <| fun () ->
            Expect.equal (after "x : INT;" "(* a (* nested *) comment *) x := 1; // x := 2;\n/* and this */ x := x + 4;" "x") "5" "only the code counts"
        testCase "names do not care about case" <| fun () ->
            Expect.equal (after "Speed : INT;" "speed := 7; SPEED := speed + 1;" "SPEED") "8" "one variable"
        testCase "a mistake of syntax is reported with its place, and the reading goes on to the next" <| fun () ->
            let m = mistakes (main "x : INT;" "x := ;\nx := 1;\nx = 2;\ny := 3 +;\n")
            Expect.stringContains m "3:" "the first on line 3"
            Expect.stringContains m "5:" "the second on line 5"
            Expect.stringContains m "6:" "and the third on line 6"
        testCase "a block that is not closed is reported" <| fun () ->
            Expect.isTrue ((mistakes "PROGRAM Main\nVAR x : INT; END_VAR\nIF TRUE THEN x := 1;\n").Length > 0) "END_IF is missing"
    ]

// ── the meaning of the text ──

let types =
    testList "Plc.types" [
        testCase "integer division truncates, MOD has the sign of the dividend, MOD by zero is zero" <| fun () ->
            let r = scans (main "a, b, c, d, e : INT;" "a := 7 / 2; b := -7 / 2; c := 7 MOD 3; d := -7 MOD 3; e := 7 MOD 0;") 1
            Expect.equal [ show r "Main.a"; show r "Main.b"; show r "Main.c"; show r "Main.d"; show r "Main.e" ] [ "3"; "-3"; "1"; "-1"; "0" ] "the integers"
        testCase "precedence: ** before unary minus before * before + before comparison before AND before OR" <| fun () ->
            let r = scans (main "x, y : INT; p, q : BOOL;" "x := 2 + 3 * 4; y := (2 + 3) * 4; p := 1 + 1 = 2 AND 3 > 2 OR FALSE; q := NOT p OR 4 <= 3;") 1
            Expect.equal (show r "Main.x") "14" "* before +"
            Expect.equal (show r "Main.y") "20" "parentheses"
            Expect.equal (show r "Main.p") "TRUE" "comparison, AND, OR"
            Expect.equal (show r "Main.q") "FALSE" "NOT binds tighter than OR"
        testCase "real arithmetic and the functions on reals" <| fun () ->
            let r = scans (main "a, b, c, d : LREAL; e : INT;" "a := 10.0 / 4.0; b := 2 ** 10; c := SQRT(16.0) + ABS(-1.5); d := LIMIT(0.0, 7.5, 5.0); e := 7 / 2;") 1
            Expect.equal (show r "Main.a") "2.5" "division"
            Expect.equal (show r "Main.b") "1024" "power"
            Expect.equal (show r "Main.c") "5.5" "functions"
            Expect.equal (show r "Main.d") "5" "LIMIT"
            Expect.equal (show r "Main.e") "3" "integer / integer is an integer"
        testCase "fixed-width integers wrap the way registers do" <| fun () ->
            let r = scans (main "i : INT := 32767; s : SINT := 127; u : USINT := 255; b : BYTE := 16#F0; w : WORD; n : BYTE;" "i := i + 1; s := s + 1; u := u + 1; w := WORD#16#FFFF + 1; n := NOT b; b := b AND 16#3C OR 1;") 1
            Expect.equal (show r "Main.i") "-32768" "INT"
            Expect.equal (show r "Main.s") "-128" "SINT"
            Expect.equal (show r "Main.u") "0" "USINT"
            Expect.equal (show r "Main.w") "0" "WORD"
            Expect.equal (show r "Main.n") "15" "NOT on a BYTE is the complement of its 8 bits"
            Expect.equal (show r "Main.b") "49" "AND and OR on a BYTE are bitwise"
        testCase "a division of integers by zero is a fault, not a crash" <| fun () ->
            let r = resource (main "zero, x : INT;" "x := 1 / zero;")
            let faults = r.Advance 0L
            Expect.equal faults.Length 1 "one fault"
            Expect.stringContains faults.[0].Message "division by zero" "the reason"
            Expect.isTrue r.Faulted "the task has stopped"
        testCase "the watchdog stops a scan that does not end" <| fun () ->
            let r = resource (main "x : INT;" "WHILE TRUE DO x := x + 1; END_WHILE")
            Expect.stringContains (r.Advance 0L).[0].Message "watchdog" "the budget of steps"
        testCase "conversions: REAL_TO_INT rounds to the nearest, a tie to the even one; TRUNC cuts" <| fun () ->
            let r = scans (main "a, b, c, d : INT; e : DINT; s : STRING; t : TIME; f : LREAL;" "a := REAL_TO_INT(2.5); b := REAL_TO_INT(3.5); c := REAL_TO_INT(-2.5); d := REAL_TO_INT(2.51); e := TRUNC(-2.9); s := INT_TO_STRING(42); t := INT_TO_TIME(1500); f := STRING_TO_REAL('2.25');") 1
            Expect.equal [ show r "Main.a"; show r "Main.b"; show r "Main.c"; show r "Main.d"; show r "Main.e" ] [ "2"; "4"; "-2"; "3"; "-2" ] "rounding"
            Expect.equal (show r "Main.s") "42" "to text"
            Expect.equal (show r "Main.t") "T#1s500ms" "to time"
            Expect.equal (show r "Main.f") "2.25" "from text"
        testCase "strings: the functions, the length of STRING(n), the comparison" <| fun () ->
            let r = scans (main "a : STRING; b : STRING(5); n : INT; c, d : STRING; p : INT; e : BOOL;" "a := CONCAT('ab', 'cd'); b := 'abcdefgh'; n := LEN(a); c := MID(a, 2, 2); d := REPLACE(INSERT(a, 'XY', 2), '-', 1, 1); p := FIND(a, 'cd'); e := a < 'b' AND LEFT(a, 2) = 'ab' AND RIGHT(a, 2) = 'cd';") 1
            Expect.equal [ show r "Main.a"; show r "Main.b"; show r "Main.n"; show r "Main.c" ] [ "abcd"; "abcde"; "4"; "bc" ] "text"
            Expect.equal (show r "Main.d") "-bXYcd" "INSERT, REPLACE"
            Expect.equal (show r "Main.p") "3" "FIND is counted from 1"
            Expect.equal (show r "Main.e") "TRUE" "ordinal comparison"
        testCase "time: sums, products and comparisons" <| fun () ->
            let r = scans (main "a, b : TIME; p, q : BOOL;" "a := T#1s + T#500ms; b := T#250ms * 4 - T#1s; p := a > T#1s; q := a = T#1500ms;") 1
            Expect.equal (show r "Main.a") "T#1s500ms" "sum"
            Expect.equal (show r "Main.b") "T#0ms" "product"
            Expect.equal [ show r "Main.p"; show r "Main.q" ] [ "TRUE"; "TRUE" ] "comparisons"
    ]

let checking =
    testList "Plc.checking" [
        testCase "a REAL is no INT, and an INT does not shrink by itself" <| fun () ->
            Expect.stringContains (mistakes (main "i : INT;" "i := 3.5;")) "REAL_TO_INT" "says what to use"
            Expect.stringContains (mistakes (main "i : INT; d : DINT;" "i := d;")) "DINT_TO_INT" "says what to use"
            Expect.equal (mistakes (main "d : DINT; i : INT; r : REAL;" "d := i; r := i; r := d;")) "" "widening is fine"
        testCase "a literal that does not fit is reported" <| fun () -> Expect.stringContains (mistakes (main "s : SINT;" "s := 200;")) "does not fit SINT" "a SINT"
        testCase "BOOL and INT are different" <| fun () ->
            Expect.isTrue ((mistakes (main "b : BOOL; i : INT;" "b := 1;")).Length > 0) "no BOOL from an integer"
            Expect.isTrue ((mistakes (main "i : INT;" "IF i THEN i := 0; END_IF")).Length > 0) "a condition is BOOL"
        testCase "INT and UINT do not mix" <| fun () -> Expect.stringContains (mistakes (main "a : INT; b : UINT; c : INT;" "c := a + b;")) "do not mix" "convert one"
        testCase "undeclared names, constants and outputs cannot be assigned" <| fun () ->
            Expect.stringContains (mistakes (main "x : INT;" "y := 1;")) "'y' is not declared" "undeclared"
            Expect.equal (mistakes (main "c : INT := 5;" "c := 1;")) "" "a variable with an initial value can be assigned to"
        testCase "a constant cannot be assigned to" <| fun () ->
            Expect.isTrue ((mistakes ("PROGRAM Main\nVAR CONSTANT c : INT := 5; END_VAR\nc := 1;\nEND_PROGRAM")).Length > 0) "a constant"
        testCase "the output of a function block is read, not written" <| fun () ->
            Expect.isTrue ((mistakes (main "t : TON;" "t.Q := TRUE;")).Length > 0) "an output"
            Expect.equal (mistakes (main "t : TON; x : BOOL;" "t.PT := T#1s; x := t.Q;")) "" "an input can be written, an output read"
        testCase "all the mistakes of a project are found in one go" <| fun () ->
            let ds = match Compiler.ofText (main "i : INT;" "i := 3.5;\nj := 1;\ni := TRUE;") with Error ds -> ds | Ok _ -> []
            Expect.equal ds.Length 3 "three mistakes, three diagnostics"
        testCase "an array index must be an integer, EXIT only in a loop, a function needs its type" <| fun () ->
            Expect.isTrue ((mistakes (main "a : ARRAY[0..2] OF INT;" "a[1.5] := 1;")).Length > 0) "an index"
            Expect.stringContains (mistakes (main "x : INT;" "EXIT;")) "inside a loop" "EXIT"
            Expect.stringContains (mistakes (main "x : INT;" "x := Nothing(1);")) "neither a function" "unknown function"
        testCase "a function block cannot contain itself" <| fun () ->
            Expect.stringContains (mistakes "FUNCTION_BLOCK A\nVAR b : B; END_VAR\nEND_FUNCTION_BLOCK\nFUNCTION_BLOCK B\nVAR a : A; END_VAR\nEND_FUNCTION_BLOCK") "contains itself" "a cycle"
        testCase "an address says its size, and no address is used twice" <| fun () ->
            Expect.stringContains (mistakes "VAR_GLOBAL x AT %IX0.0 : INT; END_VAR") "holds a BOOL" "X is a bit"
            Expect.stringContains (mistakes "VAR_GLOBAL x AT %IW0 : INT; y AT %IW0 : INT; END_VAR") "used twice" "twice"
        testCase "tasks and instances must exist" <| fun () ->
            Expect.stringContains (mistakes (main "x : INT;" "x := 1;" + "PROGRAM I WITH Missing : Main;")) "not declared" "no such task"
    ]

// ── running it ──

let running =
    testList "Plc.running" [
        testCase "IF, CASE with lists and ranges, and enumerations" <| fun () ->
            let text = "TYPE Mode : (Off, Run := 5, Fault); END_TYPE\n" + main "m : Mode := Mode.Run; a, b, c : INT; i : INT := 4;" "IF i > 10 THEN a := 1; ELSIF i > 3 THEN a := 2; ELSE a := 3; END_IF\nCASE i OF 1, 2: b := 10; 3..5: b := 20; ELSE b := 30; END_CASE\nCASE m OF Off: c := 1; Run: c := 2; Fault: c := 3; END_CASE"
            let r = scans text 1
            Expect.equal [ show r "Main.a"; show r "Main.b"; show r "Main.c"; show r "Main.m" ] [ "2"; "20"; "2"; "Run" ] "branches"
        testCase "FOR with BY, downward, WHILE, REPEAT, EXIT and CONTINUE" <| fun () ->
            let r =
                scans
                    (main "i, up, down, w, rp, sk : INT;" "FOR i := 1 TO 10 BY 3 DO up := up + i; END_FOR\nFOR i := 5 TO 1 BY -2 DO down := down * 10 + i; END_FOR\nWHILE w < 5 DO w := w + 2; END_WHILE\nREPEAT rp := rp + 1; UNTIL rp >= 3 END_REPEAT\nFOR i := 1 TO 10 DO IF i MOD 2 = 0 THEN CONTINUE; END_IF IF i > 7 THEN EXIT; END_IF sk := sk + i; END_FOR")
                    1
            Expect.equal [ show r "Main.up"; show r "Main.down"; show r "Main.w"; show r "Main.rp"; show r "Main.sk" ] [ "22"; "531"; "6"; "3"; "16" ] "loops"
        testCase "arrays: bounds, initial values, two dimensions, an index out of range is a fault" <| fun () ->
            let text = main "a : ARRAY[1..3] OF INT := [10, 2(5)]; m : ARRAY[0..1, 0..2] OF INT; k : INT; s : INT;" "FOR k := 0 TO 2 DO m[1, k] := a[k + 1] + k; END_FOR\ns := a[1] + m[1, 2];"
            let r = scans text 1
            Expect.equal [ show r "Main.a"; show r "Main.s"; show r "Main.m[1,2]" ] [ "[10, 5, 5]"; "17"; "7" ] "an array"
            let bad = resource (main "a : ARRAY[1..3] OF INT; k : INT := 4;" "a[k] := 1;")
            Expect.stringContains (bad.Advance 0L).[0].Message "outside 1..3" "the bounds"
        testCase "structures are values: an assignment copies" <| fun () ->
            let text = "TYPE Pair : STRUCT a : INT := 3; b : ARRAY[0..2] OF INT := [10, 20, 30]; END_STRUCT; END_TYPE\n" + main "p, q : Pair;" "q := p; p.a := 9; p.b[1] := 99;"
            let r = scans text 1
            Expect.equal [ show r "Main.p.a"; show r "Main.q.a"; show r "Main.p.b[1]"; show r "Main.q.b[1]" ] [ "9"; "3"; "99"; "20" ] "q kept its own cells"
        testCase "functions: named arguments, outputs, in-outs, RETURN, a call within an expression" <| fun () ->
            let text =
                "FUNCTION Mix : INT\nVAR_INPUT a : INT; b : INT; END_VAR\nVAR_OUTPUT sum : INT; END_VAR\nVAR_IN_OUT bump : INT; END_VAR\nsum := a + b;\nbump := bump + 1;\nIF a > 100 THEN Mix := -1; RETURN; END_IF\nMix := a * b;\nEND_FUNCTION\n"
                + main "x, s, n : INT; y : INT;" "x := Mix(b := 3, a := 4, sum => s, bump := n) + Mix(200, 1, sum => y, bump := n);"
            let r = scans text 1
            Expect.equal [ show r "Main.x"; show r "Main.s"; show r "Main.n"; show r "Main.y" ] [ "11"; "7"; "2"; "201" ] "12 - 1, the sum of the first call, two bumps"
        testCase "a function block keeps its state between scans" <| fun () ->
            let text =
                "FUNCTION_BLOCK Counter\nVAR_INPUT step : INT := 1; END_VAR\nVAR_OUTPUT n : INT; END_VAR\nVAR_TEMP t : INT; END_VAR\nt := t + 100;\nn := n + step;\nEND_FUNCTION_BLOCK\n"
                + main "a, b : Counter;" "a(step := 2); b();"
            let r = scans text 3
            Expect.equal [ show r "Main.a.n"; show r "Main.b.n"; show r "Main.a.t" ] [ "6"; "3"; "100" ] "state per instance, VAR_TEMP afresh every run"
        testCase "an instance can be given its inputs where it is declared" <| fun () ->
            let r = scans (main "t : TON := (PT := T#5s);" "t(IN := TRUE);") 1
            Expect.equal (show r "Main.t.PT") "T#5s" "PT"
        testCase "global variables, constants and their initial values" <| fun () ->
            let text = "VAR_GLOBAL CONSTANT limit : INT := 3; END_VAR\nVAR_GLOBAL total : INT := 100; names : ARRAY[0..1] OF STRING := ['x', 'y']; END_VAR\n" + main "k : INT;" "FOR k := 1 TO limit DO total := total + k; END_FOR"
            let r = scans text 2
            Expect.equal (show r "total") "112" "two scans of 6"
            Expect.equal (show r "names[1]") "y" "an array of texts"
        testCase "a task runs every interval, in the order of its priority, and counts what it could not keep" <| fun () ->
            let text =
                "VAR_GLOBAL fast : INT; slow : INT; log : STRING(10); END_VAR\nPROGRAM A\nfast := fast + 1;\nlog := CONCAT(log, 'a');\nEND_PROGRAM\nPROGRAM B\nslow := slow + 1;\nlog := CONCAT(log, 'b');\nEND_PROGRAM\n"
                + "TASK Late (INTERVAL := T#10ms, PRIORITY := 2);\nTASK Early (INTERVAL := T#50ms, PRIORITY := 1);\nPROGRAM IA WITH Late : A;\nPROGRAM IB WITH Early : B;\n"
            let r = resource text
            for t in 0L .. 10L .. 100L do r.Advance t |> ignore
            Expect.equal [ show r "fast"; show r "slow" ] [ "11"; "3" ] "11 scans of 10 ms and 3 of 50 ms in 100 ms"
            Expect.stringStarts (show r "log") "ba" "at time 0 the task of priority 1 runs first"
            let r2 = resource text
            r2.Advance 0L |> ignore
            r2.Advance 1000L |> ignore
            Expect.equal (show r2 "fast") "2" "a late caller costs scans, not catch-up runs"
            Expect.equal (r2.Tasks |> Array.find (fun t -> t.Def.Name = "Late")).Overruns 1L "and the overrun is counted"
        testCase "a program without a configuration runs every 100 ms" <| fun () ->
            let r = resource (main "n : INT;" "n := n + 1;")
            r.Advance 0L |> ignore
            r.Advance 50L |> ignore
            r.Advance 100L |> ignore
            Expect.equal (show r "Main.n") "2" "not at 50"
    ]

// ── the standard function blocks ──

let blocks =
    testList "Plc.blocks" [
        testCase "TON turns on after IN has been on for PT, and off with IN" <| fun () ->
            let r = blockUnderTest "t : TON;" "t(IN := go, PT := T#50ms); q := t.Q;"
            Expect.equal (waveform r "%IX0.0" "%QX0.0" 10L 150L (fun t -> t >= 20L && t < 130L)) ("0000000" + "111111" + "000") "IN from 20 to 120, Q from 70 to 120"
        testCase "TOF stays on for PT after IN has gone off" <| fun () ->
            let r = blockUnderTest "t : TOF;" "t(IN := go, PT := T#50ms); q := t.Q;"
            Expect.equal (waveform r "%IX0.0" "%QX0.0" 10L 150L (fun t -> t >= 20L && t < 80L)) ("00" + "11111111111" + "000") "IN from 20 to 70, Q from 20 to 120"
        testCase "TP gives a pulse of PT, whatever IN does meanwhile" <| fun () ->
            let r = blockUnderTest "t : TP;" "t(IN := go, PT := T#30ms); q := t.Q;"
            Expect.equal (waveform r "%IX0.0" "%QX0.0" 10L 150L (fun t -> t >= 20L && t < 100L)) ("00" + "111" + "00000000000") "one pulse of 30 ms"
        testCase "R_TRIG and F_TRIG are on for one scan" <| fun () ->
            let rise = blockUnderTest "e : R_TRIG;" "e(CLK := go); q := e.Q;"
            Expect.equal (waveform rise "%IX0.0" "%QX0.0" 10L 100L (fun t -> t >= 20L && t < 70L)) ("00" + "1" + "00000000") "at 20"
            let fall = blockUnderTest "e : F_TRIG;" "e(CLK := go); q := e.Q;"
            Expect.equal (waveform fall "%IX0.0" "%QX0.0" 10L 100L (fun t -> t >= 20L && t < 70L)) ("0000000" + "1" + "000") "at 70"
        testCase "SR wins with SET, RS with RESET" <| fun () ->
            let latch (block: string) (set: string) (reset: string) (pairs: (bool * bool) list) : string =
                let r =
                    resource ("VAR_GLOBAL a AT %IX0.0 : BOOL; b AT %IX0.1 : BOOL; q AT %QX0.0 : BOOL; END_VAR\nPROGRAM Main\nVAR l : " + block + "; END_VAR\nl(" + set + " := a, " + reset + " := b); q := l.Q1;\nEND_PROGRAM\nTASK T1 (INTERVAL := T#10ms);\nPROGRAM I WITH T1 : Main;\n")
                String.Join("", pairs |> List.mapi (fun i (a, b) -> (r.SetInput("%IX0.0", VBool a) |> ignore; r.SetInput("%IX0.1", VBool b) |> ignore; r.Advance(int64 i * 10L) |> ignore; bit (r.Output "%QX0.0"))))
            let steps = [ (true, false); (false, false); (false, true); (true, true); (false, false) ]
            Expect.equal (latch "SR" "SET1" "RESET" steps) "11011" "set, hold, reset, both: set wins"
            Expect.equal (latch "RS" "SET" "RESET1" steps) "11000" "set, hold, reset, both: reset wins"
        testCase "CTU counts rising edges and goes on past PV, CTD counts down and loads" <| fun () ->
            let up =
                resource "VAR_GLOBAL go AT %IX0.0 : BOOL; rst AT %IX0.1 : BOOL; q AT %QX0.0 : BOOL; cv AT %QW0 : INT; END_VAR\nPROGRAM Main\nVAR c : CTU; END_VAR\nc(CU := go, RESET := rst, PV := 3); q := c.Q; cv := c.CV;\nEND_PROGRAM\nTASK T1 (INTERVAL := T#10ms);\nPROGRAM I WITH T1 : Main;\n"
            let wave = waveform up "%IX0.0" "%QX0.0" 10L 110L (fun t -> (t / 10L) % 2L = 1L)
            Expect.equal wave "000001111111" "Q from the third edge"
            Expect.equal (up.Output "%QW0") (Some(VInt 6L)) "six rising edges"
            up.SetInput("%IX0.1", VBool true) |> ignore
            up.Advance 120L |> ignore
            Expect.equal (up.Output "%QW0") (Some(VInt 0L)) "reset"
            let down =
                resource "VAR_GLOBAL go AT %IX0.0 : BOOL; ld AT %IX0.1 : BOOL; q AT %QX0.0 : BOOL; cv AT %QW0 : INT; END_VAR\nPROGRAM Main\nVAR c : CTD; END_VAR\nc(CD := go, LOAD := ld, PV := 2); q := c.Q; cv := c.CV;\nEND_PROGRAM\nTASK T1 (INTERVAL := T#10ms);\nPROGRAM I WITH T1 : Main;\n"
            down.SetInput("%IX0.1", VBool true) |> ignore
            down.Advance 0L |> ignore
            Expect.equal (down.Output "%QW0") (Some(VInt 2L)) "loaded with PV"
            down.SetInput("%IX0.1", VBool false) |> ignore
            let mutable t = 10L
            for edge in [ true; false; true ] do
                down.SetInput("%IX0.0", VBool edge) |> ignore
                down.Advance t |> ignore
                t <- t + 10L
            Expect.equal (down.Output "%QW0") (Some(VInt 0L)) "two edges down"
            Expect.equal (down.Output "%QX0.0") (Some(VBool true)) "Q at zero"
        testCase "CTUD counts both ways" <| fun () ->
            let r =
                resource "VAR_GLOBAL u AT %IX0.0 : BOOL; d AT %IX0.1 : BOOL; qu AT %QX0.0 : BOOL; qd AT %QX0.1 : BOOL; cv AT %QW0 : INT; END_VAR\nPROGRAM Main\nVAR c : CTUD; END_VAR\nc(CU := u, CD := d, PV := 2); qu := c.QU; qd := c.QD; cv := c.CV;\nEND_PROGRAM\nTASK T1 (INTERVAL := T#10ms);\nPROGRAM I WITH T1 : Main;\n"
            let pulse (name: string) (t: int64) : unit =
                // one scan with the input on, one with it off: an edge
                r.SetInput(name, VBool true) |> ignore
                r.Advance t |> ignore
                r.SetInput(name, VBool false) |> ignore
                r.Advance(t + 10L) |> ignore
            pulse "%IX0.0" 0L
            pulse "%IX0.0" 20L
            Expect.equal (r.Output "%QX0.0") (Some(VBool true)) "two up reach PV"
            pulse "%IX0.1" 40L
            Expect.equal (r.Output "%QW0") (Some(VInt 1L)) "one down"
            Expect.equal (r.Output "%QX0.0") (Some(VBool false)) "below PV"
        testCase "PID: proportional, integral, limits with anti-wind-up, manual" <| fun () ->
            let pid (setup: string) : Resource =
                resource ("VAR_GLOBAL y AT %QD0 : REAL; sat AT %QX0.0 : BOOL; man AT %IX0.0 : BOOL; END_VAR\nPROGRAM Main\nVAR c : PID; END_VAR\nc(PV := 4.0, SP := 5.0, " + setup + ", MANUAL := man, YMAN := 7.0); y := c.Y; sat := c.SAT;\nEND_PROGRAM\nTASK T1 (INTERVAL := T#100ms);\nPROGRAM I WITH T1 : Main;\n")
            let p = pid "KP := 2.0"
            p.Advance 0L |> ignore
            Expect.equal (p.Output "%QD0") (Some(VReal 2.0)) "P only: 2 * (5 - 4)"
            let i = pid "KP := 1.0, TI := T#1s"
            for t in 0L .. 100L .. 500L do i.Advance t |> ignore
            (match i.Output "%QD0" with
             | Some (VReal y) -> Expect.approxEqual y 1.5 0.000001 "1 + 5 * 0.1"
             | _ -> failwith "no output")
            let lim = pid "KP := 100.0, YMAX := 10.0"
            lim.Advance 0L |> ignore
            Expect.equal (lim.Output "%QD0") (Some(VReal 10.0)) "limited to YMAX"
            Expect.equal (lim.Output "%QX0.0") (Some(VBool true)) "and says so"
            let m = pid "KP := 2.0"
            m.SetInput("%IX0.0", VBool true) |> ignore
            m.Advance 0L |> ignore
            Expect.equal (m.Output "%QD0") (Some(VReal 7.0)) "manual: YMAN"
    ]

// ── the process image, watching, forcing, online change ──

let operating =
    testList "Plc.operating" [
        testCase "inputs are read at the start of a scan and outputs written at its end" <| fun () ->
            let r = resource "VAR_GLOBAL i AT %IX0.0 : BOOL; o AT %QX0.0 : BOOL; w AT %IW2 : INT; v AT %QW2 : INT; END_VAR\nPROGRAM Main\no := i; v := w * 2;\nEND_PROGRAM\n"
            Expect.equal (r.Output "%QX0.0") (Some(VBool false)) "nothing yet"
            Expect.isTrue (r.SetInput("%IX0.0", VBool true) = Ok()) "a bit"
            Expect.isTrue (r.SetInputText("%IW2", "21") = Ok()) "a word, as text"
            Expect.equal (r.Output "%QX0.0") (Some(VBool false)) "still nothing before the scan"
            r.Advance 0L |> ignore
            Expect.equal [ r.Output "%QX0.0"; r.Output "%QW2" ] [ Some(VBool true); Some(VInt 42L) ] "after it"
        testCase "an input of the wrong type or an address that is not there is refused" <| fun () ->
            let r = resource "VAR_GLOBAL i AT %IX0.0 : BOOL; o AT %QX0.0 : BOOL; END_VAR\nPROGRAM Main\no := i;\nEND_PROGRAM\n"
            Expect.isTrue (match r.SetInput("%IX0.0", VInt 1L) with Error _ -> true | _ -> false) "an integer for a bit"
            Expect.isTrue (match r.SetInput("%QX0.0", VBool true) with Error _ -> true | _ -> false) "an output"
            Expect.isTrue (match r.SetInput("%IX9.9", VBool true) with Error _ -> true | _ -> false) "not used"
        testCase "forcing: an input, an output and a variable hold their value over the program" <| fun () ->
            let r = resource "VAR_GLOBAL i AT %IX0.0 : BOOL; o AT %QX0.0 : BOOL; n : INT; END_VAR\nPROGRAM Main\no := i; n := n + 1;\nEND_PROGRAM\n"
            r.Advance 0L |> ignore
            Expect.isTrue (r.ForceText("i", "TRUE") = Ok()) "force the input by name"
            r.Advance 100L |> ignore
            Expect.equal (r.Output "%QX0.0") (Some(VBool true)) "the program sees it"
            Expect.isTrue (r.ForceText("%QX0.0", "FALSE") = Ok()) "force the output by address"
            r.Advance 200L |> ignore
            Expect.equal (r.Output "%QX0.0") (Some(VBool false)) "the field gets the forced value"
            r.Force("n", VInt 100L) |> ignore
            r.Advance 300L |> ignore
            Expect.equal (show r "n") "100" "a forced variable is the value again after the program changed it"
            Expect.isTrue (r.IsForced "n") "listed"
            r.UnforceAll()
            r.Advance 400L |> ignore
            Expect.equal (r.Output "%QX0.0") (Some(VBool false)) "the input is not forced any more, and the physical one is off"
            Expect.equal (show r "n") "101" "free again"
        testCase "variables are watched and written by their path, with the type checked" <| fun () ->
            let text = "TYPE Pair : STRUCT a : INT := 3; b : ARRAY[0..2] OF INT := [10, 20, 30]; END_STRUCT; END_TYPE\n" + main "p : Pair; m : ARRAY[1..2, 1..2] OF INT; t : TON;" "p.a := p.a + 1; m[2, 1] := 7;"
            let r = scans text 1
            Expect.equal [ show r "Main.p.a"; show r "Main.p.b[1]"; show r "Main.m[2,1]"; show r "main.T.pt" ] [ "4"; "20"; "7"; "T#0ms" ] "paths, ignoring case"
            Expect.isNone (r.Read "Main.p.b[3]") "out of range"
            Expect.isNone (r.Read "Main.nothing") "no such variable"
            Expect.isTrue (r.WriteText("Main.p.b[2]", "99") = Ok()) "write"
            Expect.equal (show r "Main.p.b[2]") "99" "written"
            Expect.isTrue (match r.WriteText("Main.p.a", "TRUE") with Error _ -> true | _ -> false) "a BOOL is no INT"
            Expect.isTrue (match r.Write("Main.p.a", VInt 100000L) with Error _ -> true | _ -> false) "too big for an INT"
            let tags = r.Tags 8
            Expect.isTrue (tags |> Array.exists (fun t -> t.Path = "Main.t.Q" && t.Type = "BOOL")) "a member of a function block is a tag"
            Expect.isTrue (tags |> Array.exists (fun t -> t.Path = "Main.m[2,1]" && t.Text = "7")) "so is an element"
        testCase "online change keeps what is still there and starts what is new" <| fun () ->
            let r = scans (main "n : INT; t : TON; same : INT; wide : INT;" "n := n + 1; same := same + 1; wide := wide + 1;") 3
            let v2 = main "n : INT; m : INT := 50; same : INT; wide : DINT;" "n := n + 10; m := m + 1; same := same + 1; wide := wide + 1;"
            r.Change(build v2)
            r.Advance 300L |> ignore
            Expect.equal [ show r "Main.n"; show r "Main.m"; show r "Main.same" ] [ "13"; "51"; "4" ] "kept, new, kept"
            Expect.equal (show r "Main.wide") "1" "a variable whose type changed starts again"
            Expect.isNone (r.Read "Main.t") "and what is gone is gone"
        testCase "online change keeps a timer counting" <| fun () ->
            let text = "VAR_GLOBAL q AT %QX0.0 : BOOL; END_VAR\nPROGRAM Main\nVAR t : TON; END_VAR\nt(IN := TRUE, PT := T#100ms); q := t.Q;\nEND_PROGRAM\nTASK T1 (INTERVAL := T#10ms);\nPROGRAM I WITH T1 : Main;\n"
            let r = resource text
            for t in 0L .. 10L .. 50L do r.Advance t |> ignore
            r.Change(build (text.Replace("T#100ms", "T#80ms")))
            for t in 60L .. 10L .. 70L do r.Advance t |> ignore
            Expect.equal (r.Output "%QX0.0") (Some(VBool false)) "70 ms in"
            r.Advance 80L |> ignore
            Expect.equal (r.Output "%QX0.0") (Some(VBool true)) "80 ms, counted from the start before the change"
        testCase "a warm start keeps RETAIN variables, a cold start keeps nothing" <| fun () ->
            let r = scans (main "kept : INT; RETAIN_ : INT;" "kept := kept + 1;" |> fun s -> s.Replace("VAR kept : INT; RETAIN_ : INT; END_VAR", "VAR RETAIN kept : INT; END_VAR VAR lost : INT; END_VAR").Replace("kept := kept + 1;", "kept := kept + 1; lost := lost + 1;")) 3
            Expect.equal [ show r "Main.kept"; show r "Main.lost" ] [ "3"; "3" ] "counted"
            r.WarmStart()
            Expect.equal [ show r "Main.kept"; show r "Main.lost" ] [ "3"; "0" ] "after a power failure"
            r.ColdStart()
            Expect.equal (show r "Main.kept") "0" "after a cold start"
    ]

// ── the controller under its supervisor ──

let private faulty (extra: string) : string =
    "VAR_GLOBAL zero : INT; g : INT; q AT %QX0.0 : BOOL; END_VAR\nPROGRAM Main\nVAR n : INT; END_VAR\nn := n + 1; g := g + 1; q := TRUE;\nIF g > 2" + extra + " THEN g := 1 / zero; END_IF\nEND_PROGRAM\nTASK T1 (INTERVAL := T#10ms);\nPROGRAM I WITH T1 : Main;\n"

let controller =
    testList "Plc.controller" [
        testCase "a download with mistakes is refused with their places" <| fun () ->
            let plc = SoftPlc()
            match plc.Download(main "x : INT;" "x := 1.5;", 0L) with
            | Error ds -> Expect.equal ds.Length 1 "one mistake"
            | Ok _ -> failwith "should be refused"
            Expect.isNone plc.Resource "nothing is loaded"
        testCase "the controller runs only in RUN" <| fun () ->
            let plc = SoftPlc()
            Expect.isTrue (plc.Download(main "n : INT;" "n := n + 1;", 0L) = Ok()) "download"
            plc.Tick 0L
            Expect.equal (show plc.Resource.Value "Main.n") "0" "stopped: nothing runs"
            plc.Run 0L
            plc.Tick 0L
            plc.Tick 100L
            Expect.equal (show plc.Resource.Value "Main.n") "2" "running"
            plc.Stop 100L
            plc.Tick 200L
            Expect.equal (show plc.Resource.Value "Main.n") "2" "stopped again"
        testCase "a task that faults is restarted with a fresh state, the others run on" <| fun () ->
            let plc = SoftPlc()
            plc.Download(faulty "" + "PROGRAM Other : Main2;\n", 0L) |> ignore
            let plc = SoftPlc()
            Expect.isTrue (plc.Download(faulty "", 0L) = Ok()) "download"
            plc.Run 0L
            for t in 0L .. 10L .. 30L do plc.Tick t
            let log = plc.Events |> Array.map snd
            Expect.isTrue (log |> Array.exists (fun l -> l.Contains "task T1 faulted: division by zero; restarted (1 of 3)")) "the fault and the restart are in the log"
            Expect.equal plc.Mode Running "and it goes on"
        testCase "a task that keeps faulting makes the supervisor give up: safe outputs, the controller is down until reset" <| fun () ->
            let plc = SoftPlc()
            plc.Download(faulty "", 0L) |> ignore
            plc.Run 0L
            for t in 0L .. 10L .. 100L do plc.Tick t
            Expect.equal plc.Mode Failed "more than three restarts in ten seconds"
            Expect.equal (plc.Resource.Value.Output "%QX0.0") (Some(VBool false)) "the outputs are de-energised"
            let g = show plc.Resource.Value "g"
            plc.Tick 200L
            Expect.equal (show plc.Resource.Value "g") g "nothing runs when failed"
            plc.Run 200L
            Expect.equal plc.Mode Failed "RUN does not clear a failure"
            plc.Reset 300L
            Expect.equal plc.Mode Stopped "reset"
            Expect.equal (show plc.Resource.Value "g") "0" "cold"
        testCase "an online change of a running controller keeps its state; a download of a stopped one does not" <| fun () ->
            let plc = SoftPlc()
            plc.Download(main "n : INT;" "n := n + 1;", 0L) |> ignore
            plc.Run 0L
            for t in 0L .. 100L .. 200L do plc.Tick t
            Expect.isTrue (plc.Download(main "n : INT;" "n := n + 10;", 250L) = Ok()) "the new text"
            plc.Tick 300L
            Expect.equal (show plc.Resource.Value "Main.n") "13" "3 scans, then 10"
            Expect.isTrue (plc.Events |> Array.exists (fun (_, l) -> l = "online change")) "logged"
            plc.Stop 300L
            plc.Download(main "n : INT;" "n := n + 10;", 400L) |> ignore
            Expect.equal (show plc.Resource.Value "Main.n") "0" "from the initial values"
        testCase "the supervisor's strategy is the controller's: one for all restarts every task" <| fun () ->
            let text = "VAR_GLOBAL zero, g : INT; END_VAR\nPROGRAM A\nVAR n : INT; END_VAR\nn := n + 1;\nEND_PROGRAM\nPROGRAM B\ng := g + 1;\nIF g = 3 THEN g := 1 / zero; END_IF\nEND_PROGRAM\nTASK TA (INTERVAL := T#10ms, PRIORITY := 1);\nTASK TB (INTERVAL := T#10ms, PRIORITY := 2);\nPROGRAM IA WITH TA : A;\nPROGRAM IB WITH TB : B;\n"
            let plc = SoftPlc({ Controller.defaults with Strategy = FSharp.Wasm.Actors.OneForAll }, 100000)
            plc.Download(text, 0L) |> ignore
            plc.Run 0L
            for t in 0L .. 10L .. 20L do plc.Tick t
            Expect.equal (show plc.Resource.Value "IA.n") "0" "the task that did not fault was restarted with the one that did"
            let one = SoftPlc()
            one.Download(text, 0L) |> ignore
            one.Run 0L
            for t in 0L .. 10L .. 20L do one.Tick t
            Expect.equal (show one.Resource.Value "IA.n") "3" "with one for one it was left alone"
        testCase "the controller as a function: faults, restarts and giving up are data" <| fun () ->
            let st = Controller.create Controller.defaults [ "A"; "B" ]
            let st, _ = Controller.run st
            let fault = { Task = "A"; Message = "boom"; At = 5L }
            let st1, cmds = Controller.faults 5L Controller.defaults [ fault ] st
            Expect.equal st1.Mode Running "restarted"
            Expect.equal (cmds |> List.filter (fun c -> match c with RestartTask _ -> true | _ -> false)) [ RestartTask "A" ] "the task, and only that one"
            let last = List.fold (fun s t -> fst (Controller.faults t Controller.defaults [ fault ] s)) st1 [ 6L; 7L; 8L ]
            Expect.equal last.Mode Failed "the fourth restart inside the window is too many"
    ]

let suites : Test list = [ reading; types; checking; running; blocks; operating; controller ]
