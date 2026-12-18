/// The tests of FSharp.Wasm.Sim: the random sequence is the one the applications made data from before they shared it (same seed, same numbers), a frame of any length is a whole number of fixed
/// steps, a run is reproduced from its inputs on the journal, and particles fade and go.  Written with Wasmecto, run under .NET and as WebAssembly GC.
module FSharp.Wasm.Libs.SimTests

open Wasmecto
open FSharp.Wasm.Sim

let private draws (n: int) (seed: uint32) : int list =
    let mutable r = Rng.create seed
    [ for _ in 1 .. n do
        r <- Rng.next r
        yield Rng.value r ]

let rng =
    testList "Sim.Rng" [
        testCase "the same seed gives the numbers the applications made their data from: 24 bits of a linear congruential state" <| fun () ->
            Expect.equal (draws 5 12345u) [ 342300; 277626; 9112642; 10651922; 15267761 ] "seed 12345"
            Expect.equal (draws 3 0u) [ 3960563; 4673577; 13749494 ] "seed 0"
        testCase "a state is a value: the one that was kept draws the same again" <| fun () ->
            let r = Rng.next (Rng.create 7u)
            Expect.equal (Rng.value (Rng.next r)) (Rng.value (Rng.next r)) "the same next"
            Expect.equal (Rng.value r) (Rng.value r) "reading does not move it"
        testCase "below stays under its bound, covers it, and a bound under one gives 0" <| fun () ->
            let seen = Array.zeroCreate 10
            let mutable r = Rng.create 99u
            for _ in 1 .. 2000 do
                r <- Rng.next r
                let k = Rng.below 10 r
                seen.[k] <- seen.[k] + 1
            Expect.isTrue (seen |> Array.forall (fun c -> c > 100)) "every one of the ten came up a fair number of times"
            Expect.equal (Rng.below 0 r, Rng.below -5 r) (0, 0) "no bound"
        testCase "unit is in 0 up to 1 and range scales it" <| fun () ->
            let mutable r = Rng.create 5u
            let mutable inside = true
            for _ in 1 .. 1000 do
                r <- Rng.next r
                let u = Rng.unit r
                let x = Rng.range -3.0 5.0 r
                if u < 0.0 || u >= 1.0 || x < -3.0 || x >= 5.0 then inside <- false
            Expect.isTrue inside "all inside"
        testCase "draw gives the value and the state after it, belowMany a run of them" <| fun () ->
            let x, r = Rng.draw (Rng.below 1000) (Rng.create 3u)
            Expect.equal x (Rng.below 1000 (Rng.next (Rng.create 3u))) "the value of the next state"
            Expect.equal r (Rng.next (Rng.create 3u)) "the state after"
            let xs, after = Rng.belowMany 4 1000 (Rng.create 3u)
            let mutable s = Rng.create 3u
            let expected = [| for _ in 1 .. 4 do
                                s <- Rng.next s
                                yield Rng.below 1000 s |]
            Expect.equal xs expected "the same as drawing one by one"
            Expect.equal after s "and the same state after"
    ]

let private frames (clock: Clock) (dts: float list) : int list * Clock =
    let mutable c = clock
    let steps =
        [ for dt in dts do
            let c', n = Clock.feed dt c
            c <- c'
            yield n ]
    steps, c

let clock =
    testList "Sim.Clock" [
        testCase "a frame of exactly one step is one step, sixty times in a row" <| fun () ->
            let steps, _ = frames (Clock.create 60.0 4 3.0) (List.replicate 60 (1.0 / 60.0))
            Expect.equal (List.sum steps) 60 "60 frames of 1/60 s are 60 steps"
            Expect.isTrue (steps |> List.forall (fun n -> n = 1)) "one each"
        testCase "the same time is the same number of steps whatever the frame rate" <| fun () ->
            let at hz = frames (Clock.create 60.0 8 3.0) (List.replicate hz (1.0 / float hz)) |> fst |> List.sum
            Expect.equal (at 30) 60 "a second at 30 frames a second is 60 steps (30 frames of 2 steps)"
            Expect.equal (at 60) 60 "at 60"
            Expect.equal (at 120) 60 "and at 120"
            Expect.equal (at 144) 60 "and at 144"
        testCase "what is left over is kept for the next frame" <| fun () ->
            let steps, c = frames (Clock.create 60.0 4 3.0) [ 0.025; 0.025; 0.025 ]
            Expect.equal steps [ 1; 2; 1 ] "1.5 steps is one and a half left over, which with the next 1.5 is two, which leaves a half for the last 1.5"
            Expect.isTrue (c.Acc > 0.49 && c.Acc < 0.51) "half a step is left"
        testCase "a long frame is capped: at most MaxSteps steps, and no backlog of the rest" <| fun () ->
            let steps, c = frames (Clock.create 60.0 4 3.0) [ 5.0; 0.0 ]
            Expect.equal steps [ 3; 0 ] "five seconds count as the lag of three steps, the rest is dropped"
            let steps2, c2 = frames (Clock.create 60.0 2 10.0) [ 0.1; 0.0 ]
            Expect.equal steps2 [ 2; 0 ] "six steps are due, two are run, and the others are not owed"
            Expect.equal (c.Acc, c2.Acc) (0.0, 0.0) "nothing is owed"
        testCase "a negative or not-a-number frame counts as none" <| fun () ->
            let steps, _ = frames (Clock.create 60.0 4 3.0) [ -1.0; nan; 0.0 ]
            Expect.equal steps [ 0; 0; 0 ] "none"
    ]

/// A counter that walks: the input is a direction, the state its place and how many frames it was moved in.
let private walk (x: int, moved: int) (dir: int) : int * int = x + dir, (if dir <> 0 then moved + 1 else moved)

let replay =
    testList "Sim.Replay" [
        testCase "the input in force at a frame is the last one noted at or before it" <| fun () ->
            let r = Replay.empty |> Replay.record 3 1 |> Replay.record 10 -1 |> Replay.record 12 0
            Expect.equal ([ 0; 2; 3; 9; 10; 11; 12; 99 ] |> List.map (fun f -> Replay.at 0 f r)) [ 0; 0; 1; 1; -1; -1; 0; 0 ] "at the frames"
            Expect.equal (Replay.length r) 3 "three changes are noted"
        testCase "a run is its start, its inputs and the step function" <| fun () ->
            let r = Replay.empty |> Replay.record 3 1 |> Replay.record 10 -1 |> Replay.record 12 0
            Expect.equal (Replay.run walk (0, 0) 0 20 r) (7 - 2, 9) "right for seven frames (3 to 9), left for two (10 and 11), still after"
            Expect.equal (Replay.run walk (0, 0) 0 0 r) (0, 0) "no frames, no run"
        testCase "the states are every step of it, the first the start" <| fun () ->
            let r = Replay.empty |> Replay.record 1 2 |> Replay.record 3 0
            let all = Replay.states walk (0, 0) 0 5 r
            Expect.equal all [| (0, 0); (0, 0); (2, 1); (4, 2); (4, 2); (4, 2) |] "the walk"
            Expect.equal all.[5] (Replay.run walk (0, 0) 0 5 r) "the last is the run"
        testCase "an input noted for a frame that has one replaces it, and a recording that goes on leaves the one that was kept alone" <| fun () ->
            let a = Replay.empty |> Replay.record 2 1
            let b = a |> Replay.record 2 5 |> Replay.record 4 0
            Expect.equal (Replay.at 0 2 b) 5 "the later one"
            Expect.equal (Replay.length a, Replay.at 0 2 a) (1, 1) "the first recording is as it was"
    ]

let private burst : Particles.Burst = { MinSpeed = 100.0; MaxSpeed = 200.0; Spread = 6.283185307179586; Lift = -80.0; MinLife = 0.4; MaxLife = 0.6; Kinds = 3 }

let particles =
    testList "Sim.Particles" [
        testCase "a burst makes the particles asked for, at the place, with the kinds in turn and a life in range" <| fun () ->
            let ps, _ = Particles.burst burst 7 50.0 60.0 (Rng.create 1u)
            Expect.equal (List.length ps) 7 "seven"
            Expect.isTrue (ps |> List.forall (fun p -> p.X = 50.0 && p.Y = 60.0 && p.Life >= 0.4 && p.Life < 0.6 && p.Life = p.Max)) "place and life"
            Expect.equal (ps |> List.map (fun p -> p.Kind)) [ 0; 1; 2; 0; 1; 2; 0 ] "kinds"
        testCase "the same state throws the same burst, and it moves the state on" <| fun () ->
            let a, r1 = Particles.burst burst 5 0.0 0.0 (Rng.create 9u)
            let b, _ = Particles.burst burst 5 0.0 0.0 (Rng.create 9u)
            Expect.equal a b "the same"
            Expect.isTrue (r1 <> Rng.create 9u) "the state moved"
        testCase "a burst narrowed to a cone goes up (negative y) and gravity pulls it down, and it is gone when its life has run out" <| fun () ->
            let cone = { burst with Spread = 0.5; Lift = 0.0 }
            let ps, _ = Particles.burst cone 10 0.0 0.0 (Rng.create 4u)
            Expect.isTrue (ps |> List.forall (fun p -> p.Vy < 0.0)) "all of them go up"
            let later = Particles.step 600.0 0.1 ps
            Expect.isTrue (List.forall2 (fun (p: Particle) (q: Particle) -> q.Vy > p.Vy && q.Life < p.Life) ps later) "pulled down and older"
            Expect.equal (Particles.step 600.0 1.0 ps) [] "all gone after a second"
        testCase "the list is capped, the newest kept, and what is left of a life is a fade from one to nothing" <| fun () ->
            let ps, _ = Particles.burst burst 5 0.0 0.0 (Rng.create 2u)
            let more, _ = Particles.burst burst 5 9.0 9.0 (Rng.create 3u)
            let capped = Particles.add 7 more ps
            Expect.equal (List.length capped, (List.head capped).X) (7, 9.0) "seven, the newest first"
            let p = List.head ps
            Expect.equal (Particles.remaining p) 1.0 "new"
            Expect.isTrue (Particles.remaining { p with Life = p.Max / 2.0 } > 0.49 && Particles.remaining { p with Life = p.Max / 2.0 } < 0.51) "half"
            Expect.equal (Particles.remaining { p with Life = -1.0 }) 0.0 "none"
    ]

let suites : Test list = [ rng; clock; replay; particles ]
