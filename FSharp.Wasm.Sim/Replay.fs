namespace FSharp.Wasm.Sim

open FSharp.Wasm.Persist

/// An input as it was at a frame: what a player did, from that frame on, until the next one.
type Stamped<'In> = { Frame: int; Input: 'In }

/// The inputs of a run, on the journal: only the frames at which the input changed are written, and the journal is a value, so a game that goes on recording does not change the recording
/// a test or a "watch it again" holds.  A run is `init`, the inputs and a step function, and nothing else: that is what makes it a test.
type Replay<'In> = Journal<Stamped<'In>>

module Replay =

    let empty<'In> : Replay<'In> = Journal.empty

    /// Note the input from `frame` on.  Frames must not go back; an input for a frame that has one replaces it.
    let record (frame: int) (input: 'In) (r: Replay<'In>) : Replay<'In> = Journal.append [] { Frame = frame; Input = input } r

    /// How many changes of input are noted.
    let length (r: Replay<'In>) : int = Journal.count r

    /// The input in force at a frame: the last one noted at or before it, or `before` when there is none yet.
    let at (before: 'In) (frame: int) (r: Replay<'In>) : 'In =
        let mutable current = before
        for s in Journal.toArray r do
            if s.Frame <= frame then current <- s.Input
        current

    /// The state after `frames` steps from `init`, the step function being given the input in force at each frame (`before` until the first one).
    let run (step: 'S -> 'In -> 'S) (init: 'S) (before: 'In) (frames: int) (r: Replay<'In>) : 'S =
        let events = Journal.toArray r
        let mutable state = init
        let mutable current = before
        let mutable next = 0
        for frame in 0 .. frames - 1 do
            while next < events.Length && events.[next].Frame <= frame do
                current <- events.[next].Input
                next <- next + 1
            state <- step state current
        state

    /// Every state of the run, the first being `init` and the last the state after `frames` steps: what a "watch it again" scrubs through, and what a test looks at to see where a run went wrong.
    let states (step: 'S -> 'In -> 'S) (init: 'S) (before: 'In) (frames: int) (r: Replay<'In>) : 'S[] =
        let events = Journal.toArray r
        let out : 'S[] = Array.zeroCreate (frames + 1)
        out.[0] <- init
        let mutable current = before
        let mutable next = 0
        for frame in 0 .. frames - 1 do
            while next < events.Length && events.[next].Frame <= frame do
                current <- events.[next].Input
                next <- next + 1
            out.[frame + 1] <- step out.[frame] current
        out
