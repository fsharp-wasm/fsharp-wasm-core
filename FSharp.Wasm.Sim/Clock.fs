namespace FSharp.Wasm.Sim

/// Fixed time step: a frame of any length is turned into a whole number of steps of one length, so that a simulation behaves the same at 30, 60 or 144 frames a second and a replay of its inputs
/// gives the same run.  The time is kept in steps (not seconds), so that a frame of exactly one step is exactly one step.  The backlog is capped (`MaxLag` steps): a tab that was in the
/// background for a minute does not play a minute of game when it comes back, and at most `MaxSteps` steps are run in one frame, so that a slow frame does not make the next one slower
/// still.
type Clock = { Hz: float; MaxSteps: int; MaxLag: float; Acc: float }

module Clock =

    let create (hz: float) (maxSteps: int) (maxLag: float) : Clock = { Hz = hz; MaxSteps = maxSteps; MaxLag = maxLag; Acc = 0.0 }

    /// The length of a step in seconds.
    let step (c: Clock) : float = 1.0 / c.Hz

    /// A frame of `dt` seconds (a negative or not-a-number one counts as none): the clock after it and how many steps to run.
    let feed (dt: float) (c: Clock) : Clock * int =
        let seconds = if dt > 0.0 then dt else 0.0
        let acc = min c.MaxLag (c.Acc + seconds * c.Hz)
        // a frame of exactly one step must give one step, whatever the last digit of the division says
        let whole = int (acc + 1e-9)
        let n = min c.MaxSteps whole
        { c with Acc = if n < whole then 0.0 else max 0.0 (acc - float n) }, n
