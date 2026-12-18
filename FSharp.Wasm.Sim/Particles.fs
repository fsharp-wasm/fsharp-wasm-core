namespace FSharp.Wasm.Sim

/// A particle: where it is, how fast it goes, how long it has left and how long it had (so a drawing can fade it), and a kind that a drawing can colour it by.
[<Struct>]
type Particle = { X: float; Y: float; Vx: float; Vy: float; Life: float; Max: float; Kind: int }

/// Particles as a list of values: a step makes the list of the next frame and drops what has run out, a burst adds to it from a random state.  The list is capped, so that a game in which a
/// lot happens at once does not grow without bound: the oldest particles go first.
module Particles =

    /// How a burst throws: the speed (a number between the two), the direction (all around, or within `Spread` radians of straight up), what is added to the vertical speed (negative: up, in a
    /// court whose y grows downwards), and how long a particle lives (between the two).
    type Burst = { MinSpeed: float; MaxSpeed: float; Spread: float; Lift: float; MinLife: float; MaxLife: float; Kinds: int }

    /// The first particles of a burst: `count` of them from (x, y), their kind the number of the particle modulo `Kinds`.
    let burst (b: Burst) (count: int) (x: float) (y: float) (r: Rng) : Particle list * Rng =
        let mutable s = r
        let out = ResizeArray<Particle>()
        for i in 0 .. count - 1 do
            s <- Rng.next s
            let speed = Rng.range b.MinSpeed b.MaxSpeed s
            s <- Rng.next s
            let angle = Rng.range 0.0 b.Spread s - (b.Spread / 2.0) - 1.5707963267948966
            s <- Rng.next s
            let life = Rng.range b.MinLife b.MaxLife s
            out.Add { X = x; Y = y; Vx = cos angle * speed; Vy = sin angle * speed + b.Lift; Life = life; Max = life; Kind = i % max 1 b.Kinds }
        List.ofSeq out, s

    /// The particles one step of `dt` seconds later, gravity (pixels per second per second, y downwards) pulling them; those that have run out are gone.
    let step (gravity: float) (dt: float) (ps: Particle list) : Particle list =
        ps
        |> List.choose (fun p ->
            let life = p.Life - dt
            if life <= 0.0 then None
            else
                let vy = p.Vy + gravity * dt
                Some { p with X = p.X + p.Vx * dt; Y = p.Y + vy * dt; Vy = vy; Life = life })

    /// New particles in front of the old ones, at most `cap` of them in all (the newest are kept).
    let add (cap: int) (fresh: Particle list) (ps: Particle list) : Particle list = List.truncate cap (fresh @ ps)

    /// How much of its life a particle has left, from 1 (new) down to 0: the alpha of a drawing that fades it.
    let remaining (p: Particle) : float = if p.Max > 0.0 then max 0.0 (min 1.0 (p.Life / p.Max)) else 0.0
