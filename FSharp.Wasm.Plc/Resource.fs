namespace FSharp.Wasm.Plc

open System
open System.Collections.Generic

/// A task that stopped: which one, why, and when (on the clock of the resource).
type Fault = { Task: string; Message: string; At: int64 }

/// The state of a cyclic task.  `LastSteps` and `MaxSteps` are what the last and the longest scan cost in steps of the watchdog: a load that is the same on every machine.
type TaskState =
    { Def: TaskDef
      mutable Due: int64
      mutable Runs: int64
      mutable Overruns: int64
      mutable LastSteps: int
      mutable MaxSteps: int
      mutable Fault: string option }

/// A variable as an operator sees it: its path (`Main.speed`, `lamp`, `Main.timer.Q`), its type and value, whether it is forced, and its address if it has one.
[<NoEquality; NoComparison>]
type Tag = { Path: string; Type: string; Value: Value; Text: string; Forced: bool; Address: string }

/// A place that can be read and written: a variable, a member of a structure, an element of an array.
[<NoEquality; NoComparison>]
type Place = { PlaceTy: Ty; Read: unit -> Value; Write: Value -> unit }

module private Path =
    type Seg =
        | Member of string
        | Elem of int64 list

    let parse (path: string) : Seg list option =
        let segs = ResizeArray<Seg>()
        let isName (c: char) : bool = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_'
        let n = path.Length
        let mutable i = 0
        let mutable ok = true
        while ok && i < n do
            let c = path.[i]
            if c = '.' then i <- i + 1
            elif c = '[' then
                let close = path.IndexOf(']', i)
                if close < i then ok <- false
                else
                    let nums = path.Substring(i + 1, close - i - 1).Split(',') |> Array.map (fun p -> FSharp.Wasm.Data.Numbers.parseInt (p.Trim()))
                    if nums |> Array.exists Option.isNone then ok <- false
                    else
                        segs.Add(Elem(nums |> Array.map (fun x -> int64 x.Value) |> List.ofArray))
                        i <- close + 1
            elif isName c then
                let start = i
                while i < n && isName path.[i] do i <- i + 1
                segs.Add(Member(path.Substring(start, i - start)))
            else ok <- false
        if ok && segs.Count > 0 then Some(List.ofSeq segs) else None

    /// One step into a place: a member of a structure or of a block instance, an element of an array.
    let step (seg: Seg) (p: Place) : Place option =
        match seg, p.PlaceTy with
        | Member n, TyStruct (_, fields) ->
            match fields |> Array.tryFindIndex (fun f -> Names.fold f.Name = Names.fold n) with
            | Some i ->
                Some
                    { PlaceTy = fields.[i].Ty
                      Read = (fun () -> match p.Read() with VRec a -> a.[i] | v -> v)
                      Write = (fun v -> match p.Read() with VRec a -> a.[i] <- v | _ -> ()) }
            | None -> None
        | Member n, TyBlock b ->
            match b.Slots |> Array.tryFindIndex (fun s -> Names.fold s.Name = Names.fold n) with
            | Some i ->
                Some
                    { PlaceTy = b.Slots.[i].Ty
                      Read = (fun () -> match p.Read() with VRec a -> a.[i] | v -> v)
                      Write = (fun v -> match p.Read() with VRec a -> a.[i] <- v | _ -> ()) }
            | None -> None
        | Elem idx, TyArray (dims, elem) when idx.Length = dims.Length ->
            let inside = List.forall2 (fun i (lo, hi) -> i >= lo && i <= hi) idx dims
            if not inside then None
            else
                let offset = List.fold2 (fun o i (lo, hi) -> o * (hi - lo + 1L) + (i - lo)) 0L idx dims |> int
                Some
                    { PlaceTy = elem
                      Read = (fun () -> match p.Read() with VArr a -> a.[offset] | v -> v)
                      Write = (fun v -> match p.Read() with VArr a -> a.[offset] <- v | _ -> ()) }
        | _ -> None

/// The new state takes what it can of the old one: a variable of the same name and type keeps its value, a block instance, a structure or an array keeps what is still in it.
module private Carry =
    let rec carry (oldTy: Ty) (oldV: Value) (newTy: Ty) (fresh: Value) : Value =
        match newTy, oldTy, fresh, oldV with
        | TyBlock nb, TyBlock ob, VRec fs, VRec os ->
            VRec(
                nb.Slots
                |> Array.mapi (fun i ns ->
                    match ob.Slots |> Array.tryFindIndex (fun s -> Names.fold s.Name = Names.fold ns.Name) with
                    | Some j when j < os.Length -> carry ob.Slots.[j].Ty os.[j] ns.Ty fs.[i]
                    | _ -> fs.[i])
            )
        | TyStruct (_, nf), TyStruct (_, ofs), VRec fs, VRec os ->
            VRec(
                nf
                |> Array.mapi (fun i f ->
                    match ofs |> Array.tryFindIndex (fun g -> Names.fold g.Name = Names.fold f.Name) with
                    | Some j when j < os.Length -> carry ofs.[j].Ty os.[j] f.Ty fs.[i]
                    | _ -> fs.[i])
            )
        | TyArray (_, ne), TyArray (_, oe), VArr fs, VArr os -> VArr(fs |> Array.mapi (fun i f -> if i < os.Length then carry oe os.[i] ne f else f))
        | _ -> if Ty.same newTy oldTy && Value.fits newTy oldV then oldV else fresh

/// A resource: the program of a controller in a state.  It runs the cyclic tasks on a clock that the caller gives (`Advance now`), so that the same inputs on the same times
/// give the same outputs on every machine.  Every scan reads the process image into the variables bound to %I addresses, runs the programs of the task, and writes the
/// variables bound to %Q addresses out again.  A fault (an index out of range, a division by zero, the watchdog) stops the task that raised it, and is reported.
///
/// Variables can be read, written and forced by their path (`Main.speed`, `lamp`, `%QX0.1`); a forced variable has its value on every scan, after the inputs are read and
/// before the outputs are written.  `Change` loads a new program and keeps the state of everything that is still there (online change).
type Resource(program: Program, now: int64, budget: int) =
    let mutable prog = program
    let ctx : Ctx = { Now = now; Budget = budget; Globals = [||] }
    let mutable instances : (InstanceDef * Value[])[] = [||]
    let mutable tasks : TaskState[] = [||]
    let image = Dictionary<string, Value>()
    let forces = Dictionary<string, string * Value>()
    let faults = ResizeArray<Fault>()

    let makeTasks (p: Program) (at: int64) : TaskState[] =
        p.Tasks
        |> Array.mapi (fun i t -> i, t)
        // the lower the priority number, the earlier in a tick; tasks of one priority in the order of the declaration
        |> Array.sortBy (fun (i, t) -> t.Priority * 100000 + i)
        |> Array.map (fun (_, t) -> { Def = t; Due = at; Runs = 0L; Overruns = 0L; LastSteps = 0; MaxSteps = 0; Fault = None })

    let freshInstances (p: Program) : (InstanceDef * Value[])[] =
        p.Instances |> Array.map (fun i -> i, (match Value.instantiate i.Block with VRec a -> a | _ -> [||]))

    do
        ctx.Globals <- prog.Globals |> Array.map (fun s -> s.Init())
        instances <- freshInstances prog
        tasks <- makeTasks prog now

    let globalPlace (i: int) : Place =
        { PlaceTy = prog.Globals.[i].Ty; Read = (fun () -> ctx.Globals.[i]); Write = (fun v -> ctx.Globals.[i] <- v) }

    let find (path: string) : Place option =
        let trimmed = path.Trim()
        if trimmed.StartsWith "%" then
            let a = Names.fold trimmed
            match prog.Bindings |> Array.tryFind (fun b -> b.Address = a) with
            | Some b -> Some(globalPlace b.Slot)
            | None -> None
        else
            match Path.parse trimmed with
            | Some (Path.Member root :: rest) ->
                let key = Names.fold root
                let start =
                    match prog.Globals |> Array.tryFindIndex (fun s -> Names.fold s.Name = key) with
                    | Some i -> Some(globalPlace i)
                    | None ->
                        match instances |> Array.tryFind (fun (d, _) -> Names.fold d.Name = key) with
                        | Some (d, slots) -> Some { PlaceTy = TyBlock d.Block; Read = (fun () -> VRec slots); Write = (fun _ -> ()) }
                        | None -> None
                List.fold (fun acc seg -> acc |> Option.bind (Path.step seg)) start rest
            | _ -> None

    let applyForces () : unit =
        for KeyValue (_, (path, v)) in forces do
            match find path with
            | Some p -> p.Write(Value.copy v)
            | None -> ()

    let readInputs () : unit =
        for b in prog.Bindings do
            if b.Input then
                // an input that nobody set is what an open contact reads: zero
                ctx.Globals.[b.Slot] <-
                    match image.TryGetValue b.Address with
                    | true, v -> v
                    | _ -> Value.defaultOf b.Ty

    let writeOutputs () : unit =
        for b in prog.Bindings do
            if not b.Input then image.[b.Address] <- Value.copy ctx.Globals.[b.Slot]

    let run (t: TaskState) : unit =
        ctx.Budget <- budget
        try
            readInputs ()
            applyForces ()
            for d, slots in instances do
                if Names.fold d.Task = Names.fold t.Def.Name then d.Block.Run ctx slots
            applyForces ()
            writeOutputs ()
        with
        | PlcFault m ->
            t.Fault <- Some m
            faults.Add { Task = t.Def.Name; Message = m; At = ctx.Now }
        | e ->
            // a bug of a block that is not the program's (a slot of the wrong kind) is a fault of the task, not of the host
            t.Fault <- Some e.Message
            faults.Add { Task = t.Def.Name; Message = e.Message; At = ctx.Now }
        let used = budget - ctx.Budget
        t.LastSteps <- used
        if used > t.MaxSteps then t.MaxSteps <- used
        t.Runs <- t.Runs + 1L

    member _.Program : Program = prog
    member _.Now : int64 = ctx.Now
    member _.Tasks : TaskState[] = tasks

    /// The faults since the last call to `TakeFaults`.
    member _.TakeFaults() : Fault[] =
        let all = faults.ToArray()
        faults.Clear()
        all

    /// Is there a task that stopped?
    member _.Faulted : bool = tasks |> Array.exists (fun t -> t.Fault.IsSome)

    /// Brings the clock to `at` and runs every task that is due, in the order of their priority.  A task that is due again by the time it has run (it took longer than its
    /// interval, or the caller was away) runs once and counts an overrun; its next run is one interval after `at`.
    member _.Advance(at: int64) : Fault[] =
        ctx.Now <- at
        let before = faults.Count
        for t in tasks do
            if t.Fault.IsNone && at >= t.Due then
                if at - t.Due >= t.Def.IntervalMs && t.Runs > 0L then t.Overruns <- t.Overruns + 1L
                run t
                t.Due <- (if at - t.Due >= t.Def.IntervalMs then at + t.Def.IntervalMs else t.Due + t.Def.IntervalMs)
        [| for i in before .. faults.Count - 1 -> faults.[i] |]

    // ── the process image ──

    /// The host sets an input (what the field devices see): `%IX0.0`, `%IW2`.  It is in the variable at the start of the next scan.
    member _.SetInput(address: string, v: Value) : Result<unit, string> =
        let a = Names.fold (address.Trim())
        match prog.Bindings |> Array.tryFind (fun b -> b.Address = a) with
        | Some b when b.Input ->
            if Value.fits b.Ty v then
                image.[a] <- v
                Ok()
            else Error(address + " is " + Ty.name b.Ty + "; this value does not fit")
        | Some _ -> Error(address + " is an output")
        | None -> Error(address + " is not used by the program")

    /// An input given as text (from a screen), read by the type of the address.
    member this.SetInputText(address: string, text: string) : Result<unit, string> =
        let a = Names.fold (address.Trim())
        match prog.Bindings |> Array.tryFind (fun b -> b.Address = a) with
        | Some b ->
            match Value.parse b.Ty text with
            | Some v -> this.SetInput(address, v)
            | None -> Error("'" + text + "' is not a " + Ty.name b.Ty)
        | None -> Error(address + " is not used by the program")

    /// What the program has written to an output (what the field devices get); the value of the address as it stands when there was no scan yet.
    member _.Output(address: string) : Value option =
        let a = Names.fold (address.Trim())
        match prog.Bindings |> Array.tryFind (fun b -> b.Address = a && not b.Input) with
        | Some b ->
            match image.TryGetValue a with
            | true, v -> Some v
            | _ -> Some(ctx.Globals.[b.Slot])
        | None -> None

    // ── watching, writing and forcing ──

    member _.Find(path: string) : Place option = find path

    member _.Read(path: string) : Value option =
        match find path with
        | Some p -> Some(p.Read())
        | None -> None

    /// A value as it reads on a screen (`TRUE`, `T#1s500ms`, a member's name for an enumeration).
    member _.Text(path: string) : string option =
        match find path with
        | Some p -> Some(Value.show p.PlaceTy (p.Read()))
        | None -> None

    /// Writes a variable once (it keeps the value until the program writes it).
    member _.Write(path: string, v: Value) : Result<unit, string> =
        match find path with
        | None -> Error("'" + path + "' is not a variable")
        | Some p ->
            if Value.fits p.PlaceTy v then
                p.Write(Value.copy v)
                Ok()
            else Error("'" + path + "' is " + Ty.name p.PlaceTy + "; this value does not fit")

    member this.WriteText(path: string, text: string) : Result<unit, string> =
        match find path with
        | None -> Error("'" + path + "' is not a variable")
        | Some p ->
            match Value.parse p.PlaceTy text with
            | Some v -> this.Write(path, v)
            | None -> Error("'" + text + "' is not a " + Ty.name p.PlaceTy)

    /// Forces a variable to a value: on every scan it has it again, after the inputs are read and before the outputs are written.
    member _.Force(path: string, v: Value) : Result<unit, string> =
        match find path with
        | None -> Error("'" + path + "' is not a variable")
        | Some p ->
            if Value.fits p.PlaceTy v then
                forces.[Names.fold (path.Trim())] <- (path.Trim(), v)
                p.Write(Value.copy v)
                Ok()
            else Error("'" + path + "' is " + Ty.name p.PlaceTy + "; this value does not fit")

    member this.ForceText(path: string, text: string) : Result<unit, string> =
        match find path with
        | None -> Error("'" + path + "' is not a variable")
        | Some p ->
            match Value.parse p.PlaceTy text with
            | Some v -> this.Force(path, v)
            | None -> Error("'" + text + "' is not a " + Ty.name p.PlaceTy)

    member _.Unforce(path: string) : unit = forces.Remove(Names.fold (path.Trim())) |> ignore
    member _.UnforceAll() : unit = forces.Clear()
    member _.IsForced(path: string) : bool = forces.ContainsKey(Names.fold (path.Trim()))
    member _.Forced : (string * Value)[] = forces.Values |> Seq.toArray

    /// Every variable the operator can watch, down to the scalars: the globals, and the variables of every program instance (a function block's members and a structure's
    /// fields as `Main.timer.Q`).  An array of more than `limit` elements shows the first `limit`.
    member this.Tags(limit: int) : Tag[] =
        let out = ResizeArray<Tag>()
        let addressOf (slot: int) : string =
            match prog.Bindings |> Array.tryFind (fun b -> b.Slot = slot) with
            | Some b -> b.Address
            | None -> ""
        let rec walk (path: string) (ty: Ty) (v: Value) (address: string) : unit =
            match ty, v with
            | TyStruct (_, fields), VRec a -> Array.iteri (fun i (f: Field) -> walk (path + "." + f.Name) f.Ty a.[i] "") fields
            | TyBlock b, VRec a -> Array.iteri (fun i (s: Slot) -> walk (path + "." + s.Name) s.Ty a.[i] "") b.Slots
            | TyArray (dims, elem), VArr a ->
                // the flat position as the indices that the program writes: [2,1]
                let indices (offset: int) : string =
                    let parts = ResizeArray<string>()
                    let mutable rest = int64 offset
                    for lo, hi in List.rev dims do
                        let size = hi - lo + 1L
                        parts.Insert(0, string (lo + rest % size))
                        rest <- rest / size
                    "[" + String.Join(",", parts) + "]"
                for i in 0 .. (min a.Length limit) - 1 do
                    walk (path + indices i) elem a.[i] ""
            | _ ->
                out.Add
                    { Path = path
                      Type = Ty.name ty
                      Value = v
                      Text = Value.show ty v
                      Forced = forces.ContainsKey(Names.fold path)
                      Address = address }
        prog.Globals |> Array.iteri (fun i s -> walk s.Name s.Ty ctx.Globals.[i] (addressOf i))
        for d, slots in instances do walk d.Name (TyBlock d.Block) (VRec slots) ""
        out.ToArray()

    // ── the life of the resource ──

    /// Starts a task again, as a supervisor does with a child that died: the programs it runs are made afresh (their variables as declared), the fault is cleared and the
    /// task runs at the next `Advance`.  The global variables, the other tasks and the process image are not touched.
    member _.RestartTask(name: string) : unit =
        let key = Names.fold name
        for d, slots in instances do
            if Names.fold d.Task = key then
                match Value.instantiate d.Block with
                | VRec fresh -> Array.blit fresh 0 slots 0 slots.Length
                | _ -> ()
        for t in tasks do
            if Names.fold t.Def.Name = key then
                t.Fault <- None
                t.Due <- ctx.Now

    /// Stops a task: it does not run until it is restarted.
    member _.HaltTask(name: string, reason: string) : unit =
        for t in tasks do
            if Names.fold t.Def.Name = Names.fold name && t.Fault.IsNone then t.Fault <- Some reason

    /// Every output as it is when the controller has nothing to say: FALSE, 0, an empty text.  What a controller that has failed leaves its machine in.
    member _.SafeOutputs() : unit =
        for b in prog.Bindings do
            if not b.Input then
                let v = Value.defaultOf b.Ty
                ctx.Globals.[b.Slot] <- v
                image.[b.Address] <- Value.copy v

    /// Everything as the program declares it, the clock where it is.
    member _.ColdStart() : unit =
        ctx.Globals <- prog.Globals |> Array.map (fun s -> s.Init())
        instances <- freshInstances prog
        tasks <- makeTasks prog ctx.Now
        image.Clear()
        faults.Clear()

    /// As after a power failure: the variables declared RETAIN keep their values, the rest is as declared.  Forces are lifted.
    member _.WarmStart() : unit =
        let oldGlobals = ctx.Globals
        let oldInstances = instances
        let newGlobals = prog.Globals |> Array.map (fun s -> s.Init())
        prog.Globals |> Array.iteri (fun i s -> if s.Retain then newGlobals.[i] <- Value.copy oldGlobals.[i])
        let newInstances = freshInstances prog
        newInstances
        |> Array.iteri (fun k (d, slots) ->
            if k < oldInstances.Length then
                let _, old = oldInstances.[k]
                d.Block.Slots |> Array.iteri (fun i s -> if s.Retain && i < old.Length then slots.[i] <- Value.copy old.[i]))
        ctx.Globals <- newGlobals
        instances <- newInstances
        tasks <- makeTasks prog ctx.Now
        forces.Clear()
        faults.Clear()

    /// Online change: the resource runs the new program from now on and keeps the state of everything that is still there: variables of the same name and type, block
    /// instances (a timer keeps counting), the due times of the tasks, the forces.  A task that had stopped starts again.
    member _.Change(next: Program) : unit =
        let oldProg = prog
        let oldGlobals = ctx.Globals
        let oldInstances = instances
        let newGlobals = next.Globals |> Array.map (fun s -> s.Init())
        next.Globals
        |> Array.iteri (fun i s ->
            match oldProg.Globals |> Array.tryFindIndex (fun g -> Names.fold g.Name = Names.fold s.Name) with
            | Some j -> newGlobals.[i] <- Carry.carry oldProg.Globals.[j].Ty oldGlobals.[j] s.Ty newGlobals.[i]
            | None -> ())
        let newInstances = freshInstances next
        newInstances
        |> Array.iteri (fun k (d, slots) ->
            match oldInstances |> Array.tryFind (fun (o, _) -> Names.fold o.Name = Names.fold d.Name) with
            | Some (o, old) ->
                match Carry.carry (TyBlock o.Block) (VRec old) (TyBlock d.Block) (VRec slots) with
                | VRec merged -> Array.blit merged 0 slots 0 slots.Length
                | _ -> ()
            | None -> ())
        let oldTasks = tasks
        prog <- next
        ctx.Globals <- newGlobals
        instances <- newInstances
        tasks <-
            makeTasks next ctx.Now
            |> Array.map (fun t ->
                match oldTasks |> Array.tryFind (fun o -> Names.fold o.Def.Name = Names.fold t.Def.Name) with
                | Some o -> { t with Due = o.Due; Runs = o.Runs; Overruns = o.Overruns }
                | None -> t)
        faults.Clear()
