namespace FSharp.Wasm.Plc

open System
open System.Collections.Generic

/// How numbers of different types meet in an expression, and how a value of one elementary type becomes one of another.
module Numeric =
    /// Can an INT go where a DINT is expected (the widening that IEC 61131-3 allows without a conversion function)?
    let widens (a: IntType) (b: IntType) : bool =
        a.Name = b.Name || (a.Bit = b.Bit && a.Bits < b.Bits && (a.Signed = b.Signed || (not a.Signed && b.Signed)))

    let toF (v: Value) : float =
        match v with
        | VReal x -> x
        | VInt n -> float n
        | VTime n -> float n
        | VBool true -> 1.0
        | _ -> 0.0

    /// A REAL to an integer without trapping: NaN is 0, what is too big saturates.
    let saturate (x: float) : int64 =
        if x <> x then 0L
        elif x >= 9.2233720368547758e18 then Int64.MaxValue
        elif x <= -9.2233720368547758e18 then Int64.MinValue
        else int64 x

    let toI (v: Value) : int64 =
        match v with
        | VInt n -> n
        | VTime n -> n
        | VBool true -> 1L
        | VReal x -> saturate x
        | _ -> 0L

    /// The type two or more numbers have together.  A literal (3, 2.5) takes the type of the others; with nothing else around it is LINT or LREAL.
    /// Real beats integer; two different integer types must be one that the other widens to (INT and UINT are not: convert one of them).
    let unify (xs: (Ty * bool) list) : Result<Ty, string> =
        if xs |> List.exists (fun (t, _) -> not (Ty.isNumeric t)) then Error "these are not numbers"
        else
            let reals = xs |> List.filter (fun (t, _) -> Ty.isReal t)
            if not reals.IsEmpty then
                let fixedReals = reals |> List.filter (fun (_, lit) -> not lit)
                let isLong = fixedReals |> List.exists (fun (t, _) -> match t with TyReal true -> true | _ -> false)
                Ok(TyReal(fixedReals.IsEmpty || isLong))
            else
                let fixedInts = xs |> List.filter (fun (_, lit) -> not lit) |> List.map fst
                match fixedInts with
                | [] -> Ok Ty.LINT
                | first :: rest ->
                    let pick (acc: Result<Ty, string>) (t: Ty) : Result<Ty, string> =
                        match acc, t with
                        | Ok (TyInt a), TyInt b ->
                            if widens b a then Ok(TyInt a)
                            elif widens a b then Ok(TyInt b)
                            else Error(a.Name + " and " + b.Name + " do not mix; convert one of them (" + b.Name + "_TO_" + a.Name + ")")
                        | e, _ -> e
                    List.fold pick (Ok first) rest

    /// The function that turns a value of the first type into one of the second, for the `X_TO_Y` functions.  None where there is no such conversion.
    let convert (src: Ty) (dst: Ty) : (Value -> Value) option =
        let text (ty: Ty) (v: Value) : Value =
            match Value.parse ty (match v with VStr s -> s | _ -> "") with
            | Some r -> r
            | None -> Value.defaultOf ty
        match src, dst with
        | TyBool, TyBool -> Some id
        | TyBool, TyInt _ -> Some(fun v -> VInt(toI v))
        | TyBool, TyReal _ -> Some(fun v -> VReal(toF v))
        | TyBool, TyStr _ -> Some(fun v -> VStr(match v with VBool true -> "TRUE" | _ -> "FALSE"))
        | TyInt _, TyBool -> Some(fun v -> VBool(toI v <> 0L))
        | TyInt _, TyInt d -> Some(fun v -> VInt(Value.wrap d (toI v)))
        | TyInt _, TyReal _ -> Some(fun v -> VReal(toF v))
        | TyInt _, TyTime -> Some(fun v -> VTime(toI v))
        | TyInt _, TyStr n -> Some(fun v -> VStr(string (toI v)))
        | TyReal _, TyBool -> Some(fun v -> VBool(toF v <> 0.0))
        // REAL_TO_INT rounds to the nearest, a tie to the even one (2.5 is 2, 3.5 is 4)
        | TyReal _, TyInt d -> Some(fun v -> VInt(Value.wrap d (saturate (Math.Round(toF v)))))
        | TyReal _, TyReal _ -> Some id
        | TyReal _, TyTime -> Some(fun v -> VTime(saturate (Math.Round(toF v))))
        | TyReal _, TyStr _ -> Some(fun v -> VStr(string (toF v)))
        | TyTime, TyBool -> Some(fun v -> VBool(toI v <> 0L))
        | TyTime, TyInt d -> Some(fun v -> VInt(Value.wrap d (toI v)))
        | TyTime, TyReal _ -> Some(fun v -> VReal(toF v))
        | TyTime, TyTime -> Some id
        | TyTime, TyStr _ -> Some(fun v -> VStr(Value.showTime (toI v)))
        | TyStr _, TyBool -> Some(fun v -> VBool(match v with VStr s -> Names.fold (s.Trim()) = "TRUE" | _ -> false))
        | TyStr _, (TyInt _ | TyReal _ | TyTime) -> Some(text dst)
        | TyStr _, TyStr n -> Some(fun v -> match v with VStr s when s.Length > n -> VStr(s.Substring(0, n)) | _ -> v)
        | _ -> None

/// The function blocks of the standard (IEC 61131-3 table 43 to 46) and one controller of ours.  Written natively, over the slots of the instance; the order of the
/// slots is the order the comments name, and positional arguments of a call go to the inputs in that order.
module StdLib =
    let private flag (s: Value[]) (i: int) : bool = match s.[i] with VBool x -> x | _ -> false
    let private time (s: Value[]) (i: int) : int64 = match s.[i] with VTime x -> x | _ -> 0L
    let private count (s: Value[]) (i: int) : int64 = match s.[i] with VInt x -> x | _ -> 0L
    let private real (s: Value[]) (i: int) : float = match s.[i] with VReal x -> x | _ -> 0.0

    let private block (name: string) (slots: Slot[]) (run: Ctx -> Value[] -> unit) : Block = { Name = name; Ret = None; Slots = slots; Run = run }
    let private inp (name: string) (ty: Ty) : Slot = Value.slot name ty VInput
    let private out (name: string) (ty: Ty) : Slot = Value.slot name ty VOutput
    let private mem (name: string) (ty: Ty) : Slot = Value.slot name ty VLocal

    /// IN PT | Q ET | start running.  Q turns on when IN has been on for PT, and off when IN goes off.
    let private ton =
        block "TON" [| inp "IN" TyBool; inp "PT" TyTime; out "Q" TyBool; out "ET" TyTime; mem "start" TyTime; mem "running" TyBool |] (fun ctx s ->
            if flag s 0 then
                if not (flag s 5) then
                    s.[5] <- VBool true
                    s.[4] <- VTime ctx.Now
                let pt = time s 1
                let et = max 0L (min (ctx.Now - time s 4) pt)
                s.[3] <- VTime et
                s.[2] <- VBool(et >= pt)
            else
                s.[5] <- VBool false
                s.[3] <- VTime 0L
                s.[2] <- VBool false)

    /// IN PT | Q ET | start running.  Q turns on with IN and stays on for PT after IN has gone off.
    let private tof =
        block "TOF" [| inp "IN" TyBool; inp "PT" TyTime; out "Q" TyBool; out "ET" TyTime; mem "start" TyTime; mem "running" TyBool |] (fun ctx s ->
            if flag s 0 then
                s.[2] <- VBool true
                s.[3] <- VTime 0L
                s.[5] <- VBool false
            elif flag s 2 then
                if not (flag s 5) then
                    s.[5] <- VBool true
                    s.[4] <- VTime ctx.Now
                let pt = time s 1
                let et = max 0L (min (ctx.Now - time s 4) pt)
                s.[3] <- VTime et
                if et >= pt then
                    s.[2] <- VBool false
                    s.[5] <- VBool false)

    /// IN PT | Q ET | start running prev.  A rising IN starts a pulse of the length PT; the pulse does not care what IN does while it runs.
    let private tp =
        block "TP" [| inp "IN" TyBool; inp "PT" TyTime; out "Q" TyBool; out "ET" TyTime; mem "start" TyTime; mem "running" TyBool; mem "prev" TyBool |] (fun ctx s ->
            let i = flag s 0
            if not (flag s 5) && i && not (flag s 6) then
                s.[5] <- VBool true
                s.[4] <- VTime ctx.Now
                s.[2] <- VBool true
            if flag s 5 then
                let pt = time s 1
                let et = max 0L (min (ctx.Now - time s 4) pt)
                s.[3] <- VTime et
                if et >= pt then
                    s.[5] <- VBool false
                    s.[2] <- VBool false
            elif not i then s.[3] <- VTime 0L
            s.[6] <- VBool i)

    /// CLK | Q | m.  Q is on for the one scan in which CLK went on.
    let private rTrig =
        block "R_TRIG" [| inp "CLK" TyBool; out "Q" TyBool; mem "m" TyBool |] (fun _ s ->
            s.[1] <- VBool(flag s 0 && not (flag s 2))
            s.[2] <- s.[0])

    /// CLK | Q | m.  Q is on for the one scan in which CLK went off.
    let private fTrig =
        block "F_TRIG" [| inp "CLK" TyBool; out "Q" TyBool; mem "m" TyBool |] (fun _ s ->
            s.[1] <- VBool(not (flag s 0) && flag s 2)
            s.[2] <- s.[0])

    /// SET1 RESET | Q1.  A latch in which SET1 wins.
    let private sr =
        block "SR" [| inp "SET1" TyBool; inp "RESET" TyBool; out "Q1" TyBool |] (fun _ s -> s.[2] <- VBool(flag s 0 || (not (flag s 1) && flag s 2)))

    /// SET RESET1 | Q1.  A latch in which RESET1 wins.
    let private rs =
        block "RS" [| inp "SET" TyBool; inp "RESET1" TyBool; out "Q1" TyBool |] (fun _ s -> s.[2] <- VBool(not (flag s 1) && (flag s 0 || flag s 2)))

    let private intMax = 32767L
    let private intMin = -32768L

    /// CU RESET PV | Q CV | prev.  Counts the rising edges of CU, up to the top of INT (as the standard does).
    let private ctu =
        block "CTU" [| inp "CU" TyBool; inp "RESET" TyBool; inp "PV" Ty.INT; out "Q" TyBool; out "CV" Ty.INT; mem "prev" TyBool |] (fun _ s ->
            if flag s 1 then s.[4] <- VInt 0L
            elif flag s 0 && not (flag s 5) && count s 4 < intMax then s.[4] <- VInt(count s 4 + 1L)
            s.[3] <- VBool(count s 4 >= count s 2)
            s.[5] <- s.[0])

    /// CD LOAD PV | Q CV | prev.  Counts the rising edges of CD down; LOAD sets CV to PV.
    let private ctd =
        block "CTD" [| inp "CD" TyBool; inp "LOAD" TyBool; inp "PV" Ty.INT; out "Q" TyBool; out "CV" Ty.INT; mem "prev" TyBool |] (fun _ s ->
            if flag s 1 then s.[4] <- s.[2]
            elif flag s 0 && not (flag s 5) && count s 4 > intMin then s.[4] <- VInt(count s 4 - 1L)
            s.[3] <- VBool(count s 4 <= 0L)
            s.[5] <- s.[0])

    /// CU CD RESET LOAD PV | QU QD CV | prevUp prevDown.
    let private ctud =
        block
            "CTUD"
            [| inp "CU" TyBool; inp "CD" TyBool; inp "RESET" TyBool; inp "LOAD" TyBool; inp "PV" Ty.INT
               out "QU" TyBool; out "QD" TyBool; out "CV" Ty.INT; mem "prevUp" TyBool; mem "prevDown" TyBool |]
            (fun _ s ->
                if flag s 2 then s.[7] <- VInt 0L
                elif flag s 3 then s.[7] <- s.[4]
                else
                    let up = flag s 0 && not (flag s 8)
                    let down = flag s 1 && not (flag s 9)
                    if up && not down && count s 7 < intMax then s.[7] <- VInt(count s 7 + 1L)
                    elif down && not up && count s 7 > intMin then s.[7] <- VInt(count s 7 - 1L)
                s.[5] <- VBool(count s 7 >= count s 4)
                s.[6] <- VBool(count s 7 <= 0L)
                s.[8] <- s.[0]
                s.[9] <- s.[1])

    /// The slots of the PID, by name, so that its run reads like the controller it is.
    module private Pid =
        [<Literal>]
        let PV = 0
        [<Literal>]
        let SP = 1
        [<Literal>]
        let KP = 2
        [<Literal>]
        let TI = 3
        [<Literal>]
        let TD = 4
        [<Literal>]
        let YMIN = 5
        [<Literal>]
        let YMAX = 6
        [<Literal>]
        let MANUAL = 7
        [<Literal>]
        let YMAN = 8
        [<Literal>]
        let RESET = 9
        [<Literal>]
        let Y = 10
        [<Literal>]
        let SAT = 11
        [<Literal>]
        let INTEGRAL = 12
        [<Literal>]
        let LAST_PV = 13
        [<Literal>]
        let LAST_AT = 14
        [<Literal>]
        let KNOWN = 15

    /// A PID controller; not in the standard (CODESYS has one in its Util library under other names).
    /// The integral is kept in units of the output, so that a change of KP or TI does not jump; it is held back while the output is at a limit (no wind-up), and a switch
    /// to MANUAL and back is bumpless.  The derivative acts on the measurement, not on the set point.  A TI or TD of 0 switches the term off.
    let private pid =
        block
            "PID"
            [| inp "PV" Ty.REAL; inp "SP" Ty.REAL; Value.slotWith "KP" Ty.REAL VInput (VReal 1.0); inp "TI" TyTime; inp "TD" TyTime
               inp "YMIN" Ty.REAL; Value.slotWith "YMAX" Ty.REAL VInput (VReal 100.0); inp "MANUAL" TyBool; inp "YMAN" Ty.REAL; inp "RESET" TyBool
               out "Y" Ty.REAL; out "SAT" TyBool; mem "integral" Ty.REAL; mem "lastPv" Ty.REAL; mem "lastAt" TyTime; mem "known" TyBool |]
            (fun ctx s ->
                let pv, sp, kp = real s Pid.PV, real s Pid.SP, real s Pid.KP
                let ymin, ymax = real s Pid.YMIN, real s Pid.YMAX
                let clamp (y: float) : float = if y < ymin then ymin elif y > ymax then ymax else y
                let dt = if flag s Pid.KNOWN then float (ctx.Now - time s Pid.LAST_AT) / 1000.0 else 0.0
                let e = sp - pv
                if flag s Pid.RESET then
                    s.[Pid.INTEGRAL] <- VReal 0.0
                    s.[Pid.SAT] <- VBool false
                    s.[Pid.Y] <- VReal(clamp 0.0)
                elif flag s Pid.MANUAL then
                    // the integral takes over where the operator left the output, so the switch back does not jump
                    let y = clamp (real s Pid.YMAN)
                    s.[Pid.Y] <- VReal y
                    s.[Pid.INTEGRAL] <- VReal(y - kp * e)
                    s.[Pid.SAT] <- VBool false
                else
                    let ti = float (time s Pid.TI) / 1000.0
                    let td = float (time s Pid.TD) / 1000.0
                    let integral = if ti > 0.0 && dt > 0.0 then real s Pid.INTEGRAL + kp * e * dt / ti else real s Pid.INTEGRAL
                    let derivative = if td > 0.0 && dt > 0.0 then -kp * td * (pv - real s Pid.LAST_PV) / dt else 0.0
                    let y = kp * e + integral + derivative
                    let limited = clamp y
                    s.[Pid.SAT] <- VBool(limited <> y)
                    // back-calculation: what the output cannot take is taken out of the integral again
                    s.[Pid.INTEGRAL] <- VReal(integral - (y - limited))
                    s.[Pid.Y] <- VReal limited
                s.[Pid.LAST_PV] <- VReal pv
                s.[Pid.LAST_AT] <- VTime ctx.Now
                s.[Pid.KNOWN] <- VBool true)

    /// The function blocks that every program knows, by their folded names.
    let blocks : Block[] = [| ton; tof; tp; rTrig; fTrig; sr; rs; ctu; ctd; ctud; pid |]

    // ── functions ──

    let private text (v: Value) : string = match v with VStr s -> s | _ -> ""

    let private clampLen (n: int64) (s: string) : int = int (max 0L (min n (int64 s.Length)))

    /// The standard functions that work on any number, bits or text.  `args` are the types of the arguments (and whether each is a literal); the result is the type of the
    /// result and the function over the evaluated arguments, or why the arguments do not fit.  None when the name is not a standard function.
    let resolve (name: string) (args: (Ty * bool) list) : Result<Ty * (Value[] -> Value), string> option =
        let tys = args |> List.map fst
        let wrong (what: string) : Result<Ty * (Value[] -> Value), string> option = Some(Error(name + " takes " + what))
        let isInt (t: Ty) : bool = match t with TyInt _ -> true | _ -> false
        let isStr (t: Ty) : bool = match t with TyStr _ -> true | _ -> false
        let real1 (f: float -> float) =
            match tys with
            | [ t ] when Ty.isNumeric t -> Some(Ok((if Ty.isReal t then t else Ty.LREAL), fun (a: Value[]) -> VReal(f (Numeric.toF a.[0]))))
            | _ -> wrong "one number"
        let real2 (f: float -> float -> float) =
            match tys with
            | [ a; b ] when Ty.isNumeric a && Ty.isNumeric b ->
                let rt = match Numeric.unify args with Ok t when Ty.isReal t -> t | _ -> Ty.LREAL
                Some(Ok(rt, fun (v: Value[]) -> VReal(f (Numeric.toF v.[0]) (Numeric.toF v.[1]))))
            | _ -> wrong "two numbers"
        // the type of a result chosen among numbers, or a type that all the others are the same as
        let common () : Result<Ty, string> =
            match tys with
            | t :: _ when List.forall Ty.isNumeric tys -> Numeric.unify args
            | t :: rest when rest |> List.forall (Ty.same t) -> Ok t
            | _ -> Error "the arguments are not of one type"
        let pick (rt: Ty) (v: Value) : Value = match rt with TyReal _ -> VReal(Numeric.toF v) | _ -> v
        let bitsOf (t: Ty) : IntType = match t with TyInt i -> i | _ -> { Name = "LINT"; Bits = 64; Signed = true; Bit = false }
        let mask (it: IntType) : int64 = if it.Bits >= 64 then -1L else (1L <<< it.Bits) - 1L
        let shift (f: IntType -> int64 -> int -> int64) =
            match tys with
            | [ (TyInt it as t); n ] when isInt n -> Some(Ok(t, fun (a: Value[]) -> VInt(Value.wrap it (f it (Numeric.toI a.[0]) (int (Numeric.toI a.[1]))))))
            | _ -> wrong "an integer and a number of places"
        let compare (ordered: float -> float -> bool) (ints: int64 -> int64 -> bool) =
            if args.Length < 2 then wrong "two or more numbers"
            else
                match Numeric.unify args with
                | Error m -> Some(Error(name + ": " + m))
                | Ok rt ->
                    let better (a: Value) (b: Value) : bool =
                        match rt with
                        | TyReal _ -> ordered (Numeric.toF b) (Numeric.toF a)
                        | _ -> ints (Numeric.toI b) (Numeric.toI a)
                    Some(Ok(rt, fun a -> a |> Array.map (pick rt) |> Array.reduce (fun x y -> if better x y then y else x)))
        match name with
        | "ABS" ->
            match tys with
            | [ TyInt it as t ] -> Some(Ok(t, fun a -> VInt(Value.wrap it (abs (Numeric.toI a.[0])))))
            | [ TyReal _ as t ] -> Some(Ok(t, fun a -> VReal(abs (Numeric.toF a.[0]))))
            | _ -> wrong "one number"
        | "SQRT" -> real1 sqrt
        | "LN" -> real1 log
        | "LOG" -> real1 log10
        | "EXP" -> real1 exp
        | "SIN" -> real1 sin
        | "COS" -> real1 cos
        | "TAN" -> real1 tan
        | "ASIN" -> real1 asin
        | "ACOS" -> real1 acos
        | "ATAN" -> real1 atan
        | "ATAN2" -> real2 atan2
        | "EXPT" -> real2 (fun a b -> a ** b)
        | "TRUNC" ->
            match tys with
            | [ TyReal _ ] -> Some(Ok(Ty.DINT, fun a -> VInt(Value.wrap { Name = "DINT"; Bits = 32; Signed = true; Bit = false } (Numeric.saturate (truncate (Numeric.toF a.[0]))))))
            | _ -> wrong "one REAL"
        | "MIN" -> compare (fun a b -> a < b) (fun a b -> a < b)
        | "MAX" -> compare (fun a b -> a > b) (fun a b -> a > b)
        | "LIMIT" ->
            match tys with
            | [ _; _; _ ] when List.forall Ty.isNumeric tys ->
                match Numeric.unify args with
                | Ok rt ->
                    match rt with
                    | TyReal _ -> Some(Ok(rt, fun a -> VReal(max (Numeric.toF a.[0]) (min (Numeric.toF a.[2]) (Numeric.toF a.[1])))))
                    | _ -> Some(Ok(rt, fun a -> VInt(max (Numeric.toI a.[0]) (min (Numeric.toI a.[2]) (Numeric.toI a.[1])))))
                | Error m -> Some(Error(name + ": " + m))
            | _ -> wrong "a lower limit, a value and an upper limit (MN, IN, MX)"
        | "SEL" ->
            match tys with
            | TyBool :: (_ :: _ :: [] as rest) ->
                match (match rest with [ a; b ] when Ty.isNumeric a && Ty.isNumeric b -> Numeric.unify (List.tail args) | a :: b :: _ when Ty.same a b -> Ok a | _ -> Error "the two choices are not of one type") with
                | Ok rt -> Some(Ok(rt, fun a -> pick rt (match a.[0] with VBool true -> a.[2] | _ -> a.[1])))
                | Error m -> Some(Error(name + ": " + m))
            | _ -> wrong "a BOOL and two values (G, IN0, IN1)"
        | "MUX" ->
            match tys with
            | k :: rest when isInt k && rest.Length >= 2 ->
                match (if List.forall Ty.isNumeric rest then Numeric.unify (List.tail args) elif List.forall (Ty.same rest.Head) rest then Ok rest.Head else Error "the choices are not of one type") with
                | Ok rt ->
                    Some(Ok(rt, fun a ->
                        let i = int (Numeric.toI a.[0])
                        if i < 0 || i >= a.Length - 1 then raise (PlcFault("MUX selects " + string i + " of " + string (a.Length - 1) + " values")) else pick rt a.[i + 1]))
                | Error m -> Some(Error(name + ": " + m))
            | _ -> wrong "an index and two or more values (K, IN0, IN1, …)"
        | "MOD" ->
            match tys with
            | [ a; b ] when isInt a && isInt b ->
                match Numeric.unify args with
                | Ok (TyInt it as rt) -> Some(Ok(rt, fun v -> let d = Numeric.toI v.[1] in VInt(if d = 0L then 0L else Value.wrap it (Numeric.toI v.[0] % d))))
                | Ok _ -> wrong "two integers"
                | Error m -> Some(Error(name + ": " + m))
            | _ -> wrong "two integers"
        | "SHL" -> shift (fun it v n -> if n >= it.Bits then 0L else v <<< n)
        | "SHR" -> shift (fun it v n -> if n >= it.Bits then 0L else int64 ((uint64 (v &&& mask it)) >>> n))
        | "ROL" ->
            shift (fun it v n ->
                let k = n % it.Bits
                let u = uint64 (v &&& mask it)
                if k = 0 then v else int64 ((u <<< k) ||| (u >>> (it.Bits - k))))
        | "ROR" ->
            shift (fun it v n ->
                let k = n % it.Bits
                let u = uint64 (v &&& mask it)
                if k = 0 then v else int64 ((u >>> k) ||| (u <<< (it.Bits - k))))
        | "LEN" ->
            match tys with
            | [ t ] when isStr t -> Some(Ok(Ty.INT, fun a -> VInt(int64 (text a.[0]).Length)))
            | _ -> wrong "one STRING"
        | "LEFT" ->
            match tys with
            | [ t; n ] when isStr t && isInt n -> Some(Ok(Ty.STRING, fun a -> let s = text a.[0] in VStr(s.Substring(0, clampLen (Numeric.toI a.[1]) s))))
            | _ -> wrong "a STRING and a length"
        | "RIGHT" ->
            match tys with
            | [ t; n ] when isStr t && isInt n -> Some(Ok(Ty.STRING, fun a -> let s = text a.[0] in VStr(s.Substring(s.Length - clampLen (Numeric.toI a.[1]) s))))
            | _ -> wrong "a STRING and a length"
        | "MID" ->
            // MID(IN, L, P): L characters from position P (the first character is 1)
            match tys with
            | [ t; l; p ] when isStr t && isInt l && isInt p ->
                Some(Ok(Ty.STRING, fun a ->
                    let s = text a.[0]
                    let from = int (max 1L (min (Numeric.toI a.[2]) (int64 s.Length + 1L))) - 1
                    VStr(s.Substring(from, clampLen (Numeric.toI a.[1]) (s.Substring from)))))
            | _ -> wrong "a STRING, a length and a position (IN, L, P)"
        | "CONCAT" ->
            if args.Length >= 2 && List.forall isStr tys then Some(Ok(Ty.STRING, fun a -> VStr(String.Join("", a |> Array.map text))))
            else wrong "two or more STRINGs"
        | "INSERT" ->
            match tys with
            | [ a; b; p ] when isStr a && isStr b && isInt p ->
                Some(Ok(Ty.STRING, fun v ->
                    let s = text v.[0]
                    let at = clampLen (Numeric.toI v.[2]) s
                    VStr(s.Substring(0, at) + text v.[1] + s.Substring at)))
            | _ -> wrong "two STRINGs and a position (IN1, IN2, P)"
        | "DELETE" ->
            match tys with
            | [ t; l; p ] when isStr t && isInt l && isInt p ->
                Some(Ok(Ty.STRING, fun v ->
                    let s = text v.[0]
                    let from = int (max 1L (min (Numeric.toI v.[2]) (int64 s.Length + 1L))) - 1
                    let n = clampLen (Numeric.toI v.[1]) (s.Substring from)
                    VStr(s.Substring(0, from) + s.Substring(from + n))))
            | _ -> wrong "a STRING, a length and a position (IN, L, P)"
        | "REPLACE" ->
            match tys with
            | [ a; b; l; p ] when isStr a && isStr b && isInt l && isInt p ->
                Some(Ok(Ty.STRING, fun v ->
                    let s = text v.[0]
                    let from = int (max 1L (min (Numeric.toI v.[3]) (int64 s.Length + 1L))) - 1
                    let n = clampLen (Numeric.toI v.[2]) (s.Substring from)
                    VStr(s.Substring(0, from) + text v.[1] + s.Substring(from + n))))
            | _ -> wrong "two STRINGs, a length and a position (IN1, IN2, L, P)"
        | "FIND" ->
            // the position of the first IN2 in IN1, counted from 1; 0 when it is not there
            match tys with
            | [ a; b ] when isStr a && isStr b -> Some(Ok(Ty.INT, fun v -> VInt(int64 ((text v.[0]).IndexOf(text v.[1], StringComparison.Ordinal) + 1))))
            | _ -> wrong "two STRINGs"
        | _ ->
            // X_TO_Y
            let at = name.IndexOf "_TO_"
            if at <= 0 then None
            else
                let find (n: string) : Ty option = Ty.elementary |> Array.tryFind (fun (k, _) -> k = n) |> Option.map snd
                match find (name.Substring(0, at)), find (name.Substring(at + 4)) with
                | Some src, Some dst ->
                    match tys with
                    | [ t ] ->
                        // INT_TO_REAL(x) takes anything of the kind: a literal has no better name than LINT
                        match Numeric.convert t dst with
                        | Some f -> Some(Ok(dst, fun a -> f a.[0]))
                        | None -> Some(Error(name + " does not exist: " + Ty.name t + " cannot become " + Ty.name dst))
                    | _ -> wrong "one value"
                | _ -> None
