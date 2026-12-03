namespace FSharp.Wasm.Plc

open System
open System.Collections.Generic

/// A mistake in the meaning of the text (a type that does not fit, a name nobody declared); the compiler notes it and goes on with the next statement.
exception CompileError of Diagnostic

/// What a statement runs against: the variables of the block that runs (its frame), and the clock, the budget and the global variables.
type Env = { Frame: Value[]; Ctx: Ctx }

/// A cyclic task: how often it runs (milliseconds) and how important it is (the lower the number, the earlier in a tick).
type TaskDef = { Name: string; IntervalMs: int64; Priority: int }

/// A program run by a task.  The name is that of the instance, as an operator sees it (`Main.speed`).
[<NoEquality; NoComparison>]
type InstanceDef = { Name: string; Block: Block; Task: string }

/// A global variable bound to an address of the process image (`AT %IX0.0`).  Inputs are read into the variable at the start of a scan, outputs written out at its end.
[<NoEquality; NoComparison>]
type Binding = { Address: string; Slot: int; Ty: Ty; Input: bool }

/// A project, compiled: what a resource runs.
[<NoEquality; NoComparison>]
type Program =
    { Globals: Slot[]
      /// the blocks the text declares (not the standard ones)
      Blocks: Block[]
      Tasks: TaskDef[]
      Instances: InstanceDef[]
      Bindings: Binding[] }

module Compiler =
    // how a statement ends: it went on, or EXIT, CONTINUE or RETURN cut the block short
    [<Literal>]
    let private Next = 0
    [<Literal>]
    let private Leave = 1
    [<Literal>]
    let private Again = 2
    [<Literal>]
    let private Back = 3

    [<NoEquality; NoComparison>]
    type private Var = { At: int; VarTy: Ty; Mode: VarKind; VarConst: Value option; Locked: bool; IsGlobal: bool }

    [<NoEquality; NoComparison>]
    type private Scope =
        { Types: Dictionary<string, Ty>
          Globals: Dictionary<string, Var>
          Enums: Dictionary<string, ResizeArray<Ty * int64>>
          Blocks: Dictionary<string, Block>
          Programs: HashSet<string>
          Locals: Dictionary<string, Var>
          mutable Loops: int }

    [<NoEquality; NoComparison>]
    type private CExpr = { Ty: Ty; Lit: bool; Const: Value option; Eval: Env -> Value }

    [<NoEquality; NoComparison>]
    type private CRef = { RefTy: Ty; Get: Env -> Value; Set: Env -> Value -> unit; Writable: bool; RefConst: Value option }

    let private fail (pos: Pos) (msg: string) : 'a = raise (CompileError { Pos = pos; Message = msg })

    /// The watchdog: every loop turn and every call costs a step, so that nothing a program does can keep a scan for ever.
    let private tick (ctx: Ctx) : unit =
        ctx.Budget <- ctx.Budget - 1
        if ctx.Budget < 0 then raise (PlcFault "watchdog: the scan needs more steps than its budget")

    // what a constant expression runs against: nothing
    let private noEnv : Env = { Frame = [||]; Ctx = { Now = 0L; Budget = Int32.MaxValue; Globals = [||] } }

    let private flag (v: Value) : bool = match v with VBool b -> b | _ -> false

    /// An expression made of the others; when they are all constants, so is it (evaluated now).
    let private derived (pos: Pos) (parts: CExpr list) (ty: Ty) (eval: Env -> Value) : CExpr =
        let lit = parts |> List.forall (fun p -> p.Lit)
        if parts |> List.forall (fun p -> p.Const.IsSome) then
            let folded =
                try eval noEnv
                with PlcFault m -> fail pos m
            { Ty = ty; Lit = lit; Const = Some folded; Eval = fun _ -> folded }
        else { Ty = ty; Lit = lit; Const = None; Eval = eval }

    let private constant (ty: Ty) (lit: bool) (v: Value) : CExpr = { Ty = ty; Lit = lit; Const = Some v; Eval = fun _ -> v }

    let private typeName (c: CExpr) : string = if c.Lit then "a number" else Ty.name c.Ty

    // ── conversions that an assignment or an argument does by itself ──

    /// What it takes to put a value of the expression's type where `dst` is expected; None when it needs nothing, a failure when the types do not go together.
    let private convertTo (pos: Pos) (src: CExpr) (dst: Ty) : (Value -> Value) option =
        match src.Ty, dst with
        | TyBool, TyBool | TyTime, TyTime | TyReal _, TyReal _ -> None
        | TyInt a, TyInt b ->
            if src.Lit then
                match src.Const with
                | Some (VInt n) when Value.wrap b n <> n -> fail pos ("the value " + string n + " does not fit " + b.Name)
                | _ -> None
            elif Numeric.widens a b then None
            else fail pos ("cannot use " + a.Name + " where " + b.Name + " is expected; convert it with " + a.Name + "_TO_" + b.Name)
        | TyInt _, TyReal _ -> Some(fun v -> VReal(Numeric.toF v))
        | TyStr m, TyStr n -> if m <= n then None else Some(fun v -> match v with VStr s when s.Length > n -> VStr(s.Substring(0, n)) | _ -> v)
        | TyEnum (a, _), TyEnum (b, _) when a = b -> None
        | TyStruct (a, _), TyStruct (b, _) when a = b -> Some Value.copy
        | TyArray _, TyArray _ when Ty.same src.Ty dst -> Some Value.copy
        | TyReal _, TyInt b -> fail pos ("cannot use a REAL where " + b.Name + " is expected; convert it with REAL_TO_" + b.Name)
        | _ -> fail pos ("cannot use " + typeName src + " where " + Ty.name dst + " is expected")

    let private coerce (pos: Pos) (src: CExpr) (dst: Ty) : Env -> Value =
        match convertTo pos src dst with
        | None -> src.Eval
        | Some f -> fun env -> f (src.Eval env)

    // ── operators ──

    let private bitwise (op: string) (it: IntType) (a: int64) (b: int64) : int64 =
        match op with
        | "AND" -> a &&& b
        | "OR" -> a ||| b
        | _ -> a ^^^ b

    let private arithmetic (pos: Pos) (op: string) (l: CExpr) (r: CExpr) : CExpr =
        let both = [ l; r ]
        let timeOf (f: int64 -> int64) (x: Value) : Value = VTime(f (Numeric.toI x))
        match l.Ty, r.Ty with
        | TyTime, TyTime when op = "+" || op = "-" ->
            derived pos both TyTime (fun env -> let a, b = Numeric.toI (l.Eval env), Numeric.toI (r.Eval env) in VTime(if op = "+" then a + b else a - b))
        | TyTime, n when Ty.isNumeric n && (op = "*" || op = "/") ->
            derived pos both TyTime (fun env ->
                let a = Numeric.toI (l.Eval env)
                match r.Eval env with
                | VInt b -> if op = "*" then VTime(a * b) elif b = 0L then raise (PlcFault "division by zero") else VTime(a / b)
                | v -> VTime(Numeric.saturate (if op = "*" then float a * Numeric.toF v else float a / Numeric.toF v)))
        | n, TyTime when Ty.isNumeric n && op = "*" ->
            derived pos both TyTime (fun env ->
                let b = Numeric.toI (r.Eval env)
                match l.Eval env with
                | VInt a -> VTime(a * b)
                | v -> VTime(Numeric.saturate (Numeric.toF v * float b)))
        | _ ->
            match Numeric.unify [ (l.Ty, l.Lit); (r.Ty, r.Lit) ] with
            | Error m -> fail pos ("'" + op + "' does not work on " + typeName l + " and " + typeName r + (if Ty.isNumeric l.Ty && Ty.isNumeric r.Ty then ": " + m else ""))
            | Ok (TyReal _ as rt) ->
                if op = "MOD" then fail pos "MOD is for integers; use a REAL expression with TRUNC"
                else
                    let f : float -> float -> float =
                        match op with
                        | "+" -> fun a b -> a + b
                        | "-" -> fun a b -> a - b
                        | "*" -> fun a b -> a * b
                        | "/" -> fun a b -> a / b
                        | _ -> fun a b -> a ** b
                    derived pos both rt (fun env -> VReal(f (Numeric.toF (l.Eval env)) (Numeric.toF (r.Eval env))))
            | Ok (TyInt it as rt) ->
                if op = "**" then
                    derived pos both Ty.LREAL (fun env -> VReal(Numeric.toF (l.Eval env) ** Numeric.toF (r.Eval env)))
                else
                    derived pos both rt (fun env ->
                        let a, b = Numeric.toI (l.Eval env), Numeric.toI (r.Eval env)
                        let v =
                            match op with
                            | "+" -> a + b
                            | "-" -> a - b
                            | "*" -> a * b
                            | "/" -> if b = 0L then raise (PlcFault "division by zero") elif b = -1L then -a else a / b
                            // IEC 61131-3: MOD by zero is zero
                            | _ -> if b = 0L || b = -1L then 0L else a % b
                        VInt(Value.wrap it v))
            | Ok _ -> fail pos ("'" + op + "' does not work on " + typeName l + " and " + typeName r)

    let private comparison (pos: Pos) (op: string) (l: CExpr) (r: CExpr) : CExpr =
        // -1 less, 0 equal, 1 greater, 2 not comparable (NaN)
        let test (c: int) : bool =
            match op with
            | "=" -> c = 0
            | "<>" -> c <> 0
            | "<" -> c = -1
            | ">" -> c = 1
            | "<=" -> c = -1 || c = 0
            | _ -> c = 1 || c = 0
        let rel (cmp: Value -> Value -> int) : CExpr = derived pos [ l; r ] TyBool (fun env -> VBool(test (cmp (l.Eval env) (r.Eval env))))
        let ints (a: Value) (b: Value) : int = compare (Numeric.toI a) (Numeric.toI b)
        let floats (a: Value) (b: Value) : int =
            let x, y = Numeric.toF a, Numeric.toF b
            if x < y then -1 elif x > y then 1 elif x = y then 0 else 2
        let equalityOnly = op = "=" || op = "<>"
        match l.Ty, r.Ty with
        | (TyInt _ | TyReal _), (TyInt _ | TyReal _) ->
            match Numeric.unify [ (l.Ty, l.Lit); (r.Ty, r.Lit) ] with
            | Ok (TyReal _) -> rel floats
            | Ok _ -> rel ints
            | Error m -> fail pos ("'" + op + "': " + m)
        | TyTime, TyTime -> rel ints
        | TyStr _, TyStr _ ->
            rel (fun a b ->
                match a, b with
                | VStr x, VStr y -> let c = String.CompareOrdinal(x, y) in if c < 0 then -1 elif c > 0 then 1 else 0
                | _ -> 2)
        | TyBool, TyBool when equalityOnly -> rel (fun a b -> if flag a = flag b then 0 else 1)
        | TyEnum (x, _), TyEnum (y, _) when x = y && equalityOnly -> rel ints
        | _ -> fail pos ("cannot compare " + typeName l + " with " + typeName r + " using '" + op + "'")

    let private logic (pos: Pos) (op: string) (l: CExpr) (r: CExpr) : CExpr =
        match l.Ty, r.Ty with
        | TyBool, TyBool ->
            // the right side runs only when it can still change the result
            match op with
            | "AND" -> derived pos [ l; r ] TyBool (fun env -> VBool(flag (l.Eval env) && flag (r.Eval env)))
            | "OR" -> derived pos [ l; r ] TyBool (fun env -> VBool(flag (l.Eval env) || flag (r.Eval env)))
            | _ -> derived pos [ l; r ] TyBool (fun env -> VBool(flag (l.Eval env) <> flag (r.Eval env)))
        | _ ->
            let isBits (c: CExpr) : bool = (match c.Ty with TyInt it -> it.Bit | _ -> false) || (c.Lit && Ty.isNumeric c.Ty && not (Ty.isReal c.Ty))
            if isBits l && isBits r then
                match Numeric.unify [ (l.Ty, l.Lit); (r.Ty, r.Lit) ] with
                | Ok (TyInt it as rt) -> derived pos [ l; r ] rt (fun env -> VInt(Value.wrap it (bitwise op it (Numeric.toI (l.Eval env)) (Numeric.toI (r.Eval env)))))
                | Ok _ -> fail pos ("'" + op + "' is for BOOL and for BYTE, WORD, DWORD, LWORD")
                | Error m -> fail pos ("'" + op + "': " + m)
            else fail pos ("'" + op + "' is for BOOL and for BYTE, WORD, DWORD, LWORD, not for " + typeName l + " and " + typeName r)

    let private unary (pos: Pos) (op: string) (c: CExpr) : CExpr =
        match op, c.Ty with
        | "-", TyInt it -> derived pos [ c ] c.Ty (fun env -> VInt(Value.wrap it (-(Numeric.toI (c.Eval env)))))
        | "-", TyReal _ -> derived pos [ c ] c.Ty (fun env -> VReal(-(Numeric.toF (c.Eval env))))
        | "-", TyTime -> derived pos [ c ] c.Ty (fun env -> VTime(-(Numeric.toI (c.Eval env))))
        | _, TyBool -> derived pos [ c ] TyBool (fun env -> VBool(not (flag (c.Eval env))))
        | _, TyInt it when it.Bit -> derived pos [ c ] c.Ty (fun env -> VInt(Value.wrap it (~~~(Numeric.toI (c.Eval env)))))
        | "-", _ -> fail pos ("cannot negate " + typeName c)
        | _ -> fail pos ("NOT is for BOOL and for BYTE, WORD, DWORD, LWORD, not for " + typeName c)

    // ── names ──

    let private lookupVar (sc: Scope) (name: string) : Var option =
        let key = Names.fold name
        match sc.Locals.TryGetValue key with
        | true, v -> Some v
        | _ ->
            match sc.Globals.TryGetValue key with
            | true, v -> Some v
            | _ -> None

    let private varRef (v: Var) : CRef =
        let i = v.At
        if v.IsGlobal then
            { RefTy = v.VarTy; Get = (fun env -> env.Ctx.Globals.[i]); Set = (fun env x -> env.Ctx.Globals.[i] <- x); Writable = not v.Locked; RefConst = v.VarConst }
        else
            { RefTy = v.VarTy; Get = (fun env -> env.Frame.[i]); Set = (fun env x -> env.Frame.[i] <- x); Writable = not v.Locked; RefConst = v.VarConst }

    let private enumMember (sc: Scope) (pos: Pos) (name: string) : CExpr option =
        match sc.Enums.TryGetValue(Names.fold name) with
        | true, found when found.Count = 1 ->
            let ty, n = found.[0]
            Some(constant ty false (VInt n))
        | true, found when found.Count > 1 ->
            let names = found |> Seq.map (fun (t, _) -> Ty.name t + "." + name) |> Seq.toArray
            fail pos ("'" + name + "' is a member of more than one enumeration; write " + String.Join(" or ", names))
        | _ -> None

    let private resolveType (sc: Scope) (pos: Pos) (tr: TypeRef) : Ty =
        let rec go (t: TypeRef) : Ty =
            match t with
            | TName n ->
                match sc.Types.TryGetValue(Names.fold n) with
                | true, ty -> ty
                | _ ->
                    match sc.Blocks.TryGetValue(Names.fold n) with
                    | true, b when b.Ret.IsNone && not (sc.Programs.Contains(Names.fold n)) -> TyBlock b
                    | true, _ -> fail pos ("'" + n + "' is a program or a function; a variable cannot have it as its type")
                    | _ -> fail pos ("the type '" + n + "' is not declared")
            | TStringN n -> if n < 1 || n > 65535 then fail pos "the length of a STRING is 1 to 65535" else TyStr n
            | TArray (dims, e) ->
                for lo, hi in dims do
                    if hi < lo then fail pos ("the bounds " + string lo + ".." + string hi + " of the array are the wrong way round")
                if Ty.count dims > 1000000 then fail pos "an array holds one million elements at most"
                TyArray(dims, go e)
        go tr

    // ── expressions ──

    let rec private compileExpr (sc: Scope) (e: Expr) : CExpr =
        match e.Kind with
        | ELit (LBool b) -> constant TyBool false (VBool b)
        | ELit (LInt n) -> constant Ty.LINT true (VInt n)
        | ELit (LReal x) -> constant Ty.LREAL true (VReal x)
        | ELit (LTime ms) -> constant TyTime false (VTime ms)
        | ELit (LStr s) -> constant (TyStr(max 1 s.Length)) false (VStr s)
        | ELit (LTyped (tn, lit)) ->
            let dst =
                match sc.Types.TryGetValue(Names.fold tn) with
                | true, t -> t
                | _ -> fail e.Pos ("'" + tn + "#' is not a type")
            let src, v =
                match lit with
                | LBool b -> TyBool, VBool b
                | LInt n -> Ty.LINT, VInt n
                | LReal x -> Ty.LREAL, VReal x
                | LTime ms -> TyTime, VTime ms
                | LStr s -> TyStr(max 1 s.Length), VStr s
                | LTyped _ -> fail e.Pos "a typed literal has one type"
            match Numeric.convert src dst with
            | Some f -> constant dst false (f v)
            | None -> fail e.Pos (Ty.name src + " cannot be written as " + Ty.name dst + "#…")
        | EVar name ->
            match lookupVar sc name with
            | Some v ->
                let r = varRef v
                { Ty = r.RefTy; Lit = false; Const = r.RefConst; Eval = r.Get }
            | None ->
                match enumMember sc e.Pos name with
                | Some c -> c
                | None -> fail e.Pos ("'" + name + "' is not declared")
        | EMember (b, name) ->
            // Mode.Run: a member of an enumeration, unless Mode is a variable
            match b.Kind with
            | EVar tn when (lookupVar sc tn).IsNone && sc.Types.ContainsKey(Names.fold tn) ->
                match sc.Types.[Names.fold tn] with
                | TyEnum (_, ms) as ty ->
                    match ms |> Array.tryFind (fun (m, _) -> Names.fold m = Names.fold name) with
                    | Some (_, n) -> constant ty false (VInt n)
                    | None -> fail e.Pos (tn + " has no member '" + name + "'")
                | _ -> fail e.Pos ("'" + tn + "' is a type, not a variable")
            | _ ->
                let r = compileRef sc e
                { Ty = r.RefTy; Lit = false; Const = r.RefConst; Eval = r.Get }
        | EIndex _ ->
            let r = compileRef sc e
            { Ty = r.RefTy; Lit = false; Const = None; Eval = r.Get }
        | EUnary (op, x) -> unary e.Pos op (compileExpr sc x)
        | EBinary (op, a, b) ->
            let l, r = compileExpr sc a, compileExpr sc b
            match op with
            | "AND" | "OR" | "XOR" -> logic e.Pos op l r
            | "=" | "<>" | "<" | ">" | "<=" | ">=" -> comparison e.Pos op l r
            | _ -> arithmetic e.Pos op l r
        | ECall (name, args) -> compileCall sc e.Pos name args
        | EArrayInit _ | EStructInit _ -> fail e.Pos "a list of values is only for the initial value of a variable"

    /// A variable, a member, an element: something that has a place.
    and private compileRef (sc: Scope) (e: Expr) : CRef =
        match e.Kind with
        | EVar name ->
            match lookupVar sc name with
            | Some v -> varRef v
            | None -> fail e.Pos ("'" + name + "' is not declared")
        | EMember (b, name) ->
            let br = compileRef sc b
            let key = Names.fold name
            match br.RefTy with
            | TyStruct (sn, fields) ->
                match fields |> Array.tryFindIndex (fun f -> Names.fold f.Name = key) with
                | Some i ->
                    { RefTy = fields.[i].Ty
                      Get = (fun env -> match br.Get env with VRec a -> a.[i] | _ -> raise (PlcFault "a structure is missing"))
                      Set = (fun env x -> match br.Get env with VRec a -> a.[i] <- x | _ -> raise (PlcFault "a structure is missing"))
                      Writable = br.Writable
                      RefConst = None }
                | None -> fail e.Pos (sn + " has no member '" + name + "'")
            | TyBlock blk ->
                match blk.Slots |> Array.tryFindIndex (fun s -> Names.fold s.Name = key) with
                | Some i ->
                    let s = blk.Slots.[i]
                    match s.Kind with
                    | VInput | VOutput | VInOut ->
                        { RefTy = s.Ty
                          Get = (fun env -> match br.Get env with VRec a -> a.[i] | _ -> raise (PlcFault "a function block is missing"))
                          Set = (fun env x -> match br.Get env with VRec a -> a.[i] <- x | _ -> raise (PlcFault "a function block is missing"))
                          // an output is read from outside, never written
                          Writable = br.Writable && s.Kind <> VOutput
                          RefConst = None }
                    | _ -> fail e.Pos ("'" + name + "' is a variable inside " + blk.Name + "; only its inputs and outputs can be reached")
                | None -> fail e.Pos (blk.Name + " has no input or output '" + name + "'")
            | t -> fail e.Pos (Ty.name t + " has no members")
        | EIndex (b, indexes) ->
            let br = compileRef sc b
            match br.RefTy with
            | TyArray (dims, elem) ->
                if dims.Length <> indexes.Length then
                    fail e.Pos ("the array has " + string dims.Length + " dimension(s) and " + string indexes.Length + " indices were given")
                let idx =
                    indexes
                    |> List.map (fun ie ->
                        let c = compileExpr sc ie
                        match c.Ty with
                        | TyInt _ -> c.Eval
                        | _ -> fail ie.Pos ("an index is an integer, not " + typeName c))
                    |> Array.ofList
                let lows = dims |> List.map fst |> Array.ofList
                let highs = dims |> List.map snd |> Array.ofList
                let offset (env: Env) : int =
                    let mutable o = 0L
                    for k in 0 .. idx.Length - 1 do
                        let i = Numeric.toI (idx.[k] env)
                        if i < lows.[k] || i > highs.[k] then
                            raise (PlcFault("index " + string i + " is outside " + string lows.[k] + ".." + string highs.[k]))
                        o <- o * (highs.[k] - lows.[k] + 1L) + (i - lows.[k])
                    int o
                { RefTy = elem
                  Get = (fun env -> match br.Get env with VArr a -> a.[offset env] | _ -> raise (PlcFault "an array is missing"))
                  Set = (fun env x -> match br.Get env with VArr a -> a.[offset env] <- x | _ -> raise (PlcFault "an array is missing"))
                  Writable = br.Writable
                  RefConst = None }
            | t -> fail e.Pos (Ty.name t + " is not an array")
        | _ -> fail e.Pos "this is not a variable"

    /// The arguments of a call, matched with the inputs and outputs of the block: what to compute into which slot before the run, what to copy where after it.
    and private bindArgs (sc: Scope) (pos: Pos) (blk: Block) (args: Arg list) : (int * (Env -> Value))[] * (int * (Env -> Value -> unit))[] =
        let ins = ResizeArray<int * (Env -> Value)>()
        let outs = ResizeArray<int * (Env -> Value -> unit)>()
        let seen = HashSet<int>()
        // positional arguments take the inputs in the order they were declared
        let inputs = blk.Slots |> Array.mapi (fun i s -> i, s) |> Array.filter (fun (_, s) -> s.Kind = VInput || s.Kind = VInOut)
        let mutable next = 0
        for a in args do
            let apos = a.Value.Pos
            let index =
                match a.Name with
                | Some n ->
                    match blk.Slots |> Array.tryFindIndex (fun s -> Names.fold s.Name = Names.fold n && (s.Kind = VInput || s.Kind = VInOut || s.Kind = VOutput)) with
                    | Some i -> i
                    | None -> fail apos (blk.Name + " has no input or output '" + n + "'")
                | None ->
                    if next >= inputs.Length then fail apos (blk.Name + " takes " + string inputs.Length + " argument(s)")
                    let i, _ = inputs.[next]
                    next <- next + 1
                    i
            let slot = blk.Slots.[index]
            if not (seen.Add index) then fail apos ("'" + slot.Name + "' is given twice")
            match slot.Kind with
            | VOutput ->
                if not a.IsOutput then fail apos ("'" + slot.Name + "' is an output; write " + slot.Name + " => variable")
                let target = compileRef sc a.Value
                if not target.Writable then fail apos "an output goes to a variable that can be written"
                let conv = convertTo apos { Ty = slot.Ty; Lit = false; Const = None; Eval = fun _ -> Value.defaultOf slot.Ty } target.RefTy
                outs.Add((index, (fun env v -> target.Set env (match conv with Some f -> f v | None -> v))))
            | VInOut ->
                // copy in, copy out; an array or a structure is the same cells in both, so it is a reference
                let target = compileRef sc a.Value
                if not target.Writable then fail apos ("'" + slot.Name + "' is an in-out; it needs a variable that can be written")
                if not (Ty.same target.RefTy slot.Ty) then fail apos ("'" + slot.Name + "' is " + Ty.name slot.Ty + ", not " + Ty.name target.RefTy)
                ins.Add((index, target.Get))
                outs.Add((index, target.Set))
            | _ ->
                if a.IsOutput then fail apos ("'" + slot.Name + "' is an input; write " + slot.Name + " := value")
                ins.Add((index, coerce apos (compileExpr sc a.Value) slot.Ty))
        ins.ToArray(), outs.ToArray()

    and private compileCall (sc: Scope) (pos: Pos) (name: string) (args: Arg list) : CExpr =
        match sc.Blocks.TryGetValue(Names.fold name) with
        | true, blk when blk.Ret.IsSome ->
            let ret = blk.Ret.Value
            let ins, outs = bindArgs sc pos blk args
            let eval (env: Env) : Value =
                let frame = blk.Slots |> Array.map (fun s -> s.Init())
                let given = ins |> Array.map (fun (i, f) -> i, f env)
                for i, v in given do frame.[i] <- v
                tick env.Ctx
                blk.Run env.Ctx frame
                for i, set in outs do set env frame.[i]
                frame.[0]
            { Ty = ret; Lit = false; Const = None; Eval = eval }
        | true, blk -> fail pos (blk.Name + " is a function block: it is called as a statement, " + name + "(…);")
        | _ ->
            if args |> List.exists (fun a -> a.Name.IsSome || a.IsOutput) then fail pos (name + " takes its arguments by position")
            let cs = args |> List.map (fun a -> compileExpr sc a.Value)
            match StdLib.resolve (Names.fold name) (cs |> List.map (fun c -> c.Ty, c.Lit)) with
            | Some (Ok (rt, f)) ->
                let evals = cs |> List.map (fun c -> c.Eval) |> Array.ofList
                derived pos cs rt (fun env -> f (evals |> Array.map (fun ev -> ev env)))
            | Some (Error m) -> fail pos m
            | None -> fail pos ("'" + name + "' is neither a function of the project nor a standard function")

    // ── initial values ──

    and private compileInit (sc: Scope) (ty: Ty) (e: Expr) : unit -> Value =
        match ty, e.Kind with
        | TyArray (dims, elem), EArrayInit items ->
            let n = Ty.count dims
            if items.Length > n then fail e.Pos ("the array holds " + string n + " values and " + string items.Length + " were given")
            let inits = items |> List.map (compileInit sc elem) |> Array.ofList
            fun () -> VArr(Array.init n (fun i -> if i < inits.Length then inits.[i] () else Value.defaultOf elem))
        | TyStruct (sn, fields), EStructInit given ->
            let setters =
                given
                |> List.map (fun (fname, fe) ->
                    match fields |> Array.tryFindIndex (fun f -> Names.fold f.Name = Names.fold fname) with
                    | Some i -> i, compileInit sc fields.[i].Ty fe
                    | None -> fail fe.Pos (sn + " has no member '" + fname + "'"))
                |> Array.ofList
            fun () ->
                let a = match Value.defaultOf ty with VRec a -> a | _ -> [||]
                for i, f in setters do a.[i] <- f ()
                VRec a
        | TyBlock blk, EStructInit given ->
            // an instance with its inputs set: t : TON := (PT := T#5s);
            let setters =
                given
                |> List.map (fun (fname, fe) ->
                    match blk.Slots |> Array.tryFindIndex (fun s -> Names.fold s.Name = Names.fold fname && s.Kind = VInput) with
                    | Some i -> i, compileInit sc blk.Slots.[i].Ty fe
                    | None -> fail fe.Pos (blk.Name + " has no input '" + fname + "'"))
                |> Array.ofList
            fun () ->
                let a = match Value.instantiate blk with VRec a -> a | _ -> [||]
                for i, f in setters do a.[i] <- f ()
                VRec a
        | _, (EArrayInit _ | EStructInit _) -> fail e.Pos ("this list of values does not fit " + Ty.name ty)
        | _ ->
            let c = compileExpr sc e
            match c.Const with
            | Some _ ->
                let v = coerce e.Pos c ty noEnv
                fun () -> Value.copy v
            | None -> fail e.Pos "an initial value is a constant"

    // ── statements ──

    let private condition (sc: Scope) (e: Expr) : Env -> bool =
        let c = compileExpr sc e
        match c.Ty with
        | TyBool -> fun env -> flag (c.Eval env)
        | _ -> fail e.Pos ("a condition is BOOL, not " + typeName c)

    let private sequence (stmts: (Env -> int)[]) : Env -> int =
        match stmts.Length with
        | 0 -> fun _ -> Next
        | 1 -> stmts.[0]
        | _ ->
            fun env ->
                let mutable i = 0
                let mutable flow = Next
                while flow = Next && i < stmts.Length do
                    flow <- stmts.[i] env
                    i <- i + 1
                flow

    /// Every statement of a list compiled, the ones with a mistake left out (the mistake is noted), so that all the mistakes of a block are found in one go.
    let rec private compileBlock (sc: Scope) (problems: ResizeArray<Diagnostic>) (stmts: Stmt list) : Env -> int =
        let compiled = ResizeArray<Env -> int>()
        for s in stmts do
            try compiled.Add(compileStmt sc problems s)
            with CompileError d -> problems.Add d
        sequence (compiled.ToArray())

    and private compileStmt (sc: Scope) (problems: ResizeArray<Diagnostic>) (s: Stmt) : Env -> int =
        let body (stmts: Stmt list) : Env -> int = compileBlock sc problems stmts
        match s.Kind with
        | SEmpty -> fun _ -> Next
        | SAssign (target, value) ->
            let t = compileRef sc target
            if not t.Writable then fail target.Pos "this variable cannot be assigned to (a constant, or an output of a function block)"
            let v = coerce value.Pos (compileExpr sc value) t.RefTy
            fun env ->
                t.Set env (v env)
                Next
        | SCall (target, args) -> compileStatementCall sc s.Pos target args
        | SIf (branches, otherwise) ->
            let conds = branches |> List.map (fun (c, _) -> condition sc c) |> Array.ofList
            let bodies = branches |> List.map (fun (_, b) -> body b) |> Array.ofList
            let rest = body otherwise
            fun env ->
                let mutable i = 0
                let mutable taken = -1
                while taken < 0 && i < conds.Length do
                    if conds.[i] env then taken <- i
                    i <- i + 1
                if taken >= 0 then bodies.[taken] env else rest env
        | SCase (subject, branches, otherwise) ->
            let c = compileExpr sc subject
            let members = match c.Ty with TyEnum (_, ms) -> ms | TyInt _ -> [||] | _ -> fail subject.Pos ("CASE needs an integer or an enumeration, not " + typeName c)
            let label (e: Expr) : int64 =
                // inside a CASE over an enumeration a bare member name means that enumeration's member
                let fromEnum =
                    match e.Kind with
                    | EVar n -> members |> Array.tryFind (fun (m, _) -> Names.fold m = Names.fold n) |> Option.map snd
                    | _ -> None
                match fromEnum with
                | Some n -> n
                | None ->
                    match (compileExpr sc e).Const with
                    | Some (VInt n) -> n
                    | _ -> fail e.Pos "a CASE label is a constant"
            let ranges =
                branches
                |> List.mapi (fun i (labels, _) ->
                    labels
                    |> List.map (fun l ->
                        match l with
                        | CaseValue v -> let n = label v in n, n, i
                        | CaseRange (a, b) -> label a, label b, i))
                |> List.concat
                |> Array.ofList
            let bodies = branches |> List.map (fun (_, b) -> body b) |> Array.ofList
            let rest = body otherwise
            fun env ->
                let n = Numeric.toI (c.Eval env)
                let mutable found = -1
                let mutable k = 0
                while found < 0 && k < ranges.Length do
                    let lo, hi, i = ranges.[k]
                    if n >= lo && n <= hi then found <- i
                    k <- k + 1
                if found >= 0 then bodies.[found] env else rest env
        | SFor (name, first, last, by, stmts) ->
            let var = compileRef sc { Pos = s.Pos; Kind = EVar name }
            let it = match var.RefTy with TyInt it -> it | _ -> fail s.Pos ("the counter of a FOR is an integer, '" + name + "' is " + Ty.name var.RefTy)
            if not var.Writable then fail s.Pos ("'" + name + "' cannot be assigned to")
            let number (e: Expr) : Env -> int64 =
                let c = compileExpr sc e
                match c.Ty with
                | TyInt _ -> fun env -> Numeric.toI (c.Eval env)
                | _ -> fail e.Pos ("FOR counts in integers, not " + typeName c)
            let firstV, lastV = number first, number last
            let byV = match by with Some e -> number e | None -> fun _ -> 1L
            sc.Loops <- sc.Loops + 1
            let inner = body stmts
            sc.Loops <- sc.Loops - 1
            fun env ->
                let step = byV env
                if step = 0L then raise (PlcFault "a FOR with step 0 never ends")
                let stop = lastV env
                let mutable i = firstV env
                let mutable flow = Next
                while flow = Next && (if step > 0L then i <= stop else i >= stop) do
                    tick env.Ctx
                    var.Set env (VInt(Value.wrap it i))
                    let f = inner env
                    if f = Leave then flow <- Leave
                    elif f = Back then flow <- Back
                    i <- i + step
                if flow = Back then Back else Next
        | SWhile (cond, stmts) ->
            let test = condition sc cond
            sc.Loops <- sc.Loops + 1
            let inner = body stmts
            sc.Loops <- sc.Loops - 1
            fun env ->
                let mutable flow = Next
                while flow = Next && test env do
                    tick env.Ctx
                    let f = inner env
                    if f = Leave then flow <- Leave
                    elif f = Back then flow <- Back
                if flow = Back then Back else Next
        | SRepeat (stmts, cond) ->
            let test = condition sc cond
            sc.Loops <- sc.Loops + 1
            let inner = body stmts
            sc.Loops <- sc.Loops - 1
            fun env ->
                let mutable flow = Next
                let mutable go = true
                while go do
                    tick env.Ctx
                    let f = inner env
                    if f = Leave then
                        flow <- Leave
                        go <- false
                    elif f = Back then
                        flow <- Back
                        go <- false
                    elif test env then go <- false
                if flow = Back then Back else Next
        | SExit ->
            if sc.Loops = 0 then fail s.Pos "EXIT is only inside a loop"
            fun _ -> Leave
        | SContinue ->
            if sc.Loops = 0 then fail s.Pos "CONTINUE is only inside a loop"
            fun _ -> Again
        | SReturn -> fun _ -> Back

    /// `name(args);`: a function block instance runs, or a function is called and its result dropped.
    and private compileStatementCall (sc: Scope) (pos: Pos) (target: Expr) (args: Arg list) : Env -> int =
        let asFunction =
            match target.Kind with
            | EVar n when (lookupVar sc n).IsNone ->
                match sc.Blocks.TryGetValue(Names.fold n) with
                | true, b when b.Ret.IsSome -> Some n
                | _ -> None
            | _ -> None
        match asFunction with
        | Some n ->
            let c = compileCall sc pos n args
            fun env ->
                c.Eval env |> ignore
                Next
        | None ->
            let r = compileRef sc target
            match r.RefTy with
            | TyBlock blk ->
                let ins, outs = bindArgs sc pos blk args
                fun env ->
                    match r.Get env with
                    | VRec inst ->
                        let given = ins |> Array.map (fun (i, f) -> i, f env)
                        for i, v in given do inst.[i] <- v
                        tick env.Ctx
                        blk.Run env.Ctx inst
                        for i, set in outs do set env inst.[i]
                        Next
                    | _ -> raise (PlcFault "a function block is missing")
            | t -> fail pos (Ty.name t + " is not a function block and not a function")

    // ── the project ──

    let private isScalar (t: Ty) : bool = match t with TyBool | TyInt _ | TyReal _ | TyTime | TyStr _ | TyEnum _ -> true | _ -> false

    /// A type of the TYPE section.  Members of an enumeration are known by their bare names too, unless two enumerations share one.
    let private declareType (sc: Scope) (pos: Pos, def: TypeDef) : unit =
        let name = match def with DStruct (n, _) | DEnum (n, _) | DAlias (n, _) -> n
        let key = Names.fold name
        if sc.Types.ContainsKey key then fail pos ("the type '" + name + "' is declared twice")
        match def with
        | DAlias (_, tr) -> sc.Types.[key] <- resolveType sc pos tr
        | DEnum (_, members) ->
            if members.IsEmpty then fail pos ("the enumeration '" + name + "' has no members")
            let ms = ResizeArray<string * int64>()
            let mutable next = 0L
            for m, v in members do
                let value =
                    match v with
                    | Some e ->
                        match (compileExpr sc e).Const with
                        | Some (VInt k) -> k
                        | _ -> fail e.Pos "the value of an enumeration member is a constant integer"
                    | None -> next
                if ms.Exists(fun (x, _) -> Names.fold x = Names.fold m) then fail pos ("'" + m + "' is in '" + name + "' twice")
                ms.Add((m, value))
                next <- value + 1L
            let ty = TyEnum(name, ms.ToArray())
            sc.Types.[key] <- ty
            for m, value in ms do
                let k = Names.fold m
                if not (sc.Enums.ContainsKey k) then sc.Enums.[k] <- ResizeArray<Ty * int64>()
                sc.Enums.[k].Add((ty, value))
        | DStruct (_, fields) ->
            if fields.IsEmpty then fail pos ("the structure '" + name + "' has no members")
            let fs =
                fields
                |> List.map (fun (fname, tr, init) ->
                    let ty = resolveType sc pos tr
                    ({ Name = fname; Ty = ty; Init = (match init with Some e -> compileInit sc ty e | None -> fun () -> Value.defaultOf ty) } : Field))
                |> Array.ofList
            sc.Types.[key] <- TyStruct(name, fs)

    /// A type may use one that is declared further down: go through the list until nothing new is resolved, and report what is left.
    let private declareTypes (sc: Scope) (problems: ResizeArray<Diagnostic>) (defs: (Pos * TypeDef) list) : unit =
        let mutable pending = defs
        let mutable progress = true
        while progress && not pending.IsEmpty do
            progress <- false
            let still = ResizeArray<Pos * TypeDef>()
            for d in pending do
                try
                    declareType sc d
                    progress <- true
                with CompileError _ -> still.Add d
            pending <- List.ofSeq still
        for d in pending do
            try declareType sc d
            with CompileError e -> problems.Add e

    /// The address of a variable of the process image: %IX0.0 is a bit, %IW4 a 16-bit word, %QD8 a 32-bit double word.
    let private checkAddress (pos: Pos) (addr: string) (ty: Ty) : char =
        let a = Names.fold addr
        if a.Length < 4 || a.[0] <> '%' || (a.[1] <> 'I' && a.[1] <> 'Q' && a.[1] <> 'M') then fail pos ("'" + addr + "' is not an address (%IX0.0, %QW4, %MD8)")
        let ok =
            match a.[2], ty with
            | 'X', TyBool -> true
            | 'B', TyInt it -> it.Bits = 8
            | 'W', TyInt it -> it.Bits = 16
            | 'D', TyInt it -> it.Bits = 32
            | 'D', TyReal false -> true
            | 'L', TyInt it -> it.Bits = 64
            | 'L', TyReal true -> true
            | _ -> false
        if not ok then
            fail pos ("the address " + addr + " holds " + (match a.[2] with 'X' -> "a BOOL" | 'B' -> "8 bits" | 'W' -> "16 bits" | 'D' -> "32 bits (DINT, UDINT, DWORD, REAL)" | _ -> "64 bits") + ", not " + Ty.name ty)
        a.[1]

    /// A type whose slots hold a block (directly or in an array or structure) that holds it again would never end when it is made.
    let rec private holds (target: Block) (seen: HashSet<string>) (ty: Ty) : bool =
        match ty with
        | TyBlock b -> b.Name = target.Name || (seen.Add b.Name && b.Slots |> Array.exists (fun s -> holds target seen s.Ty))
        | TyArray (_, e) -> holds target seen e
        | TyStruct (_, fs) -> fs |> Array.exists (fun f -> holds target seen f.Ty)
        | _ -> false

    /// A project of the text's tree: types, the blocks (their variables first, so that they can use each other, then their initial values, then their bodies),
    /// the global variables with their addresses, the tasks and the programs they run.  All the mistakes are collected; there is no program when there is one.
    let compile (src: Source) : Result<Program, Diagnostic list> =
        let problems = ResizeArray<Diagnostic>()
        let note (f: unit -> unit) : unit =
            try f ()
            with CompileError d -> problems.Add d
        let sc =
            { Types = Dictionary<string, Ty>()
              Globals = Dictionary<string, Var>()
              Enums = Dictionary<string, ResizeArray<Ty * int64>>()
              Blocks = Dictionary<string, Block>()
              Programs = HashSet<string>()
              Locals = Dictionary<string, Var>()
              Loops = 0 }
        for name, ty in Ty.elementary do sc.Types.[name] <- ty
        for b in StdLib.blocks do sc.Blocks.[Names.fold b.Name] <- b

        // the blocks exist before anything uses them
        let declared = HashSet<string>()
        let shells = ResizeArray<Pou * Block>()
        for p in src.Pous do
            let key = Names.fold p.Name
            if not (declared.Add key) then problems.Add { Pos = p.Pos; Message = "'" + p.Name + "' is declared twice" }
            else
                let blk : Block = { Name = p.Name; Ret = None; Slots = [||]; Run = fun _ _ -> () }
                sc.Blocks.[key] <- blk
                if p.Kind = PProgram then sc.Programs.Add key |> ignore
                shells.Add((p, blk))

        declareTypes sc problems src.Types

        // the variables of every block: their names, types and kinds
        let layouts = Dictionary<string, Dictionary<string, Var> * ResizeArray<VarDecl * int>>()
        for p, blk in shells do
            let locals = Dictionary<string, Var>()
            let slots = ResizeArray<Slot>()
            let decls = ResizeArray<VarDecl * int>()
            note (fun () ->
                match p.Kind with
                | PFunction ret ->
                    let rt = resolveType sc p.Pos ret
                    blk.Ret <- Some rt
                    slots.Add(Value.slot p.Name rt VLocal)
                    locals.[Names.fold p.Name] <- { At = 0; VarTy = rt; Mode = VLocal; VarConst = None; Locked = false; IsGlobal = false }
                | _ -> ())
            for v in p.Vars do
                note (fun () ->
                    let key = Names.fold v.Name
                    if locals.ContainsKey key then fail v.Pos ("'" + v.Name + "' is declared twice in " + p.Name)
                    if v.At.IsSome then fail v.Pos "an address (AT) is for global variables"
                    if v.Kind = VGlobal then fail v.Pos "VAR_GLOBAL is outside of the blocks"
                    let ty = resolveType sc v.Pos v.Type
                    slots.Add { Name = v.Name; Ty = ty; Kind = v.Kind; Retain = v.Retain; Init = fun () -> Value.defaultOf ty }
                    locals.[key] <- { At = slots.Count - 1; VarTy = ty; Mode = v.Kind; VarConst = None; Locked = v.Constant; IsGlobal = false }
                    decls.Add((v, slots.Count - 1)))
            blk.Slots <- slots.ToArray()
            layouts.[Names.fold p.Name] <- (locals, decls)
        for p, blk in shells do
            if blk.Slots |> Array.exists (fun s -> holds blk (HashSet<string>()) s.Ty) then
                problems.Add { Pos = p.Pos; Message = p.Name + " contains itself, so it could never be made" }

        // the global variables
        let gslots = ResizeArray<Slot>()
        let bindings = ResizeArray<Binding>()
        let addresses = HashSet<string>()
        for v in src.Globals do
            note (fun () ->
                let key = Names.fold v.Name
                if sc.Globals.ContainsKey key then fail v.Pos ("the global '" + v.Name + "' is declared twice")
                let ty = resolveType sc v.Pos v.Type
                let init =
                    match v.Init with
                    | Some e -> compileInit sc ty e
                    | None ->
                        if v.Constant then fail v.Pos ("the constant '" + v.Name + "' needs a value")
                        fun () -> Value.defaultOf ty
                let var = { At = gslots.Count; VarTy = ty; Mode = VGlobal; VarConst = (if v.Constant && isScalar ty then Some(init ()) else None); Locked = v.Constant; IsGlobal = true }
                match v.At with
                | Some addr ->
                    let area = checkAddress v.Pos addr ty
                    let folded = Names.fold addr
                    if area <> 'M' then
                        if not (addresses.Add folded) then fail v.Pos ("the address " + addr + " is used twice")
                        bindings.Add { Address = folded; Slot = gslots.Count; Ty = ty; Input = (area = 'I') }
                | None -> ()
                gslots.Add { Name = v.Name; Ty = ty; Kind = VGlobal; Retain = v.Retain; Init = init }
                sc.Globals.[key] <- var)

        // the initial values of the variables of the blocks, then the bodies
        for p, blk in shells do
            let locals, decls = layouts.[Names.fold p.Name]
            let scope = { sc with Locals = locals; Loops = 0 }
            let slots = Array.copy blk.Slots
            for v, i in decls do
                note (fun () ->
                    match v.Init with
                    | Some e ->
                        let init = compileInit scope slots.[i].Ty e
                        slots.[i] <- { slots.[i] with Init = init }
                        if v.Constant && isScalar slots.[i].Ty then locals.[Names.fold v.Name] <- { locals.[Names.fold v.Name] with VarConst = Some(init ()) }
                    | None -> if v.Constant then fail v.Pos ("the constant '" + v.Name + "' needs a value"))
            blk.Slots <- slots
        for p, blk in shells do
            let locals, _ = layouts.[Names.fold p.Name]
            let scope = { sc with Locals = locals; Loops = 0 }
            let body = compileBlock scope problems p.Body
            let temps = blk.Slots |> Array.mapi (fun i s -> i, s) |> Array.filter (fun (_, s) -> s.Kind = VTemp) |> Array.map fst
            blk.Run <-
                fun ctx frame ->
                    // VAR_TEMP starts afresh with every run
                    for i in temps do frame.[i] <- blk.Slots.[i].Init()
                    body { Frame = frame; Ctx = ctx } |> ignore

        // the tasks, and the programs they run
        let constantOf (e: Expr) : Value =
            match (compileExpr sc e).Const with
            | Some v -> v
            | None -> fail e.Pos "this is a constant"
        let tasks = ResizeArray<TaskDef>()
        for t in src.Tasks do
            note (fun () ->
                if tasks.Exists(fun x -> Names.fold x.Name = Names.fold t.Name) then fail t.Pos ("the task '" + t.Name + "' is declared twice")
                let interval =
                    match t.Interval with
                    | Some e ->
                        match constantOf e with
                        | VTime ms when ms > 0L -> ms
                        | _ -> fail e.Pos "INTERVAL is a duration above zero, like T#20ms"
                    | None -> 100L
                let priority =
                    match t.Priority with
                    | Some e ->
                        match constantOf e with
                        | VInt n -> int n
                        | _ -> fail e.Pos "PRIORITY is an integer"
                    | None -> 10
                tasks.Add { Name = t.Name; IntervalMs = interval; Priority = priority })
        let instances = ResizeArray<InstanceDef>()
        if src.Tasks.IsEmpty && src.Instances.IsEmpty then
            // no configuration: every program runs in one task of 100 ms
            let programs = shells |> Seq.filter (fun (p, _) -> p.Kind = PProgram) |> Seq.toArray
            if programs.Length > 0 then
                tasks.Add { Name = "Default"; IntervalMs = 100L; Priority = 10 }
                for _, blk in programs do instances.Add { Name = blk.Name; Block = blk; Task = "Default" }
        else
            for i in src.Instances do
                note (fun () ->
                    if instances.Exists(fun x -> Names.fold x.Name = Names.fold i.Name) then fail i.Pos ("the program instance '" + i.Name + "' is declared twice")
                    let blk =
                        match sc.Blocks.TryGetValue(Names.fold i.Program) with
                        | true, b when sc.Programs.Contains(Names.fold i.Program) -> b
                        | _ -> fail i.Pos ("'" + i.Program + "' is not a program")
                    match i.Task with
                    | Some tn ->
                        if not (tasks.Exists(fun x -> Names.fold x.Name = Names.fold tn)) then fail i.Pos ("the task '" + tn + "' is not declared")
                        instances.Add { Name = i.Name; Block = blk; Task = tn }
                    | None -> fail i.Pos ("the program '" + i.Name + "' needs a task: PROGRAM " + i.Name + " WITH Task : " + i.Program + ";"))

        if problems.Count > 0 then
            Error(problems |> Seq.sortBy (fun d -> d.Pos.Line * 100000 + d.Pos.Col) |> Seq.toList)
        else
            Ok
                { Globals = gslots.ToArray()
                  Blocks = shells |> Seq.map snd |> Seq.toArray
                  Tasks = tasks.ToArray()
                  Instances = instances.ToArray()
                  Bindings = bindings.ToArray() }

    /// From the text of a project: read, check and compile it.  Every mistake comes back with its line and column; while there is a mistake of syntax the meaning is not looked at
    /// (its mistakes would only be echoes).
    let ofText (text: string) : Result<Program, Diagnostic list> =
        let tokens, lexical = Lexer.tokenize text
        let source, syntax = Parser.parse tokens
        match lexical @ syntax with
        | [] -> compile source
        | problems -> Error(problems |> List.sortBy (fun d -> d.Pos.Line * 100000 + d.Pos.Col))
