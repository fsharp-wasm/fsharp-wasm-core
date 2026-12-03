namespace FSharp.Wasm.Plc

open System
open System.Collections.Generic

/// A fault of the running program: an index out of range, a division by zero, the watchdog.  The task that raised it stops; what follows is the controller's decision.
exception PlcFault of string

/// What a variable holds while the program runs.  An integer of any width is a `VInt` (the declared type says where it wraps), an enumeration is its number,
/// an array is a flat `VArr` (row-major), a structure and an instance of a function block are a `VRec` of their slots.
type Value =
    | VBool of bool
    | VInt of int64
    | VReal of float
    | VTime of int64
    | VStr of string
    | VArr of Value[]
    | VRec of Value[]

/// A fixed-width integer; `Bit` is for BYTE, WORD, DWORD and LWORD, which take the bit operations and no arithmetic with INT.
type IntType = { Name: string; Bits: int; Signed: bool; Bit: bool }

/// The state a scan sees: the clock (milliseconds, set by the host so that a run is repeatable), the steps left before the watchdog speaks, and the global variables.
type Ctx =
    { mutable Now: int64
      mutable Budget: int
      mutable Globals: Value[] }

[<NoEquality; NoComparison>]
type Ty =
    | TyBool
    | TyInt of IntType
    /// true: LREAL.  Both are a double here; REAL does not round to single precision.
    | TyReal of bool
    | TyTime
    /// STRING(n): the longest text it keeps
    | TyStr of int
    | TyArray of (int64 * int64) list * Ty
    | TyStruct of string * Field[]
    | TyEnum of string * (string * int64)[]
    | TyBlock of Block

and [<NoEquality; NoComparison>] Field = { Name: string; Ty: Ty; Init: unit -> Value }

and [<NoEquality; NoComparison>] Slot =
    { Name: string
      Ty: Ty
      Kind: VarKind
      Retain: bool
      /// a fresh initial value; called for every instance and every call
      Init: unit -> Value }

/// A program, a function block or a function, compiled.  The slots are its variables in the order of declaration; a function has its result in slot 0.
/// `Run` takes the slots of the instance (a function: of the call) and does one execution of the body.
and [<NoEquality; NoComparison>] Block =
    { Name: string
      mutable Ret: Ty option
      mutable Slots: Slot[]
      mutable Run: Ctx -> Value[] -> unit }

module Names =
    /// IEC 61131-3 names are case-insensitive.  Folded by hand: the ASCII letters are all a name has.
    let fold (s: string) : string =
        let cs = s.ToCharArray()
        for i in 0 .. cs.Length - 1 do
            if cs.[i] >= 'a' && cs.[i] <= 'z' then cs.[i] <- char (int cs.[i] - 32)
        String(cs)

module Ty =
    let private int' (name: string) (bits: int) (signed: bool) (bit: bool) : Ty = TyInt { Name = name; Bits = bits; Signed = signed; Bit = bit }

    let SINT = int' "SINT" 8 true false
    let INT = int' "INT" 16 true false
    let DINT = int' "DINT" 32 true false
    let LINT = int' "LINT" 64 true false
    let USINT = int' "USINT" 8 false false
    let UINT = int' "UINT" 16 false false
    let UDINT = int' "UDINT" 32 false false
    let ULINT = int' "ULINT" 64 false false
    let BYTE = int' "BYTE" 8 false true
    let WORD = int' "WORD" 16 false true
    let DWORD = int' "DWORD" 32 false true
    let LWORD = int' "LWORD" 64 false true
    let REAL = TyReal false
    let LREAL = TyReal true
    /// STRING without a length is 80 characters
    let STRING = TyStr 80

    /// The names every program knows.
    let elementary : (string * Ty)[] =
        [| "BOOL", TyBool; "SINT", SINT; "INT", INT; "DINT", DINT; "LINT", LINT
           "USINT", USINT; "UINT", UINT; "UDINT", UDINT; "ULINT", ULINT
           "BYTE", BYTE; "WORD", WORD; "DWORD", DWORD; "LWORD", LWORD
           "REAL", REAL; "LREAL", LREAL; "TIME", TyTime; "STRING", STRING |]

    let rec name (t: Ty) : string =
        match t with
        | TyBool -> "BOOL"
        | TyInt i -> i.Name
        | TyReal false -> "REAL"
        | TyReal true -> "LREAL"
        | TyTime -> "TIME"
        | TyStr n -> if n = 80 then "STRING" else "STRING(" + string n + ")"
        | TyArray (dims, e) ->
            "ARRAY[" + String.Join(",", dims |> List.map (fun (lo, hi) -> string lo + ".." + string hi)) + "] OF " + name e
        | TyStruct (n, _) -> n
        | TyEnum (n, _) -> n
        | TyBlock b -> b.Name

    let rec same (a: Ty) (b: Ty) : bool =
        match a, b with
        | TyBool, TyBool | TyTime, TyTime -> true
        | TyInt x, TyInt y -> x.Name = y.Name
        | TyReal x, TyReal y -> x = y
        | TyStr _, TyStr _ -> true
        | TyArray (d1, e1), TyArray (d2, e2) -> d1 = d2 && same e1 e2
        | TyStruct (x, _), TyStruct (y, _) -> x = y
        | TyEnum (x, _), TyEnum (y, _) -> x = y
        | TyBlock x, TyBlock y -> x.Name = y.Name
        | _ -> false

    let isReal (t: Ty) : bool = match t with TyReal _ -> true | _ -> false
    let isNumeric (t: Ty) : bool = match t with TyInt _ | TyReal _ -> true | _ -> false

    /// The number of elements an array of these bounds holds.
    let count (dims: (int64 * int64) list) : int = dims |> List.fold (fun n (lo, hi) -> n * int (hi - lo + 1L)) 1

module Value =
    /// Where an integer of this type wraps (two's complement), the way a fixed-width register does.
    let wrap (t: IntType) (v: int64) : int64 =
        if t.Bits >= 64 then v
        else
            let m = (1L <<< t.Bits) - 1L
            let u = v &&& m
            if t.Signed && u >= (1L <<< (t.Bits - 1)) then u - (1L <<< t.Bits) else u

    /// An assignment of an array or a structure is a copy, never a second name for the same cells.
    let rec copy (v: Value) : Value =
        match v with
        | VArr a -> VArr(Array.map copy a)
        | VRec a -> VRec(Array.map copy a)
        | _ -> v

    let rec defaultOf (t: Ty) : Value =
        match t with
        | TyBool -> VBool false
        | TyInt _ -> VInt 0L
        | TyReal _ -> VReal 0.0
        | TyTime -> VTime 0L
        | TyStr _ -> VStr ""
        | TyArray (dims, e) -> VArr(Array.init (Ty.count dims) (fun _ -> defaultOf e))
        | TyStruct (_, fields) -> VRec(fields |> Array.map (fun f -> f.Init()))
        // the first member of an enumeration is its default (IEC 61131-3)
        | TyEnum (_, ms) -> VInt(snd ms.[0])
        | TyBlock b -> instantiate b

    /// The instance of a block: one fresh value per slot.
    and instantiate (b: Block) : Value = VRec(b.Slots |> Array.map (fun s -> s.Init()))

    let slot (name: string) (ty: Ty) (kind: VarKind) : Slot = { Name = name; Ty = ty; Kind = kind; Retain = false; Init = fun () -> defaultOf ty }

    let slotWith (name: string) (ty: Ty) (kind: VarKind) (init: Value) : Slot = { slot name ty kind with Init = fun () -> init }

    let showTime (ms: int64) : string =
        if ms = 0L then "T#0ms"
        else
            let a = if ms < 0L then -ms else ms
            let part (n: int64) (unit: string) : string = if n = 0L then "" else string n + unit
            "T#"
            + (if ms < 0L then "-" else "")
            + part (a / 86400000L) "d"
            + part ((a / 3600000L) % 24L) "h"
            + part ((a / 60000L) % 60L) "m"
            + part ((a / 1000L) % 60L) "s"
            + part (a % 1000L) "ms"

    /// How a value reads on a screen: what the type knows (the name of an enumeration member), what IEC writes (TRUE, T#1s500ms).
    let rec show (ty: Ty) (v: Value) : string =
        match ty, v with
        | _, VBool b -> if b then "TRUE" else "FALSE"
        | TyEnum (_, ms), VInt n ->
            match ms |> Array.tryFind (fun (_, x) -> x = n) with
            | Some (m, _) -> m
            | None -> string n
        | _, VInt n -> string n
        | _, VReal x -> string x
        | _, VTime ms -> showTime ms
        | _, VStr s -> s
        | TyArray (_, e), VArr a -> "[" + String.Join(", ", a |> Array.map (show e)) + "]"
        | TyStruct (_, fs), VRec a -> "(" + String.Join(", ", Array.map2 (fun (f: Field) x -> f.Name + " := " + show f.Ty x) fs a) + ")"
        | TyBlock b, VRec a -> b.Name
        | _ -> "?"

    /// A value typed by a person (a variable written from the screen): the elementary types, an enumeration member or number.  None when the text is not a value of the type.
    let parse (ty: Ty) (text: string) : Value option =
        let t = text.Trim()
        match ty with
        | TyBool ->
            match Names.fold t with
            | "TRUE" | "1" -> Some(VBool true)
            | "FALSE" | "0" -> Some(VBool false)
            | _ -> None
        | TyInt it ->
            let toks, problems = Lexer.tokenize t
            match toks with
            | [| a; e |] when problems.IsEmpty && a.Kind = TInt && e.Kind = TEof -> Some(VInt(wrap it a.Int))
            | [| m; a; e |] when problems.IsEmpty && m.Kind = TOp && m.Text = "-" && a.Kind = TInt && e.Kind = TEof -> Some(VInt(wrap it (-a.Int)))
            | _ -> None
        | TyReal _ ->
            match FSharp.Wasm.Data.Numbers.parseFloat t with
            | Some x -> Some(VReal x)
            | None -> None
        | TyTime ->
            let toks, problems = Lexer.tokenize t
            match toks with
            | [| a; e |] when problems.IsEmpty && a.Kind = TTimeLit && e.Kind = TEof -> Some(VTime a.Int)
            | _ -> None
        | TyStr n -> Some(VStr(if text.Length > n then text.Substring(0, n) else text))
        | TyEnum (_, ms) ->
            match ms |> Array.tryFind (fun (m, _) -> Names.fold m = Names.fold t) with
            | Some (_, n) -> Some(VInt n)
            | None ->
                match FSharp.Wasm.Data.Numbers.parseInt t with
                | Some n when ms |> Array.exists (fun (_, x) -> x = int64 n) -> Some(VInt(int64 n))
                | _ -> None
        | _ -> None

    /// Does this value belong to this type?  The check at the edge of the program, where the host hands a value in.
    let fits (ty: Ty) (v: Value) : bool =
        match ty, v with
        | TyBool, VBool _ | TyReal _, VReal _ | TyTime, VTime _ | TyStr _, VStr _ -> true
        | TyInt it, VInt n -> wrap it n = n
        | TyEnum (_, ms), VInt n -> ms |> Array.exists (fun (_, x) -> x = n)
        | _ -> false
