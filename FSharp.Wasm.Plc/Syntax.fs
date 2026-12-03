namespace FSharp.Wasm.Plc

/// Where in the text something is, from 1.
type Pos = { Line: int; Col: int }

/// What is wrong, and where.  The same shape for the lexer, the parser and the checker, so that an editor underlines them alike.
type Diagnostic = { Pos: Pos; Message: string }

// ── the text of a program ──

/// A type as it is written: a name (`INT`, `Motor`), an array with its bounds, a string with its length.
type TypeRef =
    | TName of string
    | TArray of (int64 * int64) list * TypeRef
    | TStringN of int

type Lit =
    | LBool of bool
    | LInt of int64
    /// a literal with a type in front of it: `INT#5`, `REAL#1`
    | LTyped of string * Lit
    | LReal of float
    /// milliseconds
    | LTime of int64
    | LStr of string

type Expr = { Pos: Pos; Kind: ExprKind }

and ExprKind =
    | ELit of Lit
    | EVar of string
    | EMember of Expr * string
    | EIndex of Expr * Expr list
    /// `f(a, b := c)`: a function, or the call of a function block as an expression is not allowed
    | ECall of string * Arg list
    | EUnary of string * Expr
    | EBinary of string * Expr * Expr
    /// the initial value of an array: `[1, 2, 3]`
    | EArrayInit of Expr list
    /// the initial value of a structure: `(a := 1, b := TRUE)`
    | EStructInit of (string * Expr) list

/// An argument of a call: by position or by name (`PT := T#5s`), and an output that is assigned to a variable (`Q => ready`).
and Arg = { Name: string option; Value: Expr; IsOutput: bool }

type Stmt = { Pos: Pos; Kind: StmtKind }

and StmtKind =
    | SAssign of Expr * Expr
    /// the call of a function block instance (`timer(IN := x)`) or a function whose result is not used
    | SCall of Expr * Arg list
    | SIf of (Expr * Stmt list) list * Stmt list
    | SCase of Expr * (CaseLabel list * Stmt list) list * Stmt list
    | SFor of string * Expr * Expr * Expr option * Stmt list
    | SWhile of Expr * Stmt list
    | SRepeat of Stmt list * Expr
    | SExit
    | SContinue
    | SReturn
    | SEmpty

and CaseLabel =
    | CaseValue of Expr
    | CaseRange of Expr * Expr

type VarKind =
    | VInput
    | VOutput
    | VInOut
    | VLocal
    | VGlobal
    | VTemp

type VarDecl =
    { Pos: Pos
      Name: string
      Type: TypeRef
      Init: Expr option
      Kind: VarKind
      Constant: bool
      Retain: bool
      /// the direct address of the process image: `%IX0.0`, `%QW2`
      At: string option }

type PouKind =
    | PProgram
    | PFunctionBlock
    /// a function, and the type of its result
    | PFunction of TypeRef

type Pou =
    { Pos: Pos
      Name: string
      Kind: PouKind
      Vars: VarDecl list
      Body: Stmt list }

type TypeDef =
    | DStruct of name: string * fields: (string * TypeRef * Expr option) list
    | DEnum of name: string * members: (string * Expr option) list
    | DAlias of name: string * TypeRef

type TaskDecl = { Pos: Pos; Name: string; Interval: Expr option; Priority: Expr option }

/// `PROGRAM Instance WITH Task : Program`
type InstanceDecl = { Pos: Pos; Name: string; Task: string option; Program: string }

type Source =
    { Types: (Pos * TypeDef) list
      Pous: Pou list
      Globals: VarDecl list
      Tasks: TaskDecl list
      Instances: InstanceDecl list }
