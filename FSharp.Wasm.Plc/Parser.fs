namespace FSharp.Wasm.Plc

open System

/// A mistake in the text that stops the statement or the declaration it is in; the parser notes it and reads on after the next `;`.
exception ParseFailure of Diagnostic

module Parser =

    type private State =
        { Tokens: Token[]
          mutable Index: int
          Problems: ResizeArray<Diagnostic> }

    let private cur (st: State) : Token = st.Tokens.[min st.Index (st.Tokens.Length - 1)]
    let private ahead (st: State) (k: int) : Token = st.Tokens.[min (st.Index + k) (st.Tokens.Length - 1)]
    let private advance (st: State) : unit = if st.Index < st.Tokens.Length - 1 then st.Index <- st.Index + 1

    let private describe (t: Token) : string =
        match t.Kind with
        | TEof -> "the end of the text"
        | TStr -> "a string"
        | TTimeLit -> "a duration"
        | _ -> "'" + t.Text + "'"

    let private failAt (pos: Pos) (msg: string) : 'a = raise (ParseFailure { Pos = pos; Message = msg })

    let private isOp (st: State) (text: string) : bool = (cur st).Kind = TOp && (cur st).Text = text
    let private isKw (st: State) (text: string) : bool = (cur st).Kind = TKeyword && (cur st).Text = text
    let private isAheadOp (st: State) (k: int) (text: string) : bool = (ahead st k).Kind = TOp && (ahead st k).Text = text

    let private expectOp (st: State) (text: string) : Pos =
        let t = cur st
        if t.Kind = TOp && t.Text = text then
            advance st
            t.Pos
        else failAt t.Pos ("expected '" + text + "' but found " + describe t)

    let private expectKw (st: State) (text: string) : Pos =
        let t = cur st
        if t.Kind = TKeyword && t.Text = text then
            advance st
            t.Pos
        else failAt t.Pos ("expected " + text + " but found " + describe t)

    let private acceptOp (st: State) (text: string) : bool =
        if isOp st text then
            advance st
            true
        else false

    let private acceptKw (st: State) (text: string) : bool =
        if isKw st text then
            advance st
            true
        else false

    let private ident (st: State) : string * Pos =
        let t = cur st
        if t.Kind = TIdent then
            advance st
            t.Text, t.Pos
        else failAt t.Pos ("expected a name but found " + describe t)

    // ── expressions ──

    let private mk (pos: Pos) (kind: ExprKind) : Expr = { Pos = pos; Kind = kind }

    let rec private parseExpr (st: State) : Expr = parseOr st

    and private parseOr (st: State) : Expr =
        let mutable left = parseXor st
        while isKw st "OR" do
            let pos = (cur st).Pos
            advance st
            left <- mk pos (EBinary("OR", left, parseXor st))
        left

    and private parseXor (st: State) : Expr =
        let mutable left = parseAnd st
        while isKw st "XOR" do
            let pos = (cur st).Pos
            advance st
            left <- mk pos (EBinary("XOR", left, parseAnd st))
        left

    and private parseAnd (st: State) : Expr =
        let mutable left = parseEquality st
        while isKw st "AND" || isOp st "&" do
            let pos = (cur st).Pos
            advance st
            left <- mk pos (EBinary("AND", left, parseEquality st))
        left

    and private parseEquality (st: State) : Expr =
        let mutable left = parseRelation st
        while isOp st "=" || isOp st "<>" do
            let t = cur st
            advance st
            left <- mk t.Pos (EBinary(t.Text, left, parseRelation st))
        left

    and private parseRelation (st: State) : Expr =
        let mutable left = parseAdditive st
        while isOp st "<" || isOp st ">" || isOp st "<=" || isOp st ">=" do
            let t = cur st
            advance st
            left <- mk t.Pos (EBinary(t.Text, left, parseAdditive st))
        left

    and private parseAdditive (st: State) : Expr =
        let mutable left = parseMultiplicative st
        while isOp st "+" || isOp st "-" do
            let t = cur st
            advance st
            left <- mk t.Pos (EBinary(t.Text, left, parseMultiplicative st))
        left

    and private parseMultiplicative (st: State) : Expr =
        let mutable left = parseUnary st
        while isOp st "*" || isOp st "/" || isKw st "MOD" do
            let t = cur st
            advance st
            left <- mk t.Pos (EBinary(t.Text, left, parseUnary st))
        left

    /// `-` and NOT bind weaker than `**` and tighter than `*`
    and private parseUnary (st: State) : Expr =
        let t = cur st
        if isOp st "-" then
            advance st
            mk t.Pos (EUnary("-", parseUnary st))
        elif isOp st "+" then
            advance st
            parseUnary st
        elif isKw st "NOT" then
            advance st
            mk t.Pos (EUnary("NOT", parseUnary st))
        else parsePower st

    and private parsePower (st: State) : Expr =
        let mutable left = parsePostfix st true
        while isOp st "**" do
            let t = cur st
            advance st
            left <- mk t.Pos (EBinary("**", left, parsePostfix st true))
        left

    /// a primary and what follows it: `.field`, `[index]`, and (where a call is allowed) `(arguments)` after a plain name
    and private parsePostfix (st: State) (allowCall: bool) : Expr =
        let mutable e = parsePrimary st
        let mutable go = true
        while go do
            if isOp st "." then
                advance st
                let name, _ = ident st
                e <- mk e.Pos (EMember(e, name))
            elif isOp st "[" then
                advance st
                let indexes = ResizeArray<Expr>()
                indexes.Add(parseExpr st)
                while acceptOp st "," do indexes.Add(parseExpr st)
                expectOp st "]" |> ignore
                e <- mk e.Pos (EIndex(e, List.ofSeq indexes))
            elif allowCall && isOp st "(" then
                match e.Kind with
                | EVar name ->
                    let args = parseArgs st
                    e <- mk e.Pos (ECall(name, args))
                | _ -> go <- false
            else go <- false
        e

    and private parseArgs (st: State) : Arg list =
        expectOp st "(" |> ignore
        let args = ResizeArray<Arg>()
        if not (isOp st ")") then
            let mutable more = true
            while more do
                let t = cur st
                if t.Kind = TIdent && (isAheadOp st 1 ":=" || isAheadOp st 1 "=>") then
                    advance st
                    let isOut = isOp st "=>"
                    advance st
                    args.Add { Name = Some t.Text; Value = parseExpr st; IsOutput = isOut }
                else args.Add { Name = None; Value = parseExpr st; IsOutput = false }
                more <- acceptOp st ","
        expectOp st ")" |> ignore
        List.ofSeq args

    and private parsePrimary (st: State) : Expr =
        let t = cur st
        match t.Kind with
        | TInt ->
            advance st
            mk t.Pos (ELit(LInt t.Int))
        | TReal ->
            advance st
            mk t.Pos (ELit(LReal t.Real))
        | TTimeLit ->
            advance st
            mk t.Pos (ELit(LTime t.Int))
        | TStr ->
            advance st
            mk t.Pos (ELit(LStr t.Text))
        | TKeyword when t.Text = "TRUE" ->
            advance st
            mk t.Pos (ELit(LBool true))
        | TKeyword when t.Text = "FALSE" ->
            advance st
            mk t.Pos (ELit(LBool false))
        | TOp when t.Text = "(" ->
            advance st
            let e = parseExpr st
            expectOp st ")" |> ignore
            e
        | TIdent ->
            advance st
            if isOp st "#" then
                // a literal with its type: INT#5, REAL#2, BOOL#TRUE
                advance st
                let neg = acceptOp st "-"
                let v = cur st
                let lit =
                    match v.Kind with
                    | TInt -> LInt(if neg then -v.Int else v.Int)
                    | TReal -> LReal(if neg then -v.Real else v.Real)
                    | TKeyword when v.Text = "TRUE" -> LBool true
                    | TKeyword when v.Text = "FALSE" -> LBool false
                    | _ -> failAt v.Pos ("expected a value after '" + t.Text + "#' but found " + describe v)
                advance st
                mk t.Pos (ELit(LTyped(t.Text.ToUpperInvariant(), lit)))
            else mk t.Pos (EVar t.Text)
        | _ -> failAt t.Pos ("expected a value but found " + describe t)

    // ── types and declarations ──

    let private constInt (st: State) : int64 =
        // a bound of an array: a number, perhaps negative
        let neg = acceptOp st "-"
        let t = cur st
        if t.Kind = TInt then
            advance st
            if neg then -t.Int else t.Int
        else failAt t.Pos ("expected a number but found " + describe t)

    let rec private parseType (st: State) : TypeRef =
        if isKw st "ARRAY" then
            advance st
            expectOp st "[" |> ignore
            let dims = ResizeArray<int64 * int64>()
            let mutable more = true
            while more do
                let lo = constInt st
                expectOp st ".." |> ignore
                let hi = constInt st
                dims.Add((lo, hi))
                more <- acceptOp st ","
            expectOp st "]" |> ignore
            expectKw st "OF" |> ignore
            TArray(List.ofSeq dims, parseType st)
        else
            let name, _ = ident st
            if name.ToUpperInvariant() = "STRING" && (isOp st "[" || isOp st "(") then
                let close = if isOp st "[" then "]" else ")"
                advance st
                let n = constInt st
                expectOp st close |> ignore
                TStringN(int n)
            else TName name

    /// the initial value after `:=`: an expression, an array `[1, 2]`, a structure `(a := 1)`
    let private parseInit (st: State) : Expr =
        let t = cur st
        if isOp st "[" then
            advance st
            let items = ResizeArray<Expr>()
            let mutable more = true
            while more do
                let e = parseExpr st
                // 3(0) repeats a value: 3 times 0
                if isOp st "(" then
                    advance st
                    let v = parseExpr st
                    expectOp st ")" |> ignore
                    match e.Kind with
                    | ELit(LInt n) -> for _ in 1L .. n do items.Add v
                    | _ -> failAt e.Pos "a repeat count is a number: 3(0)"
                else items.Add e
                more <- acceptOp st ","
            expectOp st "]" |> ignore
            mk t.Pos (EArrayInit(List.ofSeq items))
        elif isOp st "(" && (ahead st 1).Kind = TIdent && isAheadOp st 2 ":=" then
            advance st
            let fields = ResizeArray<string * Expr>()
            let mutable more = true
            while more do
                let name, _ = ident st
                expectOp st ":=" |> ignore
                fields.Add((name, parseExpr st))
                more <- acceptOp st ","
            expectOp st ")" |> ignore
            mk t.Pos (EStructInit(List.ofSeq fields))
        else parseExpr st

    /// `VAR_INPUT [CONSTANT] [RETAIN] a, b AT %IX0.0 : INT := 5; … END_VAR`
    let private parseVarBlock (st: State) (globalKind: VarKind option) : VarDecl list =
        let kw = cur st
        let kind =
            match kw.Text with
            | "VAR_INPUT" -> VInput
            | "VAR_OUTPUT" -> VOutput
            | "VAR_IN_OUT" -> VInOut
            | "VAR_GLOBAL" -> VGlobal
            | "VAR_TEMP" -> VTemp
            | _ -> VLocal
        advance st
        let mutable constant = false
        let mutable retain = false
        let mutable going = true
        while going do
            if acceptKw st "CONSTANT" then constant <- true
            elif acceptKw st "RETAIN" || acceptKw st "PERSISTENT" then retain <- true
            else going <- false
        let decls = ResizeArray<VarDecl>()
        while not (isKw st "END_VAR") && (cur st).Kind <> TEof do
            try
                let names = ResizeArray<string * Pos>()
                names.Add(ident st)
                while acceptOp st "," do names.Add(ident st)
                let at =
                    if acceptKw st "AT" then
                        let a = cur st
                        if a.Kind = TAddr then
                            advance st
                            Some a.Text
                        else failAt a.Pos ("expected an address like %IX0.0 but found " + describe a)
                    else None
                expectOp st ":" |> ignore
                let ty = parseType st
                let init = if acceptOp st ":=" then Some(parseInit st) else None
                expectOp st ";" |> ignore
                for name, pos in names do
                    decls.Add { Pos = pos; Name = name; Type = ty; Init = init; Kind = kind; Constant = constant; Retain = retain; At = at }
            with ParseFailure d ->
                st.Problems.Add d
                // go on after the next ';' (or at END_VAR)
                while not (isOp st ";") && not (isKw st "END_VAR") && (cur st).Kind <> TEof do advance st
                acceptOp st ";" |> ignore
        expectKw st "END_VAR" |> ignore
        List.ofSeq decls

    // ── statements ──

    let private isBlockEnd (st: State) : bool =
        let t = cur st
        t.Kind = TEof
        || (t.Kind = TKeyword
            && (match t.Text with
                | "END_IF" | "ELSIF" | "ELSE" | "END_CASE" | "END_FOR" | "END_WHILE" | "UNTIL" | "END_REPEAT"
                | "END_PROGRAM" | "END_FUNCTION" | "END_FUNCTION_BLOCK" | "END_RESOURCE" | "END_CONFIGURATION" -> true
                | _ -> false))

    /// In a CASE, a new branch starts with its labels: a number (or a name) followed by ':' ',' or '..'
    let private looksLikeCaseLabel (st: State) : bool =
        let t = cur st
        let afterSign = if isOp st "-" then ahead st 1 else t
        let nextAfter = if isOp st "-" then ahead st 2 else ahead st 1
        (afterSign.Kind = TInt || afterSign.Kind = TIdent)
        && nextAfter.Kind = TOp
        && (nextAfter.Text = ":" || nextAfter.Text = "," || nextAfter.Text = "..")

    let rec private parseStmts (st: State) (stopAtCaseLabel: bool) : Stmt list =
        let out = ResizeArray<Stmt>()
        while not (isBlockEnd st) && not (stopAtCaseLabel && looksLikeCaseLabel st) do
            let startIndex = st.Index
            try
                out.Add(parseStmt st)
            with ParseFailure d ->
                st.Problems.Add d
                while not (isOp st ";") && not (isBlockEnd st) && (cur st).Kind <> TEof do advance st
                acceptOp st ";" |> ignore
            // never stand still
            if st.Index = startIndex then advance st
        List.ofSeq out

    and private parseStmt (st: State) : Stmt =
        let t = cur st
        let mkS (kind: StmtKind) : Stmt = { Pos = t.Pos; Kind = kind }
        let endStmt () : unit = acceptOp st ";" |> ignore
        match t.Kind with
        | TOp when t.Text = ";" ->
            advance st
            mkS SEmpty
        | TKeyword when t.Text = "IF" ->
            advance st
            let branches = ResizeArray<Expr * Stmt list>()
            let cond = parseExpr st
            expectKw st "THEN" |> ignore
            branches.Add((cond, parseStmts st false))
            while isKw st "ELSIF" do
                advance st
                let c = parseExpr st
                expectKw st "THEN" |> ignore
                branches.Add((c, parseStmts st false))
            let otherwise = if acceptKw st "ELSE" then parseStmts st false else []
            expectKw st "END_IF" |> ignore
            endStmt ()
            mkS (SIf(List.ofSeq branches, otherwise))
        | TKeyword when t.Text = "CASE" ->
            advance st
            let subject = parseExpr st
            expectKw st "OF" |> ignore
            let branches = ResizeArray<CaseLabel list * Stmt list>()
            while not (isKw st "ELSE") && not (isKw st "END_CASE") && (cur st).Kind <> TEof do
                let labels = ResizeArray<CaseLabel>()
                let mutable more = true
                while more do
                    let a = parseExpr st
                    if acceptOp st ".." then labels.Add(CaseRange(a, parseExpr st)) else labels.Add(CaseValue a)
                    more <- acceptOp st ","
                expectOp st ":" |> ignore
                branches.Add((List.ofSeq labels, parseStmts st true))
            let otherwise = if acceptKw st "ELSE" then parseStmts st false else []
            expectKw st "END_CASE" |> ignore
            endStmt ()
            mkS (SCase(subject, List.ofSeq branches, otherwise))
        | TKeyword when t.Text = "FOR" ->
            advance st
            let name, _ = ident st
            expectOp st ":=" |> ignore
            let first = parseExpr st
            expectKw st "TO" |> ignore
            let last = parseExpr st
            let by = if acceptKw st "BY" then Some(parseExpr st) else None
            expectKw st "DO" |> ignore
            let body = parseStmts st false
            expectKw st "END_FOR" |> ignore
            endStmt ()
            mkS (SFor(name, first, last, by, body))
        | TKeyword when t.Text = "WHILE" ->
            advance st
            let cond = parseExpr st
            expectKw st "DO" |> ignore
            let body = parseStmts st false
            expectKw st "END_WHILE" |> ignore
            endStmt ()
            mkS (SWhile(cond, body))
        | TKeyword when t.Text = "REPEAT" ->
            advance st
            let body = parseStmts st false
            expectKw st "UNTIL" |> ignore
            let cond = parseExpr st
            expectKw st "END_REPEAT" |> ignore
            endStmt ()
            mkS (SRepeat(body, cond))
        | TKeyword when t.Text = "EXIT" ->
            advance st
            endStmt ()
            mkS SExit
        | TKeyword when t.Text = "CONTINUE" ->
            advance st
            endStmt ()
            mkS SContinue
        | TKeyword when t.Text = "RETURN" ->
            advance st
            endStmt ()
            mkS SReturn
        | TIdent ->
            // a variable to assign to, or a function block to call
            let target = parsePostfix st false
            if isOp st ":=" then
                advance st
                let value = parseExpr st
                expectOp st ";" |> ignore
                mkS (SAssign(target, value))
            elif isOp st "(" then
                let args = parseArgs st
                expectOp st ";" |> ignore
                mkS (SCall(target, args))
            else failAt (cur st).Pos ("expected ':=' or '(' after the name but found " + describe (cur st))
        | _ -> failAt t.Pos ("a statement does not start with " + describe t)

    // ── program organisation units, types, configuration ──

    let private parsePou (st: State) : Pou =
        let kw = cur st
        advance st
        let name, _ = ident st
        let kind =
            match kw.Text with
            | "PROGRAM" -> PProgram
            | "FUNCTION_BLOCK" -> PFunctionBlock
            | _ ->
                expectOp st ":" |> ignore
                PFunction(parseType st)
        let vars = ResizeArray<VarDecl>()
        while (cur st).Kind = TKeyword && (cur st).Text.StartsWith "VAR" do vars.AddRange(parseVarBlock st None)
        let body = parseStmts st false
        let closer =
            match kw.Text with
            | "PROGRAM" -> "END_PROGRAM"
            | "FUNCTION_BLOCK" -> "END_FUNCTION_BLOCK"
            | _ -> "END_FUNCTION"
        expectKw st closer |> ignore
        { Pos = kw.Pos; Name = name; Kind = kind; Vars = List.ofSeq vars; Body = body }

    let private parseTypeBlock (st: State) : (Pos * TypeDef) list =
        advance st
        let defs = ResizeArray<Pos * TypeDef>()
        while not (isKw st "END_TYPE") && (cur st).Kind <> TEof do
            let name, pos = ident st
            expectOp st ":" |> ignore
            if acceptKw st "STRUCT" then
                let fields = ResizeArray<string * TypeRef * Expr option>()
                while not (isKw st "END_STRUCT") && (cur st).Kind <> TEof do
                    let names = ResizeArray<string>()
                    names.Add(fst (ident st))
                    while acceptOp st "," do names.Add(fst (ident st))
                    expectOp st ":" |> ignore
                    let ty = parseType st
                    let init = if acceptOp st ":=" then Some(parseInit st) else None
                    expectOp st ";" |> ignore
                    for n in names do fields.Add((n, ty, init))
                expectKw st "END_STRUCT" |> ignore
                acceptOp st ";" |> ignore
                defs.Add((pos, DStruct(name, List.ofSeq fields)))
            elif isOp st "(" then
                advance st
                let members = ResizeArray<string * Expr option>()
                let mutable more = true
                while more do
                    let m, _ = ident st
                    let v = if acceptOp st ":=" then Some(parseExpr st) else None
                    members.Add((m, v))
                    more <- acceptOp st ","
                expectOp st ")" |> ignore
                acceptOp st ";" |> ignore
                defs.Add((pos, DEnum(name, List.ofSeq members)))
            else
                let ty = parseType st
                acceptOp st ";" |> ignore
                defs.Add((pos, DAlias(name, ty)))
        expectKw st "END_TYPE" |> ignore
        List.ofSeq defs

    /// `TASK Name (INTERVAL := T#20ms, PRIORITY := 1);`
    let private parseTask (st: State) : TaskDecl =
        let kw = cur st
        advance st
        let name, _ = ident st
        let mutable interval = None
        let mutable priority = None
        if isOp st "(" then
            for a in parseArgs st do
                match a.Name with
                | Some n when n.ToUpperInvariant() = "INTERVAL" -> interval <- Some a.Value
                | Some n when n.ToUpperInvariant() = "PRIORITY" -> priority <- Some a.Value
                | _ -> failAt a.Value.Pos "a task has INTERVAL and PRIORITY"
        expectOp st ";" |> ignore
        { Pos = kw.Pos; Name = name; Interval = interval; Priority = priority }

    /// `PROGRAM Instance WITH Task : Program;`
    let private parseInstance (st: State) : InstanceDecl =
        let kw = cur st
        advance st
        let name, _ = ident st
        let task = if acceptKw st "WITH" then Some(fst (ident st)) else None
        expectOp st ":" |> ignore
        let prog, _ = ident st
        // arguments of the instance are not used yet; they are read and dropped
        if isOp st "(" then parseArgs st |> ignore
        expectOp st ";" |> ignore
        { Pos = kw.Pos; Name = name; Task = task; Program = prog }

    /// The text of a project as a tree, and every mistake that was found on the way (the reading goes on after one, so that an editor shows them all).
    let parse (tokens: Token[]) : Source * Diagnostic list =
        let st = { Tokens = tokens; Index = 0; Problems = ResizeArray<Diagnostic>() }
        let types = ResizeArray<Pos * TypeDef>()
        let pous = ResizeArray<Pou>()
        let globals = ResizeArray<VarDecl>()
        let tasks = ResizeArray<TaskDecl>()
        let instances = ResizeArray<InstanceDecl>()
        let topLevel (kw: Token) : unit =
            match kw.Text with
            | "TYPE" -> types.AddRange(parseTypeBlock st)
            | "VAR_GLOBAL" -> globals.AddRange(parseVarBlock st None)
            | "TASK" -> tasks.Add(parseTask st)
            | "PROGRAM" when (ahead st 2).Kind = TKeyword && (ahead st 2).Text = "WITH" || (ahead st 1).Kind = TIdent && isAheadOp st 2 ":" -> instances.Add(parseInstance st)
            | "PROGRAM" | "FUNCTION_BLOCK" | "FUNCTION" -> pous.Add(parsePou st)
            | "CONFIGURATION" | "RESOURCE" ->
                // the frame of a configuration is read through: its names are not needed, its contents are
                advance st
                if (cur st).Kind = TIdent then advance st
                // RESOURCE name ON processor: the processor's name is not used. ON is no keyword, a variable may be called `on`.
                if (cur st).Kind = TIdent && (cur st).Text.ToUpperInvariant() = "ON" then
                    advance st
                    advance st
            | "END_CONFIGURATION" | "END_RESOURCE" -> advance st
            | _ -> failAt kw.Pos ("expected PROGRAM, FUNCTION_BLOCK, FUNCTION, TYPE, VAR_GLOBAL, TASK or CONFIGURATION but found " + describe kw)
        while (cur st).Kind <> TEof do
            let startIndex = st.Index
            let kw = cur st
            try
                if kw.Kind = TKeyword then topLevel kw
                else failAt kw.Pos ("expected PROGRAM, FUNCTION_BLOCK, FUNCTION, TYPE, VAR_GLOBAL, TASK or CONFIGURATION but found " + describe kw)
            with ParseFailure d ->
                st.Problems.Add d
                // go on at the next unit
                while (cur st).Kind <> TEof
                      && not ((cur st).Kind = TKeyword
                              && (match (cur st).Text with
                                  | "PROGRAM" | "FUNCTION_BLOCK" | "FUNCTION" | "TYPE" | "VAR_GLOBAL" | "TASK" | "CONFIGURATION" -> true
                                  | _ -> false)
                              && st.Index <> startIndex) do
                    advance st
            if st.Index = startIndex then advance st
        { Types = List.ofSeq types; Pous = List.ofSeq pous; Globals = List.ofSeq globals; Tasks = List.ofSeq tasks; Instances = List.ofSeq instances },
        List.ofSeq st.Problems
