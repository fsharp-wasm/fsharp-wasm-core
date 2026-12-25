/// Writing Markdown: what has to be escaped so that text stays text.
namespace FSharp.Wasm.Documents

open System.Text

module internal Markdown =

    let private alphanumeric (text: string) (at: int) = at >= 0 && at < text.Length && System.Char.IsLetterOrDigit text.[at]

    /// Text that is meant as it is written: what Markdown would read as markup gets a backslash.
    let escape (inTable: bool) (text: string) =
        let out = StringBuilder()
        for i in 0 .. text.Length - 1 do
            let c = text.[i]
            let needs =
                c = '\\' || c = '`' || c = '*' || c = '[' || c = ']' || c = '<'
                // an underscore inside a word (snake_case) is no emphasis
                || (c = '_' && not (alphanumeric text (i - 1) && alphanumeric text (i + 1)))
                || (c = '~' && i + 1 < text.Length && text.[i + 1] = '~')
                || (c = '|' && inTable)
            if needs then out.Append('\\') |> ignore
            out.Append(c) |> ignore
        out.ToString()

    /// Is a line of text read as the start of a block of its own?  Then the column of the character that has to be escaped.
    let blockStart (text: string) : int voption =
        let followed (at: int) = at >= text.Length || text.[at] = ' '
        if text.Length = 0 then ValueNone
        elif text.[0] = '#' || text.[0] = '>' then ValueSome 0
        elif (text.[0] = '-' || text.[0] = '+') && (followed 1 || text.StartsWith "---") then ValueSome 0
        else
            let mutable digits = 0
            while digits < text.Length && text.[digits] >= '0' && text.[digits] <= '9' do digits <- digits + 1
            if digits > 0 && digits < text.Length && (text.[digits] = '.' || text.[digits] = ')') && followed (digits + 1) then ValueSome digits
            else ValueNone
