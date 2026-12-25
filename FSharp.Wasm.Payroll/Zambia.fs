/// Zambia, as read on 2026-12-25.  Ngwee.  Check the sources before paying anyone: ceilings are set anew every year.
///   PAYE  bands of 2026, and the 39.5 % band proposed by the 2027 budget from January 2027 (not enacted when this was written): KPMG Zambia, "2027 National Budget Highlights".
///   NAPSA 5 % + 5 % of gross earnings up to K37,236 a month in 2026 (NAPSA's contribution calculator; NAPSA's own pages also still carry an older ceiling).
///   NHIMA 1 % + 1 % of basic pay (NHIMA notice of September 2026; SI 63 of 2019).
///   SDL   0.5 % of gross, employer only.
/// Not covered: the tax credit for persons with disabilities, gratuity, terminal benefits.
module FSharp.Wasm.Payroll.Zambia

let private kwacha (whole: int64) : int64 = whole * 100L

let private paye (bands: (int64 * int) list) : Contribution =
    { Key = "paye"; Title = "PAYE"; On = Base.Gross
      Employee = Some(Progressive(bands |> List.map (fun (above, rate) -> { Above = kwacha above; Rate = rate }))); Employer = None }

let private others : Contribution list =
    let both (rate: int) (cap: int64 option) = Some(Share(rate, cap))
    let napsa = both 500 (Some(kwacha 37236L))
    let nhima = both 100 None
    [ { Key = "napsa"; Title = "NAPSA"; On = Base.Gross; Employee = napsa; Employer = napsa }
      { Key = "nhima"; Title = "NHIMA"; On = Base.Basic; Employee = nhima; Employer = nhima }
      { Key = "sdl"; Title = "Skills levy"; On = Base.Gross; Employee = None; Employer = both 50 None } ]

let private bands2026 : (int64 * int) list = [ 0L, 0; 5100L, 2000; 7100L, 3000; 9200L, 3700 ]

let rules : Rules list =
    [ { From = 202601; Source = "Zambia 2026"; Proposed = false; Contributions = paye bands2026 :: others }
      { From = 202701; Source = "Zambia 2027, as proposed in the budget"; Proposed = true; Contributions = paye (bands2026 @ [ 37000L, 3950 ]) :: others } ]
