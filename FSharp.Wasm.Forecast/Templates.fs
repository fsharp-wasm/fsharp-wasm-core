namespace FSharp.Wasm.Forecast

/// A company to start from: the drivers it lives on, the three statements that follow from them, the key values, and a check that the balance sheet balances.  Both templates share every
/// row below the drivers except the stock; a person changes what they find, renames what is theirs and adds what is missing.
module Templates =
    open Row

    let private pct (x: float) = x

    /// The drivers of the sales, the costs of what is sold and the stock, which are what differs between the kinds of company.
    type private Kind' =
        | Service
        | Products

    let private salesDrivers (kind: Kind') : Row[] =
        match kind with
        | Products ->
            [| calc "UnitsSold" "Units sold" 2 Flow Count "UnitsSold[-1] * (1 + Growth)" |> opening "1000" |> note "Units sold in a month: last month's, grown by the growth below."
               driver "Growth" "Growth of units a month" 2 Rate Percent 0.02 |> changes [| (13, 0.01) |] |> note "From month 13 the growth halves."
               driver "Price" "Price per unit" 2 Rate Money 25.0 |> changes [| (7, 26.0) |] |]
        | Service ->
            [| calc "Staff" "Billable staff" 2 Balance Count "Staff[-1] + Hires" |> opening "8"
               driver "Hires" "Hires in the month" 2 Flow Count 0.0 |> changes [| (4, 1.0); (5, 0.0); (10, 2.0); (11, 0.0) |] |> note "A hire counts from the month it is entered; it is a flow, so the next month is zero again."
               driver "Hours" "Hours a person a month" 2 Rate Count 150.0
               driver "Utilisation" "Utilisation (billable share)" 2 Rate Percent 0.70
               driver "HourlyRate" "Rate per hour" 2 Rate Money 85.0 |> changes [| (13, 90.0) |] |]

    let private costDrivers (kind: Kind') : Row[] =
        match kind with
        | Products -> [| driver "UnitCost" "Cost per unit" 2 Rate Money 14.0 |> note "The stock is valued at the cost of the month." |]
        | Service -> [| driver "StaffCost" "Cost of a person a month" 2 Rate Money 3200.0 |]

    let private workingCapital (kind: Kind') : Row[] =
        Array.concat
            [ [| driver "DSO" "Days customers take to pay" 2 Rate Days (if kind = Service then 45.0 else 30.0) |]
              (if kind = Products then [| driver "DIO" "Days of stock held" 2 Rate Days 45.0 |] else [||])
              [| driver "DPO" "Days we take to pay" 2 Rate Days 30.0 |] ]

    let private funding : Row[] =
        [| driver "TaxRate" "Tax on profit" 2 Rate Percent (pct 0.25)
           driver "LoanRate" "Interest on the loan, a year" 2 Rate Percent 0.09
           driver "DepRate" "Depreciation of fixed assets, a month" 2 Rate Percent 0.015
           driver "Capex" "Buying fixed assets" 2 Flow Money 0.0 |> changes [| (6, 12000.0); (7, 0.0) |]
           driver "LoanDraw" "Borrowing" 2 Flow Money 0.0
           driver "LoanRepay" "Loan repaid" 2 Flow Money 1000.0
           driver "EquityIn" "Money put in by the owners" 2 Flow Money 0.0 |]

    let private build (kind: Kind') (name: string) (startYear: int) (months: int) : Model =
        let stock = (kind = Products)
        let revenueFormula = if kind = Products then "UnitsSold * Price" else "Staff * Hours * Utilisation * HourlyRate"
        let costFormula = if kind = Products then "UnitsSold * UnitCost" else "Staff * StaffCost"
        let bought = if kind = Products then "Purchases" else "CostOfSales"
        let stockDelta = if stock then " - (Inventory - Inventory[-1])" else ""
        let rows =
            Array.concat
                [ [| header "Drivers" "Drivers" 0
                     header "SalesDrivers" "Sales" 1 |]
                  salesDrivers kind
                  [| header "CostDrivers" "Costs" 1 |]
                  costDrivers kind
                  [| header "WorkingCapital" "Working capital" 1 |]
                  workingCapital kind
                  [| header "FundingDrivers" "Funding and tax" 1 |]
                  funding
                  [| header "IncomeStatement" "Income statement" 0
                     total "Revenue" "Revenue" 1 Money
                     calc "Sales" (if kind = Products then "Sales of goods" else "Fees") 2 Flow Money revenueFormula
                     calc "CostOfSales" (if kind = Products then "Cost of goods sold" else "Cost of delivery") 1 Flow Money costFormula
                     calc "GrossProfit" "Gross profit" 1 Flow Money "Revenue - CostOfSales"
                     total "Opex" "Operating costs" 1 Money
                     driver "Salaries" "Salaries of the office" 2 Flow Money 9000.0
                     driver "Rent" "Rent" 2 Flow Money 3000.0
                     driver "Marketing" "Marketing" 2 Flow Money 2000.0
                     driver "OtherOpex" "Other costs" 2 Flow Money 1500.0
                     calc "EBITDA" "EBITDA" 1 Flow Money "GrossProfit - Opex"
                     calc "Depreciation" "Depreciation" 1 Flow Money "FixedAssets[-1] * DepRate"
                     calc "EBIT" "Operating result" 1 Flow Money "EBITDA - Depreciation"
                     calc "Interest" "Interest" 1 Flow Money "Loan[-1] * LoanRate / 12"
                     calc "EBT" "Result before tax" 1 Flow Money "EBIT - Interest"
                     calc "Tax" "Tax" 1 Flow Money "MAX(0, EBT) * TaxRate" |> note "No loss carried forward: a loss month pays no tax and a later profit pays in full."
                     calc "NetIncome" "Net income" 1 Flow Money "EBT - Tax" |]
                  (if stock then
                       [| header "Stock" "Stock and purchases" 0
                          calc "StockUnits" "Units in stock" 1 Balance Count "DIO / Days * UnitsSold" |> opening "=Inventory / UnitCost"
                          calc "PurchaseUnits" "Units bought" 1 Flow Count "UnitsSold + StockUnits - StockUnits[-1]"
                          calc "Purchases" "Purchases" 1 Flow Money "PurchaseUnits * UnitCost" |]
                   else [||])
                  [| header "BalanceSheet" "Balance sheet" 0
                     total "Assets" "Assets" 1 Money
                     calc "Cash" "Cash" 2 Balance Money "Cash[-1] + NetCashFlow" |> opening "60000"
                     calc "Receivables" "Money owed by customers" 2 Balance Money "Revenue * DSO / Days" |> opening "25000" |]
                  (if stock then [| calc "Inventory" "Stock" 2 Balance Money "StockUnits * UnitCost" |> opening "30000" |] else [||])
                  [| calc "FixedAssets" "Fixed assets" 2 Balance Money "FixedAssets[-1] + Capex - Depreciation" |> opening "60000"
                     total "Liabilities" "Liabilities" 1 Money
                     calc "Payables" "Money owed to suppliers" 2 Balance Money ("(" + bought + " + Opex) * DPO / Days") |> opening "20000"
                     calc "Loan" "Loan" 2 Balance Money "Loan[-1] + LoanDraw - LoanRepay" |> opening "40000"
                     total "Equity" "Equity" 1 Money
                     calc "ShareCapital" "Share capital" 2 Balance Money "ShareCapital[-1] + EquityIn" |> opening "50000"
                     calc "RetainedEarnings" "Retained earnings" 2 Balance Money "RetainedEarnings[-1] + NetIncome" |> opening "=Assets - Liabilities - ShareCapital"
                     calc "CheckBalance" "Check: assets less liabilities and equity" 1 Result Money "Assets - Liabilities - Equity" |> note "Zero in every month, or the model is wrong."
                     header "CashFlow" "Cash flow" 0
                     calc "OperatingCF" "From operations" 1 Flow Money ("NetIncome + Depreciation - (Receivables - Receivables[-1])" + stockDelta + " + (Payables - Payables[-1])")
                     calc "InvestingCF" "From investing" 1 Flow Money "-Capex"
                     calc "FinancingCF" "From financing" 1 Flow Money "LoanDraw - LoanRepay + EquityIn"
                     calc "NetCashFlow" "Net cash flow" 1 Flow Money "OperatingCF + InvestingCF + FinancingCF"
                     header "KeyValues" "Key values" 0
                     calc "RevenueGrowth" "Revenue growth on the period before" 1 Result Percent "IFERROR(Revenue / Revenue[-1] - 1, 0)"
                     calc "GrossMargin" "Gross margin" 1 Result Percent "IFERROR(GrossProfit / Revenue, 0)"
                     calc "EBITDAMargin" "EBITDA margin" 1 Result Percent "IFERROR(EBITDA / Revenue, 0)"
                     calc "NetMargin" "Net margin" 1 Result Percent "IFERROR(NetIncome / Revenue, 0)"
                     calc "Runway" "Months of cash left at this burn (0: not burning)" 1 Result Ratio "IF(NetCashFlow < 0, Cash / -NetCashFlow, 0)" |] ]
        let scenarios =
            match kind with
            | Products ->
                [| { Name = "Base"; Overrides = [||] }
                   { Name = "Strong demand"; Overrides = [| ("Growth", Series.constant 0.035); ("Price", Series.constant 26.0) |] }
                   { Name = "Slow customers"; Overrides = [| ("Growth", Series.constant 0.005); ("DSO", Series.constant 60.0); ("UnitCost", Series.constant 15.5) |] } |]
            | Service ->
                [| { Name = "Base"; Overrides = [||] }
                   { Name = "Busy"; Overrides = [| ("Utilisation", Series.constant 0.80); ("HourlyRate", Series.constant 92.0) |] }
                   { Name = "Quiet"; Overrides = [| ("Utilisation", Series.constant 0.58); ("DSO", Series.constant 60.0) |] } |]
        { Name = name; StartYear = startYear; StartMonth = 1; Months = months; Rows = rows; Scenarios = scenarios; Actuals = [||] }

    /// A company that sells what it buys: units, a price, a cost per unit, stock held for some days and bought to match.
    let products (name: string) (startYear: int) (months: int) : Model = build Products name startYear months

    /// A company that sells the time of its people: staff, hours, utilisation and a rate.
    let service (name: string) (startYear: int) (months: int) : Model = build Service name startYear months

    /// The templates a person can start from: an id, a title, and what it is for.
    let all : (string * string * string)[] =
        [| ("service", "Service company", "Consulting, agencies, clinics, schools: people, hours, utilisation and a rate.")
           ("products", "Products and stock", "Shops, wholesalers, makers: units, price, cost per unit, days of stock, suppliers.") |]

    let make (id: string) (name: string) (startYear: int) (months: int) : Model =
        if id = "products" then products name startYear months else service name startYear months
