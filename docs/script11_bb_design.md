# Banco do Brasil across the three papers

Research decision note, 29 December 2026. Implementation candidate only. Run `python R/11g_bb_architecture.py` after 11f. No change to live parameters. Model names below apply only to BB. Preserve Script 10 B and C as the separate FX deposit alternatives.

## Material for the historical section

Article 19 of the [original 1964 banking law](https://www2.camara.leg.br/legin/fed/lei/1960-1969/lei-4595-31-dezembro-1964-353886-publicacaooriginal-1-pl.html) gave BB Treasury agency, agricultural, industrial, foreign exchange and commercial functions under CMN supervision. Separate the mandate from the means of settlement. [World Bank memorandum, chapter 2, Tables 2.4–2.5 and note 7](https://documents1.worldbank.org/curated/en/198571468238484024/pdf/multi-page.pdf#page=83) describes a floating BCB facility. Its 1980 accounts separately record Cr$1,218 billion in BB private credit and 690 billion in fiscal items through the monetary budget. These are year-end stocks with different coverage. No allocation of BB credit to investment follows from these figures.

[CMN 263, February 1976, paragraphs 35–41 and 67](https://www.bcb.gov.br/conteudo/cmn/AtasCmn/Ata_0263_CMN.pdf#page=29) separates loans under ceilings from earmarked funding, excesses and public loans. [CMN 278, January 1977, pp.30–31 and 50](https://www.bcb.gov.br/conteudo/cmn/AtasCmn/Ata_0278_CMN.pdf#page=41) reports 1976 and proposes 1977. The initial design and subsequent execution can be compared. Later revisions or reclassification could explain overruns. The separate discussion of about Cr$25 billion does not exactly equal the difference of the two total lines. Do not infer illegality, causality or an unchanged final ceiling. [Transcribed balances](../data/raw/historical_monetary_financing/11g_bb.csv) in Cr$ million, from extracted tables, should receive a final visual check before publication.

[CMN 460, Vote 045, 30 January 1986](https://www.bcb.gov.br/conteudo/cmn/Extrato%20de%20Atas%20das%20Reunies/Extrato_CMN_1986.pdf#page=5) separates BB from BCB in the monetary budget, ends automatic reserve leveling and specifies funding for Treasury programs. Check the subsequent operational votes before coding exact implementation dates. Model the loss of automatic access separately from changes in statistical reporting. In Paper III use actual program funding and market terms. Never restore the old facility just to fit inflation.

## Historical exhibits and possible results

- Use [10.3](script10_monetary_counterparts.md) for FX accumulation in 1972, the reversal and BB credit in 1973–75, and the 1980 petroleum account. [10.4](script10_fx_liquidity.md) and [10.5](script10_deposit_comparison.md) separate net FX, guaranteed deposits, valuation and cash. Keep alternative vintages and do not infer a fiscal share from a residual.
- [11.4](script11_money_utility.md) documents the measurement of household liquidity, conditional money curvature tests and the timing reversal. [11.4B](script11_multiplier.md) documents rising then falling multipliers, indexed saving and the eligibility of securities. [11.4C](script11_base_reconciliation.md) supersedes the April placebo label, quantifies 1975–79, and records all source discrepancies. The 52% increase concerns 1968–75 project averages. Show matched December data separately. The 94% implied bank component is a residual accounting contribution. Its 1979 cash mismatch prevents identifying a reserve policy effect. Distinguish the 1986 statistical revision from an actual change of behavior.
- [Budget comparison](../output/estimates/script11/bb_budget.csv) reports planned and observed stocks. Total lending exceeded the initial 1976 proposal by Cr$28.324 billion. The public line accounts for only 2.198 billion of this difference. A private classification can include policy programs. The monetary authorities' base exceeded the initial proposal by 19.308 billion. Never use their ratio as a pass-through coefficient.
- [Funding bridge](../output/estimates/script11/bb_bridge.csv) uses 10d loan changes, Senate sight deposit changes and BCB asset stocks in Script 09 converted to billions. Rural changes are roughly half of 1973–80 BB lending changes under this source, with a classification caveat around 1979. CMN total loan growth in 1976 was 84.578 billion versus 85.1 in 10d. Preserve both. BCB securities changes are carrying-value changes. Other BCB net includes everything else and valuation. Exclude post-1977 operations labels from the facility proxy. A movement in the account is a net stock change. It does not measure gross drawings.
- [Conditional screen](../output/estimates/script11/bb_screen.csv) compares annual CM changes in 1975–77. Fit a zero-intercept share clipped to [0,1] on 1973 through t−1. Hold current loans and sight deposits observed. RMSE in nominal billions is 22.93 for partial funding, 27.88 for lag, 38.20 for zero change, 43.43 for the full partial gap, 51.27 for full loan change. Share estimates range from .053 to .491. They absorb omitted funding and are not structural. The lag uses fewer inputs. Three years and nominal scale cannot rank DSGEs. Include 1975 as an explicit failure of the fitted rule.
- [Unit paths](../output/estimates/script11/bb_unit_paths.csv) use a one-unit credit deviation that decays geometrically, financing shares and offsets of 0, .5 and 1, fixed prices, no net change in deposits, no repricing and sufficient securities for sales. BCB sales are outstanding deviations, not repeated flows. The 351 rows verify consolidation. They are constructed illustrations. No inflation or output response is estimated.

## Structural alternatives and complexity

Rank by historical restrictions satisfied and independently testable implications per new persistent state, behavioral parameter and market closure. The counts below are indicative lower bounds for stripped-down implementations relative to an existing BCB block with common shocks. Bookkeeping identities and observation equations do not constitute independent behavior.

| Alternative | Added structure | Value and failure mode |
|---|---|---|
| Consolidate BB and BCB | Only an observation bridge | Reproduces the historical perimeter, loses internal funding and the 1986 experiment |
| Fiscal conduit | Fixed allocation from public spending | Cheap benchmark for identified programs, cannot explain private portfolios |
| Passive ledger | BB identity, observed lending and funding | Benchmark for historical replay, no autonomous credit propagation |
| Mandate with flexible execution | One credit state and one adjustment coefficient, plus an optional funding share | Preferred first simulation. Tests persistence and accommodates deposit and facility data |
| Separate program and commercial portfolios | Second stock and return schedule | Add only if separate loan flows and prices improve prediction |
| Occasionally binding credit and funding limits | Slack variables, dated limits and nonlinear solution | Useful if final ceilings and revisions can be observed. The initial budget alone is insufficient |
| Dynamic mandate optimizer | Adjustment cost, mandate weight relative to profits, spreads, portfolio and funding choices | Challenger for changing costs and binding limits. Can reduce to the simple rule |
| Profit maximizing commercial bank | Funding demand and loan demand, spread and default schedules | Valuable post-reform benchmark. Needs policy constraints to represent Paper I |
| Capital constrained intermediary | Net worth state, loss rates, leverage, payouts and recapitalization | Can extend propagation. Requires independent capital evidence and can generate spurious persistence |
| Joint CMN planner | Welfare weights, fiscal and monetary constraints and expectation commitments | Better for policy counterfactuals than as a description of BB discretion |

## Candidate equations and closure

Use local notation. L is BB credit, D public BB deposits, R BB reserves, F BCB facility, N net other funding including equity net of other assets. All balance-sheet objects use common nominal book units. Match the deposit perimeter to the data and keep commercial banks outside BB.

    L + R = D + F + N
    ΔF = a Δ(L + R − D)                 for a stripped-down interior funding rule
    ΔN = (1 − a) Δ(L + R − D)
    ΔH = ΔF + ΔS_BCB + ΔFX_net + ΔOther_BCB

H includes R. S_BCB is domestic securities held by BCB. Other_BCB is net of nonmonetary liabilities and equity. Separate transactions from valuation and interest. Eliminate F and R on consolidation. The historical observation also needs BB public deposits, interbank claims and cash adjustments. Do not impose H as an independent policy instrument under an interest rule and MIU clearing. Let the originally specified sterilization instrument or residual credit adjust consistently. Close N with an identified funding source, such as household-held BB funding priced at the existing safe rate with explicit interest and redemption, before treating the residual as behavioral. Close D through the deposit allocation in liquidity demand or fixed measured shares. Do not give households ownership of reserve balances. If those closures fail, run only the ledger and conditional experiments.

In detrended real deviations, use l_t = rho l_(t−1) + (1−rho) target_t. Start with the observed program or a mapping to an existing policy driver. Use no additional autonomous shock until forecast residuals justify one. Keep planned revisions distinct from observed execution. Apply partial funding to the eligible gap only. Where tied funding is observed remove it before applying the rule. After reform freeze new automatic draws, service legacy balances, and book authorized replacements at explicit terms. If other funding is capped, ration loans or book a funded Treasury program. A funding switch alone cannot reduce credit if residual funding is unlimited.

The Treasury records purchases, explicit subsidy payments, transfers, debt service and recapitalization net of BB distributions. BB books loan assets, funding costs, defaults and subsidy receipts. Public borrowers record the liability and their actual spending. A below-market loan's implicit subsidy is the discounted rate difference conditional on expected repayment. It need not be a contemporaneous Treasury cash payment. Never add the principal to GDP, record both an implicit subsidy and its reimbursement as separate real costs, or add seigniorage again after BCB advances are in the budget. Without borrower behavior, show only settlement and fiscal effects. If a real credit channel is needed, test a financing constraint on an already specified investment program with separate evidence.

## Strongest optimizing challenger

For real deviations let BB choose lending l, facility f and marginal market funding n subject to the balance sheet, eligible program funding, f bounded by authorized access, and dated lending limits where actually binding. Given regulated loan yields, minimize discounted expected losses

    sum beta^j [ (l−target)^2/2 + gamma (l−l_lag)^2/2
                 + cost_F(f) + cost_N(n) + expected_losses(l) − loan_revenue(l) ]

Use common utility units or a mandate weight to convert monetary payoffs to loss units. Costs are convex or quantity constrained, including a marginal scarcity cost for cheap official funding. Otherwise the cheapest source is a corner. Interior marginal funding costs coincide. With marginal cost of funds u and expected marginal net loan revenue v the loan FOC is

    (1+gamma+beta gamma)l = target + gamma l_lag + beta gamma E[l_lead] + v − u.

Add the shadow cost of a binding cap to u. Compare against a pure profit objective by dropping the mandate penalty and imposing decreasing loan returns or a loan demand curve. In the linear interior with target and spreads at baseline after impact, the stable root rho implies gamma = rho / ((1−rho)(1−beta rho)). Thus persistence alone cannot discriminate. Test responses to announced target revisions, independent funding spreads and observed constraints. A positive-spread response conditional on policy targets would favor the optimizer.

## Selection before writing results

Run the same oil, world rate, FX, fiscal and indexation histories, trend and equilibrium checks for every nested design. Hold out episodes by shock, score scaled prediction errors by observable against a common benchmark, and report each series as well as equal-weight macro and banking groups. Include inflation, wages, output, consumption, FX, reserves, public debt, H, M1, BB credit, facility and securities. Never score as a prediction an input imposed in the same experiment. Compare peak timing, half-life when defined, cumulative responses at 4, 8 and 12 quarters and interaction with sterilization. Test both 1986 institutional and reporting switches separately. Promote a more complex design only when improvements recur across episodes and data definitions without compromising macro fit or accounting. Treat ties as support for the simpler design. Do not select on inflation persistence alone.
