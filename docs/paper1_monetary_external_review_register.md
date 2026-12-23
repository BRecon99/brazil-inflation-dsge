# Monetary, fiscal and external review register

19 December 2026 | Paper I, with continuity through Papers II and III

Companion to [the Script 07 decisions](paper1_structural_review_decisions.md) and [master claims](paper1_master_claims.csv). The research agenda is agreed. Every empirical test below remains pending independent validation. No model, data or registry change follows from this note. The frozen 26-equation model is A0. Keep prior decisions on GDP reconciliation, investment imports, fuel inside Z, wage versus price indexation and competing explanations.

## Selection protocol

Compare on common samples with documented coverage, sources, frequency, annualization, timing, transformations, missingness and limitations. Record estimates, uncertainty, diagnostics, failures and rejected variants alongside the claims matrix. Prefer the simpler admissible model when differences in predictive performance and historical fit are small relative to uncertainty. Report inconclusive or unidentifiable cases. Require multiple observables, not inflation persistence alone. Historical regressions and model counterfactuals answer different questions.

## Outstanding decisions and empirical tests

Numbers refer to the 17 design questions. Test IDs retain the prior discussion. Preferred means a starting candidate only.

| # | Working direction | Evidence or decision needed |
|---|---|---|
| 1 | Consolidate monetary functions of BCB and Banco do Brasil | Map Conta de Movimento, Treasury, BNDE, SOEs and other counterparties by era. Eliminate internal claims only within a common perimeter. |
| 2 | Keep IG separate from G | F1. Trace domestic issues, external loans, internal funds and directed credit. Separate primary funding from secondary-market purchases. |
| 3 | Test directed credit L | M5. Identify actual SOE exposure versus other lending. Compare omission, proportional response to IG and persistent response. |
| 4 | MIU, domestic bonds and no explicit commercial bank or household foreign bond | Distinguish household liquidity M from monetary base H. Interest-bearing savings enter next-period resources. Prevent duplicate deposit/bond counting. |
| 5 | M = multiplier times H | M2. Compare fixed and varying multiplier, currency and deposits, financial substitution, overnight and remonetization across eras. |
| 6 | Prefer utility restrictions | M1. Compare restricted versus free consumption elasticity and rate semi-elasticity. Settle nominal opportunity cost, log gross versus net rate deviations and positive trend inflation. |
| 7 | Desired rate and realized rate may differ | E2. Compare direct implementation with liquidity-based implementation. Identify which instrument adjusts. |
| 8 | Imperfect sterilization is a priority hypothesis | M3/M4. Reconcile transactions, estimate offset of FX versus domestic credit, separate valuation, test lagged/asymmetric responses and instrument constraints. |
| 9 | Indexed crawl | E1. Lagged inflation differential versus smoothed target. Compare imported prices with independent partner inflation. Handle pre-crawl, maxi-devaluation and pre-fixation separately. |
| 10 | Smoothed inflation and crawl-gap reaction, no output gap initially | E2. Compare inflation-only, old external-cost term, crawl gap and combined. Test stronger FX response in common units, standardized contributions and historical decompositions. Small gaps can reflect successful intervention. |
| 11 | Endogenous reserves | E3. Intervention on crawl deviation with/without reserve rebuilding. Compare rate-only, FX-only and dual instruments. Check pressure, reserve feasibility and regime changes. |
| 12 | Separate gross debt, reserves and net debt | D01/D02. Reconcile public, private, SOE and monetary liabilities, maturity, currency, gross versus net reserves and GDP timing. |
| 13 | Compete RP5 A–E | RP1–RP3 below. Preserve debt-only benchmark. |
| 14 | Test imperfect mobility | E4. Identify relevant borrowers, market access, controls, maturities, taxes and rate differentials. Test UIP after RP and propagate first-stage uncertainty. |
| 15 | Distinguish credit supply from price | E5. Compare observed international lending and funding conditions with a separate availability shock only if supported. Distinguish 1979 transition from 1982 rationing. |
| 16 | Separate marginal cost and servicing | F1. Compare new-loan rates with effective interest on inherited liabilities, floating-rate resets, maturity and reserve earnings. |
| 17 | Joint fiscal and monetary closure | F2/F3. Test sterilization costs, domestic debt rollover, loss of external financing and substitution toward taxes, spending adjustment, domestic debt or base money. Weak inflation response alone cannot identify fiscal dominance. |

## Script 008/08 acceptance checklist

- [ ] Preserve and reproduce legacy 1970–72 net and gross debt ratios, .001 quarterly debt closure and .0001/.01 sensitivities. No debt-change loading or relative global debt in preferred candidates. Reconcile with Scripts 01, 09, 10, 13, 14a and 99.
- [ ] Resolve the numerator first. Script 08 labels Bresser Table 4 debt/GDP gross then multiplies by Serra net/gross. Check original edition, notes and implied nominal GDP against independent dollar GDP. [Bresser parallel Table 8.5](https://bresserpereira.org.br/books/developmentcrisis/8-the-crisis-of-the-1970s.pdf#page=12) gives 15.2% in 1978. [Batista Jr. Table 11](https://documents1.worldbank.org/curated/en/708191468744077018/pdf/multi-page.pdf#page=27) explicitly defines 15.2% as medium/long debt less gross reserves over GDP. Other years differ. This is a warning, not a resolution for 1970–72. Show both interpretations and independently reconstructed ratios. Never subtract reserves twice.
- [ ] Retain 1964–80 annual panel. Target 1968–80 pre-oil extension, no invented quarters. Preserve provenance, release vintage, source conflicts, dates, units, stock versus flow, common GDP denominator, debt/reserves coverage and CA surplus-positive sign. Separate valuation from FX purchases. CA includes primary and secondary income. Avoid counting interest twice. Distinguish debt versus other inflows. Debt less reserves is not full negative NIIP.
- [ ] Bring exploratory RP5 audit and historical extension into reproducible repository-relative R work. Verify provisional Abreu–Fritsch 1968–73 flat observations, 1972 anchor, Bacha partial 1974, Sachs/Fishlow, FGV quarterly 1974Q2–1979Q2 including 1978Q3 transcription and effective-cost series separately. Check OECD CA and SGS 3560/3563 coverage. No pooled duplicate observations. Match quarterly rates to quarter-end stocks and document GDP scaling.
- [ ] Keep TB3MS decomposition for replication. With Eurodollar proxy i*, add country spread only after checking benchmark basis. Reserve vartheta* for LIBOR minus TB3MS and L for credit. Recenter shocks consistently, check quoted rates versus effective conversion and preserve missing observations.
- [ ] RP1/RP2. A net debt, B net debt + CA, C gross debt and reserves + CA, D log gross debt/reserves, E D + CA. Compare gross-only and reserves-only diagnostics. With surplus-positive CA and negative reserve loading, test equal debt and reserve magnitudes, zero reserve and CA loadings, positive coverage-risk slope and 1979 stability. Check near-zero reserves. Compare lagged versus current, denominators, influential years, small-sample intervals, common-sample forecast errors and forward holdouts where estimable. Flag collinearity and leakage. Seven principal annual observations cannot settle a rich regime model. Keep unidentified parameters deferred.
- [ ] RP3 belongs to subsequent UIP validation. Deliver matched inputs now. Compare conventional, sovereign-adjusted, finite-mobility and residual-wedge UIP. Separate expected depreciation from realized forecast errors. Use real-time crawl forecasts, available expectations and model-consistent forecasts. Do not fit an unconstrained wedge as evidence for parity.
- [ ] Validate clean runs, hashes, identities, missingness, source crosswalk, benchmark arithmetic, downstream schemas and independent replication. Update F01/D01/D02 and linked claims, audit documentation and candidate outputs. Only Script 99 writes the registry. Leave frozen Dynare unchanged.

## Monetary implementation and cross-paper tests

Preserve base issuance SG = change in H / P, real balance accumulation and inflation tax separately. Split reserve purchases, securities trades, directed credit and other flows, net worth, valuation and transfers. Central bank foreign debt is a subset where already included. Consolidate Treasury financing without treating FX acquisition as additional fiscal revenue. Compare Mehrling-inspired balance-sheet size, composition and cycles in nominal, real and GDP units while retaining the small-open-economy NK framework.

A0 frozen. A1 endogenous reserves with unrestricted target implementation. A2 partial implementation. A3 explicit financing or securities constraints. Vary one mechanism at a time. Given initial transaction injection J, compare actual net security purchases equal to a fraction of desired base change less J, i.e. lambda times (desired change minus J), in deviations. Distinguish this coefficient from an empirical FX-offset fraction. Clear MIU at the realized rate. Do not independently fix money supply and the realized policy rate. Test whether an injection at prior prices produces inflation or depreciation and whether indexation propagates it. Determine admissible fiscal response and financing residual for each regime.

Keep two cross-paper hypotheses falsifiable. Petrodollar inflows may cushion immediate pressure while raising future exposure. Sterilization may shift the burden into future fiscal servicing depending on returns, maturity and rollover. Run matched experiments for oil × II PND, wage indexation × accommodation, oil × sterilization, petrodollars × public investment, petrodollars × sterilization, global rates × gross debt, reserves × premium, sterilization × future servicing, PAEG × policy regime and FX × wage indexation. Also compare oil, export and foreign-rate shocks with CA loading off/on and credit-supply shocks. Separate 1964–67, 1968–72, 1973–74, 1975–78 and 1979–80 descriptively. Reserve the 1982 rupture for Paper II.

## Domestic debt research question D04 and Script 13 return checks

- [ ] D04. Did increasing debt indexation reduce the government's ability to liquidate domestic debt through unexpected inflation, thereby increasing subsequent financing pressures? See D03 and D04 in the claims matrix. Compare identical inflation surprises on inherited portfolios, holding maturity and starting market value fixed. Vary the predetermined effective indexed share and lag of correction. Separate the real valuation effect from cash payments and track new borrowing, BCB credit and monetary financing over one to four quarters. Test indexation crossed with accommodation. Reject the full chain if smaller erosion fails to raise financing requirements. Control primary balances, output growth, refinancing conditions and changes in investor demand. Use prior information to estimate surprises and flag weak historical identification.

Before selecting rdom_ss in Script 13, revisit 09 if any mapping fails. Keep 1.019141% quarterly as the historical benchmark.

- [ ] 13-R1. Separate the observed overnight money-market proxy from the policy instrument. Check timing, market access and the 1974 start.
- [ ] 13-R2. Identify the household savings return and consistent Euler discount factor. Compare accessible instruments, ex-ante inflation, maturity, compounding and taxes against the ex-post ORTN/LTN proxy.
- [ ] 13-R3. Reconcile the effective Treasury servicing cost with issue discounts, indexed principal, coupons and maturities. Separate gross Treasury from consolidated outside-sector payments. Avoid charging monetary correction twice.
- [ ] 13-R4. Test whether one steady-state return can serve all roles. Compare 1968–72 with adjacent windows and instrument weights, the Fisher relation, MIU opportunity cost and the return on sterilization securities. If incompatible, reopen 09 before 99 and document any supported spread or revised mapping.

## Approved domestic bond design and Paper II hypotheses

The preferred research design keeps one domestic claim. Compare B0 nominal, B1 full contemporaneous correction on the indexed share, and B2 lagged imperfect correction (preferred candidate). Keep separate rules for wage, price and bond resetting. A common lag structure is an analogy, with contract-specific timing and coverage. See [09.5 and 09.6](script09_bond_euler.md). No new optimizing bank, firm debt choice or capital stock. Keep D04 and 13-R1 to R4 open.

For the late 1980s, record the following as untested Paper II hypotheses. Use data from that period before transferring any calibration. Compare interactions at common shocks, initial conditions and fiscal paths. Test alternative external disruptions and fiscal shocks.

- [ ] II-1. Did wage and price indexation reinforce one another? Run a two-by-two comparison and measure the interaction in cumulative inflation, duration, output and real wages. Check whether shortening reset intervals amplified the effect.
- [ ] II-2. Did automatic financial correction or shorter repricing weaken the effect of a discretionary rate change on expected real returns, demand and inflation? Separate the compensating nominal adjustment from the policy innovation. Reject attenuation if real transmission remains equally strong.
- [ ] II-3. Extend D04. Test erosion of inherited debt, rollover costs, real money demand and real seigniorage separately. Indexed alternatives may induce substitution away from base money and shrink the base for the inflation tax. Compare gross issuance revenue, real balances and net fiscal relief after servicing and sterilization costs. Higher indexed service alone does not prove lower seigniorage.
- [ ] II-4. Did defending the crawl deplete usable reserves, raise debt relative to reserves and increase borrowing costs, depreciation pressure and inflation? Compare defense with greater flexibility under identical export, foreign-rate and credit-supply shocks. Separate intervention from valuation and debt payments. Track sterilization and the possible monetary contraction from FX sales. Test whether the change in reserves preceded the premium response.
- [ ] II-5. Cross financial and wage-price indexation with FX defense and fiscal accommodation. Require incremental joint fit for debt service, real money balances, reserves, spreads, wages, output and prices. Retain the simpler specification if extra interactions do not help.

## Script 10 research closeout, 23 December 2026

[Audit and verification](script10_audit_closeout.md) cover M01, M03, M04 and G04. B is the preferred net FX position baseline, C the endogenous deposit challenger. Preserve gross reserves in vulnerability tests. Match deposit flows before varying behavior. Retain the 1979 break and separate policy changes from international shocks. Keep M02 and D04 open for Script 13. Do not promote a fiscal allocation, sterilization coefficient or FX deposit elasticity from these screens.

## Sequence and completion

Resume 008/08, 009/09, 010/10, 011/11, 012/12, 013/013a/13, 014/14/14a and 99. Add 015/15 monetary accounts and sterilization, 016/16 credit supply and UIP, 17 joint FX policy, 18 stock-flow checks and 19 architecture comparison only if existing scripts cannot cover them cleanly. Preserve original repository paths. Test the partial block before full integration.

Require reconciled social accounts, auditable calibrations, nonlinear steady state and independent equations, determinacy and regime feasibility, joint fit to output, inflation, wages, money, debt, spreads, FX and reserves, and robust counterfactuals. Distinguish latent states and observable measurements. BK failure alone does not demonstrate historical hyperinflation.

After simulations, compare Brazil against Latin America excluding Brazil, individual peers and appropriate world benchmarks for inflation, GDP and per capita growth, money, CA, debt, reserves, terms of trade, real rates and public investment. Document comparability and separate shared shocks from country-specific patterns without inferring causality from charts.
