# Who frames prediction vs accommodation as a tradeoff? Differentiation for our paper (2026-09-23)

**Written by Claude (Opus 5.5). Not human checked.** Quotes come from PyMuPDF
extraction of cellar PDFs. Read: Fatollahi 2023 in full; H&S §6 (all 5
cases), §10, and abstract; KLS 1992 §3; KLS 1996 abstract + §3.3-3.4.

## Our paper's tradeoff (for reference)

Abstract: the optimal sequencing "trades off a 'Darwinian Learning' effect
from theorizing first with a 'Statistical Learning' effect from examining the
data first." Big data + mature theory -> post hoc is typically optimal.
Lit review (post_hoc.tex ~l.92-94) says Maher/KLS "conclude that a priori
theorizing is optimal" and that Statistical Learning "is ruled out by the
assumptions in Maher and KLS."

## Map of the literature onto DL vs SL

| Paper | Tradeoff? | "Theorize first" benefit | "Look first" benefit | What drives which wins |
|---|---|---|---|---|
| Maher 88/90/93 | no | reliability signal (= DL) | none | n/a, one-directional |
| Howson-Franklin 91, Howson 84/88, White 03 | no | (argue it's small/illusory, or conditional) | not modeled | n/a |
| Fatollahi 23 | **no, explicitly** ("always") | fewer fitted params -> AIC/BIC bonus | none | gap *grows* with log n (BIC) |
| KLS 1992 | **yes** (planner) | survivors more likely true (= DL) | no wasted rejected theories | # researchers, payoffs of standing/falling bridge |
| KLS 1996 | **yes** ("either regime might be preferred") | separates types (= DL-ish screening) + pay by type | no waste | p+q (cost of TF) vs value of separation |
| H&S 2004 | **yes, case-by-case** | protection vs overfitting; success = evidence of balancing (case 5 = DL) | total evidence (case 4 = SL-ish) | which method each used; "no uniform solution" |

## Details on the tradeoff papers

### KLS 1992 (§3, bridge planner)
- "The advantage of 'theorize first' is that any theory it produces and which
  survives testing has an enhanced probability of being true... The
  disadvantage... is that it might produce a theory that is ultimately
  rejected by the new observation, and is therefore useless."
- Many researchers -> theorize first. Few -> depends on payoffs.
- Tradeoff = credibility vs **waste**. Noise-free observation.

### KLS 1996 (§3.3)
- "either the LL optimum or the TL optimum could dominate the other."
- **Key quote:** "In the absence of any informational problems regarding
  scientists' abilities, it would always be optimal to have everybody look
  first." TF's cost = rejected type-C theories. TF's benefit = separation of
  types: (1) don't build type-j bridges, (2) pay by type.
- "LL is preferable when the costs of theorizing first are high (as when p+q
  is small); TL is preferable when the benefits of separation are high."
- TL dominates TT; LT not incentive-compatible.

### Hitchcock & Sober 2004 (§6 cases, §10)
- Penny = fit D1 then predict D2 (sample split). Annie = fit all of D.
  Note: their "prediction" is still a fitted model, not a theory fixed in
  advance; effectively the train/test tradeoff.
- Abstract: "since accommodation involves making use of relevant evidence,
  accommodation will sometimes be superior to prediction."
- Case 1: same hypothesis -> no difference.
- Case 2: known curves -> compare AIC directly; history irrelevant. (Contains
  the "little harm in treating Annie's curve as though it were fitted... from
  the class of polynomials of degree k_a" line that Fatollahi attacks.)
- **Case 3** (both interpolate): Penny "is providing herself with some
  protection against overfitting... At the same time, she is exposing herself
  to the risk of underfitting... once we learn that Penny's curve in fact does
  fit the new data well... Penny has succeeded in reaping the benefit without
  paying the cost." Explicit over/underfit tradeoff.
- **Case 4** (both use AIC): Annie wins. "Once pains are taken to avoid
  overfitting, there is no residual advantage to prediction over
  accommodation... one should base one's theorizing on all of the data." This
  is SL-like: using more data helps.
- **Case 5** (method unknown): successful prediction is evidence Penny used a
  balancing method: Pr(fit-via-pred | balance) > Pr(fit-via-pred | overfit).
  They present this as filling in Maher: "Maher never says what makes a method
  reliable... We have done this explicitly." = DL with type = {balancer,
  overfitter}.
- Fn 20: even in case 5, Annie might still be better in expectation. "The
  problem has no uniform solution, but must be answered on a case-by-case
  basis."
- §10 Table 1: I (max-fit D) < II (max-fit D1, predict D2); III (AIC on D) >
  IV (AIC on D1).

## Fatollahi 2023 as a foil (no tradeoff)

- EJPS 13:9. "Very Strong Predictivism": prediction *always* gives
  significantly more support, even with full knowledge of hypothesis, data,
  and method. Advantage reduces to simplicity. Prediction defined by
  inessentiality (Worrall, Leplin), not timing.
- Mechanism: the same H can come from {H} (k=0, predicted) or as the MLE of Q
  (k=3, accommodated). Same fit -> AIC gap k, BIC gap (k/2) log n. Penalty =
  number of parameters actually fit to data. Partial prediction: k - r.
- Cites H&S ~12x. Main attack: their "little harm" line (case 2) is
  "incorrect." Says their setup excludes the cases where prediction wins.
- His Objection 4 (large n) answer: AIC gap constant, BIC gap grows. So he
  predicts the *opposite* comparative static to ours.
- Weaknesses (ours):
  - Drops Forster-Sober's /n normalization (fn 11, 20). Per prediction the gap
    is k/n -> 0; only the Akaike weight ratio (e^3) stays fixed.
  - Stipulates that the predictor's H equals the MLE exactly. With informative
    data any O(1) misspecification costs O(n). He conditions on the bet
    paying off.
  - Ignores search: if the predictor tried many singleton theories, the true
    model is the union and the penalty comes back. Our post hoc argmax step
    is exactly this hidden df.
  - Applies Burnham-Anderson Delta thresholds to his half-scale AIC
    (his Delta 3 = B&A Delta 6). BIC magnitude depends on the implicit prior
    (Lindley).

## How we differ (pitch)

1. **We unify both effects in one model with a comparative static.** H&S have
   DL-ish (case 5) and SL-ish (case 4) effects but in separate cases, with "no
   uniform solution." KLS have a tradeoff but the look-first benefit is
   avoiding waste, not better ideas, and nothing depends on noise. We give a
   single condition (Prop 2) and say which way it moves.
2. **Data size / noise is the driver.** Nobody else makes it the key
   parameter. KLS: p+q, # researchers, payoffs. H&S: which fitting method.
   Fatollahi goes the *opposite* direction (predictor's BIC advantage grows
   with log n). Our result: big data -> post hoc optimal. Clean contrast.
3. **Selection/search over N ideas + publication hurdle.** H&S and Fatollahi
   have one theorist fitting one curve; no search over ideas, no hurdle. KLS
   have types but no argmax over ideas. Our post hoc i* = argmax mu_hat is the
   search that both H&S's overfitting and Fatollahi's hidden df are about.
4. **Economics/publication bias framing.** Links to Andrews-Kasy, Abadie,
   Kasy-Spiess, etc. H&S are instrumentalist philosophy of science (AIC). KLS
   are econ but pre-publication-bias literature.

## Risks for our lit review (flag, not yet acted on)

- **KLS characterization.** post_hoc.tex says Maher/KLS "conclude that a
  priori theorizing is optimal" and that SL "is ruled out by the assumptions
  in Maher and KLS." KLS 1996 §3.3 says either regime can dominate and that
  absent info problems look-first is *always* optimal. A KLS-aware referee may
  push back. Possible fix: "KLS show look-first can dominate because
  theorize-first wastes effort; in their model looking first does not improve
  ideas, since observation is noiseless" (check against their model first).
- **H&S not cited.** They already have an offsetting effect to Maher-style
  selection (case 4 vs case 5) and say accommodation "will sometimes be
  superior." Probably should cite and differentiate per points 1-3.
- Fatollahi 2023 is optional; useful as a foil for point 2.

## Sources

- No prior project notes on H&S or Fatollahi; neither is in post_hoc.bib.
- `cellar/Publication Bias/Hitchcock-PredictionversusAccommodation-2004.pdf`
  (BJPS 55(1):1-34; filed under Publication Bias, not Meta Science).
- `cellar/Meta Science/Fatollahi 2023 Predictivism and Model Selection.pdf`.
  Also `Fatollahi 2020 Dissertation Model Selection.pdf` (not read; 2
  background highlights on p. 25).
- `cellar/Meta Science/`: Kahn Landsburg Stockman 1992, 1996; Maher 1988,
  1990, 1993; Howson Franklin 1991; White 2003.
- Other cellar papers citing H&S: Novel_Confirmation_and_the_Underdetermination
  (15 mentions), Rubin 2017 HARKing (7), Rubin & Donkin 2024, Rubin 2022,
  Hollenbeck & Wright 2017, Hardwicke & Wagenmakers 2022.

## TODO
- Check KLS model details: is look-first in KLS literally noise-free / is
  there any sense in which looking improves the theory?
- Decide on wording for the KLS sentence and whether to add H&S (+ Fatollahi)
  to bib and lit review.
- Skim Fatollahi 2020 dissertation for anything beyond the 2023 paper.
