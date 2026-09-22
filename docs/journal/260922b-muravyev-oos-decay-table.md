# Out-of-sample decay by field, Muravyev (2026) (2026-09-22)

**Written by Claude (Opus 4.8). Not human checked.** Table transcribed from a
screenshot the user supplied; column definitions below are quoted/paraphrased
from the paper text. Numbers still worth verifying against the source PDF.

## Source

Dmitriy Muravyev, "Does Empirical Finance Replicate?" (University of Illinois
Urbana-Champaign). Column definitions here are from the 2026-09 version:
`cellar/Replication/Muravyev,2026-09.pdf` (an earlier Aug draft is at
`cellar/muravyev,2026-08.pdf`). Marked *preliminary — do not cite or circulate
without permission*.

The paper attempts to replicate the main result of every empirical paper
published in JF, JFE, and RFS from 2000–2020, first in each paper's original
sample and then in subsequent (out-of-sample) years, via an autonomous LLM
pipeline with independent audits.

## Table: "Out-of-sample decay spans all fields"

Screenshot saved alongside this entry as
`260922b-muravyev-oos-decay-table.png`.

|                    | Category match: IS | OOS   | OOS adj. | Coeff. ratio: IS | OOS  |
|--------------------|--------------------|-------|----------|------------------|------|
| Asset pricing      | 80.9%              | 35.8% | 46.2%    | 0.95             | 0.42 |
| Corporate finance  | 69.2%              | 48.4% | 51.0%    | 0.89             | 0.49 |
| Intermediation     | 69.0%              | 41.3% | 49.7%    | 0.84             | 0.48 |
| Investments        | 71.5%              | 42.8% | 38.1%    | 0.97             | 0.45 |
| Microstructure     | 69.9%              | 58.1% | 52.7%    | 0.87             | 0.46 |
| Household / other  | 75.7%              | 54.6% | 61.1%    | 0.98             | 0.82 |

Caption / takeaway line: "Five of six field groups retain less than half their
published magnitude."

Note: the paper's own headline table is cut by **original-strength quartile**,
not by field. This screenshot is a by-field cut; the column definitions are the
same.

## Column definitions (from the paper)

The two blocks measure genuinely different things — one is a discrete hit rate,
the other a continuous magnitude — so neither is an arithmetic function of the
other.

**Category match** — a *hit rate*. Each estimate is binned into one of three
categories: negative-and-significant, insignificant, or
positive-and-significant (5% level, or the paper's stated one-sided
convention). An estimate "matches" if the replication lands in the *same*
category as published. The column is the mean paper-level share of key
estimates that match (papers equal-weighted). Example from the text: "If three
of four originally positive and significant coefficients retain that category,
the paper's match is 0.75."

- **IS** = published → in-sample replication match.
- **OOS** = published category recovered in later (out-of-sample) data.
- **OOS adj.** = precision-adjusted OOS. Later samples are shorter, so
  significance decays *mechanically*. This column holds standard errors at their
  in-sample level and re-evaluates the later coefficients, isolating the
  non-mechanical decay. Overall it raises the match from 42% to 48%. (A
  complementary "no-decay" benchmark that instead holds the IS *coefficients*
  fixed predicts 61%, well above what is observed.)

**Coefficient ratio** — a *magnitude*. Median across papers of the paper-mean
replicated ÷ original coefficient, sign-oriented so the published sign is
positive; winsorized at the pooled 1st/99th percentiles. Explicitly, per the
paper: *"Coefficient ratios do not depend on window length."*

- **IS** = in-sample coefficient / original published coefficient.
- **OOS** = later coefficient / **original published** coefficient (not / IS).

## Why the columns are not related by a simple formula

The user asked whether `Coeff. ratio OOS` equals `Category IS × Category OOS`,
or `Category OOS / Category IS`. Neither holds (checked numerically; both are
off, and not by a constant factor). Reasons:

1. **Different units.** Category match is a share of estimates that fall in the
   right sign-and-significance bin; coefficient ratio is a magnitude. A result
   can keep its sign and significance (category match ✓) while shedding most of
   its magnitude (low coeff ratio), or vice versa — they are logically
   independent.
2. **Different denominators.** The OOS coefficient ratio is measured against the
   *original published* coefficient, not against IS. So the quantity that
   captures magnitude *decay* is `Coeff OOS / Coeff IS` (later ÷ in-sample),
   whereas `Category OOS / Category IS` is decay of a hit rate. Different
   numerators, different denominators.
3. **Window-length dependence differs.** Category match decays partly
   mechanically with shorter post-sample windows (which is exactly what
   `OOS adj.` corrects for); coefficient ratios do not depend on window length
   at all.
