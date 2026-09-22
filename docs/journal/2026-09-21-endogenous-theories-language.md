# "Endogenous theories" vs "heterogeneous theories + selection" (2026-09-21)

**Written by Claude (Opus 5). Not human checked.** Quotes below come from
PyMuPDF text extraction of the cellar PDFs and may contain OCR glitches.

## Question

Slide 17 and the Section 2 header call the second block of the model
"Endogenous, heterogeneous theories", and the irrelevance slide says the
irrelevance result is "Broken if theories are endogenous (Maher 1988; KLS
1996)". Is "endogenous" (a) what actually breaks irrelevance in our model,
and (b) the language Maher and KLS use?

## Findings

### (a) In our model, endogeneity is not the active ingredient

- Endogenous ideas are already present in Section 1: the *post hoc* idea is
  $i^* = \arg\max_i \hat\mu_i$, and the irrelevance result holds anyway.
- What Section 2 adds is (i) theory types $\theta \in \{G, B\}$ and (ii) the
  publication hurdle $\hat\mu_{i^*} > h$. Prop 1 (Darwinian selection) needs
  both: one type makes $P(G \mid \cdot)$ degenerate; no hurdle makes
  $P(G \mid \mathcal{T}) = P(G \mid \mathcal{D}) = $ prior.
- Statistical Learning in Prop 2 is Lemma 2 averaged over types; it is not new
  to Section 2.
- The irrelevance slide already has selection (largest $\hat\mu$ becomes
  well-known). So: selection + homogeneous theorists = irrelevance;
  selection + heterogeneous theorists = Darwinian selection.

### (b) Maher and KLS do not say "endogenous theories"

Checked in `cellar/Meta Science/`: Maher 1988, 1990, 1993; KLS 1992, 1996;
Howson-Franklin 1991. Grep for `endogen*`:

| Paper | hits |
|---|---|
| Maher 1988, 1990, 1993 | 0 |
| KLS 1992 | 0 |
| KLS 1996 | 1 ("endogenizing the research strategy decision") |
| Howson-Franklin 1991 | 0 |

Their actual vocabulary:

- **Maher 1988**: the unit is the *method* that generates the hypothesis and
  the parameter is its *reliability*: "method M1 is known to be either
  completely reliable, or else random." `method` 44 hits, `reliable/reliability`
  20.
- **KLS 1992**: Section 2 is titled "Scientists of Uncertain Abilities":
  "when scientists differ in their abilities (as measured by p and q), and when
  the abilities of a given scientist are unknown to the observer, the argument
  of Section 1 breaks down... the equation will fail in any example where
  scientists have differing, unobservable abilities." `type(s)` 51 hits,
  `abilities` 13, `talented` 5.
- **KLS 1996**: Section 2 is titled "Heterogeneous Scientists": "there are two
  types of scientists, type i and type j. No one knows a given scientist's
  type." The only endogeneity language is Section 3, which endogenizes the
  *theorize-first vs look-first choice* (our $\mathcal{I}$), calling the
  philosophers' fixed-strategy setup "exogenous". That is a different thing
  from endogenous theories, and our model does not do it (we take
  $\mathcal{I}$ as given, as in KLS 1992 / Maher).

## Conclusion

The literature's vocabulary matches "heterogeneous types of unknown ability
+ a conditioning event that filters them", i.e. heterogeneity + selection.
"Endogenous theories" is neither what does the work in our model nor the
cited authors' language. The line "Broken if theories are endogenous (Maher
1988; KLS 1996)" is a mis-attribution.

Suggested replacements (not yet applied):

- Section / divider / plan slide: "Heterogeneous theories and selection"
- Slide 17 title: "Add to model: theory types and a publication hurdle"
- Irrelevance slide: "Broken if theorists differ in unobserved ability
  (Maher 1988; KLS 1992, 1996)"

Caveat: if we ever cite KLS 1996 for "endogenous", it should mean the
endogenous *strategy* choice, which is their Section 3 and gives a stronger
result (the decision to theorize first itself signals type).
