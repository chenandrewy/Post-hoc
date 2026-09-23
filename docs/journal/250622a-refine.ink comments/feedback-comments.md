# Proofreader Feedback

## Comment 1

**Indirect connection between the model's contribution and an empirical finding**

"Breaking this irrelevance helps us understand the empirical findings of Chen, Lopez-Lira, and Zimmermann (2024), which shows that asset pricing theories add little value for selecting strategies with strong post-research performance (see also Chen and Dim (2025))."

**Message:** The link between "breaking this irrelevance" and explaining an empirical finding where "theory adds little value" may be counterintuitive to readers at this stage. The logic—that breaking the irrelevance allows the model to identify conditions (e.g., weak Darwinian learning) under which a priori theory is not valuable—could be stated more directly to pre-empt confusion.

---

## Comment 2

**Potentially flawed argument in the proof of Lemma 1**

"Proof. The LHS can be written as

$$
E\left(\mu_{i} \mid i=\arg \max _{j \in S} \hat{\mu}_{j}\right)+E\left(\varepsilon_{i} \mid i \in S,\left\{\varepsilon_{i}>\hat{\mu}_{j}-\mu_{i}, \quad \forall j \in(S \backslash\{i\})\right\}\right)
$$

The first term is the RHS of Equation (5). Thus we just need to show the second term is positive."

**Message:** The decomposition of the left-hand side (LHS) in the proof of Lemma 1 is unclear. Let $i^* = \arg \max_{j \in S} \hat{\mu}_j$. The LHS is $E[\hat{\mu}_{i^*}]$. By linearity of expectation, this decomposes into $E[\mu_{i^*}] + E[\varepsilon_{i^*}]$. The proof, however, presents a different decomposition where the second term is not clearly equivalent to $E[\varepsilon_{i^*}]$. The notation for this second term is confusing and seems to conflate the expectation of the error for the winning idea, $E[\varepsilon_{i^*}]$, with the conditional expectation of the error for a fixed idea $i$, given that it wins.

---

## Comment 3

**Potentially confusing notation in proof of Lemma 1**

"The LHS can be written as

$$
E\left(\mu_{i} \mid i=\arg \max _{j \in S} \hat{\mu}_{j}\right)+E\left(\varepsilon_{i} \mid i \in S,\left\{\varepsilon_{i}>\hat{\mu}_{j}-\mu_{i}, \quad \forall j \in(S \backslash\{i\})\right\}\right)
$$

The first term is the RHS of Equation (5). Thus we just need to show the second term is positive.

The second term is positive because $E\left(\varepsilon_{i} \mid i \in S\right)=0$, and because the second condition on $\varepsilon_{i}$ cuts off the lower tail of the distribution."

**Message:** The notation in the proof's decomposition could be clarified. The index $i$ appears to be used in two ways: as the random index of the maximizing idea, and as a fixed index within the conditioning statement. This makes the expression for the second term, $E\left(\varepsilon_{i} \mid i \in S,\left\{\varepsilon_{i}>\hat{\mu}_{j}-\mu_{i}, \quad \forall j \in(S \backslash\{i\})\right\}\right)$, difficult to parse. Furthermore, the argument relies on $E\left(\varepsilon_{i} \mid i \in S\right)=0$. It would be clearer to ground this in the unconditional expectation $E(\varepsilon_{i})=0$, since the set $S$ is exogenous.

---

## Comment 4

**Potentially oversimplified argument in proof of Lemma 2**

"Proof. The LHS can be written as

$$
E\left(\mu_{i} \mid i \in S,\left\{\mu_{i}>\hat{\mu}_{j}-\varepsilon_{i}, \quad \forall j \in(S \backslash\{i\})\right\}\right)
$$

The second condition in this expression cuts off the lower tail of the distribution of $\mu_{i}$. Thus, this expression exceeds the expectation of $\mu_{i}$ conditioning on $i \in S$ alone, which is the RHS of Equation (7)."

**Message:** The proof's argument that the condition $\mu_{i}>\hat{\mu}_{j}-\varepsilon_{i}$ "cuts off the lower tail of the distribution of $\mu_{i}$" is an oversimplification, as the bound is stochastic. While the conclusion is correct, the argument as stated glosses over statistical dependencies. A more explicit justification, perhaps using the law of iterated expectations, would be more rigorous.

---

## Comment 5

**Ambiguity in the setup for the irrelevance result**

"To model limited attention, suppose a priori theory actually involves two steps. First, the researcher selects $i \in S$ (applies theory). Then, the reader reads only about $i$ with the largest $\hat{\mu}_{i}$ (perhaps through a screening process, like peer review)."

**Message:** The description of the two-step process for a priori theory with limited attention is confusing. It suggests a single researcher selects an idea $i$, after which a reader selects the one with the largest $\hat{\mu}_{i}$. This is contradictory if the reader only sees one idea. While the subsequent equation correctly implies selection over a population of a priori studies (by taking an $\arg \max$ over $S$), the prose should be clarified to reflect this population-level interpretation to avoid ambiguity.

---

## Comment 6

**Specification of the post hoc theorizing process**

"If theory is done post hoc, researchers combine a priori recommended ideas $i^{*} \mid T, \mathcal{O}$ with measured quality $\hat{\mu}_{i}$ to generate a selected idea $i^{*} \mid T, \mathcal{D}$. I allow this process to be general, but assume the following restriction:

$$
P\left(i^{*}=\arg \max _{i \in S} \hat{\mu}_{i} \mid B, \mathcal{D}\right)=1.0
$$"

**Message:** The description of the post-hoc theorizing process ($i^{*} \mid T, \mathcal{D}$) could be clarified. The text states this process combines a priori recommendations with data. For bad theories, it is not immediately obvious how Equation (10) follows from this principle. More importantly, the specific mechanism for good theories ($i^{*} \mid G, \mathcal{D}$) is left undefined in the main text, with a concrete assumption only appearing later in the description of Figure 2. Clarifying this mechanism upfront would help the reader grasp the "Statistical Learning" concept more easily.

---

## Comment 7

**Potential notational inconsistency in the CLZ example**

"We do not know if the peer-reviewed ideas were generated by $G$ or $B$ theories. In contrast, we can think of the data-mined ideas as $\hat{\mu}_{i^{*}} \mid B, \mathcal{O}$. As powerfully demonstrated by Novy-Marx and Velikov (2025), anyone can add text to these ideas and call it a theory."

**Message:** The mapping of the CLZ example onto the model's notation appears inconsistent. Data-mined ideas are described as being conditioned on $\mathcal{O}$, which the model defines as an a priori (no data) process. This is counterintuitive, as data mining is a post-hoc activity that should correspond to conditioning on $\mathcal{D}$.

---

## Comment 8

**Clarity of the proof for Proposition 1**

"Proof. Apply Bayes rule to the LHS and simplify to yield

$$
\frac{P\left(\hat{\mu}_{i^{*}}>h \mid G, \mathcal{O}\right)}{P\left(\hat{\mu}_{i^{*}}>h \mid B, \mathcal{O}\right)}>\frac{P\left(\hat{\mu}_{i^{*}}>h \mid G, \mathcal{D}\right)}{P\left(\hat{\mu}_{i^{*}}>h \mid B, \mathcal{D}\right)}
$$

Lemma 3 shows that the LHS is greater than 1.0. But since bad theories always select the largest $\hat{\mu}_{i}$ post hoc (Equation (10)), the RHS is at most 1.0."

**Message:** The final step of the proof for Proposition 1, which claims the RHS ratio is at most 1.0, is difficult to follow from the preceding text. The claim rests on an unstated assumption about the behavior of good theories under post-hoc ($\mathcal{D}$) analysis—specifically, that they constrain the search over ideas more than bad theories do. This assumption is clarified later in the description of Figure 2, but it should be stated before the proposition to make the proof's logic transparent.

---

## Comment 9

**Potentially confusing analogy**

"An interesting feature of Proposition 1 is that it shows a virtue of publication bias. While requiring $\hat{\mu}_{i^{*}}>h$ leads to biased estimates, it helps weed out bad theories. This result is closely analogous to Lemma 1."

**Message:** The analogy to Lemma 1 could be clarified. Lemma 1 frames selection on a noisy signal as a problem (creating biased estimates), while Proposition 1 frames it as a benefit (weeding out bad theories). While the underlying statistical mechanism is the same, calling the results "closely analogous" without this clarification can be jarring, since their roles in the paper's argument are opposite.

---

## Comment 10

**Connection between sample size and variance of quality**

"Larger datasets can be modeled as a higher dispersion of actual quality $\mu_{i}$. To see this, note that a natural definition of the publication $h$ fixes it at 2.0, implying that $\hat{\mu}_{i}$ is a t -statistic, and thus $\operatorname{Var}\left(\varepsilon_{i}\right)$ is fixed at 1.0."

**Message:** The argument that larger datasets can be modeled as a higher $\operatorname{Var}(\mu_i)$ is a key step in the paper's logic, but the current explanation is quite compressed. The reasoning could be clarified by more explicitly detailing how normalizing by a standard error, which shrinks with sample size, translates an underlying distribution of effects into a distribution of true t-statistics ($\mu_i$) whose variance grows with the sample size.

---

