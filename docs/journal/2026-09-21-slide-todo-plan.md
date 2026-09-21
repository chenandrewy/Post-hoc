# Slide TODO plan (2026-09-21)

Grouping of the `\hl{}` notes in `slides/slides.tex` into work streams.
Each task quotes its `\hl{}` text verbatim, under the frame title.
A task is checked when its `\hl{}` note is gone from `slides.tex`.

## Order

- [x] 1. **A1 global-sweeps** (agent worktree) runs while human does **H1 intro-unify** on `slides/umd`.
- [x] 2. Merge A1. Human specifies the model-to-CLZ mapping for A2.
- [ ] 3. **A2 setup-clz** and **A3 figures** (agent worktrees) run in parallel while human does **H2 popper**.
- [ ] 4. Merge A2, A3. Human does **H3 key-argument**, then **H4 motif** (touches many slides, so last).

## Human tasks (on `slides/umd` directly)

**H1 intro-unify** — narrative decisions, agent drafts only
- [ ] H1a "A paradox": `unify with previous slides intro slides`
- [ ] H1b "This paper: a Bayesian model of the paradox": `unify with previous slides intro slides`
- [ ] H1c "Related literature": `consider: explaning more of the philsophy lit, including Keynes. unify with prev slides`
- [ ] H1d "Maher and KLS push further": `encrich slide. audience won't know these papers. add quotes or big picture of lit`

**H2 popper**
- [ ] H2a "Aside: Popper and HARKing": `improve all around. unify with next slide`

**H3 key-argument**
- [ ] H3a "Optimal post hoc theory": `manually revisit. can we make this cleaner? this is the key result`
- [ ] H3b "Optimal theorizing in modern economics": `manually revisit. how can we make this argument more cleanly?`

**H4 motif**
- [ ] H4a "Two effects": `consider weaving medeleev vs planck throughout`

## Agent tasks (worktrees in `.wt/<name>`, branched off `slides/umd`)

- [x] **A1 global-sweeps** — mechanical
    - A1a "A priori theorizing is the unbiased ideal": `remove excess spacing around theorem boxes. do this for all slides`
    - A1b "An irrelevance result": `check klamer cite.` `check cites for all papers mentioned`
    - A1c "Heterogeneity of theories": `add section intro slide`

- [x] **A2 setup-clz** — needs the mapping from step 2
    - A2a "Setup": `make clearer, particularly $S$ def`
    - A2b "Setup": `add slide mapping $\hat{\mu}$ and $\mu$ to CLZ`
    - A2c "Setup: theory = data input + theory type": `clarify: spread out on two slides, show timing`
    - A2d "Heterogeneous theories => heterogeneous measured quality": `add slide show CLZ figure again to illustrate lemma`

- [ ] **A3 figures**
    - A3a "Lemmas 1 and 2 in a simulation": `maybe: explore swapping y and x axes.`
    - A3b "Examples of Lemma 2": `add illustration of some sort`
