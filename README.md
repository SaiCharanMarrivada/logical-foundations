# Software Foundations, Vol. 1: Logical Foundations (my solutions)

Working through [Logical Foundations](https://softwarefoundations.cis.upenn.edu/lf-current/index.html)
in Rocq 9.2. The book's own description of these files is in [`README`](README).

> **Keep this repository private.** The Preface asks readers not to post
> solutions anywhere public, especially where search engines can find them.

## Progress

- [x] 1. Basics: Functional Programming in Rocq
- [x] 2. Induction: Proof by Induction
- [x] 3. Lists: Working with Structured Data
- [x] 4. Poly: Polymorphism and Higher-Order Functions
- [x] 5. Tactics: More Basic Tactics
- [x] 6. Logic: Logic in Rocq
- [ ] 7. IndProp: Inductively Defined Propositions
- [x] 8. Maps: Total and Partial Maps
- [ ] 9. ProofObjects: The Curry-Howard Correspondence
- [ ] 10. IndPrinciples: Induction Principles
- [ ] 11. CurryHoward: A Formal Development of the Curry-Howard Correspondence
- [ ] 12. Rel: Properties of Relations
- [ ] 13. Imp: Simple Imperative Programs
- [ ] 14. ImpParser: Lexing and Parsing in Rocq
- [ ] 15. ImpCEvalFun: An Evaluation Function for Imp
- [ ] 16. Extraction: Extracting OCaml from Rocq
- [ ] 17. Auto: More Automation
- [ ] 18. AltAuto: A Streamlined Treatment of Automation

## Build and grade a chapter

Rocq 9.2 has no `coqc`; use `rocq compile`. Compile chapters in order,
since each one loads the compiled previous chapter.

```sh
rocq compile -Q . LF Logic.v && rocq compile -Q . LF LogicTest.v
```

In the grader output, every exercise should read
`Closed under the global context`. Watch for `Missing`, `Type: wrong`,
or axioms other than the allowed ones (an `Admitted` shows up as an axiom).

Remaining placeholders in a chapter:

```sh
grep -n 'Admitted\.' Logic.v
```

## Revision material

- **Slides:** `RevisionSlides/RevisionSlides.tex` (Beamer; STIX Two + Lilex).
  Build with `lualatex RevisionSlides.tex` twice, inside `RevisionSlides/`.
- **HTML notes with my proofs:**

  ```sh
  mkdir -p MyNotes && rocq doc --html --toc -Q . LF -d MyNotes Basics.v Induction.v Lists.v Poly.v Tactics.v Logic.v
  ```

Both outputs are git-ignored; rebuild them from source.
