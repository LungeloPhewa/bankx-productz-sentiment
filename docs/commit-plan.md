# Development and commit plan

One focused task per day, each ending in a commit (and a push) that leaves the repository in a working state. This is the plan for doing the work *yourself*. Make each commit on the day you actually complete and check that task. Do not back-date commits: a faithful history is part of reproducibility.

Conventional prefixes: `feat:` (new analysis), `fix:`, `docs:`, `test:`, `build:` (environment), `ci:`.

## Setting up once

```bash
git init -b main
git remote add origin git@github.com:LungeloPhewa/bankx-productz-sentiment.git
```

In the GitHub repository, set **Settings → Pages → Source: GitHub Actions**.

## Day-by-day

| Day | Task | Files to `git add` | Commit message |
|---|---|---|---|
| 1 | Project skeleton, licence, ignore rules | `.gitignore .dockerignore LICENSE LICENSE.md bankx-productz-sentiment.Rproj DESCRIPTION README.md` | `build: initialise project structure and licence` |
| 2 | R environment | `renv.lock .Rprofile renv/activate.R renv/settings.json renv/.gitignore` | `build: pin R packages with renv` |
| 3 | Utilities and seeds | `R/00_utils.R` | `feat: add constants, per-task seeds and plotting theme` |
| 4 | Data-generating process | `R/01_simulate.R tests/testthat/setup.R tests/testthat/test-simulation.R tests/testthat.R` | `feat: hierarchical simulator for Product Z tweets with tests` |
| 5 | Generate and checksum corpus | `data-raw/simulate_corpus.R data/raw/` | `feat: generate corpus and record MD5 checksum` |
| 6 | Preprocessing | `R/02_preprocess.R tests/testthat/test-text.R` | `feat: regex cleaning, tokenisation and amended stop words` |
| 7 | Exploration | `R/03_explore.R` | `feat: frequencies, Zipf fit and weighted log-odds` |
| 8 | Lexicon methods | `R/04_lexicon.R` | `feat: Bing + domain lexicon with negation window and metrics` |
| 9 | Features | `R/05_features.R` | `feat: stratified split and BoW / TF-IDF representations` |
| 10 | Classifiers | `R/06_models.R tests/testthat/test-models.R` | `feat: naive Bayes, elastic net and CART experiments` |
| 11 | Python environment and neural models | `requirements.txt R/07_neural.R` | `feat: keras3 embedding, CNN and BiLSTM classifiers` |
| 12 | Topic models | `R/08_topics.R` | `feat: Gibbs LDA and EM mixture of unigrams with BIC` |
| 13 | Insight models | `R/09_insights.R` | `feat: ITS, multinomial logit, NB engagement and priority matrix` |
| 14 | Reporting helpers and pipeline | `R/10_reporting.R _targets.R` | `feat: targets pipeline and reproducibility checks` |
| 15 | Book skeleton | `_quarto.yml _common.R references.bib index.qmd chapters/references.qmd` | `docs: Quarto book configuration and summary` |
| 16 | Chapters 1–3 | `chapters/01-introduction.qmd chapters/02-data.qmd chapters/03-preprocessing.qmd` | `docs: introduction, data and preprocessing chapters` |
| 17 | Chapters 4–5 | `chapters/04-exploration.qmd chapters/05-lexicon.qmd` | `docs: exploration and lexicon chapters` |
| 18 | Chapters 6–7 | `chapters/06-supervised.qmd chapters/07-neural.qmd` | `docs: supervised and neural model chapters` |
| 19 | Chapters 8–9 | `chapters/08-topics.qmd chapters/09-insights.qmd` | `docs: topic model and insight chapters` |
| 20 | Docker and Makefile | `Dockerfile Makefile` | `build: Docker image and Makefile for one-command builds` |
| 21 | Reproducibility chapter | `chapters/10-reproducibility.qmd` | `docs: reproducibility chapter` |
| 22 | Conclusion and appendices | `chapters/11-conclusion.qmd chapters/A-code-reference.qmd chapters/B-ai-statement.qmd` | `docs: conclusion, code reference and AI statement` |
| 23 | CI and publishing | `.github/workflows/publish.yml` | `ci: rebuild in Docker and deploy book to GitHub Pages` |
| 24 | Handoff test and release | any fixes | `fix: …` then `git tag -a v1.0.0 -m "Report as submitted"` and `git push --tags` |

## Each day

```bash
make test            # nothing is committed with failing tests
make pipeline        # (from day 14) results still build
git status           # check that no generated files are staged
git add <files of the day>
git commit -m "<message>"
git push
```

After a change to packages, run `renv::snapshot()` and commit `renv.lock` **in the same commit** as the code that needs the change.

## Day 24: handoff test

On a different machine, or in a fresh clone in a new directory:

```bash
git clone … && cd bankx-productz-sentiment
make docker-build && make docker-run
```

Compare the key numbers (Chapter 7 model comparison and the Chapter 10 checksums) with the published report.
