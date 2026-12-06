# Listening to Product Z

**A reproducible statistical analysis of customer sentiment on social media for BankX.**

BankX launched *Product Z*, a digital transactional account with an app, card and cashback programme, and has been receiving a steady stream of feedback on social media ever since. This project turns 6,000 tweets into evidence for the product team. It covers:

* tweet cleaning with regular expressions and tidy text;
* lexicon, bag-of-words / TF-IDF and neural (keras3) sentiment classifiers;
* topic models (LDA by Gibbs sampling, and a mixture of unigrams by EM);
* generalised linear models for event effects, drivers of sentiment and engagement.

The corpus is **simulated** from an explicit hierarchical generative model (`R/01_simulate.R`). Because the true sentiment and aspect of every tweet are known, every method can be validated against ground truth.

📖 **Report:** <https://lungelophewa.github.io/bankx-productz-sentiment/>

## Selected findings

| Question | Result |
|---|---|
| Can a dictionary do the job? | No: the best lexicon reaches a macro-F1 of 0.65 on held-out tweets; a convolutional network reaches 0.91 |
| What hurts the product most? | Fees: 63% of fee-related tweets are negative. The app generates the most volume |
| Did the App v2.0 release matter? | Yes: an interrupted time series finds a jump in the log-odds of a negative app tweet of about 1.1 at release, reversed (about −1.8) by the hot-fix, with the damage concentrated on Android (odds ratio 1.86 vs iOS) |
| Does negativity spread? | Negative tweets receive about twice as many likes as neutral ones, holding followers and channel fixed (negative binomial) |
| Can topics be recovered from tweets? | A mixture of unigrams recovers the true aspects better than LDA (adjusted Rand index 0.66) |

Because the corpus is simulated with known sentiment and aspects, each method is scored against the truth rather than against noisy labels alone.

Author: **Lungelo Phewa** · [GitHub profile](https://github.com/LungeloPhewa) · see also [Market Microstructure of the JSE](https://github.com/LungeloPhewa/jse-market-microstructure)

## Quick start

### With Docker (recommended: identical environment)

```bash
git clone https://github.com/LungeloPhewa/bankx-productz-sentiment.git
cd bankx-productz-sentiment
make docker-build    # build the pinned image (first time ~10-15 min)
make docker-run      # tests → targets pipeline → Quarto book in _book/
```

On Apple-silicon Macs, run `make docker-build PLATFORM=--platform=linux/amd64` (and the same for `docker-run`). TensorFlow wheels and results are pinned for x86-64.

### Without Docker

Requirements: R 4.5.3, Quarto 1.11.9, Python ≥ 3.11, and the system library GSL (for `topicmodels`).

```bash
Rscript -e 'install.packages("renv"); renv::restore()'
python3 -m venv .venv && .venv/bin/pip install -r requirements.txt
export RETICULATE_PYTHON="$PWD/.venv/bin/python"
make all
```

Run `make help` to see every stage (`make test`, `make pipeline`, `make render`, `make check-data`, …).

## Repository structure

| Path | Purpose |
|---|---|
| `R/` | All analysis code: one script per task, every function with a roxygen docstring |
| `data-raw/simulate_corpus.R` | Generates the input corpus (already run; output committed) |
| `data/raw/` | Input CSV and its MD5 checksum |
| `_targets.R` | The pipeline from inputs to results (`targets`) |
| `index.qmd`, `chapters/`, `_quarto.yml` | The Quarto book; chapters only *read* pipeline results |
| `tests/testthat/` | Unit tests |
| `renv.lock`, `renv/`, `.Rprofile` | Pinned R packages |
| `requirements.txt` | Pinned Python packages (TensorFlow / Keras) |
| `Dockerfile`, `Makefile` | Full computational environment and one-command build |
| `.github/workflows/publish.yml` | CI: rebuild in Docker, reproduce, publish to GitHub Pages |
| `docs/commit-plan.md` | The day-by-day development plan |

## How results are produced

```
data-raw/ ──▶ data/raw/*.csv (+ .md5) ──▶ _targets.R ──▶ _targets/ store ──▶ chapters/*.qmd ──▶ _book/
                                         (sources R/)                     (tar_load + show_source)
```

* `targets` only reruns steps whose code or inputs changed.
* The book shows each function's real source, with its docstring, through `show_source()`.

Chapter 10 of the report documents the reproducibility design in detail.

## Licence

Code: MIT (see `LICENSE`). The data are synthetic and contain no real customer information. "BankX" and "Product Z" are fictitious.
