# Makefile ------------------------------------------------------------------
# One command per stage. `make all` reproduces the whole project from the
# committed input CSV. Run `make help` for a summary.

IMAGE ?= bankx-productz-sentiment
# On Apple silicon: make docker-build PLATFORM=--platform=linux/amd64 (same for docker-run)
PLATFORM ?=
RSCRIPT = Rscript --no-save --no-restore

.PHONY: help all data check-data test pipeline render publish clean clean-all \
        docker-build docker-run docker-shell

help:            ## Show this help
	@grep -E '^[a-zA-Z_-]+:.*?## ' $(MAKEFILE_LIST) | \
	  awk 'BEGIN {FS = ":.*?## "}; {printf "  %-14s %s\n", $$1, $$2}'

all: test pipeline render   ## Run tests, the analysis pipeline and render the book

data:            ## Regenerate the simulated corpus (only needed if the DGP changes)
	$(RSCRIPT) data-raw/simulate_corpus.R

check-data:      ## Verify the input CSV against its recorded MD5 checksum
	$(RSCRIPT) -e 'source("R/00_utils.R"); source("R/01_simulate.R"); invisible(read_corpus()); message("Checksum OK")'

test:            ## Run unit tests
	$(RSCRIPT) tests/testthat.R

pipeline:        ## Run the targets pipeline (skips up-to-date targets)
	$(RSCRIPT) -e 'targets::tar_make()'

render:          ## Render the Quarto book into _book/
	quarto render

publish:         ## Publish _book to the gh-pages branch (programmatic push)
	quarto publish gh-pages --no-prompt --no-browser

clean:           ## Remove rendered output
	rm -rf _book _freeze .quarto

clean-all: clean ## Also remove the targets store and saved models
	rm -rf _targets outputs

docker-build:    ## Build the Docker image
	docker build $(PLATFORM) -t $(IMAGE) .

docker-run:      ## Reproduce everything inside the container (writes to this folder)
	docker run $(PLATFORM) --rm -v "$(CURDIR)":/project $(IMAGE) make all

docker-shell:    ## Open an interactive shell in the container
	docker run $(PLATFORM) --rm -it -v "$(CURDIR)":/project $(IMAGE) bash
