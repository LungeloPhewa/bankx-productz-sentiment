# data-raw/simulate_corpus.R ----------------------------------------------
# Generates the input data set data/raw/bankx_productz_tweets.csv and its MD5
# checksum. Run once (`make data`); the analysis pipeline then reads the saved
# CSV rather than regenerating it, so the input stays fixed even if this
# script is later edited. The reproducibility checks in the pipeline confirm
# that rerunning this script reproduces the file bit for bit.

source("R/00_utils.R")
source("R/01_simulate.R")

tweets <- simulate_tweets(n = 6000, n_labelled = 2000,
                          start = as.Date("2025-02-01"), end = as.Date("2025-12-31"),
                          seed = task_seed("simulate"))
write_corpus(tweets, "data/raw/bankx_productz_tweets.csv")
message("Wrote ", nrow(tweets), " tweets; MD5 ",
        readLines("data/raw/bankx_productz_tweets.md5"))
