## Bundled umbrella-review example data (synthetic, for illustration only).
##
## Three linked tables:
##   umbrella_reviews  one row per reported meta-analysis result (5 rows:
##                     Mortality and Readmission from three fictitious reviews)
##   umbrella_overlap  one row per review-primary-study membership (50 rows)
##   umbrella_primary  one row per primary study inside each review (50 rows)
## The CSV files next to this script are the single source. Run from the
## package root after editing them:
##     source("data-raw/umbrella_example.R")
read_example <- function(name) {
  utils::read.csv(file.path("data-raw", paste0(name, ".csv")),
    stringsAsFactors = FALSE, check.names = FALSE)
}
umbrella_reviews <- read_example("umbrella_reviews")
umbrella_overlap <- read_example("umbrella_overlap")
umbrella_primary <- read_example("umbrella_primary")

## Internal consistency: every membership and primary row names a review and
## an outcome that exist in the review results.
key <- function(d) paste(d$review, d$outcome)
stopifnot(
  !anyDuplicated(key(umbrella_reviews)),
  all(key(umbrella_overlap) %in% key(umbrella_reviews)),
  all(key(umbrella_primary) %in% key(umbrella_reviews)),
  identical(sort(unique(umbrella_overlap$primary_study)), sort(unique(umbrella_primary$primary_study))),
  is.logical(umbrella_overlap$included),
  all(umbrella_primary$lower <= umbrella_primary$effect & umbrella_primary$effect <= umbrella_primary$upper)
)

save(umbrella_reviews, file = "data/umbrella_reviews.rda", compress = "bzip2", version = 2)
save(umbrella_overlap, file = "data/umbrella_overlap.rda", compress = "bzip2", version = 2)
save(umbrella_primary, file = "data/umbrella_primary.rda", compress = "bzip2", version = 2)
cat("written data/umbrella_{reviews,overlap,primary}.rda\n")
