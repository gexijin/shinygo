testthat::local_edition(3)

# convertID() must keep the ID type that matches the most pasted IDs, not
# the most database rows. Counting rows mapped Entrez IDs as GeneCards IDs
# and Ensembl IDs as HPA IDs. Needs the human database; skipped without it.

human_id <- "95" # Human in orgInfo

skip_if_no_human_db <- function() {
  skip_if_no_db()
  skip_if(
    !file.exists(sub("scerevisiae_gene_ensembl__Yeast", "hsapiens_gene_ensembl__Human", yeast_db())),
    "no human database"
  )
}

test_that("Entrez IDs map to their own genes, not GeneCards IDs", {
  skip_if_no_human_db()
  converted <- app_env()$convertID("7157 672 1956", human_id)
  expect_setequal(
    converted$IDs,
    c("ENSG00000141510", "ENSG00000012048", "ENSG00000146648") # TP53 BRCA1 EGFR
  )
})

test_that("every Demo genes Ensembl ID maps to itself, not via HPA IDs", {
  skip_if_no_human_db()
  env <- app_env()
  converted <- env$convertID(env$ExampleGeneList1, human_id)
  expect_length(converted$originalIDs, 81)
  expect_setequal(converted$IDs, converted$originalIDs) # includes RAD9B
})
