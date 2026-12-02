#!/usr/bin/env Rscript

if (!file.exists("api/helpers/gene_info_reference.R")) {
  cat("ERROR: run from the API repository root\n")
  quit(status = 1)
}

source("api/helpers/gene_info_reference.R")

checks <- 0L
check <- function(description, condition) {
  if (!isTRUE(condition)) {
    cat("[FAIL] ", description, "\n", sep = "")
    quit(status = 1)
  }
  checks <<- checks + 1L
  cat("[PASS] ", description, "\n", sep = "")
}

check(
  "gene-info accepts each supported organism",
  identical(
    validate_local_gene_info_request("Arabidopsis thaliana"),
    "Arabidopsis thaliana"
  )
)
check(
  "gene-info rejects unsupported organisms",
  inherits(
    try(validate_local_gene_info_request("Rattus norvegicus"), silent = TRUE),
    "try-error"
  )
)

genes <- data.frame(
  ensembl_gene_id = c("ENSG1", "ENSG2", "ENSG3", "ENSG1"),
  external_gene_name = c("GENE1", "", NA, "DUPLICATE"),
  entrezgene_id = c("101", NA, NA, "999"),
  entrezgene_id_from_ncbi = c(NA, NA, NA, NA),
  gene_info = c("", NA, "", "duplicate"),
  description = c("First description", "Second description", "", "duplicate"),
  stringsAsFactors = FALSE
)
payload <- build_local_gene_info_payload(genes, "Homo sapiens")
check(
  "gene-info payload retains only unique annotated records",
  identical(payload$organism, "Homo sapiens") && nrow(payload$genes) == 2L
)
check(
  "gene-info payload includes symbol, description fallback, and Entrez values",
  identical(payload$genes$symbol[[1]], "GENE1") &&
    identical(payload$genes$geneInfo[[1]], "First description") &&
    identical(payload$genes$entrez[[1]], "101") &&
    identical(payload$genes$geneInfo[[2]], "Second description")
)

cached_json <- serialize_local_gene_info_payload(payload)
decoded <- jsonlite::fromJSON(rawToChar(cached_json), simplifyVector = FALSE)
check(
  "gene-info preserves its genes array and null fields in JSON",
  length(decoded$genes) == 2L &&
    is.null(decoded$genes[[2]]$symbol) &&
    identical(decoded$genes[[2]]$geneInfo, "Second description")
)

cached_payload <- jsonlite::fromJSON(rawToChar(cached_json), simplifyVector = FALSE)
check(
  "pre-serialized gene-info is raw JSON with the normal response shape",
  is.raw(cached_json) &&
    identical(cached_payload$organism, "Homo sapiens") &&
    length(cached_payload$genes) == 2L
)

connection <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
DBI::dbWriteTable(connection, "genes", genes)
queried_payload <- get_local_gene_info_payload(connection, "Homo sapiens")
DBI::dbDisconnect(connection)
check(
  "gene-info reads its compact fields from the selected gene table",
  nrow(queried_payload$genes) == 2L &&
    identical(queried_payload$genes$id[[1]], "ENSG1")
)

cat(sprintf("\nGene-info reference helper checks passed: %d\n", checks))
