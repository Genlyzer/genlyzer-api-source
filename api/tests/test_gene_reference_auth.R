#!/usr/bin/env Rscript

if (!requireNamespace("RestRserve", quietly = TRUE)) {
  cat("SKIP: RestRserve not installed\n")
  quit(status = 0)
}

library(RestRserve)
source("api/helpers/error_handling.R")
source("api/helpers/authentication.R")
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

actual_validator <- validate_supabase_access_token
Sys.unsetenv(c("SUPABASE_URL", "SUPABASE_PUBLISHABLE_KEY"))
check(
  "token validation fails closed when Supabase auth is not configured",
  is.na(actual_validator("test-token"))
)
Sys.setenv(
  SUPABASE_URL = "http://supabase.example.invalid",
  SUPABASE_PUBLISHABLE_KEY = "test-publishable-key"
)
check(
  "token validation rejects non-HTTPS Supabase URLs",
  is.na(actual_validator("test-token"))
)
Sys.unsetenv(c("SUPABASE_URL", "SUPABASE_PUBLISHABLE_KEY"))

validate_supabase_access_token <- function(token) {
  identical(token, "accepted-token")
}
CORS_ALLOWED_HEADERS <- "Content-Type, Authorization, X-Analysis-Key"
GENE_INFO_JSON_CACHE <- list(
  "Mus musculus" = charToRaw('{"organism":"Mus musculus","genes":[]}')
)
app <- Application$new()
source("api/routes/analyses.R")

unauthorized_gene_info <- app$process_request(Request$new(
  path = "/v1/gene-info",
  method = "GET",
  parameters_query = list(organism = "Mus musculus")
))
unauthorized_gene_sets <- app$process_request(Request$new(
  path = "/v1/gene-sets",
  method = "GET"
))
check(
  "gene-info and gene-set downloads reject requests without a token",
  identical(as.integer(unauthorized_gene_info$status_code), 403L) &&
    identical(as.integer(unauthorized_gene_sets$status_code), 403L)
)

invalid_token <- app$process_request(Request$new(
  path = "/v1/gene-info",
  method = "GET",
  parameters_query = list(organism = "Mus musculus"),
  headers = list(authorization = "Bearer rejected-token")
))
check(
  "reference downloads reject invalid tokens",
  identical(as.integer(invalid_token$status_code), 403L)
)

authorized <- app$process_request(Request$new(
  path = "/v1/gene-info",
  method = "GET",
  parameters_query = list(organism = "Mus musculus"),
  headers = list(authorization = "Bearer accepted-token")
))
check(
  "a verified token can access gene annotations",
  identical(as.integer(authorized$status_code), 200L)
)

Sys.setenv(GENLYZER_LOCAL_REFERENCE_AUTH_BYPASS = "1")
local_bypass_status <- as.integer(app$process_request(Request$new(
  path = "/v1/gene-info",
  method = "GET",
  parameters_query = list(organism = "Mus musculus"),
  headers = list(Host = "localhost:8080")
))$status_code)
non_local_bypass_status <- as.integer(app$process_request(Request$new(
  path = "/v1/gene-info",
  method = "GET",
  parameters_query = list(organism = "Mus musculus"),
  headers = list(Host = "api.example.com")
))$status_code)
Sys.unsetenv("GENLYZER_LOCAL_REFERENCE_AUTH_BYPASS")
check(
  "local bypass accepts loopback requests but not non-local hosts",
  identical(local_bypass_status, 200L) &&
    identical(non_local_bypass_status, 403L)
)

cat(sprintf("\nGene reference auth checks passed: %d\n", checks))
