# Genlyzer API Server
# Serves reference data for the browser-only UI plus build/version metadata.

library(RestRserve)
library(jsonlite)
library(data.table)
library(DBI)
library(RSQLite)

message("Starting Genlyzer API Server...")

API_VERSION <- "v1"
API_PORT <- as.integer(Sys.getenv("API_PORT", "8080"))

source("api/config/database_config.R")
source("api/helpers/error_handling.R")
source("api/helpers/authentication.R")
source("api/helpers/cors.R")
source("api/helpers/content_types.R")
source("api/helpers/versions.R")
source("api/helpers/dataset_loader.R")
source("api/helpers/gene_sets_reference.R")
source("api/helpers/gene_info_reference.R")
source("api/helpers/build_info.R")

if (identical(
  Sys.getenv("GENLYZER_LOCAL_REFERENCE_AUTH_BYPASS", unset = ""),
  "1"
)) {
  message("Supabase reference-data auth bypass is enabled")
} else {
  auth_config_problem <- supabase_auth_config_problem()
  if (is.null(auth_config_problem)) {
    message("Supabase reference-data auth is configured")
  } else {
    message(sprintf(
      paste0(
        "WARNING: Supabase reference-data auth is not configured (%s); ",
        "Gated endpoints will return 503 until it is fixed."
      ),
      auth_config_problem
    ))
  }
}

GENE_INFO_JSON_CACHE <- prebuild_local_gene_info_json_cache()

app <- RestRserve::Application$new(middleware = list(
  create_cors_middleware(),
  create_content_type_middleware()
))
message("RestRserve application initialized")

source("api/routes/reference.R")
message("Reference and metadata routes loaded")

yaml_file <- file.path("openapi.yaml")
app$add_openapi(path = "/openapi.yaml", file_path = yaml_file)
app$add_swagger_ui(path = "/doc", path_openapi = "/openapi.yaml", use_cdn = TRUE)
message("OpenAPI spec and Swagger UI routes added")

cat(
  sprintf(
    "Genlyzer API Server running on port %d (API: /%s)\n", API_PORT, API_VERSION
  )
)
if (!interactive()) {
  backend <- BackendRserve$new()
  on.exit({
    try(Rserve::shutdown(), silent = TRUE)
  }, add = TRUE)
  if (identical(
    # Avoid bearer token external verification for the local development
    Sys.getenv("GENLYZER_LOCAL_REFERENCE_AUTH_BYPASS", unset = ""),
    "1"
  )) {
    message(
      "Local reference auth bypass is enabled; binding the API to loopback."
    )
    backend$start(
      app,
      http_port = API_PORT,
      remote = FALSE,
      background = FALSE
    )
  } else {
    backend$start(app, http_port = API_PORT, background = FALSE)
  }
}
