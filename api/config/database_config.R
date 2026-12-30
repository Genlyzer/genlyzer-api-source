# Default annotation database paths.
DB_MOUSE_PATH <- "db/genes_info_mouse.sqlite"
DB_HUMAN_PATH <- "db/genes_info_human.sqlite"
DB_ARABIDOPSIS_PATH <- "db/genes_info_arabidopsis.sqlite"

# Return the annotation database path for an organism.
getDatabasePath <- function(organism) {
  if (organism == "Mus musculus") {
    DB_MOUSE_PATH
  } else if (organism == "Homo sapiens") {
    DB_HUMAN_PATH
  } else if (organism == "Arabidopsis thaliana") {
    DB_ARABIDOPSIS_PATH
  } else {
    stop("Unsupported organism: ", organism)
  }
}
