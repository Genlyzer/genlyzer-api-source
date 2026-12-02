LOCAL_GENE_INFO_ORGANISMS <- c(
  "Mus musculus",
  "Homo sapiens",
  "Arabidopsis thaliana"
)

validate_local_gene_info_request <- function(organism) {
  if (
    is.null(organism) || length(organism) != 1L ||
      !is.character(organism) ||
      !organism %in% LOCAL_GENE_INFO_ORGANISMS
  ) {
    stop(
      "Organism must be one of: ",
      paste(LOCAL_GENE_INFO_ORGANISMS, collapse = ", "), "."
    )
  }
  organism
}

build_local_gene_info_payload <- function(genes, organism) {
  required_columns <- c(
    "ensembl_gene_id",
    "external_gene_name",
    "entrezgene_id",
    "entrezgene_id_from_ncbi",
    "gene_info",
    "description"
  )
  if (!all(required_columns %in% names(genes))) {
    stop("Gene annotations are missing required columns.")
  }

  gene_id <- trimws(as.character(genes$ensembl_gene_id))
  symbol <- trimws(as.character(genes$external_gene_name))
  gene_info <- trimws(as.character(genes$gene_info))
  description <- trimws(as.character(genes$description))
  entrez <- trimws(as.character(genes$entrezgene_id))
  entrez_ncbi <- trimws(as.character(genes$entrezgene_id_from_ncbi))
  is_blank <- function(values) is.na(values) | !nzchar(values)

  missing_gene_info <- is_blank(gene_info)
  gene_info[missing_gene_info] <- description[missing_gene_info]
  symbol[is_blank(symbol)] <- NA_character_
  gene_info[is_blank(gene_info)] <- NA_character_
  entrez[is_blank(entrez)] <- NA_character_
  entrez_ncbi[is_blank(entrez_ncbi)] <- NA_character_

  keep <- !is_blank(gene_id) &
    !(is_blank(symbol) & is_blank(gene_info) &
        is_blank(entrez) & is_blank(entrez_ncbi))
  keep <- keep & !duplicated(gene_id)

  items <- data.frame(
    id = gene_id[keep],
    symbol = symbol[keep],
    geneInfo = gene_info[keep],
    entrez = entrez[keep],
    entrezNcbi = entrez_ncbi[keep],
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  list(organism = organism, genes = items)
}

get_local_gene_info_payload <- function(con, organism) {
  organism <- validate_local_gene_info_request(organism)
  genes <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT ensembl_gene_id, external_gene_name,",
      "entrezgene_id, entrezgene_id_from_ncbi, gene_info, description",
      "FROM genes"
    )
  )
  build_local_gene_info_payload(genes, organism)
}

serialize_local_gene_info_payload <- function(payload) {
  json <- jsonlite::toJSON(
    payload,
    dataframe = "rows",
    auto_unbox = TRUE,
    null = "null",
    na = "null",
    digits = NA
  )
  charToRaw(enc2utf8(as.character(json)))
}

prebuild_local_gene_info_json_cache <- function() {
  prebuild_one_organism <- function(organism) {
    con <- DBI::dbConnect(
      RSQLite::SQLite(),
      dbname = getDatabasePath(organism),
      flags = RSQLite::SQLITE_RO
    )
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    serialize_local_gene_info_payload(
      get_local_gene_info_payload(con, organism)
    )
  }

  started_at <- Sys.time()
  cache <- stats::setNames(
    vector("list", length(LOCAL_GENE_INFO_ORGANISMS)),
    LOCAL_GENE_INFO_ORGANISMS
  )

  for (organism in LOCAL_GENE_INFO_ORGANISMS) {
    cache[[organism]] <- prebuild_one_organism(organism)
  }

  message(sprintf(
    "Prebuilt gene-info JSON for %d organisms in %.2f seconds",
    length(cache),
    as.numeric(difftime(Sys.time(), started_at, units = "secs"))
  ))
  cache
}
