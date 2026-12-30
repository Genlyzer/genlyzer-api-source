# Reference gene-set loader for browser-local GSEA.

getGeneSetsAndDescriptions <- function(con, collection, value, organism = "Mus musculus") {
  term2gene <- data.table(term_id = character(), ensembl_gene_id = character())
  term2name <- data.table(
    term_id = character(), term_name = character(), term_description = character(),
    external_id = character(), systematic_name = character()
  )
  tables <- DBI::dbListTables(con)
  if (!("gene_sets_collections" %in% tables)) {
    stop("Gene-set collection table not found in database")
  }
  collections_source <- sprintf(
    "%s INDEXED BY %s",
    as.character(DBI::dbQuoteIdentifier(con, "gene_sets_collections")),
    as.character(DBI::dbQuoteIdentifier(
      con,
      "idx_gene_sets_collections_collection_subcollection"
    ))
  )
  collections_fields <- DBI::dbListFields(con, "gene_sets_collections")
  systematic_name_sql <- if ("systematic_name" %in% collections_fields) {
    "systematic_name"
  } else {
    "NULL AS systematic_name"
  }

  if (organism == "Mus musculus") {
    gene_sets_table <- "gene_sets_mgi"
  } else if (organism %in% c("Homo sapiens", "Arabidopsis thaliana")) {
    gene_sets_table <- "gene_sets_goa"
  } else {
    stop("Unsupported organism: ", organism)
  }

  if (collection == "GOA_GO") {
    if (value == "BP+MF+CC") {
      query <- sprintf(
        paste(
          "SELECT GO_ID AS term_id, ensembl_gene_id,",
          "go_name AS term_name, go_description AS term_description",
          "FROM %s INDEXED BY idx_gene_sets_goa_go_id",
          "WHERE Qualifier NOT LIKE 'NOT%%'"
        ),
        gene_sets_table
      )
    } else {
      query <- sprintf(
        paste(
          "SELECT GO_ID AS term_id, ensembl_gene_id,",
          "go_name AS term_name, go_description AS term_description",
          "FROM %s INDEXED BY idx_gene_sets_goa_namespace",
          "WHERE namespace = 'GO:%s' AND Qualifier NOT LIKE 'NOT%%'"
        ),
        gene_sets_table,
        toupper(value)
      )
    }
  } else if (collection == "MSigDB_GO") {
    msigdb_collection <- if (organism == "Mus musculus") "M5" else "C5"
    if (value == "BP+MF+CC") {
      query <- sprintf(
        paste(
          "SELECT exact_source AS term_id, ensembl_gene_id,",
          "go_name AS term_name, go_description AS term_description,",
          "exact_source AS external_id, %s",
          "FROM %s",
          "WHERE collection = '%s' AND subcollection IN ('GO:BP', 'GO:MF', 'GO:CC')"
        ),
        systematic_name_sql, collections_source, msigdb_collection
      )
    } else {
      query <- sprintf(
        paste(
          "SELECT exact_source AS term_id, ensembl_gene_id,",
          "go_name AS term_name, go_description AS term_description,",
          "exact_source AS external_id, %s",
          "FROM %s",
          "WHERE collection = '%s' AND subcollection = 'GO:%s'"
        ),
        systematic_name_sql, collections_source, msigdb_collection, toupper(value)
      )
    }
  } else if (collection %in% c("PlantReactome", "WikiPathways")) {
    subcollection_filter <- if (collection == "PlantReactome") "All Levels" else "WIKIPATHWAYS"
    query <- sprintf(
      paste(
        "SELECT gene_set_id AS term_id, ensembl_gene_id,",
        "gene_set_name AS term_name,",
        "COALESCE(go_description, description) AS term_description,",
        "exact_source AS external_id, %s",
        "FROM %s",
        "WHERE collection = '%s' AND subcollection = '%s'"
      ),
      systematic_name_sql, collections_source, collection, subcollection_filter
    )
  } else if (collection %in% c(
    "MSigDB_BIOCARTA", "MSigDB_Reactome", "MSigDB_WikiPathways",
    "MSigDB_KEGG_MEDICUS", "MSigDB_KEGG_LEGACY"
  )) {
    coll <- if (collection == "MSigDB_BIOCARTA") {
      if (organism == "Mus musculus") "M2" else "C2"
    } else if (collection %in% c("MSigDB_Reactome", "MSigDB_WikiPathways")) {
      if (organism == "Mus musculus") "M2" else "C2"
    } else {
      "C2"
    }
    subcoll <- switch(
      collection,
      MSigDB_BIOCARTA = "CP:BIOCARTA",
      MSigDB_Reactome = "CP:REACTOME",
      MSigDB_WikiPathways = "CP:WIKIPATHWAYS",
      MSigDB_KEGG_MEDICUS = "CP:KEGG_MEDICUS",
      MSigDB_KEGG_LEGACY = "CP:KEGG_LEGACY"
    )
    query <- sprintf(
      paste(
        "SELECT gene_set_id AS term_id, ensembl_gene_id,",
        "gene_set_name AS term_name,",
        "COALESCE(go_description, description) AS term_description,",
        "exact_source AS external_id, %s",
        "FROM %s",
        "WHERE collection = '%s' AND subcollection = '%s'"
      ),
      systematic_name_sql, collections_source, coll, subcoll
    )
  } else if (collection == "MSigDB_Hallmark") {
    hallmark_collection <- if (organism == "Mus musculus") "MH" else "H"
    query <- sprintf(
      paste(
        "SELECT gene_set_id AS term_id, ensembl_gene_id,",
        "gene_set_name AS term_name,",
        "COALESCE(go_description, description) AS term_description,",
        "exact_source AS external_id, %s",
        "FROM %s",
        "WHERE collection = '%s'"
      ),
      systematic_name_sql, collections_source, hallmark_collection
    )
  } else {
    stop("Invalid collection")
  }

  result <- data.table()
  res <- NULL

  tryCatch({
    res <- dbSendQuery(con, query)
    while (!dbHasCompleted(res)) {
      chunk <- dbFetch(res, n = 50000)
      result <- rbindlist(list(result, as.data.table(chunk)))
    }
  }, error = function(e) stop("Failed to load gene-set annotations", call. = FALSE),
  finally = {
    if (!is.null(res)) dbClearResult(res)
  })

  if (nrow(result) > 0) {
    term2gene <- unique(result[
      !is.na(term_id) & trimws(as.character(term_id)) != "" &
        !is.na(ensembl_gene_id) & trimws(as.character(ensembl_gene_id)) != "",
      .(term_id, ensembl_gene_id)
    ])
    if (!"external_id" %in% names(result)) result[, external_id := as.character(term_id)]
    if (!"systematic_name" %in% names(result)) result[, systematic_name := NA_character_]
    term2name <- unique(result[
      !is.na(term_id) & trimws(as.character(term_id)) != "" &
        !is.na(term_name) & trimws(as.character(term_name)) != "",
      .(term_id, term_name, term_description, external_id, systematic_name)
    ])
  }

  list(TERM2GENE = term2gene, TERM2NAME = term2name)
}
