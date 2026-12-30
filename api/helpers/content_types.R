# JSON response encoding middleware.

create_content_type_middleware <- function() {
  middleware <- EncodeDecodeMiddleware$new()

  middleware$ContentHandlers$set_encode("application/json", function(x, unbox = TRUE) {
    if (is.raw(x)) return(x)
    res <- jsonlite::toJSON(x, dataframe = "columns", auto_unbox = unbox, null = "null", na = "null", digits = NA)
    unclass(res)
  })

  middleware
}
