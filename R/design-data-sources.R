# Design, task populations and membership. Normalize user declarations about
# data origin, licensing and preparation for inclusion in design and
# reproducibility records.

# Descriptive source declarations are deliberately outside scientific identities.
data_source_declarations <- function(sources) {
  # Recognize a nonempty plain list with unique, nonmissing field names for
  # structured provenance declarations.
  named_list <- function(x) {
    is.list(x) && !is.object(x) && length(x) > 0L &&
      length(names(x)) == length(x) && !anyNA(names(x)) &&
      all(nzchar(names(x))) && !anyDuplicated(names(x))
  }
  fields <- c("title", "provider", "identifier", "url", "version", "acquired",
              "licence", "preprocessing", "checksum")
  if (!is.null(sources) &&
      (!named_list(sources) || !all(vapply(sources, function(source) {
        named_list(source) && all(names(source) %in% fields) &&
          all(vapply(source, prediction_label, logical(1)))
      }, logical(1))))) {
    stop("Source provenance must be a named list of sources with supported, nonempty text fields.",
         call. = FALSE)
  }
  sources
}
