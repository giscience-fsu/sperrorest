# Audit documentation for production R files without loading the package.
# Run from the repository root with Rscript. Pass --write to refresh the
# checked-in source indexes after reviewing documentation findings.

# Find the ordinary or roxygen prose in the comment block directly above a
# definition. Tag payloads and their continuations count only when the tag
# provides an overview or details about the function's responsibility.
header_kind <- function(header) {
  ordinary <- trimws(sub("^\\s*#+\\s*", "", grep("^\\s*#(?!')", header,
                                              perl = TRUE, value = TRUE)))
  ordinary <- ordinary[!grepl("^(nocov|nolint)\\b", ordinary)]
  prose <- trimws(sub("^\\s*#'\\s*", "", grep("^\\s*#'", header, value = TRUE)))
  tag <- sub("^@([[:alnum:]]+).*", "\\1", prose)
  overview <- c("title", "description", "details")
  responsible <- TRUE
  description <- character()
  for (i in seq_along(prose)) {
    if (startsWith(prose[i], "@")) {
      responsible <- tag[i] %in% overview
      if (responsible) {
        description <- c(description, sub("^@[[:alnum:]]+\\s*", "", prose[i]))
      }
    } else if (responsible) {
      description <- c(description, prose[i])
    }
  }
  has_prose <- function(lines) {
    length(regmatches(paste(lines, collapse = " "),
                     gregexpr("[[:alpha:]]{2,}", paste(lines, collapse = " ")))[[1L]]) >= 3L
  }
  if (has_prose(ordinary)) {
    return("ordinary description")
  }
  if (has_prose(description)) {
    return("roxygen description")
  }
  if (length(prose)) {
    return("roxygen tags or short text")
  }
  if (length(header)) {
    return("short or directive-only comment")
  }
  "missing header"
}

# Accept a directly assigned function or an assigned local() expression
# whose final value is a function, as in the legacy transition message.
assigned_function <- function(expr) {
  if (!is.call(expr) || length(expr) != 3L ||
      !as.character(expr[[1L]])[1L] %in% c("<-", "=") || !is.symbol(expr[[2L]])) {
    return(NULL)
  }
  value <- expr[[3L]]
  if (is.call(value) && identical(value[[1L]], as.name("local")) && length(value) == 2L) {
    value <- value[[2L]]
    if (is.call(value) && identical(value[[1L]], as.name("{"))) {
      value <- value[[length(value)]]
    }
  }
  if (is.call(value) && identical(value[[1L]], as.name("function"))) {
    return(value)
  }
  NULL
}

# Locate declarations and call sites from parse data rather than searching
# raw text for function names, which would also find documentation and code
# examples. A call in a local helper may appear in its enclosing function.
inspect_file <- function(file, exports, methods) {
  source <- readLines(file, encoding = "UTF-8", warn = FALSE)
  parsed <- parse(file, keep.source = TRUE, encoding = "UTF-8")
  nodes <- utils::getParseData(parsed)
  calls <- nodes[nodes$token == "SYMBOL_FUNCTION_CALL", c("line1", "line2", "text")]
  assignments <- nodes[nodes$token %in% c("LEFT_ASSIGN", "EQ_ASSIGN"), ]
  rows <- list()

  visit <- function(expr, enclosing = "") {
    if (!is.call(expr) && !is.expression(expr) && !is.pairlist(expr)) {
      return(invisible(NULL))
    }
    fn <- assigned_function(expr)
    if (!is.null(fn)) {
      name <- as.character(expr[[2L]])
      ref <- fn[[4L]]
      start <- ref[[1L]]
      if (!identical(fn, expr[[3L]])) {
        # The function returned by a factory starts below its assignment.
        # Read the closest preceding binding for that exact name.
        candidate <- assignments$line1[assignments$line1 <= start &
          grepl(paste0("^\\s*", name, "\\s*(<-|=)"), source[assignments$line1])]
        if (!length(candidate)) {
          stop("Cannot locate factory assignment for ", name, " in ", file)
        }
        start <- max(candidate)
      }
      before <- start - 1L
      while (before > 0L && grepl("^\\s*#", source[before])) {
        before <- before - 1L
      }
      comments <- if (before + 1L < start) source[seq.int(before + 1L, start - 1L)] else character()
      visibility <- if (nzchar(enclosing)) "local" else if (name %in% exports) {
        "exported"
      } else if (name %in% methods) "registered S3" else "private"
      rows[[length(rows) + 1L]] <<- list(file = basename(file), start = start, name = name,
        enclosing = enclosing, visibility = visibility,
        signature = paste(deparse(fn[[2L]], width.cutoff = 100L), collapse = " "),
        syntactic_package_calls = unique(calls$text[calls$line1 >= start & calls$line2 <= ref[[3L]]]),
        header = paste(trimws(comments), collapse = " "), documentation = header_kind(comments))
      visit(fn[[3L]], paste(c(enclosing[nzchar(enclosing)], name), collapse = "/"))
      return(invisible(NULL))
    }
    for (part in as.list(expr)) {
      if (!missing(part)) {
        visit(part, enclosing)
      }
    }
  }
  visit(parsed)
  rows
}

# The role labels are navigation aids, not declarations of public stability.
function_roles <- function(inv) {
  constructors <- c("observation_registry", "validation_design", "new_validation_design",
    "deployment_task", "prediction_result", "new_prediction_record", "new_prediction_collection",
    "build_prediction_collection", "model_spec", "model_spec_mlr3", "new_task_weights",
    "new_validation_collector", "new_validation_operations", "reproducibility_report", "fit_model")
  orchestrators <- c("run_validation", "dispatch_validation", "dispatch_validation_jobs",
    "validation_job", "execute_model_split", "estimate_validation_run",
    "estimate_prediction_collection", "characterize_tasks", "accept_validation_job",
    "finish_validation_run", "resume_validation", "read_validation_store", "solve_calibration",
    "ratio_cross_fit", "export_validation", "collect_reproducibility_evidence")
  role <- rep("subsystem helper", nrow(inv))
  role[grepl("^legacy-", inv$file)] <- "compatibility helper"
  role[grepl("^(check|validate|verify)[_.]", inv$name)] <- "verification"
  role[inv$visibility == "exported" & role == "subsystem helper"] <- "public entry point"
  role[inv$name %in% constructors] <- "constructor or result builder"
  role[inv$name %in% orchestrators] <- "workflow orchestration"
  role[inv$visibility == "registered S3"] <- "S3 method"
  role[inv$visibility == "local"] <- "local helper"
  role
}

# Refresh only the line anchors in the hand-written source index, preserving
# its organization and descriptions. Require exactly one link per module.
source_index <- function(path, files, inv) {
  index <- readLines(path, encoding = "UTF-8")
  marked <- grepl("^\\s*- \\[[^]]+\\]\\(\\.\\./R/[^)]+\\)", index)
  linked <- sub("^.*\\(\\.\\./R/([^#)]+)[^)]*\\).*$", "\\1", index[marked])
  stopifnot(!anyDuplicated(linked), setequal(linked, files))
  for (i in which(marked)) {
    file <- sub("^.*\\(\\.\\./R/([^#)]+)[^)]*\\).*$", "\\1", index[i])
    definitions <- inv$start[inv$file == file]
    line <- if (length(definitions)) min(definitions) else 1L
    index[i] <- sub("\\.\\./R/[^)]+", paste0("../R/", file, "#L", line), index[i])
  }
  index
}

# Verify the inventory and optionally refresh its versioned documentation.
# The audit distinguishes comment text from registration-only blocks but
# cannot judge whether an explanation is scientifically adequate.
audit_source <- function(write = FALSE) {
  previous <- options(keep.parse.data = TRUE)
  on.exit(options(previous))
  files <- sort(list.files("R", "[.]R$", full.names = TRUE), method = "radix")
  if (!length(files) || !file.exists("NAMESPACE")) {
    stop("Run this script from the repository root.")
  }
  namespace <- readLines("NAMESPACE", warn = FALSE)
  exports <- sub("^export\\(([^)]+)\\)$", "\\1", grep("^export\\(", namespace, value = TRUE))
  methods <- sub("^S3method\\(([^,]+),([^,]+)\\)$", "\\1.\\2",
                 grep("^S3method\\(", namespace, value = TRUE))
  mapping <- utils::read.delim("dev-notes/m10-source-file-map.tsv", fileEncoding = "UTF-8")
  stopifnot(setequal(basename(files), mapping$new_file))
  first_lines <- vapply(files, readLines, character(1), n = 1L, encoding = "UTF-8")
  file_gaps <- basename(files[!grepl("^# [[:alpha:]]", first_lines)])
  rows <- unlist(lapply(files, inspect_file, exports = exports, methods = methods),
                 recursive = FALSE)
  field <- function(name) vapply(rows, function(row) row[[name]], character(1))
  package_names <- sort(unique(c(field("name")[!nzchar(field("enclosing"))], exports, methods)))
  calls <- lapply(rows, function(row) intersect(row$syntactic_package_calls, package_names))
  inv <- data.frame(file = field("file"), start = vapply(rows, function(row) row$start, integer(1)),
    name = field("name"), enclosing = field("enclosing"), visibility = field("visibility"),
    signature = field("signature"), syntactic_package_calls = vapply(calls, paste, "", collapse = " "),
    header = field("header"), documentation = field("documentation"))
  stopifnot(all(c(exports, methods) %in% inv$name[!nzchar(inv$enclosing)]))
  inv$subsystem <- mapping$subsystem[match(inv$file, mapping$new_file)]
  inv$role <- function_roles(inv)
  inv <- inv[c("subsystem", "file", "start", "name", "enclosing", "visibility", "role",
               "signature", "syntactic_package_calls", "header", "documentation")]
  groups <- stats::setNames(inv$subsystem[!nzchar(inv$enclosing)], inv$name[!nzchar(inv$enclosing)])
  links <- do.call(rbind, lapply(seq_along(rows), function(i) {
    callee <- calls[[i]]
    if (length(callee)) {
      data.frame(caller_subsystem = inv$subsystem[i], callee_subsystem = unname(groups[callee]),
                 callee = callee)
    }
  }))
  links <- unique(links[which(links$caller_subsystem != links$callee_subsystem), ])
  links <- links[with(links, order(caller_subsystem, callee_subsystem, callee, method = "radix")), ]
  index_path <- "dev-notes/m10-source-index.md"
  index <- source_index(index_path, basename(files), inv)
  print(table(inv$visibility, inv$documentation))
  cat(length(files), "modules,", nrow(inv), "named functions,",
      nrow(links), "cross-subsystem callee relationships\n")
  weak <- !inv$documentation %in% c("ordinary description", "roxygen description")
  if (length(file_gaps)) {
    cat("Modules without a file introduction:", paste(file_gaps, collapse = ", "), "\n")
  }
  if (any(weak)) {
    print(inv[weak, c("file", "start", "name", "documentation")], row.names = FALSE)
  }
  if (write) {
    write_index <- function(value, name) {
      utils::write.table(value, file.path("dev-notes", name), sep = "\t", row.names = FALSE,
                         quote = TRUE, qmethod = "double", fileEncoding = "UTF-8")
    }
    write_index(inv, "m10-function-inventory.tsv")
    write_index(links, "m10-cross-subsystem-calls.tsv")
    writeLines(enc2utf8(index), index_path, useBytes = TRUE)
  }
  if (length(file_gaps) || any(weak)) {
    stop("Review the flagged documentation before accepting coverage.")
  }
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) && !identical(args, "--write")) {
  stop("Usage: Rscript dev-notes/audit-source-documentation.R [--write]")
}
audit_source(write = identical(args, "--write"))
