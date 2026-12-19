# Compatibility functions. Coerce, validate and display the nested resampling
# objects used by the legacy interface.

#' @title Resampling objects such as partitionings or bootstrap samples
#'
#' @description Create/coerce and print resampling objects, e.g., partitionings
#'   or bootstrap samples derived from a data set.
#'
#' @param object depending on the function/method, a list or a vector of type
#'   factor defining a partitioning of the dataset.
#' @param x object of class `resampling`.
#' @param ... currently not used.
#'
#' @name as.resampling
#'
#' @return `as.resampling` methods: An object of class `resampling`.
#'
#' @details A `resampling` object is a list of lists defining a set of training
#'   and test samples.
#'
#' In the case of `k`-fold cross-validation partitioning, for example, the
#' corresponding `resampling` object would be of length `k`, i.e. contain `k`
#' lists. Each of these `k` lists defines a training set of size `n(k-1)/k`
#' (where `n` is the overall sample size), and a test set of size `n/k`. The
#' `resampling` object does, however, not contain the data itself, but only
#' indices between `1` and `n` identifying the selection (see Examples).
#'
#' Another example is bootstrap resampling. [represampling_bootstrap] with
#' argument `oob = TRUE` generates [`rep`]`resampling` objects with indices of a
#' bootstrap sample in the `train` component and indices of the out-of-bag
#' sample in the test component (see Examples below).
#'
#' `as.resampling.factor`: For each factor level of the input variable,
#' `as.resampling.factor` determines the indices of samples in this level (=
#' test samples) and outside this level (= training samples). Empty levels of
#' `object` are dropped without warning.
#'
#' `as.resampling_list` checks if the list in `object` has a valid `resampling`
#' object structure (with components `train` and `test` etc.) and assigns the
#' class attribute `'resampling'` if successful.
#'
#' @examples
#' # Muenchow et al. (2012), see ?ecuador
#'
#' # Partitioning by elevation classes in 200 m steps:
#' parti <- factor(as.character(floor(ecuador$dem / 200)))
#' smp <- as.resampling(parti)
#' summary(smp)
#' # Compare:
#' summary(parti)
#'
#' # k-fold (non-spatial) cross-validation partitioning:
#' parti <- partition_cv(ecuador)
#' parti <- parti[[1]] # the first (and only) resampling object in parti
#' # data corresponding to the test sample of the first fold:
#' str(ecuador[parti[[1]]$test, ])
#' # the corresponding training sample - larger:
#' str(ecuador[parti[[1]]$train, ])
#'
#' # Bootstrap training sets, out-of-bag test sets:
#' parti <- represampling_bootstrap(ecuador, oob = TRUE)
#' parti <- parti[[1]] # the first (and only) resampling object in parti
#' # out-of-bag test sample: approx. one-third of nrow(ecuador):
#' str(ecuador[parti[[1]]$test, ])
#' # bootstrap training sample: same size as nrow(ecuador):
#' str(ecuador[parti[[1]]$train, ])
#' @seealso [represampling], [partition_cv],
#' [partition_kmeans], [represampling_bootstrap], etc.
#'
#' @aliases as.resampling resampling
#' @export
as.resampling <- function(object, # nolint
                          ...) {
  if (inherits(object, "resampling")) {
    return(object)
  } else {
    return(UseMethod("as.resampling", object))
  }
}

# Coerce an ordinary vector to a factor and interpret its levels as held-out
# groups using the legacy factor method.
#' @rdname as.resampling
#' @name as.resampling_default
#' @method as.resampling default
#' @export
as.resampling.default <- function(object,
                                  ...) {
  as.resampling.factor(factor(object)) # nocov
}

# Create one fold per nonempty factor level, with that level held out and all
# other levels used for training.
#' @rdname as.resampling
#' @name as.resampling.factor
#' @method as.resampling factor
#' @export
as.resampling.factor <- function(object,
                                 ...) {
  object <- factor(object) # drop empty level

  # Turn factor levels into test sets, one after the other:
  resampling <- lapply(levels(object), function(x, spl) {
    list(train = which(spl != x), test = which(spl == x))
  }, spl = object)
  # result is a list with nlevels (object) levels
  names(resampling) <- levels(object)
  class(resampling) <- "resampling"
  resampling
}

# Check the legacy fold-list structure before assigning its resampling class;
# do not generate or reorder indices.
#' @rdname as.resampling
#' @name as.resampling_list
#' @method as.resampling list
#' @export
as.resampling.list <- function(object,
                               ...) {
  stopifnot(validate.resampling(object)) # nolint
  class(object) <- "resampling"
  object
}

# Check that a legacy fold list contains numeric train and test vectors. This
# is a structural check, not a check of bounds or overlap.
#' @rdname as.resampling
#' @name validate.resampling
#' @export
validate.resampling <- function(object) { # nolint
  if (!is.list(object)) {
    return(FALSE) # nocov
  }
  for (i in seq_along(object)) {
    if (!is.list(object[[i]])) {
      return(FALSE) # nocov
    }
    if (length(object[[i]]) < 2) {
      return(FALSE) # nocov
    }
    if (!all(c("train", "test") %in% names(object[[i]]))) {
      return(FALSE) # nocov
    }
    if (!is.numeric(object[[i]]$train) || !is.numeric(object[[i]]$test)) {
      return(FALSE) # nocov
    }
  }
  TRUE
}

# Test whether an object inherits the legacy resampling class, without
# validating its contents.
#' @rdname as.resampling
#' @name is.resampling
#' @export
is.resampling <- function(x, # nocov #nolint
                          ...) {
  inherits(x, "resampling")
}

#' @rdname as.resampling
#' @name print.resampling
#' @method print resampling
#' @export

# nocov start
# Print the sizes and labels of folds in a legacy resampling object.
print.resampling <- function(x,
                             ...) {
  cat("\nSample sizes in resampling object with", length(x), "folds:\n")
  print(as.data.frame(t(sapply(x, function(y) sapply(y, length)))))
  cat("\n")
} # nocov end


#' @title Resampling objects with repetition, i.e. sets of partitionings or
#'   bootstrap samples
#'
#' @description Functions for handling `represampling` objects, i.e. `list`s of
#'   [resampling] objects.
#'
#' @param object object of class `represampling`, or a list to be coerced to
#'   this class.
#' @param x object of class `represampling`.
#' @param ... currently not used.
#'
#' @name as.represampling
#'
#' @return `as.represampling` methods return an object of class `represampling`
#'   with the contents of `object`.
#'
#' @details `represampling` objects are (names) lists of [resampling] objects.
#'   Such objects are typically created by [partition_cv], [partition_kmeans],
#'   [represampling_disc_bootstrap] and related functions.
#'
#'   In `r`-repeated `k`-fold cross-validation, for example, the corresponding
#'   `represampling` object has length `r`, and each of its `r` [resampling]
#'   objects has length `k`.
#'
#'   `as.resampling_list` coerces `object` to class `represampling` while
#'   coercing its elements to [resampling] objects. Some validity checks are
#'   performed.
#'
#' @seealso [resampling], [partition_cv], [partition_kmeans],
#'   [represampling_disc_bootstrap], etc.
#'
#' @examples
#' # Muenchow et al. (2012), see ?ecuador
#' # Partitioning by elevation classes in 200 m steps:
#' fac <- factor(as.character(floor(ecuador$dem / 300)))
#' summary(fac)
#' parti <- as.resampling(fac)
#' # a list of lists specifying sets of training and test sets,
#' # using each factor at a time as the test set:
#' str(parti)
#' summary(parti)
#' @aliases as.represampling represampling
#' @export
as.represampling <- function(object, # nolint
                             ...) {
  if (inherits(object, "represampling")) {
    object # nocov
  }
  else {
    UseMethod("as.represampling", object)
  }
}

# Validate each repetition as a fold list, coerce it to resampling, and
# assign the repeated-resampling class to the outer list.
#' @rdname as.represampling
#' @name as.represampling_list
#' @method as.represampling list
#' @export
as.represampling.list <- function(object,
                                  ...) {
  valid <- sapply(object, validate.resampling) # nolint
  # nocov start
  if (any(!valid)) {
    msg <- paste(
      "cannot coerce to 'represampling' object: invalid list
                 elements number\n   ",
      paste(which(!valid), collapse = " ")
    )
    stop(msg) # nocov end
  }
  object <- lapply(object, as.resampling) # nolint
  class(object) <- "represampling"
  object
}

#' @rdname as.represampling
#' @name print.represampling
#' @method print represampling
#' @export

# nocov start
# Print a concise overview of the repeated legacy partition list.
print.represampling <- function(x,
                                ...) {
  txt <- paste("Replicated Selection Object (r=", length(x), ")", sep = "")
  cat("\n", txt, "\n", sep = "")
  cat(paste(rep("-", nchar(txt)), collapse = ""), "\n\n")
  for (i in seq_along(x)) {
    print(x[[i]])
  }
} # nocov end

# Test whether an object inherits the legacy repeated-resampling class; this
# does not validate membership.
#' @rdname as.represampling
#' @name is_represampling
#' @export
is_represampling <- function(object) inherits(object, "represampling") # nocov

#' title Summary statistics for a resampling objects
#'
#' @description Calculates sample sizes of training and test sets within
#'   repetitions and folds of a `resampling` or `represampling` object.
#'
#' @name summary.represampling
#'
#' @method summary represampling
#'
#' @param object A `resampling` or `represampling` object.
#' @param ... currently ignored.
#'
#' @return A list of `data.frame`s summarizing the sample sizes of training and
#'   test sets in each fold of each repetition.
#'
#' @export
summary.represampling <- function(object,
                                  ...) {
  lapply(object, function(x) {
    as.data.frame(t(sapply(x, function(y) {
      data.frame(
        n.train = length(y$train),
        n.test = length(y$test)
      )
    })))
  })
}

# Return one row per fold with training and test draw counts, including any
# repeated draws.
#' @rdname summary.represampling
#' @name summary.resampling
#' @method summary resampling
#' @export
summary.resampling <- function(object, # nocov start
                               ...) {
  as.data.frame(t(sapply(object, function(y) {
    data.frame(
      n.train = length(y$train),
      n.test = length(y$test)
    )
  })))
} # nocov end
