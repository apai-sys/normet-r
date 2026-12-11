#' Save a trained model
#'
#' \code{nm_save_model} is a high-level wrapper that saves a trained model.
#' It automatically detects the model type from its "backend" attribute and calls
#' the appropriate backend-specific saving function.
#'
#' @param model The trained model object to save. It must have a "backend" attribute.
#' @param path A string specifying the directory path where the model will be saved.
#' @param filename A string specifying the desired filename for the saved model.
#' @param metadata Named list, optional. If given, a JSON sidecar is written
#'        beside the saved model recording \code{normet_version},
#'        \code{backend}, \code{saved_at}, \code{features} and this list as
#'        \code{metadata} -- e.g. \code{list(log_transform = TRUE,
#'        smearing_factor = 1.2)} so the preprocessing can be recovered with
#'        \code{\link{nm_load_model_metadata}}.
#' @param verbose Should the function print log messages? Default is TRUE.
#'
#' @return A string indicating the path of the saved model.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("lightgbm", quietly = TRUE)) {
#'   covariates <- c("ws", "wd", "temp", "RH", "blh", "ssrd")
#'   predictors <- c(covariates, "date_unix", "day_julian", "weekday", "hour")
#'   build <- nm_build_model(
#'     my1[1:150, c("date", "NO2", covariates)],
#'     target = "NO2", covariates = predictors,
#'     model_config = list(n_trials = 1, cv_folds = 2, nrounds = 15,
#'                          num_leaves_min = 5, num_leaves_max = 15),
#'     seed = 42, verbose = FALSE
#'   )
#'   tmp <- tempfile()
#'   path <- nm_save_model(build$model, path = tmp, filename = "model.rds",
#'                          metadata = list(log_transform = FALSE), verbose = FALSE)
#'   meta <- nm_load_model_metadata(path = tmp, filename = "model.rds")
#'   unlink(tmp, recursive = TRUE)
#' }
#' }
#'
#' @export
nm_save_model <- function(model, path = "./", filename = "model", verbose = TRUE,
                          metadata = NULL) {

  log <- nm_get_logger("model.save")

  # Automatically detect the backend from the model's attribute
  model_backend <- attr(model, "backend")

  if (verbose) log$info("Dispatching to backend for saving: %s", model_backend)

  if (!is.null(metadata) && (!is.list(metadata) || is.null(names(metadata)))) {
    stop("`metadata` must be a named list.")
  }

  # Dispatch to the correct implementation based on the detected backend
  if (!is.null(model_backend) && startsWith(model_backend, "h2o")) {
    saved_path <- nm_save_h2o(
      model = model, path = path, filename = filename, verbose = verbose
    )

  } else if (!is.null(model_backend) && model_backend == "lightgbm") {
    saved_path <- nm_save_lgb(
      model = model, path = path, filename = filename, verbose = verbose
    )

  } else {
    err_msg <- paste("Unsupported model backend for saving:", model_backend %||% "NULL")
    log$error(err_msg)
    stop(err_msg)
  }

  if (!is.null(metadata)) {
    pkg_ver <- tryCatch(
      as.character(utils::packageVersion("normet")),
      error = function(e) NA_character_
    )
    feats <- tryCatch(nm_model_feature_names(model), error = function(e) NULL)
    payload <- list(
      normet_version = pkg_ver,
      backend = model_backend,
      saved_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      features = feats,
      metadata = .nm_json_safe(metadata)
    )
    meta_file <- paste0(saved_path, ".meta.json")
    writeLines(
      jsonlite::toJSON(payload, auto_unbox = TRUE, pretty = TRUE,
        null = "null", na = "null"),
      meta_file
    )
    if (verbose) log$info("Saved model metadata sidecar to: %s", meta_file)
  }

  saved_path
}


# Recursively convert R values to something jsonlite can serialise without
# losing the structure (unknown classes become a readable string).
.nm_json_safe <- function(obj) {
  if (is.null(obj)) {
    return(NULL)
  }
  if (inherits(obj, "POSIXt")) {
    return(format(obj, "%Y-%m-%dT%H:%M:%S%z"))
  }
  if (inherits(obj, "Date")) {
    return(format(obj, "%Y-%m-%d"))
  }
  if (is.factor(obj)) {
    obj <- as.character(obj)
  }
  if (is.atomic(obj) && length(obj) == 1L) {
    return(obj)
  }
  if (is.data.frame(obj)) {
    return(lapply(obj, .nm_json_safe))
  }
  if (is.list(obj)) {
    out <- lapply(obj, .nm_json_safe)
    if (!is.null(names(obj))) names(out) <- names(obj)
    return(out)
  }
  if (is.atomic(obj)) {
    return(lapply(as.list(obj), .nm_json_safe))
  }
  tryCatch(
    paste(format(obj), collapse = " "),
    error = function(e) paste0("<", paste(class(obj), collapse = "/"), ">")
  )
}


# Discover the single model file in a directory when unambiguous.
# `filename` wins when it names an existing file. When `filename` is NULL (or
# the default was absent and `allow_fallback = TRUE`), a directory holding
# exactly one `.rds`/`.txt` model file resolves to it; multiple candidates
# raise a clear error instead of silently guessing.
.nm_discover_model_file <- function(folder, filename = NULL, allow_fallback = TRUE) {
  if (!is.null(filename) && nzchar(filename)) {
    named <- file.path(folder, filename)
    if (file.exists(named) && !dir.exists(named)) {
      return(named)
    }
    if (!isTRUE(allow_fallback)) {
      return(NULL)
    }
  }
  entries <- list.files(folder, full.names = TRUE, recursive = FALSE)
  entries <- entries[!dir.exists(entries)]
  candidates <- sort(entries[grepl("\\.(rds|txt)$", basename(entries), ignore.case = TRUE)])
  if (length(candidates) == 1L) {
    return(candidates[1L])
  }
  if (length(candidates) == 0L) {
    return(NULL)
  }
  names_str <- paste(basename(candidates), collapse = ", ")
  stop(sprintf(
    "Several model files found in '%s': %s. Pass `filename` to choose which one to load.",
    folder, names_str
  ), call. = FALSE)
}


#' Load a Saved Model's Metadata Sidecar
#'
#' Reads the JSON sidecar written by \code{\link{nm_save_model}} when it was
#' called with a \code{metadata} list.
#'
#' @param path A directory holding the saved model, the model file itself, or
#'        a \code{.meta.json} file.
#' @param filename The saved model's filename (used when \code{path} is a
#'        directory). Default \code{"automl"}.
#'
#' @return The parsed metadata as a list, or \code{NULL} when no sidecar
#'   exists or it cannot be parsed.
#' @export
nm_load_model_metadata <- function(path = "./", filename = "automl") {
  log <- nm_get_logger("model.load.metadata")

  meta_file <- if (length(path) == 1L && grepl("\\.meta\\.json$", path) &&
    file.exists(path)) {
    path
  } else {
    model_path <- if (dir.exists(path)) {
      if (is.null(filename) || !nzchar(filename)) {
        resolved <- .nm_discover_model_file(path, NULL, allow_fallback = TRUE)
        if (is.null(resolved)) return(NULL)
        resolved
      } else {
        file.path(path, filename)
      }
    } else {
      path
    }
    paste0(model_path, ".meta.json")
  }

  if (!file.exists(meta_file)) return(NULL)

  tryCatch(
    {
      raw <- jsonlite::fromJSON(meta_file, simplifyVector = FALSE)
      if (!is.list(raw) || is.null(names(raw))) {
        return(list(metadata = raw))
      }
      if (!is.null(raw$features)) {
        raw$features <- unlist(raw$features, use.names = FALSE)
      }
      raw
    },
    error = function(e) {
      log$warn("Could not parse model metadata file %s: %s", meta_file, e$message)
      NULL
    }
  )
}


#' Load a saved model from a specified backend
#'
#' @description
#' `nm_load_model` is a high-level wrapper that dispatches the model loading task.
#'
#' @param path A string specifying either the directory path where the model is
#'        saved or the direct path to the model file itself.
#' @param filename A string specifying the filename of the saved model when
#'        \code{path} is a directory, or \code{NULL} to discover a single
#'        \code{.rds}/\code{.txt} model file in the directory. When the default
#'        \code{"automl"} file is absent and the directory holds a single
#'        \code{.rds}/\code{.txt} model file, that file is discovered
#'        automatically; multiple candidates raise an error. Ignored when
#'        \code{path} is a file.
#' @param backend A string specifying the model backend: 'lightgbm' (default) or 'h2o'.
#' @param return_metadata Logical. If \code{TRUE}, return
#'        \code{list(model = , metadata = )}, reading the adjacent
#'        \code{.meta.json} sidecar with \code{\link{nm_load_model_metadata}}
#'        (\code{metadata} is \code{NULL} when there is none). Default \code{FALSE}.
#' @param verbose Should the function print log messages? Default is TRUE.
#'
#' @return The loaded model object, or a list with \code{model} and
#'   \code{metadata} when \code{return_metadata = TRUE}.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("lightgbm", quietly = TRUE)) {
#'   covariates <- c("ws", "wd", "temp", "RH", "blh", "ssrd")
#'   predictors <- c(covariates, "date_unix", "day_julian", "weekday", "hour")
#'   build <- nm_build_model(
#'     my1[1:150, c("date", "NO2", covariates)],
#'     target = "NO2", covariates = predictors,
#'     model_config = list(n_trials = 1, cv_folds = 2, nrounds = 15,
#'                          num_leaves_min = 5, num_leaves_max = 15),
#'     seed = 42, verbose = FALSE
#'   )
#'   tmp <- tempfile()
#'   nm_save_model(build$model, path = tmp, filename = "model.rds", verbose = FALSE)
#'   model2 <- nm_load_model(path = tmp, filename = "model.rds", backend = "lightgbm", verbose = FALSE)
#'   unlink(tmp, recursive = TRUE)
#' }
#' }
#'
#' @export
nm_load_model <- function(path = "./", filename = "automl", backend = "lightgbm",
                          return_metadata = FALSE, verbose = TRUE) {
  log <- nm_get_logger("model.load")
  if (verbose) log$info("Dispatching to backend for loading: %s", backend)

  resolved <- NULL
  if (file.exists(path) && !dir.exists(path)) {
    load_path <- if (backend == "h2o") dirname(path) else path
    filename_arg <- if (backend == "h2o") basename(path) else NULL
    meta_path <- path
    meta_filename <- NULL
  } else if (dir.exists(path)) {
    allow_fallback <- is.null(filename) || identical(filename, "automl")
    resolved <- .nm_discover_model_file(path, filename, allow_fallback = allow_fallback)
    load_path <- path
    filename_arg <- if (!is.null(resolved)) basename(resolved) else filename
    meta_path <- if (!is.null(resolved)) resolved else path
    meta_filename <- if (!is.null(resolved)) NULL else filename
  } else {
    load_path <- path
    filename_arg <- filename
    meta_path <- path
    meta_filename <- filename
  }

  if (backend == "h2o") {
    model <- nm_load_h2o(path = load_path, filename = filename_arg, verbose = verbose)
  } else if (backend == "lightgbm") {
    model <- nm_load_lgb(path = load_path, filename = filename_arg, verbose = verbose)
  } else {
    err_msg <- paste("Unsupported backend for loading:", backend)
    log$error(err_msg)
    stop(err_msg)
  }
  if (isTRUE(return_metadata)) {
    return(list(
      model = model,
      metadata = nm_load_model_metadata(path = meta_path, filename = meta_filename)
    ))
  }
  model
}
