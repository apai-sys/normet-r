# One-Command Report Generation
#
# Ported from Python normet report.py
# Renders a single self-contained HTML or Markdown report from an
# `nm_run` object (see nm_make_run / nm_save_run / nm_load_run in
# nm_utils_provenance.r): an auto-selected plot, a preview of the result
# table, the model summary, and the full provenance metadata.

NULL

.NM_EM_DASH <- "\u2014"

.NM_IMAGE_MIME <- c(
  png  = "image/png",
  jpg  = "image/jpeg",
  jpeg = "image/jpeg",
  svg  = "image/svg+xml",
  gif  = "image/gif",
  webp = "image/webp"
)

.nm_html_escape <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x <- gsub("'", "&#39;", x, fixed = TRUE)
  x
}

.nm_format_cell <- function(v) {
  if (is.null(v) || length(v) == 0L) return(NA_character_)
  if (length(v) == 1L && is.na(v)) return(NA_character_)
  if (is.logical(v)) return(as.character(v))
  if (inherits(v, "POSIXt")) return(format(v, "%Y-%m-%d %H:%M:%S"))
  if (inherits(v, "Date")) return(as.character(v))
  if (is.numeric(v)) {
    if (length(v) == 1L && is.nan(v)) return(NA_character_)
    return(formatC(v, digits = 4, format = "g"))
  }
  paste(as.character(v), collapse = ", ")
}

.nm_fmt_meta <- function(val) {
  if (is.null(val) || length(val) == 0L) return(.NM_EM_DASH)
  if (length(val) == 1L) {
    if (is.na(val)) return(.NM_EM_DASH)
    s <- as.character(val)
    if (!nzchar(s)) return(.NM_EM_DASH)
    return(s)
  }
  parts <- vapply(val, function(v) {
    if (is.null(v) || length(v) == 0L || is.na(v)) {
      .NM_EM_DASH
    } else {
      s <- as.character(v)
      if (!nzchar(s)) .NM_EM_DASH else s
    }
  }, character(1))
  s <- paste(parts, collapse = ", ")
  if (!nzchar(s)) .NM_EM_DASH else s
}

.nm_meta_get <- function(meta, key) {
  .nm_fmt_meta(meta[[key]])
}

# Preserve names on named atomic vectors so JSON renders {"D1": 0.6} rather than [0.6].
.nm_json_prepare <- function(obj) {
  if (is.atomic(obj) && !is.null(obj) && !is.null(names(obj)) && length(obj) > 0L) {
    return(lapply(as.list(obj), .nm_json_prepare))
  }
  if (is.list(obj) && !is.data.frame(obj)) {
    return(lapply(obj, .nm_json_prepare))
  }
  .coerce_json_safe(obj)
}

.nm_json_or_repr <- function(obj) {
  tryCatch(
    list(
      lang = "json",
      text = as.character(jsonlite::toJSON(.nm_json_prepare(obj), pretty = TRUE, auto_unbox = TRUE))
    ),
    error = function(e) {
      list(
        lang = "text",
        text = paste(utils::capture.output(print(obj)), collapse = "\n")
      )
    }
  )
}

.nm_is_report_scalar <- function(val) {
  if (is.null(val)) return(TRUE)
  is.atomic(val) && !is.matrix(val) && length(val) <= 1L && is.null(names(val))
}

.nm_df_table_html <- function(df, max_rows = 12) {
  if (!is.data.frame(df)) return(.nm_result_html(df, max_rows = max_rows))
  if (nrow(df) == 0L) return("<p><em>(empty)</em></p>")

  head_df <- utils::head(df, max_rows)
  cols <- colnames(head_df)

  header_html <- paste0("<th>", vapply(cols, .nm_html_escape, character(1)), "</th>", collapse = "")
  row_html <- vapply(seq_len(nrow(head_df)), function(i) {
    cells <- vapply(cols, function(col) {
      val <- .nm_format_cell(head_df[[col]][[i]])
      if (is.na(val)) .NM_EM_DASH else .nm_html_escape(val)
    }, character(1))
    paste0("<tr>", paste0("<td>", cells, "</td>", collapse = ""), "</tr>")
  }, character(1))

  paste0(
    "<table class=\"nm-tbl\" border=\"0\">\n<thead><tr>", header_html, "</tr></thead>\n<tbody>\n",
    paste(row_html, collapse = "\n"), "\n</tbody>\n</table>"
  )
}

.nm_render_html_leaf <- function(val, max_rows = 12) {
  if (is.null(val)) return("<p><em>(empty)</em></p>")
  if (is.data.frame(val)) return(.nm_df_table_html(val, max_rows = max_rows))
  if (is.matrix(val)) return(.nm_df_table_html(as.data.frame(val), max_rows = max_rows))
  if (is.list(val) || (is.atomic(val) && !is.null(names(val)))) {
    return(.nm_json_pre(val))
  }
  if (is.atomic(val)) {
    if (length(val) == 0L) return("<p><em>(empty)</em></p>")
    return(.nm_df_table_html(data.frame(value = val, stringsAsFactors = FALSE), max_rows = max_rows))
  }
  txt <- paste(utils::capture.output(print(val)), collapse = "\n")
  paste0("<pre class=\"nm-meta\">", .nm_html_escape(txt), "</pre>")
}

.nm_result_html <- function(result, max_rows = 12) {
  if (is.null(result)) return("<p><em>(empty)</em></p>")
  if (is.data.frame(result)) return(.nm_df_table_html(result, max_rows = max_rows))
  if (is.list(result) && !is.null(names(result)) && any(nzchar(names(result)))) {
    if (length(result) == 0L) return("<p><em>(empty)</em></p>")
    parts <- character(0)
    kv_buf <- character(0)
    flush_kv <- function() {
      if (length(kv_buf) > 0L) {
        parts <<- c(parts, paste0("<dl class=\"kv\">\n", paste(kv_buf, collapse = "\n"), "\n</dl>"))
        kv_buf <<- character(0)
      }
    }
    nms <- names(result)
    for (i in seq_along(result)) {
      key <- if (nzchar(nms[i])) nms[i] else sprintf("[[%d]]", i)
      val <- result[[i]]
      if (.nm_is_report_scalar(val)) {
        kv_buf <- c(
          kv_buf,
          sprintf("<dt>%s</dt><dd>%s</dd>",
                  .nm_html_escape(key), .nm_html_escape(.nm_fmt_meta(val)))
        )
      } else {
        flush_kv()
        parts <- c(
          parts,
          sprintf("<h3>%s</h3>\n%s", .nm_html_escape(key), .nm_render_html_leaf(val, max_rows))
        )
      }
    }
    flush_kv()
    return(paste(parts, collapse = "\n"))
  }
  .nm_render_html_leaf(result, max_rows = max_rows)
}

.nm_df_table_md <- function(df, max_rows = 12) {
  if (!is.data.frame(df)) return(.nm_result_md(df, max_rows = max_rows))
  if (nrow(df) == 0L) return("*(empty)*")

  head_df <- utils::head(df, max_rows)
  cols <- colnames(head_df)

  header <- paste0("| ", paste(cols, collapse = " | "), " |")
  align <- paste0("| ", paste(rep("---", length(cols)), collapse = " | "), " |")
  rows <- vapply(seq_len(nrow(head_df)), function(i) {
    vals <- vapply(cols, function(col) {
      val <- .nm_format_cell(head_df[[col]][[i]])
      if (is.na(val)) {
        .NM_EM_DASH
      } else {
        gsub("\n", " ", gsub("|", "\\|", val, fixed = TRUE), fixed = TRUE)
      }
    }, character(1))
    paste0("| ", paste(vals, collapse = " | "), " |")
  }, character(1))

  paste(c(header, align, rows), collapse = "\n")
}

.nm_render_md_leaf <- function(val, max_rows = 12) {
  if (is.null(val)) return("*(empty)*")
  if (is.data.frame(val)) return(.nm_df_table_md(val, max_rows = max_rows))
  if (is.matrix(val)) return(.nm_df_table_md(as.data.frame(val), max_rows = max_rows))
  if (is.list(val) || (is.atomic(val) && !is.null(names(val)))) {
    res <- .nm_json_or_repr(val)
    return(paste(c(paste0("```", res$lang), res$text, "```"), collapse = "\n"))
  }
  if (is.atomic(val)) {
    if (length(val) == 0L) return("*(empty)*")
    return(.nm_df_table_md(data.frame(value = val, stringsAsFactors = FALSE), max_rows = max_rows))
  }
  txt <- paste(utils::capture.output(print(val)), collapse = "\n")
  paste(c("```text", txt, "```"), collapse = "\n")
}

.nm_result_md <- function(result, max_rows = 12) {
  if (is.null(result)) return("*(empty)*")
  if (is.data.frame(result)) return(.nm_df_table_md(result, max_rows = max_rows))
  if (is.list(result) && !is.null(names(result)) && any(nzchar(names(result)))) {
    if (length(result) == 0L) return("*(empty)*")
    lines <- character(0)
    in_bullets <- FALSE
    nms <- names(result)
    for (i in seq_along(result)) {
      key <- if (nzchar(nms[i])) nms[i] else sprintf("[[%d]]", i)
      val <- result[[i]]
      if (.nm_is_report_scalar(val)) {
        lines <- c(lines, sprintf("- **%s**: `%s`", key, .nm_fmt_meta(val)))
        in_bullets <- TRUE
      } else {
        if (in_bullets) {
          lines <- c(lines, "")
          in_bullets <- FALSE
        }
        lines <- c(lines, paste0("### ", key), "", .nm_render_md_leaf(val, max_rows), "")
      }
    }
    if (length(lines) > 0L && identical(lines[length(lines)], "")) {
      lines <- lines[-length(lines)]
    }
    return(paste(lines, collapse = "\n"))
  }
  .nm_render_md_leaf(result, max_rows = max_rows)
}

.nm_json_pre <- function(obj) {
  s <- .nm_json_or_repr(obj)$text
  paste0("<pre class=\"nm-meta\">", .nm_html_escape(s), "</pre>")
}

# The share of the run's observed series below 1 in the original units.
# That population is what the log scale is for: below 1, expm1 is nearly
# linear, so a log fit's relative accuracy is exactly what a linear fit's
# absolute error budget would otherwise spend on the high values instead.
# NULL when the result carries no usable observed column.
.nm_low_value_share <- function(result) {
  if (is.data.frame(result) && "observed" %in% colnames(result)) {
    obs <- suppressWarnings(as.numeric(result[["observed"]]))
    obs <- obs[!is.na(obs)]
    if (length(obs) > 0) return(mean(obs < 1.0))
  }
  NULL
}

# A paragraph saying the run was fitted on the log scale and back-transformed.
# The flag rides in the run's provenance -- metadata$config$log_transform when
# the caller recorded its config, or metadata$log_transform -- and the note
# adds the share of low observations the scale exists for, when the result
# carries an observed column. "" when the flag is off, so a linear run's
# report is byte-for-byte what it was before.
.nm_log_scale_note <- function(run, say) {
  meta <- run$metadata %||% list()
  cfg <- meta$config
  flag <- if (is.list(cfg)) cfg$log_transform else meta$log_transform
  if (is.null(flag) || !isTRUE(flag)) return("")
  text <- say(
    paste0(
      "Log-scale fit: the model was fitted on log1p(value) and every column of ",
      "the result is back-transformed through expm1, so the numbers below are ",
      "in the original units (and non-negative by construction)."
    )
  )
  share <- .nm_low_value_share(run$result)
  if (!is.null(share)) {
    text <- paste0(
      text,
      say(
        paste0(
          " {s0} of the observations sit below 1 in the original units \u2014 ",
          "the low-concentration tail where a linear fit spends most of its ",
          "error budget on the high values instead."
        ),
        sprintf("%.0f%%", 100 * share)
      )
    )
  }
  sprintf('<p class="nm-note">%s</p>', .nm_html_escape(text))
}

.nm_fig_to_b64 <- function(plot_obj, width = 10, height = 6, dpi = 110) {
  nm_require("base64enc", hint = "install.packages('base64enc')")
  tmp <- tempfile(fileext = ".png")
  on.exit(unlink(tmp), add = TRUE)
  ggplot2::ggsave(tmp, plot = plot_obj, width = width, height = height, dpi = dpi, bg = "white")
  raw <- readBin(tmp, what = "raw", n = file.info(tmp)$size)
  paste0("data:image/png;base64,", base64enc::base64encode(raw))
}

.nm_image_to_b64 <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("image path must be a non-empty character string", call. = FALSE)
  }
  ext <- tolower(tools::file_ext(path))
  if (!nzchar(ext) || !ext %in% names(.NM_IMAGE_MIME)) {
    stop(
      sprintf(
        "cannot embed '%s': use one of %s",
        basename(path),
        paste0(".", sort(names(.NM_IMAGE_MIME)), collapse = ", ")
      ),
      call. = FALSE
    )
  }
  if (!file.exists(path)) {
    stop(sprintf("image file not found: '%s'", path), call. = FALSE)
  }
  nm_require("base64enc", hint = "install.packages('base64enc')")
  sz <- file.info(path)$size
  raw <- if (is.finite(sz) && sz > 0) readBin(path, what = "raw", n = sz) else raw(0)
  list(
    src = paste0("data:", .NM_IMAGE_MIME[[ext]], ";base64,", base64enc::base64encode(raw)),
    alt = basename(path)
  )
}

# Pick a sensible default plot for an nm_run, based on the columns present
# in run$result. Returns NULL (rather than erroring) if nothing matches or
# the chosen plotting function fails, so report generation never aborts.
.nm_auto_plot <- function(run) {
  res <- run$result
  if (!is.data.frame(res) || nrow(res) == 0) return(NULL)

  meta <- run$metadata %||% list()
  kind <- tolower(meta$kind %||% "")
  cols <- colnames(res)

  tryCatch({
    if (all(c("observed", "normalised") %in% cols)) {
      q_cols <- cols[grepl("^q[0-9.]+$", cols)]
      ci_low <- NULL
      ci_high <- NULL
      if (length(q_cols) >= 2) {
        q_vals <- suppressWarnings(as.numeric(sub("^q", "", q_cols)))
        if (!anyNA(q_vals)) {
          q_sorted <- q_cols[order(q_vals)]
          ci_low <- q_sorted[1]
          ci_high <- q_sorted[length(q_sorted)]
        }
      }
      nm_plot_normalise(res,
        observed_col = "observed", normalised_col = "normalised",
        ci_low = ci_low, ci_high = ci_high,
        title = if (nzchar(kind)) kind else "normalised series", ylabel = "value"
      )

    } else if (all(c("observed", "synthetic", "effect") %in% cols)) {
      cutoff <- meta$config$cutoff_date
      if (is.null(cutoff)) return(NULL)
      if ("synthetic_low" %in% cols) {
        nm_plot_bayesian_scm(res, cutoff_date = as.character(cutoff),
          title = if (nzchar(kind)) kind else "Bayesian SCM")
      } else {
        nm_plot_scm_dashboard(res, cutoff_date = as.character(cutoff),
          title = if (nzchar(kind)) kind else "SCM")
      }

    } else if ("observed" %in% cols &&
               length(setdiff(cols, c("observed", "model_pred", "residual", "base"))) >= 2) {
      nm_plot_decomposition_stack(res, observed_col = "observed",
        title = if (nzchar(kind)) kind else "decomposition")

    } else if (all(c("fold", "RMSE") %in% cols) || all(c("fold", "r") %in% cols)) {
      metric <- if ("RMSE" %in% cols) "RMSE" else "r"
      ggplot2::ggplot(res, ggplot2::aes(x = !!rlang::sym("fold"), y = !!rlang::sym(metric))) +
        ggplot2::geom_col(fill = nm_colours[["component"]], width = 0.6) +
        ggplot2::labs(title = .say("Walk-forward CV scores"), x = .say("fold"), y = metric) +
        nm_theme_normet() +
        ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())

    } else {
      NULL
    }
  }, error = function(e) {
    nm_get_logger("report")$debug("auto_plot failed: %s", conditionMessage(e))
    NULL
  })
}

.NM_REPORT_CSS <- "
body { font-family: -apple-system, system-ui, sans-serif; max-width: 1100px;
       margin: 2rem auto; padding: 0 1rem; color: #222; }
h1, h2 { border-bottom: 1px solid #ddd; padding-bottom: .3rem; }
h1 { font-size: 1.6rem; }
h2 { font-size: 1.2rem; margin-top: 2.2rem; }
dl.kv { display: grid; grid-template-columns: 12rem 1fr; gap: .25rem 1rem; font-size: .9rem; }
dl.kv dt { color: #888; }
dl.kv dd { margin: 0; font-family: ui-monospace, monospace; }
pre.nm-meta { background: #f7f7f8; padding: .8rem; border-radius: 4px;
              overflow-x: auto; font-size: .8rem; line-height: 1.4; }
table.nm-tbl { border-collapse: collapse; font-size: .85rem; }
table.nm-tbl th, table.nm-tbl td { padding: .25rem .6rem; text-align: right; }
table.nm-tbl th { background: #f0f0f2; border-bottom: 1px solid #ccc; }
table.nm-tbl tr:nth-child(even) { background: #fafafa; }
img.nm-plot { max-width: 100%; border: 1px solid #eee; padding: 6px; background: #fff; margin-top: .6rem; }
footer { margin-top: 3rem; color: #888; font-size: .8rem; border-top: 1px solid #eee; padding-top: .6rem; }
"

.NM_REPORT_KV_KEYS <- c("kind", "normet_version", "r_version", "platform", "host", "user",
  "timestamp", "seed", "data_hash", "config_hash")

#' Generate an HTML Report
#'
#' Render a single self-contained HTML report for an \code{nm_run} object:
#' an auto-selected, embedded base64-encoded PNG plot, a preview of the
#' result table, the model summary, and the full provenance metadata. The
#' output has no external JS or CSS dependencies.
#'
#' @param run An \code{nm_run} object (see \code{\link{nm_make_run}},
#'        typically loaded with \code{\link{nm_load_run}}).
#' @param out_path Character. Destination \code{.html} file. Its parent
#'        directory is created if missing.
#' @param title Character. Report title. Defaults to
#'        \code{"normet run report - <kind>"}.
#' @param extra_plots List of ggplot2/patchwork objects to embed below the
#'        auto-selected plot.
#' @param lang \code{"en"} (default) or \code{"zh"}: the report's language -- its
#'        headings, labels and its figure's texts. Data's own words (column names,
#'        file names, the provenance record) stay as they are. Figures drawn while
#'        \code{options(normet.lang = "zh")} is set are in Chinese too.
#' @param extra_images Character vector of paths to browser-displayable image
#'        files (\code{.png}, \code{.jpg}, \code{.jpeg}, \code{.svg}, \code{.gif},
#'        \code{.webp}) to embed in order below the plots. Unsupported suffixes or
#'        missing files emit a warning and are skipped.
#'
#' @return Invisibly, \code{out_path}.
#' @export
nm_generate_html <- function(run, out_path, title = NULL, extra_plots = NULL,
                             lang = c("en", "zh"), extra_images = NULL) {
  if (!inherits(run, "nm_run")) stop("`run` must be an 'nm_run' object (see nm_make_run()).")
  lang <- match.arg(lang)
  log <- nm_get_logger("report")
  old_lang <- options(normet.lang = lang)
  on.exit(options(old_lang), add = TRUE)
  say <- function(text, ...) .say(text, ..., lang = lang, part = "report")

  out_dir <- dirname(out_path)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

  meta <- run$metadata %||% list()
  kind <- meta$kind %||% "run"
  title <- title %||% say("normet run report - {s0}", kind)

  kv_rows <- paste(vapply(.NM_REPORT_KV_KEYS, function(k) {
    sprintf("<dt>%s</dt><dd>%s</dd>", .nm_html_escape(say(k)), .nm_html_escape(.nm_meta_get(meta, k)))
  }, character(1)), collapse = "\n")

  fig <- .nm_auto_plot(run)
  plot_parts <- character(0)
  if (!is.null(fig)) {
    plot_parts <- c(plot_parts, sprintf('<img class="nm-plot" src="%s" alt="auto plot">', .nm_fig_to_b64(fig)))
  }
  for (extra in extra_plots %||% list()) {
    b64 <- tryCatch(.nm_fig_to_b64(extra), error = function(e) {
      log$warn("extra plot serialisation failed: %s", conditionMessage(e))
      NULL
    })
    if (!is.null(b64)) {
      plot_parts <- c(plot_parts, sprintf('<img class="nm-plot" src="%s" alt="user plot">', b64))
    }
  }
  if (!is.null(extra_images) && length(extra_images) > 0L) {
    for (img in as.list(extra_images)) {
      embedded <- tryCatch(.nm_image_to_b64(img), error = function(e) {
        msg <- sprintf("extra image serialisation failed: %s", conditionMessage(e))
        log$warn("%s", msg)
        warning(msg, call. = FALSE)
        NULL
      })
      if (!is.null(embedded)) {
        plot_parts <- c(
          plot_parts,
          sprintf('<img class="nm-plot" src="%s" alt="%s">',
                  embedded$src, .nm_html_escape(embedded$alt))
        )
      }
    }
  }
  plot_block <- if (length(plot_parts) > 0) paste(plot_parts, collapse = "\n") else {
    sprintf("<p><em>%s</em></p>", .nm_html_escape(say("No plot available.")))
  }

  table_block <- .nm_result_html(run$result)
  meta_block <- .nm_json_pre(meta)

  # A log-scale run gets one paragraph saying its numbers are back in the
  # original units; a linear run's body is exactly what it was before.
  scale_block <- .nm_log_scale_note(run, say)

  model_block <- ""
  if (!is.null(run$model)) {
    model_type <- class(run$model)[1]
    backend <- .nm_fmt_meta(attr(run$model, "backend"))
    model_block <- paste0(
      "\n<h2>", say("Model"), "</h2>\n<dl class=\"kv\">\n",
      sprintf("<dt>%s</dt><dd>%s</dd>\n", say("type"), .nm_html_escape(model_type)),
      sprintf("<dt>%s</dt><dd>%s</dd>\n", say("backend"), .nm_html_escape(backend)),
      "</dl>\n"
    )
  }

  generated_at <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  body <- paste0(
    "<!doctype html>\n",
    "<html lang=\"", lang, "\"><head>\n",
    "<meta charset=\"utf-8\">\n",
    "<title>", .nm_html_escape(title), "</title>\n",
    "<style>", .NM_REPORT_CSS, "</style>\n",
    "</head><body>\n\n",
    "<h1>", .nm_html_escape(title), "</h1>\n",
    "<dl class=\"kv\">\n", kv_rows, "\n</dl>\n\n",
    if (nzchar(scale_block)) paste0(scale_block, "\n\n") else "",
    "<h2>", say("Plot"), "</h2>\n", plot_block, "\n\n",
    "<h2>", say("Result preview"), "</h2>\n", table_block, "\n\n",
    "<h2>", say("Provenance"), "</h2>\n", meta_block, "\n",
    model_block, "\n",
    "<footer>", .nm_html_escape(say("Generated by normet on {s0}.", generated_at)), "</footer>\n\n",
    "</body></html>\n"
  )

  writeLines(enc2utf8(body), out_path, useBytes = TRUE)
  log$info("HTML report -> %s (%.1f KB)", out_path, file.info(out_path)$size / 1024)
  invisible(out_path)
}

#' Generate a Markdown Report
#'
#' Render a single-file plain-text Markdown report for an \code{nm_run}
#' object: a metadata overview, a preview of the result table, the model
#' summary, and the full provenance metadata as a JSON code block.
#'
#' @inheritParams nm_generate_html
#'
#' @return Invisibly, \code{out_path}.
#' @export
nm_report_to_markdown <- function(run, out_path, title = NULL) {
  if (!inherits(run, "nm_run")) stop("`run` must be an 'nm_run' object (see nm_make_run()).")
  log <- nm_get_logger("report")

  out_dir <- dirname(out_path)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

  meta <- run$metadata %||% list()
  kind <- meta$kind %||% "run"
  title <- title %||% paste0("normet report - ", kind)

  lines <- c(paste0("# ", title), "")

  for (k in .NM_REPORT_KV_KEYS) {
    lines <- c(lines, sprintf("- **%s**: `%s`", k, .nm_meta_get(meta, k)))
  }
  lines <- c(lines, "")

  lines <- c(lines, "## Result Preview", "", .nm_result_md(run$result), "")

  if (!is.null(run$model)) {
    model_type <- class(run$model)[1]
    backend <- .nm_fmt_meta(attr(run$model, "backend"))
    lines <- c(lines, "## Model Summary", "",
      sprintf("- **type**: `%s`", model_type),
      sprintf("- **backend**: `%s`", backend),
      "")
  }

  json_str <- .nm_json_or_repr(meta)$text
  lines <- c(lines, "## Full Provenance Metadata", "", "```json", json_str, "```", "")

  generated_at <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  lines <- c(lines, sprintf("Generated by normet on %s.", generated_at))

  writeLines(enc2utf8(paste(lines, collapse = "\n")), out_path, useBytes = TRUE)
  log$info("Markdown report -> %s (%.1f KB)", out_path, file.info(out_path)$size / 1024)
  invisible(out_path)
}
