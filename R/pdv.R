#' Read a data set with its SAS metadata
#'
#' Reads `<stem>.csv` and its sidecar `<stem>.pdv.json` (written by
#' [pdv_write()] in R or Python, or by `%pdv_export` in SAS) into a data frame.
#' Labels, formats, informats and lengths are attached as column attributes
#' using haven's names (`label`, `format.sas`, `informat.sas`, `width`), so the
#' result can go straight to `haven::write_xpt()`.
#'
#' @param path The `.csv` file, the `.pdv.json` file or the bare stem.
#' @param convert_dates If `TRUE`, numeric columns with a SAS date, date-time
#'   or time format become `Date`, `POSIXct` (UTC) or `difftime` (seconds).
#' @return A data frame. The data set label is in `attr(x, "label")`.
#' @export
#' @examples
#' dm <- data.frame(USUBJID = c("01-001", "01-002"), AGE = c(64, 23))
#' attr(dm$AGE, "label") <- "Age"
#' stem <- file.path(tempdir(), "dm")
#' pdv_write(dm, stem)
#' pdv_attrs(pdv_read(stem))
pdv_read <- function(path, convert_dates = TRUE) {
  stem <- .pdv_stem(path)
  json <- paste0(stem, ".pdv.json")
  if (!file.exists(json)) .pdv_error("no sidecar ", json, " next to the CSV")
  meta <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  # the JSON number 1 (1.0 is the same number); not "1", true or 1.5
  v <- meta$pdv
  if (!(is.numeric(v) && length(v) == 1 && !is.na(v) && v == 1)) {
    .pdv_error("sidecar is not pdv version 1")
  }
  vars <- meta$variables
  names_ <- vapply(vars, function(v) v$name, character(1))
  raw <- .pdv_read_csv(paste0(stem, ".csv"))
  header <- if (nrow(raw) > 0) unname(unlist(raw[1, ])) else character(0)
  if (!identical(header, names_)) {
    .pdv_error("CSV header (", paste(header, collapse = ", "),
               ") does not match the sidecar names (", paste(names_, collapse = ", "), ")")
  }
  data <- raw[-1, , drop = FALSE]
  out <- vector("list", length(vars))
  for (j in seq_along(vars)) {
    v <- vars[[j]]
    nm <- v$name
    f <- if (length(vars) > 0) data[[j]] else character(0)
    fmt <- .pdv_normalize_format(v$format)
    if (identical(v$type, "char")) {
      col <- enc2utf8(f)
    } else if (identical(v$type, "num")) {
      s <- trimws(f)
      miss <- grepl(.pdv_missing_rx, s)
      bad <- !miss & !grepl(.pdv_number_rx, s)
      if (any(bad)) {
        i <- which(bad)[1]
        .pdv_error("column '", nm, "', line ", i + 1, ": '", s[i], "' is not a number")
      }
      col <- rep(NA_real_, length(s))
      col[!miss] <- .pdv_parse_num(s[!miss])
      kind <- if (convert_dates) .pdv_format_kind(fmt) else NA_character_
      if (!is.na(kind)) col <- .pdv_from_units(col, kind)
    } else {
      .pdv_error("variable '", nm, "': type '", v$type, "' is not num or char")
    }
    if (!.pdv_missing(v$label)) attr(col, "label") <- enc2utf8(v$label)
    if (!is.na(fmt)) attr(col, "format.sas") <- fmt
    inf <- .pdv_normalize_format(v$informat)
    if (!is.na(inf)) attr(col, "informat.sas") <- inf
    if (!.pdv_missing(v$length)) attr(col, "width") <- .pdv_as_length(v$length, nm)
    out[[j]] <- col
  }
  names(out) <- names_
  df <- structure(out, names = names_, class = "data.frame",
                  row.names = .set_row_names(nrow(data)))
  ds <- meta$dataset
  if (!.pdv_missing(ds$label)) attr(df, "label") <- enc2utf8(ds$label)
  if (!.pdv_missing(ds$name)) attr(df, "pdv.name") <- ds$name
  df
}

#' Write a data set with its SAS metadata
#'
#' Validates `x`, then writes `<stem>.csv` (the values) and `<stem>.pdv.json`
#' (data set label, and per variable name, type, length, label, format and
#' informat). Metadata a column does not carry is inferred: see [pdv_attrs()].
#'
#' @param x A data frame.
#' @param path The `.csv` file, the `.pdv.json` file or the bare stem.
#' @param name The SAS member name recorded in the sidecar. Defaults to
#'   `attr(x, "pdv.name")`, then the file stem. An empty name counts as none.
#' @return The stem, invisibly.
#' @export
pdv_write <- function(x, path, name = NULL) {
  x <- as.data.frame(x, stringsAsFactors = FALSE, optional = TRUE)
  metas <- .pdv_validate(x)
  cols <- lapply(metas, function(m) {
    if (m$type == "char") .pdv_char_values(x[[m$name]])
    else .pdv_fmt_num(.pdv_num_values(x[[m$name]], m$kind))
  })
  stem <- .pdv_stem(path)
  # an empty or missing name means the file stem (spec section 2)
  no_name <- function(v) .pdv_missing(v) || identical(as.character(v), "")
  if (no_name(name)) name <- attr(x, "pdv.name", exact = TRUE)
  if (no_name(name)) name <- basename(stem)
  lab <- attr(x, "label", exact = TRUE)
  lab <- if (.pdv_missing(lab)) NA_character_ else lab

  header <- paste(.pdv_quote(vapply(metas, `[[`, "", "name")), collapse = ",")
  rows <- character(0)
  if (length(cols) > 0 && nrow(x) > 0) {
    quoted <- lapply(cols, .pdv_quote)
    rows <- do.call(paste, c(quoted, sep = ","))
    if (length(cols) == 1) rows[rows == ""] <- "\"\""
  }
  .pdv_write_utf8(paste0(paste(c(header, rows), collapse = "\n"), "\n"), paste0(stem, ".csv"))
  .pdv_write_utf8(.pdv_sidecar_text(metas, name, lab), paste0(stem, ".pdv.json"))
  invisible(stem)
}

#' SAS metadata of a data frame
#'
#' One row per column: stored values where the column has them, and inferred
#' values otherwise (character columns get the longest value in UTF-8 bytes;
#' `Date`, `POSIXct` and `difftime` get `DATE9.`, `DATETIME20.` and `TIME8.`).
#'
#' @param x A data frame.
#' @return A data frame with columns `name`, `type`, `length`, `label`,
#'   `format`, `informat`.
#' @export
pdv_attrs <- function(x) {
  metas <- lapply(names(x), function(nm) .pdv_effective(x, nm))
  data.frame(
    name = vapply(metas, `[[`, "", "name"),
    type = vapply(metas, `[[`, "", "type"),
    length = vapply(metas, `[[`, 0L, "length"),
    label = vapply(metas, `[[`, "", "label"),
    format = vapply(metas, `[[`, "", "format"),
    informat = vapply(metas, `[[`, "", "informat"),
    stringsAsFactors = FALSE
  )
}

#' Attach SAS metadata from a specification table
#'
#' @param x A data frame.
#' @param spec A data frame with a `name` (or `variable`) column and any of
#'   `type`, `length`, `label`, `format`, `informat`; column names are matched
#'   ignoring case, so metacore or xportr specifications work. Variable names
#'   match ignoring case. Missing or empty spec values leave the column as is.
#'   Types accept `char`/`character`/`text` and `num`/`numeric`/`integer`/`float`.
#' @param label Optional data set label.
#' @return `x` with the metadata attached (validated as by [pdv_write()]).
#' @export
pdv_apply <- function(x, spec, label = NULL) {
  spec <- as.data.frame(spec, stringsAsFactors = FALSE)
  cols <- stats::setNames(names(spec), tolower(names(spec)))
  if (!"name" %in% names(cols) && "variable" %in% names(cols)) cols["name"] <- cols["variable"]
  if (!"name" %in% names(cols)) .pdv_error("spec needs a 'name' column")
  attr_of <- c(type = "pdv.type", length = "width", label = "label",
               format = "format.sas", informat = "informat.sas")
  upper <- toupper(names(x))
  for (i in seq_len(nrow(spec))) {
    want <- as.character(spec[[cols[["name"]]]][i])
    j <- match(toupper(want), upper)
    if (is.na(j)) {
      warning("spec variable '", want, "' is not a column", call. = FALSE)
      next
    }
    target <- names(x)[j]
    col <- x[[target]]
    for (f in names(attr_of)) {
      if (!f %in% names(cols)) next
      val <- spec[[cols[[f]]]][i]
      if (.pdv_missing(val) || identical(as.character(val), "")) next
      val <- switch(f,
        length = .pdv_as_length(val, target),
        format = , informat = .pdv_normalize_format(val),
        type = .pdv_type_alias(val, target),
        enc2utf8(as.character(val))
      )
      attr(col, attr_of[[f]]) <- val
    }
    x[[target]] <- col
  }
  if (!is.null(label)) attr(x, "label") <- label
  .pdv_validate(x)
  x
}
