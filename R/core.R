# Internal helpers. The rules are in spec/SPEC.md; python/src/tandempdv/_core.py is
# the reference implementation and this file follows it step for step.

.pdv_fields <- c("name", "type", "length", "label", "format", "informat")
.pdv_name_rx <- "^[A-Za-z_][A-Za-z0-9_]{0,31}$"
.pdv_format_rx <- "^(\\$?)([A-Za-z_](?:[A-Za-z0-9_]*[A-Za-z_])?)?(\\d*)\\.(\\d*)$"
.pdv_number_rx <- "^[+-]?(\\d+\\.?\\d*|\\.\\d+)([eE][+-]?\\d+)?$"
.pdv_missing_rx <- "^(\\.[A-Za-z_]?)?$"
.pdv_type_aliases <- c(
  char = "char", character = "char", text = "char", string = "char", "$" = "char",
  num = "num", numeric = "num", number = "num", integer = "num", int = "num",
  float = "num", double = "num"
)
.pdv_default_format <- c(date = "DATE9.", datetime = "DATETIME20.", time = "TIME8.")
.pdv_unit <- c(date = 86400, datetime = 1, time = 1)
.pdv_epoch_days <- 3653          # 1960-01-01 to 1970-01-01
.pdv_epoch_secs <- 315619200

.pdv_error <- function(...) stop(paste0(...), call. = FALSE)

.pdv_missing <- function(v) is.null(v) || length(v) == 0 || (length(v) == 1 && is.na(v))

.pdv_nbytes <- function(x) nchar(enc2utf8(x), type = "bytes")

.pdv_date_formats <- function() {
  path <- system.file("extdata", "date_formats.csv", package = utils::packageName())
  df <- utils::read.csv(path, colClasses = "character", encoding = "UTF-8")
  stats::setNames(df$kind, df$name)
}

.pdv_normalize_format <- function(value) {
  if (.pdv_missing(value) || trimws(value) == "") return(NA_character_)
  s <- toupper(trimws(as.character(value)))
  if (!grepl(".", s, fixed = TRUE)) s <- paste0(s, ".")
  m <- regmatches(s, regexec(.pdv_format_rx, s, perl = TRUE))[[1]]
  if (length(m) == 0 || (m[3] == "" && m[4] == "")) {
    .pdv_error("not a SAS format: '", value, "'")
  }
  s
}

.pdv_format_kind <- function(fmt) {
  if (is.na(fmt)) return(NA_character_)
  m <- regmatches(fmt, regexec(.pdv_format_rx, fmt, perl = TRUE))[[1]]
  if (length(m) == 0 || m[2] != "" || m[3] == "") return(NA_character_)
  kind <- .pdv_date_formats()[toupper(m[3])]
  if (is.na(kind)) NA_character_ else unname(kind)
}

.pdv_stem <- function(path) {
  p <- as.character(path)
  low <- tolower(p)
  for (ext in c(".pdv.json", ".csv")) {
    if (endsWith(low, ext)) return(substr(p, 1, nchar(p) - nchar(ext)))
  }
  p
}

.pdv_kind <- function(col, name) {
  if (is.factor(col) || is.character(col)) return("char")
  if (inherits(col, "Date")) return("date")
  if (inherits(col, "POSIXt")) return("datetime")
  if (inherits(col, "difftime")) return("time")
  if ((is.numeric(col) || is.logical(col)) && !is.complex(col)) return("num")
  .pdv_error("column '", name, "': unsupported type ", class(col)[1],
             " (use text, numbers or dates)")
}

.pdv_char_values <- function(col) {
  x <- enc2utf8(as.character(col))
  x[is.na(x)] <- ""
  sub(" +$", "", x)
}

.pdv_effective <- function(x, name) {
  col <- x[[name]]
  kind <- .pdv_kind(col, name)
  fmt <- .pdv_normalize_format(attr(col, "format.sas", exact = TRUE))
  if (kind == "datetime" && identical(.pdv_format_kind(fmt), "date")) kind <- "date"
  inferred <- if (kind == "char") max(c(1L, .pdv_nbytes(.pdv_char_values(col)))) else 8L
  len <- attr(col, "width", exact = TRUE)
  lab <- attr(col, "label", exact = TRUE)
  list(
    name = name,
    type = if (kind == "char") "char" else "num",
    length = if (.pdv_missing(len)) as.integer(inferred) else .pdv_as_length(len, name),
    label = if (.pdv_missing(lab)) NA_character_ else enc2utf8(as.character(lab)),
    format = if (!is.na(fmt)) fmt else
      if (kind %in% names(.pdv_default_format)) unname(.pdv_default_format[kind]) else NA_character_,
    informat = .pdv_normalize_format(attr(col, "informat.sas", exact = TRUE)),
    kind = kind,
    stored_type = attr(col, "pdv.type", exact = TRUE)
  )
}

# A length given as a whole number, possibly as text such as "8" or "8.0".
.pdv_as_length <- function(value, name) {
  v <- if (is.factor(value)) as.character(value) else value
  if (is.character(v)) {
    v <- trimws(v)
    v <- if (length(v) == 1 && grepl(.pdv_number_rx, v)) .pdv_parse_num(v) else NA_real_
  }
  if (!(is.numeric(v) && length(v) == 1) || is.na(v) || !is.finite(v) || v != floor(v) ||
      abs(v) > .Machine$integer.max) {
    .pdv_error("column '", name, "': length '", paste(value, collapse = " "), "' is not a whole number")
  }
  as.integer(v)
}

.pdv_type_alias <- function(value, name) {
  t <- .pdv_type_aliases[tolower(trimws(as.character(value)))]
  if (is.na(t)) .pdv_error("column '", name, "': type '", value, "' is not num or char")
  unname(t)
}

.pdv_validate <- function(x) {
  nms <- names(x)
  seen <- character(0)
  metas <- vector("list", length(nms))
  for (i in seq_along(nms)) {
    nm <- nms[i]
    if (is.na(nm) || !grepl(.pdv_name_rx, nm)) {
      .pdv_error("'", nm, "' is not a valid SAS name (letters, digits, _; up to 32)")
    }
    key <- toupper(nm)
    if (key %in% names(seen)) {
      .pdv_error("column names '", seen[[key]], "' and '", nm, "' clash (SAS ignores case)")
    }
    seen[[key]] <- nm
    m <- .pdv_effective(x, nm)
    if (!.pdv_missing(m$stored_type)) {
      t <- .pdv_type_alias(m$stored_type, nm)
      if (t != m$type) .pdv_error("column '", nm, "': type ", t, " does not match a ", m$type, " column")
    }
    if (m$type == "char") {
      if (m$length < 1 || m$length > 32767) {
        .pdv_error("column '", nm, "': char length ", m$length, " is not 1 to 32767")
      }
      longest <- max(c(0L, .pdv_nbytes(.pdv_char_values(x[[nm]]))))
      if (longest > m$length) {
        .pdv_error("column '", nm, "': a value is ", longest,
                   " bytes, longer than its length ", m$length)
      }
    } else if (m$length < 3 || m$length > 8) {
      .pdv_error("column '", nm, "': num length ", m$length, " is not 3 to 8")
    }
    if (!is.na(m$label) && .pdv_nbytes(m$label) > 256) {
      .pdv_error("column '", nm, "': label is over 256 bytes")
    }
    metas[[i]] <- m
  }
  lab <- attr(x, "label", exact = TRUE)
  if (!.pdv_missing(lab) && .pdv_nbytes(lab) > 256) .pdv_error("data set label is over 256 bytes")
  metas
}

# Text to double, correctly rounded. Base R's as.numeric() is off by one bit
# for some 17-digit values with large exponents, so parse with jsonlite's C
# parser instead. Input must already match .pdv_number_rx.
.pdv_parse_num <- function(s) {
  if (length(s) == 0) return(numeric(0))
  s <- sub("^\\+", "", s)
  s <- sub("^(-?)\\.", "\\10.", s)
  s <- sub("\\.([eE]|$)", "\\1", s)
  s <- sub("^(-?)0+([0-9])", "\\1\\2", s)
  as.double(jsonlite::parse_json(paste0("[", paste(s, collapse = ","), "]"),
                                 simplifyVector = TRUE))
}

# C printf "%.<p>g", correctly rounded. Base R's sprintf() on Windows rounds the
# 16th and 17th digits wrongly for about 0.4% of values; jsonlite formats with
# the C runtime's printf, which is exact and matches Python.
.pdv_g <- function(v, p) {
  if (length(v) == 0) return(character(0))
  s <- as.character(jsonlite::toJSON(v, digits = I(p)))
  strsplit(substr(s, 2, nchar(s) - 1), ",", fixed = TRUE)[[1]]
}

.pdv_fmt_num <- function(x) {
  x <- as.numeric(x)
  if (any(is.infinite(x))) .pdv_error("infinite values cannot be stored in SAS")
  out <- character(length(x))
  ok <- !is.na(x)
  v <- x[ok]
  s <- .pdv_g(v, 15)
  for (p in c(16, 17)) {
    bad <- .pdv_parse_num(s) != v
    if (!any(bad)) break
    s[bad] <- .pdv_g(v[bad], p)
  }
  s[v == 0] <- "0"
  out[ok] <- s
  out
}

# Exact arithmetic for date-times. A double such as 4410732728.998833 has no
# room for an extra rounding step, so values are split into whole units and an
# integer count of ticks (microseconds), and the result is computed with one
# correct rounding, as Python does with integers.

# x as whole units w and ticks f = round(frac(x) * ticks), half up, 0 <= f < ticks.
.pdv_split <- function(x, ticks) {
  w <- floor(x)
  f <- floor((x - w) * ticks + 0.5)  # x - w is exact
  carry <- !is.na(f) & f >= ticks
  w[carry] <- w[carry] + 1
  f[carry] <- 0
  list(w = w, f = f)
}

# The double nearest to a + b / d (ties to even), for whole a, whole 0 <= b < d
# and whole d < 2^46: the value a computation in exact integers would give.
.pdv_ratio <- function(a, b, d) {
  out <- rep(NA_real_, length(a))
  ok <- !is.na(a) & !is.na(b)
  neg <- ok & a < 0
  # sign and magnitude: |a + b/d| = A + B/d
  A <- a
  B <- b
  nb <- neg & b > 0
  A[neg] <- -a[neg] - as.numeric(nb[neg])
  B[nb] <- d - b[nb]
  small <- ok & A < floor(2^53 / d) - 1        # A * d + B is an exact double
  out[small] <- (A[small] * d + B[small]) / d  # one correctly rounded division
  big <- ok & !small
  if (any(big)) out[big] <- .pdv_ratio_big(A[big], B[big], d)
  out[neg] <- -out[neg]
  out
}

# A + B / d for A >= 2^53 / d - 2: the result's last bit is 2^-k with k < 53, so
# round B / d to a multiple of 2^-k by binary long division (all steps exact).
.pdv_ratio_big <- function(A, B, d) {
  e <- floor(log2(A))
  e <- e - (2^e > A) + (2^(e + 1) <= A)
  k <- 52 - e
  out <- A + B / d                 # k <= 0 (|value| >= 2^52): whole numbers anyway
  r <- B
  q <- numeric(length(A))
  for (i in seq_len(max(0, k))) {
    on <- i <= k
    r[on] <- 2 * r[on]
    q[on] <- 2 * q[on]
    ge <- on & r >= d
    r[ge] <- r[ge] - d
    q[ge] <- q[ge] + 1
  }
  up <- 2 * r > d | (2 * r == d & q %% 2 == 1)
  q[up] <- q[up] + 1
  pos <- k > 0
  out[pos] <- A[pos] + q[pos] / 2^k[pos]
  out
}

# A POSIXct as SAS wall-clock seconds: list(w = whole seconds since 1960,
# f = microseconds). A time zone shifts the whole seconds to its wall clock.
.pdv_wall_us <- function(col) {
  col <- as.POSIXct(col)
  secs <- unclass(col)
  attributes(secs) <- NULL
  p <- .pdv_split(as.numeric(secs), 1e6)
  tz <- attr(col, "tzone", exact = TRUE)
  if (is.null(tz) || !tz[1] %in% c("UTC", "GMT", "Etc/UTC")) {
    ok <- !is.na(p$w)
    wall <- as.POSIXct(format(.POSIXct(p$w[ok], tz = if (is.null(tz)) "" else tz[1]),
                              "%Y-%m-%d %H:%M:%S"), tz = "UTC")
    p$w[ok] <- as.numeric(wall)
  }
  p$w <- p$w + .pdv_epoch_secs
  p
}

.pdv_num_values <- function(col, kind) {
  if (kind == "num") return(as.numeric(col))
  if (kind == "time") {  # to the nanosecond, as pandas holds times (spec section 3)
    p <- .pdv_split(as.numeric(col, units = "secs"), 1e9)
    return(.pdv_ratio(p$w, p$f, 1e9))
  }
  day_us <- 86400e6
  if (inherits(col, "Date")) {
    # days since 1970, possibly with a time of day: to the microsecond, one rounding
    v <- unclass(col)
    attributes(v) <- NULL
    p <- .pdv_split(as.numeric(v), day_us)
    return(.pdv_ratio(p$w + .pdv_epoch_days, p$f, day_us))
  }
  p <- .pdv_wall_us(col)
  if (kind == "datetime") return(.pdv_ratio(p$w, p$f, 1e6))
  days <- floor(p$w / 86400)  # whole seconds: exact
  .pdv_ratio(days, (p$w - days * 86400) * 1e6 + p$f, day_us)
}

.pdv_quote <- function(x) {
  q <- grepl("[,\"\r\n]", x)
  x[q] <- paste0("\"", gsub("\"", "\"\"", x[q], fixed = TRUE), "\"")
  x
}

.pdv_json_str <- function(v) {
  if (.pdv_missing(v)) return("null")
  s <- enc2utf8(as.character(v))
  s <- gsub("\\", "\\\\", s, fixed = TRUE)
  s <- gsub("\"", "\\\"", s, fixed = TRUE)
  s <- gsub("\n", "\\n", s, fixed = TRUE)
  s <- gsub("\r", "\\r", s, fixed = TRUE)
  s <- gsub("\t", "\\t", s, fixed = TRUE)
  cp <- utf8ToInt(s)
  if (any(cp < 32L)) {
    parts <- vapply(cp, function(c) {
      if (c < 32L) sprintf("\\u%04x", c) else intToUtf8(c)
    }, character(1))
    s <- paste0(parts, collapse = "")
  }
  paste0("\"", s, "\"")
}

.pdv_sidecar_text <- function(metas, name, label) {
  lines <- c("{", "  \"pdv\": 1,",
             paste0("  \"dataset\": {\"name\": ", .pdv_json_str(name),
                    ", \"label\": ", .pdv_json_str(label), "},"))
  if (length(metas) == 0) {
    lines <- c(lines, "  \"variables\": []")
  } else {
    body <- vapply(metas, function(m) {
      paste0("    {\"name\": ", .pdv_json_str(m$name), ", \"type\": ", .pdv_json_str(m$type),
             ", \"length\": ", as.integer(m$length), ", \"label\": ", .pdv_json_str(m$label),
             ", \"format\": ", .pdv_json_str(m$format),
             ", \"informat\": ", .pdv_json_str(m$informat), "}")
    }, character(1))
    lines <- c(lines, "  \"variables\": [", paste(body, collapse = ",\n"), "  ]")
  }
  paste0(paste(c(lines, "}"), collapse = "\n"), "\n")
}

.pdv_write_utf8 <- function(text, path) {
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeBin(charToRaw(enc2utf8(text)), con)
}

.pdv_from_units <- function(x, kind) {
  if (kind == "date") {
    # whole days move exactly; a time of day is kept to the microsecond
    p <- .pdv_split(x, 86400e6)
    return(structure(.pdv_ratio(p$w - .pdv_epoch_days, p$f, 86400e6), class = "Date"))
  }
  if (kind == "datetime") {
    # to the microsecond, then one rounding to the 1970 base (spec section 3)
    p <- .pdv_split(x, 1e6)
    return(.POSIXct(.pdv_ratio(p$w - .pdv_epoch_secs, p$f, 1e6), tz = "UTC"))
  }
  p <- .pdv_split(x, 1e9)  # times to the nanosecond
  as.difftime(.pdv_ratio(p$w, p$f, 1e9), units = "secs")
}

.pdv_read_csv <- function(path) {
  bytes <- readBin(path, "raw", file.info(path)$size)
  if (length(bytes) >= 3 && identical(bytes[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) bytes <- bytes[-(1:3)]
  text <- rawToChar(bytes)
  Encoding(text) <- "UTF-8"
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  # Skip blank lines, but not line breaks inside a quoted field: a line starts
  # inside quotes when the lines before it hold an odd number of quote marks.
  quotes <- nchar(lines, type = "bytes") - nchar(gsub("\"", "", lines, fixed = TRUE), type = "bytes")
  inside <- (cumsum(quotes) - quotes) %% 2 == 1
  ends_inside <- cumsum(quotes) %% 2 == 1
  # A CR before the LF ends a CRLF line. Any other CR is data, which read.csv
  # would turn into a line break, so it is swapped for a placeholder and back.
  crlf <- !ends_inside & endsWith(lines, "\r")
  lines[crlf] <- substr(lines[crlf], 1, nchar(lines[crlf]) - 1)
  lines <- lines[!(lines == "" & !inside)]
  if (length(lines) == 0) return(data.frame())
  cr <- "\032PDVCR\032"
  while (any(grepl(cr, lines, fixed = TRUE))) cr <- paste0(cr, "\032")
  has_cr <- any(grepl("\r", lines, fixed = TRUE))
  if (has_cr) lines <- gsub("\r", cr, lines, fixed = TRUE)
  df <- utils::read.csv(text = lines, header = FALSE, colClasses = "character",
                        na.strings = character(0), check.names = FALSE,
                        strip.white = FALSE, blank.lines.skip = FALSE, fill = FALSE,
                        quote = "\"", comment.char = "", encoding = "UTF-8")
  if (has_cr) df[] <- lapply(df, function(v) gsub(cr, "\r", v, fixed = TRUE))
  df
}
