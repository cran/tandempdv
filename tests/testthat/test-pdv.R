find_fixtures <- function() {
  d <- normalizePath(testthat::test_path(), mustWork = FALSE)
  for (i in 1:6) {
    cand <- file.path(d, "spec", "fixtures")
    if (dir.exists(cand)) return(cand)
    d <- dirname(d)
  }
  NULL
}
FX <- find_fixtures()
# Outside the repository (R CMD check), fall back to the copies in inst/extdata.
EXT <- system.file("extdata", package = utils::packageName())
fixture_dir <- function(name) {
  if (!is.null(FX)) return(FX)
  if (file.exists(file.path(EXT, paste0(name, ".csv")))) return(EXT)
  testthat::skip("fixtures not available")
}

withr_tempdir <- function() {
  d <- tempfile("pdv")
  dir.create(d)
  d
}

same_files <- function(stem_a, stem_b) {
  for (ext in c(".csv", ".pdv.json")) {
    a <- readBin(paste0(stem_a, ext), "raw", 1e7)
    b <- readBin(paste0(stem_b, ext), "raw", 1e7)
    expect_identical(b, a, label = paste0(basename(stem_b), ext))
  }
}

for (nm in c("dm", "dates", "text", "infer")) {
  test_that(paste("fixture round trip:", nm), {
    d <- fixture_dir(nm)
    out <- file.path(withr_tempdir(), nm)
    pdv_write(pdv_read(file.path(d, paste0(nm, ".csv"))), out)
    same_files(file.path(d, nm), out)
    out2 <- file.path(withr_tempdir(), nm)
    pdv_write(pdv_read(file.path(d, nm), convert_dates = FALSE), paste0(out2, ".csv"))
    same_files(file.path(d, nm), out2)
  })

  test_that(paste("attrs match sidecar:", nm), {
    d <- fixture_dir(nm)
    want <- jsonlite::fromJSON(file.path(d, paste0(nm, ".pdv.json")), simplifyVector = FALSE)$variables
    got <- pdv_attrs(pdv_read(file.path(d, paste0(nm, ".pdv.json"))))
    expect_named(got, c("name", "type", "length", "label", "format", "informat"))
    for (i in seq_along(want)) {
      for (k in names(want[[i]])) {
        w <- want[[i]][[k]]
        g <- got[[k]][i]
        if (is.null(w)) expect_true(is.na(g), label = paste(nm, i, k)) else
          expect_equal(g, w, label = paste(nm, i, k), ignore_attr = TRUE)
      }
    }
  })
}

test_that("an inferred frame matches the infer fixture", {
  d <- fixture_dir("infer")
  df <- data.frame(
    C = c("a", NA, "long value"),
    I = c(1L, NA, 3L),
    D = c(1.5, NaN, -2),
    L = c(TRUE, FALSE, NA),
    DT = as.Date(c("2020-01-01", NA, "1960-01-01")),
    TS = as.POSIXct(c("2020-01-01 12:00:00", NA, "1960-01-01 00:00:01"), tz = "UTC"),
    stringsAsFactors = FALSE
  )
  df$TM <- as.difftime(c(3600, NA, 59), units = "secs")
  out <- file.path(withr_tempdir(), "infer")
  pdv_write(df, out)
  same_files(file.path(d, "infer"), out)
})

test_that("date values", {
  d <- pdv_read(file.path(fixture_dir("dates"), "dates"))
  expect_equal(as.character(d$BRTHDT[1:2]), c("1960-01-01", "1959-12-31"))
  expect_s3_class(d$ADTM, "POSIXct")
  expect_equal(format(d$ADTM[1], "%Y-%m-%d %H:%M:%OS1", tz = "UTC"), "2022-03-15 08:30:00.5")
  expect_equal(as.numeric(d$ATM[1], units = "secs"), 45296)
  expect_type(d$ADY, "double")
  raw <- pdv_read(file.path(fixture_dir("dates"), "dates"), convert_dates = FALSE)
  expect_equal(as.numeric(raw$BRTHDT[1:2]), c(0, -1))
})

test_that("text values", {
  t <- pdv_read(file.path(fixture_dir("text"), "text"))
  expect_equal(t$TXT, c("a,b", "say \"hi\"", "line1\nline2", ""), ignore_attr = TRUE)
  expect_equal(t$LEAD, c("  x", "", "x", " y"), ignore_attr = TRUE)
  expect_identical(as.numeric(t$NUM[4]), 0.1 + 0.2)
  expect_equal(attr(t, "label"), paste0("Edge \"cases\", ", "ünïcode"))
})

test_that("time zones are written as wall-clock time", {
  df <- data.frame(TS = as.POSIXct("2020-01-01 12:00:00", tz = "America/New_York"))
  out <- file.path(withr_tempdir(), "tz")
  pdv_write(df, out)
  expect_equal(readLines(paste0(out, ".csv"))[2], "1893499200")
})

sidecar_x <- '{"pdv": 1, "dataset": {"name": "m", "label": null}, "variables": [{"name": "X", "type": "num", "length": 8, "label": null, "format": null, "informat": null}]}'

test_that("dot, special missing and blank lines", {
  d <- withr_tempdir()
  writeLines(sidecar_x, file.path(d, "m.pdv.json"))
  writeBin(charToRaw("X\n.\n.a\n._\n\"\"\n\n2\n"), file.path(d, "m.csv"))
  x <- pdv_read(file.path(d, "m"))$X
  expect_equal(is.na(x), c(TRUE, TRUE, TRUE, TRUE, FALSE))
  writeBin(charToRaw("X\n1\n3,4\n"), file.path(d, "m.csv"))
  expect_error(pdv_read(file.path(d, "m")))
})

test_that("a single empty column row is quoted", {
  out <- file.path(withr_tempdir(), "e")
  pdv_write(data.frame(C = c("", "a")), out)
  expect_identical(rawToChar(readBin(paste0(out, ".csv"), "raw", 100)), "C\n\"\"\na\n")
  expect_equal(pdv_read(out)$C, c("", "a"), ignore_attr = TRUE)
})

test_that("a bad number names its line", {
  d <- withr_tempdir()
  writeLines(sidecar_x, file.path(d, "b.pdv.json"))
  writeBin(charToRaw("X\n1\nabc\n"), file.path(d, "b.csv"))
  expect_error(pdv_read(file.path(d, "b")), "line 3")
})

test_that("header must match the sidecar", {
  out <- file.path(withr_tempdir(), "h")
  pdv_write(data.frame(A = 1), out)
  writeBin(charToRaw("B\n1\n"), paste0(out, ".csv"))
  expect_error(pdv_read(out), "header")
})

test_that("missing sidecar", {
  d <- withr_tempdir()
  writeBin(charToRaw("A\n1\n"), file.path(d, "x.csv"))
  expect_error(pdv_read(file.path(d, "x.csv")), "sidecar")
})

test_that("validation", {
  out <- file.path(withr_tempdir(), "v")
  expect_error(pdv_write(data.frame(`1A` = 1, check.names = FALSE), out), "valid SAS name")
  expect_error(pdv_write(data.frame(a = 1, A = 2), out), "clash")
  expect_error(pdv_apply(data.frame(X = "abcdef"), data.frame(name = "x", length = 3)), "longer than")
  expect_error(pdv_apply(data.frame(X = 1), data.frame(name = "X", length = 2)), "3 to 8")
  expect_error(pdv_apply(data.frame(X = 1), data.frame(name = "X", type = "char")), "does not match")
  expect_error(pdv_apply(data.frame(X = 1), data.frame(name = "X", format = "not a format")),
               "not a SAS format")
  expect_error(pdv_apply(data.frame(X = 1), data.frame(name = "X", label = strrep("x", 257))), "256")
  expect_error(pdv_write(data.frame(X = Inf), out), "infinite")
  expect_error(pdv_write(data.frame(X = I(list(1:2))), out), "unsupported")
})

test_that("apply: spec aliases and case", {
  df <- data.frame(AGE = 64, SEX = "F")
  spec <- data.frame(
    Variable = c("age", "sex", "NOPE"),
    Label = c("Age", "Sex", "x"),
    Type = c("integer", "text", "num"),
    Format = c("8", "$1", NA),
    Length = c(8, 1, 8)
  )
  expect_warning(out <- pdv_apply(df, spec, label = "Demographics"), "NOPE")
  a <- pdv_attrs(out)
  expect_equal(a$label, c("Age", "Sex"))
  expect_equal(a$format, c("8.", "$1."))
  expect_equal(attr(out, "label"), "Demographics")
  expect_null(attr(df$AGE, "label"))
})

test_that("formats without a period are normalized", {
  df <- pdv_apply(data.frame(D = 1), data.frame(name = "D", format = "date9", informat = "e8601da"))
  a <- pdv_attrs(df)
  expect_equal(c(a$format, a$informat), c("DATE9.", "E8601DA."))
})

test_that("empty frame", {
  out <- file.path(withr_tempdir(), "z")
  pdv_write(data.frame(A = numeric(0), B = character(0)), out)
  expect_identical(rawToChar(readBin(paste0(out, ".csv"), "raw", 100)), "A,B\n")
  back <- pdv_read(out)
  expect_named(back, c("A", "B"))
  expect_equal(nrow(back), 0)
})

test_that("number text is the shortest exact form", {
  x <- c(0.1, 1 / 3, 0.1 + 0.2, 1e-5, 123456789012345678901, -0.0, 2^53, 1e300, 5e-324)
  s <- .pdv_fmt_num(x)
  expect_equal(s, c("0.1", "0.3333333333333333", "0.30000000000000004", "1e-05",
                    "1.2345678901234568e+20", "0", "9007199254740992", "1e+300",
                    "4.94065645841247e-324"))
  expect_identical(as.numeric(s), x + 0)
})

test_that("frames from haven-style attributes write directly", {
  df <- data.frame(USUBJID = "01-001", BRTHDT = as.Date("1980-05-17"))
  attr(df$USUBJID, "label") <- "Unique Subject Identifier"
  attr(df$USUBJID, "width") <- 20L
  attr(df$BRTHDT, "format.sas") <- "YYMMDD10"
  out <- file.path(withr_tempdir(), "hv")
  pdv_write(df, out)
  a <- pdv_attrs(pdv_read(out))
  expect_equal(a$length, c(20L, 8L))
  expect_equal(a$format, c(NA, "YYMMDD10."))
})

test_that("number parsing is exact and accepts SAS-style text", {
  s <- c("3.7724221643120758e+292", "-3.8711446289335058e-295", ".5", "5.", "+7", "007",
         "1E-5", "-0.25", "5.e3")
  expect_identical(.pdv_parse_num(s),
                   c(3.7724221643120758e+292, -3.8711446289335058e-295, 0.5, 5, 7, 7,
                     1e-5, -0.25, 5000))
})

test_that("17-digit values are correctly rounded", {
  # Base R's sprintf() gets the last digit of these wrong on Windows.
  s <- c("-3.8711446289335058e-295", "3.9879967643648127e+30", "2.3965013717570892e-27",
         "3.7724221643120758e+292")
  expect_identical(.pdv_fmt_num(.pdv_parse_num(s)), s)
})

num_file <- function(stem, text, fmt) {
  writeLines(sprintf(paste0('{"pdv": 1, "dataset": {"name": "x", "label": null}, "variables": ',
                            '[{"name": "X", "type": "num", "length": 8, "label": null, ',
                            '"format": "%s", "informat": null}]}'), fmt), paste0(stem, ".pdv.json"))
  writeBin(charToRaw(paste0("X\n", text, "\n")), paste0(stem, ".csv"))
}

test_that("dates up to 2262 read and write back (issue #3)", {
  cases <- list(c("103119", "DATE9.", "2242-05-01"), c("110403", "DATE9.", "2262-04-10"),
                c("8909481600", "DATETIME20.", "2242-05-01 00:00:00"),
                c("9277804800.5", "DATETIME20.", "2254-01-01 00:00:00.5"),
                c("-3652", "DATE9.", "1950-01-01"))
  for (cs in cases) {
    d <- withr_tempdir()
    num_file(file.path(d, "far"), cs[1], cs[2])
    x <- pdv_read(file.path(d, "far"))$X
    got <- if (inherits(x, "Date")) format(x) else format(x, "%Y-%m-%d %H:%M:%OS1", tz = "UTC")
    want <- if (inherits(x, "Date")) cs[3] else format(as.POSIXct(cs[3], tz = "UTC"), "%Y-%m-%d %H:%M:%OS1", tz = "UTC")
    expect_identical(got, want)
    pdv_write(pdv_read(file.path(d, "far")), file.path(d, "back"))
    expect_identical(readLines(file.path(d, "back.csv")), c("X", cs[1]))
  }
})

FAR_DATETIMES <- c("4410732728.998833", "4373171871.035871", "-4205986040.811149",
                   "4294967296.000001", "-4294967296.999999", "1e-06", "-1e-06")

test_that("far datetimes keep the microsecond (issue #4)", {
  d <- withr_tempdir()
  num_file(file.path(d, "far"), paste(FAR_DATETIMES, collapse = "\n"), "DATETIME26.6")
  x <- pdv_read(file.path(d, "far"))$X
  expect_identical(as.numeric(x[1]), .pdv_parse_num("4095113528.998833"))
  pdv_write(pdv_read(file.path(d, "far")), file.path(d, "back"))
  expect_identical(readLines(file.path(d, "back.csv"))[-1], FAR_DATETIMES)
})

test_that("random datetimes round trip to the microsecond", {
  set.seed(4)
  us <- round(runif(5000, -4.9e15, 9.2e15))
  text <- .pdv_fmt_num(us / 1e6)  # us is exact, so this is the correctly rounded value
  d <- withr_tempdir()
  num_file(file.path(d, "rnd"), paste(text, collapse = "\n"), "DATETIME26.6")
  pdv_write(pdv_read(file.path(d, "rnd")), file.path(d, "back"))
  expect_identical(readLines(file.path(d, "back.csv"))[-1], text)
})

test_that("exact ratio matches integer arithmetic", {
  # a + b / d with one rounding; values checked against Python's exact int division
  expect_identical(.pdv_ratio(-1, 7e5, 1e6), -0.3)
  expect_identical(.pdv_ratio(-1, 2592e7 * 2, 864e8), -0.4)
  expect_identical(.pdv_ratio(9277804800, 5e5, 1e6), 9277804800.5)
  expect_identical(.pdv_ratio(9277804800, 1, 1e6), 9277804800.000002)
  expect_identical(.pdv_ratio(c(NA, 0), c(0, 0), 1e6), c(NA, 0))
})

DATE_FRACTIONS <- list(  # date-time with a date format -> correctly rounded days (issue #5)
  c("1959-12-31 16:48:00", "-0.3"),
  c("1960-01-01 02:24:00", "0.1"),
  c("1959-12-31 12:00:00", "-0.5"),
  c("1960-04-10 00:00:01", "100.00001157407408"),
  c("1955-06-01 13:14:15.123", "-1674.4484360763888")
)  # (2262-04-10 12:00:00.000001 needs finer steps than a POSIXct has there)

test_that("fractional days are correctly rounded and stable", {
  for (cs in DATE_FRACTIONS) {
    x <- as.POSIXct(cs[1], tz = "UTC", format = "%Y-%m-%d %H:%M:%OS")
    attr(x, "format.sas") <- "DATE9."
    d <- withr_tempdir()
    pdv_write(data.frame(X = x), file.path(d, "f"))
    expect_identical(readLines(file.path(d, "f.csv")), c("X", cs[2]), label = cs[1])
    pdv_write(pdv_read(file.path(d, "f")), file.path(d, "g"))  # read -> write is stable
    expect_identical(readLines(file.path(d, "g.csv")), c("X", cs[2]), label = cs[1])
  }
})

test_that("random fractional days match exact division", {
  set.seed(5)
  us <- round(runif(5000, -100000, 106000) * 86400e6)
  days <- floor(us / 86400e6)
  want <- .pdv_fmt_num(.pdv_ratio(days, us - days * 86400e6, 86400e6))
  d <- withr_tempdir()
  num_file(file.path(d, "f"), paste(want, collapse = "\n"), "DATE9.")
  pdv_write(pdv_read(file.path(d, "f")), file.path(d, "g"))
  expect_identical(readLines(file.path(d, "g.csv"))[-1], want)
  expect_identical(.pdv_ratio(-1, 6048e7, 86400e6), -0.3)
})

test_that("negative times are correctly rounded", {
  out <- file.path(withr_tempdir(), "t")
  pdv_write(data.frame(T = as.difftime(c(-0.3, -1.1, 0.7), units = "secs")), out)
  expect_identical(readLines(paste0(out, ".csv")), c("T", "-0.3", "-1.1", "0.7"))
})

test_that("a name with a line break is rejected (issue #6)", {
  out <- file.path(withr_tempdir(), "n")
  for (nm in c("AGE\n", "AGE\r\n", "\nAGE", "AG E")) {
    df <- data.frame(X = 1)
    names(df) <- nm
    expect_error(pdv_write(df, out), "valid SAS name")
  }
  expect_false(file.exists(paste0(out, ".csv")))
})

test_that("sidecar version must be the number 1 (issue #7)", {
  d <- withr_tempdir()
  for (v in c("1", "1.0", "\"1\"", "1.5", "true", "2", "null")) {
    writeLines(paste0('{"pdv": ', v, ', "variables": [{"name": "A", "type": "num"}]}'), file.path(d, "v.pdv.json"))
    writeBin(charToRaw("A\n1\n"), file.path(d, "v.csv"))
    if (v %in% c("1", "1.0")) expect_identical(pdv_read(file.path(d, "v"))$A, 1, label = v)
    else expect_error(pdv_read(file.path(d, "v")), "version", label = v)
  }
})

test_that("an empty data set name means the stem (issue #8)", {
  d <- withr_tempdir()
  writeLines('{"pdv": 1, "dataset": {"name": "", "label": null}, "variables": [{"name": "A", "type": "num"}]}',
             file.path(d, "e.pdv.json"))
  writeBin(charToRaw("A\n1\n"), file.path(d, "e.csv"))
  pdv_write(pdv_read(file.path(d, "e")), file.path(d, "e2"))
  expect_match(paste(readLines(file.path(d, "e2.pdv.json")), collapse = "\n"),
               '"dataset": {"name": "e2", "label": null}', fixed = TRUE)
  pdv_write(data.frame(A = 1), file.path(d, "e3"), name = "")
  expect_match(paste(readLines(file.path(d, "e3.pdv.json")), collapse = "\n"),
               '"dataset": {"name": "e3", "label": null}', fixed = TRUE)
})

# issue #9: small R/Python differences

test_that("a read column may change type", {
  df <- pdv_read(file.path(fixture_dir("dm"), "dm"))
  df$AGE <- as.character(df$AGE)
  out <- file.path(withr_tempdir(), "dm")
  pdv_write(df, out)
  expect_match(paste(readLines(paste0(out, ".pdv.json")), collapse = "\n"),
               '{"name": "AGE", "type": "char"', fixed = TRUE)
})

test_that("length must be a whole number", {
  for (len in list("8.0", " 8 ", 8)) {
    expect_identical(pdv_attrs(pdv_apply(data.frame(X = 1), data.frame(name = "X", length = len)))$length, 8L)
  }
  for (len in list("8.5", 8.5, "x", "0x8")) {
    expect_error(pdv_apply(data.frame(X = 1), data.frame(name = "X", length = len)), "whole number")
  }
})

test_that("a complex column is an error", {
  expect_error(pdv_write(data.frame(X = 1 + 2i), file.path(withr_tempdir(), "c")), "unsupported")
})

test_that("times are kept to the nanosecond", {
  d <- withr_tempdir()
  num_file(file.path(d, "t"), "0.1234567891234\n-0.0000000015\n86399.5", "TIME8.")
  pdv_write(pdv_read(file.path(d, "t")), file.path(d, "back"))
  expect_identical(readLines(file.path(d, "back.csv")), c("X", "0.123456789", "-1e-09", "86399.5"))
})

test_that("date-times are read to the microsecond", {
  d <- withr_tempdir()
  num_file(file.path(d, "dt"), "2024870399.999999\n0.0000004", "DATETIME26.6")
  x <- pdv_read(file.path(d, "dt"))$X
  expect_identical(as.numeric(x), c(.pdv_parse_num("1709251199.999999"), -315619200))
})
