test_that("functions fail gracefully when internet/host is unreachable", {
  old_base <- Sys.getenv("NHANES_TABLE_BASE", unset = NA_character_)
  Sys.setenv(NHANES_TABLE_BASE = "https://nonexistent.invalid")
  on.exit({
    if (is.na(old_base)) Sys.unsetenv("NHANES_TABLE_BASE")
    else Sys.setenv(NHANES_TABLE_BASE = old_base)
  }, add = TRUE)

  ns <- asNamespace("nhanesA")
  old_dxa <- get("dxaURL", envir = ns)
  old_data <- get("dataURL", envir = ns)
  old_lad <- get("ladDataURL", envir = ns)
  old_vars <- get("varURLs", envir = ns)
  assignInNamespace("dxaURL", "https://nonexistent.invalid/nchs/data/nhanes/public/", ns = "nhanesA")
  assignInNamespace("dataURL", "https://nonexistent.invalid/Nchs/Nhanes/search/DataPage.aspx", ns = "nhanesA")
  assignInNamespace("ladDataURL", "https://nonexistent.invalid/Nchs/Nhanes/search/DataPage.aspx?Component=LimitedAccess", ns = "nhanesA")
  assignInNamespace("varURLs", "https://nonexistent.invalid/v1", ns = "nhanesA")
  on.exit({
    assignInNamespace("dxaURL", old_dxa, ns = "nhanesA")
    assignInNamespace("dataURL", old_data, ns = "nhanesA")
    assignInNamespace("ladDataURL", old_lad, ns = "nhanesA")
    assignInNamespace("varURLs", old_vars, ns = "nhanesA")
  }, add = TRUE)

  expect_message(
    expect_null(nhanes("AUX_D")),
    "Data set\\s+AUX_D\\s+is not available"
  )
  expect_null(suppressMessages(nhanesCodebook("AUX_D")))
  expect_null(suppressMessages(nhanesCodebook("AUX_D", "AUQ020D")))
  expect_null(suppressMessages(nhanesCodebook("DXX_D", dxa = TRUE)))
  expect_null(suppressMessages(nhanesCodebookFromURL("https://nonexistent.invalid/AUX_D.htm")))

  expect_null(suppressMessages(nhanesTableSummary("DEMO_D", use = "codebook")))
  expect_null(suppressMessages(nhanesTableSummary("DEMO_D", use = "data")))
  expect_null(suppressMessages(nhanesTableSummary("DEMO_D", use = "both")))

  expect_null(suppressMessages(nhanesDXA(2001)))
  expect_null(suppressMessages(nhanesDXA(2001, adjust_timeout = FALSE)))
  dest <- tempfile(fileext = ".xpt")
  on.exit(unlink(dest), add = TRUE)
  expect_null(suppressMessages(nhanesDXA(2001, destfile = dest)))

  xpt_url <- "https://nonexistent.invalid/Nchs/Data/Nhanes/Public/2007/DataFiles/VIX_E.xpt"
  expect_null(suppressMessages(nhanesFromURL(xpt_url)))
  expect_null(suppressMessages(nhanesFromURL(xpt_url, adjust_timeout = FALSE)))

  expect_null(suppressMessages(nhanesTranslate("DEMO_B", c("DMDBORN", "DMDCITZN"))))
  expect_null(suppressMessages(
    nhanesTranslate("DEMO_B", c("DMDBORN"), data = data.frame(SEQN = 1, DMDBORN = 1))
  ))

  expect_null(suppressMessages(nhanesManifest("public", use_cache = FALSE)))
  expect_null(suppressMessages(nhanesManifest("public", dxa = TRUE, use_cache = FALSE)))
  expect_null(suppressMessages(nhanesManifest("limitedaccess", use_cache = FALSE)))
  expect_null(suppressMessages(nhanesManifest("variables", use_cache = FALSE)))
})

test_that("non-codebook HTML pages fail gracefully during parsing", {
  tf <- tempfile(fileext = ".html")
  on.exit(unlink(tf), add = TRUE)
  writeLines("<html><head><title>Not Found</title></head><body>No codebook here</body></html>", tf)
  doc <- xml2::read_html(tf)

  expect_equal(
    nhanesA:::.getVarNames(doc),
    list(VarNames = character(0), VarDesc = character(0))
  )
  expect_null(suppressMessages(nhanesCodebookFromURL(tf)))

  old_checkHtml <- get(".checkHtml", envir = asNamespace("nhanesA"))
  assignInNamespace(".checkHtml", function(url) doc, ns = "nhanesA")
  on.exit(assignInNamespace(".checkHtml", old_checkHtml, ns = "nhanesA"), add = TRUE)
  expect_message(
    expect_null(nhanesCodebook("AUX_D")),
    "Could not parse codebook web page for AUX_D"
  )
})

test_that("nhanesTranslate handles empty matched codebook cleanly", {
  cb <- list(
    DMDBORN = list(
      "Variable Name:" = "DMDBORN",
      "SAS Label:" = "Country of birth",
      DMDBORN = data.frame(
        `Code or Value` = c("1", "2"),
        `Value Description` = c("Born in 50 US states", "Other"),
        check.names = FALSE
      )
    )
  )
  res <- nhanesTranslate("DEMO_B", colnames = "DMDBORN", codebook = cb)
  expect_type(res, "list")
  expect_named(res, "DMDBORN")

  empty_res <- nhanesTranslate("DEMO_B", colnames = "MISSING_COL", codebook = cb)
  expect_type(empty_res, "list")
  expect_length(empty_res, 0L)

  df <- data.frame(SEQN = 1, DMDBORN = 1)
  expect_warning(
    df_out <- nhanesTranslate("DEMO_B", colnames = "MISSING_COL", data = df, codebook = cb),
    "No columns were translated"
  )
  expect_equal(df_out, df)
})
