expect_upload_na_parity <- function(observed, check_col_types) {
  expected <- data.frame(
    PopulationName = rep("Fictional", 3L),
    Year = 2020:2022,
    Month = c(7L, NA_integer_, NA_integer_)
  )
  for (column in names(observed)) {
    expected[[column]] <- c(observed[[column]], NA_integer_, NA_integer_)
  }

  # Row 2 uses literal text placeholders. Row 3 has genuinely blank cells.
  upload <- expected
  for (column in c("Month", names(observed))) {
    upload[[column]] <- as.character(upload[[column]])
    upload[[column]][2L] <- "NA"
  }

  csv <- withr::local_tempfile(fileext = ".csv")
  xlsx <- withr::local_tempfile(fileext = ".xlsx")
  readr::write_csv(upload, csv, na = "")
  writexl::write_xlsx(upload, xlsx)

  for (path in c(csv, xlsx)) {
    imported <- suppressMessages(read_upload_data(path))
    expect_identical(names(imported), names(expected))
    expect_identical(nrow(imported), 3L)
    expect_identical(as.data.frame(check_col_types(imported)), expected)
  }

  upload$Month[2L] <- "invalid"
  readr::write_csv(upload, csv, na = "")
  writexl::write_xlsx(upload, xlsx)
  for (path in c(csv, xlsx)) {
    imported <- suppressMessages(read_upload_data(path))
    expect_error(
      check_col_types(imported),
      "'Month' should be a integer: .*invalid"
    )
  }
}

test_that("survival uploads match for Excel and CSV missing values", {
  expect_upload_na_parity(
    c(StartTotal = 8L, MortalitiesCertain = 0L, MortalitiesUncertain = 1L),
    check_survival_col_types
  )
})

test_that("recruitment uploads match for Excel and CSV missing values", {
  expect_upload_na_parity(
    c(
      Day = 12L,
      Cows = 4L,
      Bulls = 0L,
      UnknownAdults = 1L,
      Yearlings = 0L,
      Calves = 2L
    ),
    check_recruitment_col_types
  )
})
