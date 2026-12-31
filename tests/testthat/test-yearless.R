D <- function(...) as.Date(c(...))

test_that("latest_year_on_or_before keeps month-day and handles leap days", {
  expect_equal(latest_year_on_or_before(D("2026-12-20"), D("2026-06-18")), D("2025-12-20"))
  expect_equal(latest_year_on_or_before(D("2000-02-29"), D("2026-06-18")), D("2024-02-29"))
  expect_equal(guid_infer_yearless("February 29", D("2026-06-18")), D("2024-02-29"))
})

test_that("roll_yearless continues from the previous page and tolerates small disorder", {
  # Page 2 of a listing whose page 1 ended in Jan 2025
  expect_equal(roll_yearless(D("2026-01-05", "2025-12-20"), c(TRUE, TRUE), D("2025-01-10")),
               D("2025-01-05", "2024-12-20"))
  # A same-week swap is not a year boundary
  expect_equal(roll_yearless(D("2026-09-22", "2026-09-24"), c(TRUE, TRUE)),
               D("2026-09-22", "2026-09-24"))
  expect_equal(roll_yearless(D("2026-02-01", "2026-02-16", "2026-01-30"), rep(TRUE, 3)),
               D("2026-02-01", "2026-02-16", "2026-01-30"))
  # Dates printed in full are never changed
  expect_equal(roll_yearless(D("2026-09-22"), FALSE, D("2020-01-01")), D("2026-09-22"))
})

test_that("year_from_item_page trusts only a matching month and day", {
  doc <- rvest::read_html('<head><meta property="article:published_time" content="2021-01-03"></head><body></body>')
  expect_equal(year_from_item_page(doc, D("2026-01-03")), D("2021-01-03"))
  expect_true(is.na(year_from_item_page(doc, D("2026-04-17"))))
  expect_true(is.na(year_from_item_page(rvest::read_html("<p>x</p>"), D("2026-04-17"))))
})

# A three-page year-less listing spanning three years, as houlahan.house.gov prints it.
yearless_site <- function(url, timeout = 30) {
  row <- function(id, md) sprintf('<article><span class="date">%s</span><a href="/news/documentsingle.aspx?DocumentID=%d">Release %d</a></article>', md, id, id)
  if (grepl("documentsingle", url)) {
    id <- sub(".*=", "", url)
    meta <- if (id == "4") '<meta property="article:published_time" content="2023-11-02">' else ""
    return(rvest::read_html(paste0("<head>", meta, "</head><body><div class='bodycopy'>Text ", id, "</div></body>")))
  }
  page <- if (grepl("Page=", url)) sub(".*Page=", "", url) else "1"
  html <- switch(page,
    "1" = paste0(row(6, "March 1"), row(5, "January 9")),
    "2" = paste0(row(4, "November 2"), row(3, "February 7")),
    "3" = paste0(row(2, "December 12"), row(1, "March 4")), "")
  rvest::read_html(paste0("<body>", html, "</body>"))
}

test_that("walk_listing carries the year across pages", {
  local_mocked_bindings(get_html = yearless_site, guid_today = function() D("2026-06-18"))
  items <- walk_listing(aspx_extractor(), "https://x.house.gov/news/documentquery.aspx",
                        D("2010-01-01"), D("2026-06-18"), 10, "x", TRUE)
  expect_equal(items$date, D("2026-03-01", "2026-01-09", "2025-11-02", "2025-02-07",
                             "2024-12-12", "2024-03-04"))
  expect_named(items, c("date", "title", "url"))
})

test_that("a release page's own date overrides the inferred year, within the window", {
  local_mocked_bindings(get_html = yearless_site, guid_today = function() D("2026-06-18"))
  run <- function(from) scrape_member_core("https://x.house.gov", D(from), D("2026-06-18"),
                                           "aspx", 10, TRUE, TRUE)
  res <- run("2010-01-01")
  expect_equal(res$date[res$title == "Release 4"], D("2023-11-02"))
  expect_false("Release 4" %in% run("2025-01-01")$title)
})
