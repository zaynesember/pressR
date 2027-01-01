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

# An ASP.NET listing printing "Month DD", with the undated entries (md = NA) a
# pinned release leaves. `flat` drops the per-entry wrapper.
yearless_rows <- function(ids, md, layout = "date_first") {
  one <- function(id, md) {
    d <- if (is.na(md)) "" else sprintf('<span class="date">%s</span>', sub(" (\\d+)$", " <span>\\1</span>", md))
    a <- sprintf('<strong><a href="/news/documentsingle.aspx?DocumentID=%d">Release %d</a></strong>', id, id)
    switch(layout,
      date_first = paste0("<article><div>", d, a, "</div><p>Text about it.</p></article>"),
      no_excerpt = paste0("<article>", d, a, "</article>"),
      title_first = paste0("<article><div>", a, d, "</div></article>"),
      flat = paste0(d, a, "<p>Text about it.</p>"))
  }
  rvest::read_html(paste0("<body><div>", paste0(mapply(one, ids, md), collapse = ""), "</div></body>"))
}

test_that("an undated entry doesn't shift the yearless dates around it", {
  local_mocked_bindings(guid_today = function() D("2026-06-18"))
  md <- c("March 1", "January 9", "November 2", "October 30", "February 7")
  want <- D("2026-03-01", "2026-01-09", "2025-11-02", "2025-10-30", "2025-02-07")
  for (layout in c("date_first", "no_excerpt", "title_first", "flat")) for (at in 0:5) {
    items <- aspx_list_items(yearless_rows(append(5:1, 99, at), append(md, NA, at), layout),
                             "https://x.house.gov/news/documentquery.aspx")
    where <- paste(layout, "undated entry after", at)
    expect_equal(items$title, paste("Release", 5:1), info = where)
    expect_equal(items$date, want, info = where)
    expect_equal(attr(items, "date_inferred"), rep(TRUE, 5), info = where)
  }
})

test_that("a listing mixing full and yearless dates keeps both", {
  local_mocked_bindings(guid_today = function() D("2026-06-18"))
  items <- aspx_list_items(
    yearless_rows(5:1, c("March 1", NA, "January 9", "December 30, 2025", "November 2, 2025")),
    "https://x.house.gov/news/documentquery.aspx")
  expect_equal(items$date, D("2026-03-01", "2026-01-09", "2025-12-30", "2025-11-02"))
  expect_equal(attr(items, "date_inferred"), c(TRUE, TRUE, FALSE, FALSE))
})

test_that("walk_listing keeps years right with an undated entry on any page", {
  pages <- list(c("March 1", "January 9"), c("November 2", "February 7"), c("December 12", "March 4"))
  want <- D("2026-03-01", "2026-01-09", "2025-11-02", "2025-02-07", "2024-12-12", "2024-03-04")
  for (pg in 1:3) for (at in 0:2) {
    site <- function(url, timeout = 30) {
      p <- if (grepl("Page=", url)) as.integer(sub(".*Page=", "", url)) else 1L
      if (p > 3) return(rvest::read_html("<body></body>"))
      ids <- 6:5 - 2L * (p - 1L)
      md <- pages[[p]]
      if (p == pg) { ids <- append(ids, 99, at); md <- append(md, NA, at) }
      yearless_rows(ids, md)
    }
    local_mocked_bindings(get_html = site, guid_today = function() D("2026-06-18"))
    items <- walk_listing(aspx_extractor(), "https://x.house.gov/news/documentquery.aspx",
                          D("2010-01-01"), D("2026-06-18"), 10, "x", TRUE)
    expect_equal(items$title, paste("Release", 6:1), info = paste("page", pg, "after", at))
    expect_equal(items$date, want, info = paste("page", pg, "after", at))
  }
})
