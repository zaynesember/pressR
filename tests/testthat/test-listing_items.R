# Dates, titles and bodies on live pages saved 2027-01-01. Expected dates are the
# ones printed on each release's own page, not on the listing.
D <- function(...) as.Date(c(...))

expect_listing_dates <- function(fixture, url, dates, parse = generic_list_items) {
  items <- parse(fixture_doc(fixture), url)
  expect_equal(items$date[seq_along(dates)], dates, info = fixture)
  invisible(items)
}

# --- An entry keeps its own date, not its neighbour's --------------------------
test_that("a date printed after the title stays with that title (flat markup, king)", {
  expect_listing_dates(
    "list_generic_king.html", "https://www.king.senate.gov/newsroom/press-releases",
    D("2026-12-31", "2026-12-28", "2026-12-22", "2026-12-21", "2026-12-18")
  )
})

test_that("a date printed after the title stays with that title (cards)", {
  expect_listing_dates(
    "list_generic_murphy.html", "https://www.murphy.senate.gov/newsroom/press-releases",
    D("2026-12-22", "2026-12-07", "2026-11-06", "2026-11-01", "2026-10-30")
  )
  expect_listing_dates(
    "list_generic_lummis.html", "https://www.lummis.senate.gov/press-releases",
    D("2026-12-09", "2026-11-20", "2026-11-20", "2026-11-20", "2026-11-18")
  )
  expect_listing_dates(
    "list_generic_hamadeh.html", "https://hamadeh.house.gov/news",
    D("2026-12-28", "2026-12-28", "2026-12-18", "2026-12-17", "2026-12-10")
  )
})

test_that("a date inside the title's own link is used (cruz, heinrich, hoeven, curtis)", {
  expect_listing_dates(
    "list_generic_cruz.html", "https://www.cruz.senate.gov/newsroom/press-releases",
    D("2026-12-30", "2026-12-30", "2026-12-30", "2026-12-29", "2026-12-28", "2026-12-21")
  )
  expect_listing_dates(
    "list_generic_heinrich.html", "https://www.heinrich.senate.gov/newsroom/press-releases",
    D("2026-12-31", "2026-12-30", "2026-12-30", "2026-12-30", "2026-12-29", "2026-12-28")
  )
  expect_listing_dates(
    "list_generic_hoeven.html", "https://www.hoeven.senate.gov/newsroom/press-releases",
    D("2026-12-29", "2026-12-28", "2026-12-28", "2026-12-23")
  )
  curtis <- generic_list_items(
    fixture_doc("list_generic_curtis.html"), "https://www.curtis.senate.gov/newsroom/press-releases"
  )
  death_bets <- grepl("curtis-schiff-death-bets-act", curtis$url)
  expect_equal(curtis$date[death_bets], D("2026-12-22"))
})

test_that("boebert's listing parses alike through the drupal and generic extractors", {
  url <- "https://boebert.house.gov/media/press-releases"
  want <- D("2026-10-26", "2026-10-22", "2026-10-21", "2026-10-21", "2026-10-15", "2026-10-14")
  expect_listing_dates("list_drupal_boebert.html", url, want, drupal_list_items)
  expect_listing_dates("list_drupal_boebert.html", url, want)
})

test_that("a pinned aspx entry without a date doesn't shift the ones below it (beyer)", {
  url <- "https://beyer.house.gov/news/documentquery.aspx?DocumentTypeID=27"
  items <- expect_listing_dates(
    "list_aspx_pinned.html", url,
    D("2026-12-23", "2026-12-23", "2026-12-22", "2026-12-22", "2026-12-18"), aspx_list_items
  )
  expect_false(any(grepl("DocumentID=5262", items$url)))
})

test_that("an undated entry at the top isn't given the next entry's date", {
  entry <- function(i, d) sprintf(
    '<article>%s<h3><a href="/news/release-%d">Release number %d</a></h3></article>', d, i, i)
  d <- c("", sprintf('<span class="date">March %d, 2026</span>', c(9, 5, 1)))
  items <- generic_list_items(
    rvest::read_html(paste0("<body>", paste0(mapply(entry, 1:4, d), collapse = ""), "</body>")),
    "https://x.house.gov/news")
  expect_equal(items$title, paste("Release number", 2:4))
  expect_equal(items$date, D("2026-03-09", "2026-03-05", "2026-03-01"))
})

test_that("flat markup works with the date on either side of the title", {
  entry <- function(i, before) {
    d <- sprintf("<p>March %d, 2026</p>", 20 - i)
    h <- sprintf("<h2><a href='/news/release-%d'>Release number %d</a></h2>", i, i)
    paste0(if (before) c(d, h) else c(h, d), collapse = "")
  }
  page <- function(before, excerpt = "") rvest::read_html(paste0(
    "<html><body><div>", paste0(vapply(1:4, entry, "", before), excerpt, collapse = ""), "</div></body></html>"
  ))
  excerpt <- "<p>The senator today introduced a bill that would do a great many things.</p>"
  want <- as.Date("2026-03-20") - 1:4
  for (before in c(TRUE, FALSE)) for (ex in c("", excerpt)) {
    expect_equal(generic_list_items(page(before, ex), "https://x.senate.gov/news")$date, want)
  }
})

test_that("a date in the title isn't taken for the publish date", {
  doc <- rvest::read_html(paste0(
    "<html><body><article class='elementor-post'><h3><a href='/remembering-9-11-01/'>Remembering 9/11/01</a></h3>",
    "<span>September 11, 2026</span></article></body></html>"
  ))
  expect_equal(wp_elementor_items(doc, "https://x.house.gov")$date, D("2026-09-11"))
  expect_equal(permalink_date(c("https://x.house.gov/2026/09/11/remembering/", "https://x.house.gov/news/a")),
               D("2026-09-11", NA))
})

# --- Listing URLs with a fragment ----------------------------------------------
test_that("a listing linked with a fragment still pages (capito, cramer)", {
  expect_equal(add_query("https://x.senate.gov/news/press-releases#aria-skip-nav", "pagenum_rs", 2),
               "https://x.senate.gov/news/press-releases?pagenum_rs=2")
  expect_equal(add_query("https://x.senate.gov/news?a=1#top", "page", 2), "https://x.senate.gov/news?a=1&page=2")

  home <- rvest::read_html(
    "<html><body><a href='/news/press-releases#aria-skip-nav'>Press Releases</a></body></html>"
  )
  local_mocked_bindings(generic_try_listing = function(url) paste0(url, GENERIC_SEP, "pagenum_rs"))
  handle <- generic_list_url("https://x.senate.gov", home)
  expect_equal(handle, paste0("https://x.senate.gov/news/press-releases", GENERIC_SEP, "pagenum_rs"))

  asked <- NULL
  local_mocked_bindings(get_html = function(url, ...) {
    asked <<- url
    NULL
  })
  generic_fetch_page(handle, 1)
  expect_equal(asked, "https://x.senate.gov/news/press-releases?pagenum_rs=2")
})

# --- Titles ---------------------------------------------------------------------
test_that("titles drop a section label and date (blackburn, tillis)", {
  tillis <- generic_list_items(fixture_doc("list_generic_tillis.html"), "https://www.tillis.senate.gov/press-releases")
  expect_equal(tillis$title[2], "Tillis, Colleagues Call for Investigation Into Starlink Disruptions in Ukraine")
  expect_equal(tillis$date[2], D("2026-10-16"))

  blackburn <- generic_list_items(fixture_doc("list_generic_blackburn.html"), "https://www.blackburn.senate.gov/news")
  expect_equal(nrow(blackburn), 10)
  expect_true(all(grepl("/2026/", blackburn$url)))
  expect_false(any(grepl("^News|[0-9]/20[0-9]{2}|\n", blackburn$title)))

  expect_equal(strip_dated_label("News 05/22/2019 Blackburn Statement"), "05/22/2019 Blackburn Statement")
  expect_equal(strip_dated_label("News Conference on May 5, 2019"), "News Conference on May 5, 2019")
})

test_that("titles stop before the excerpt (cruz, hoeven, curtis)", {
  cruz <- generic_list_items(fixture_doc("list_generic_cruz.html"), "https://www.cruz.senate.gov/newsroom/press-releases")
  expect_equal(cruz$title[5], "Sen. Cruz Statement on U.S. Strikes Against Cuban Regime")
  expect_false(any(grepl("WASHINGTON, D.C.", cruz$title, fixed = TRUE)))

  hoeven <- generic_list_items(fixture_doc("list_generic_hoeven.html"), "https://www.hoeven.senate.gov/newsroom/press-releases")
  expect_equal(hoeven$title[4], "Hoeven Joins President Trump As Farm Bill Is Signed Into Law")

  # Elementor gives the date a "title" class as well.
  curtis <- generic_list_items(fixture_doc("list_generic_curtis.html"), "https://www.curtis.senate.gov/newsroom/press-releases")
  expect_equal(nrow(curtis), 10)
  expect_true("Curtis, Schiff DEATH BETS Act to Be Sent to the President\u2019s Desk to Become Law" %in% curtis$title)
})

# --- Bodies ---------------------------------------------------------------------
test_that("Divi pages give the release's text, not a related post's", {
  cases <- list(
    c("item_wp_divi_budd.html", "Washington, D.C. \u2014 U.S. Senator Ted Budd", "3000"),
    c("item_wp_divi_gluesenkampperez.html", "Today, I voted to advance Pete Hegseth", "300"),
    c("item_wp_divi_loudermilk.html", "Washington, D.C. (Friday, December 11, 2026)", "1400")
  )
  for (case in cases) for (body_of in list(generic_item_body, wp_item_body)) {
    body <- body_of(fixture_doc(case[1]), "https://x.house.gov/a-release")$body
    expect_true(startsWith(body, case[2]), info = case[1])
    expect_gt(nchar(body), as.integer(case[3]))
  }
})

test_that("related-post cards are never the body, whatever holds the text", {
  card <- "<article><h2><a href='/other'>Another release</a></h2><p>Teaser for another release.</p></article>"
  url <- "https://x.house.gov/this"
  only_cards <- rvest::read_html(paste0("<html><body><main>", card, card, "</main></body></html>"))
  expect_true(is.na(generic_item_body(only_cards, url)$body))

  mixed <- rvest::read_html(paste0("<html><body><main><p>The actual text.</p>", card, "</main></body></html>"))
  expect_equal(generic_item_body(mixed, url)$body, "The actual text.")

  # An article whose heading links to itself is the release.
  self <- rvest::read_html("<html><body><article><h1><a href='/this'>This</a></h1><p>Own text.</p></article></body></html>")
  expect_match(generic_item_body(self, url)$body, "Own text.")
})

test_that("bodies in .ArticleBody, .RawHTML and Elementor post content are found", {
  articlebody <- generic_item_body(fixture_doc("item_generic_articlebody.html"), "x")$body
  expect_match(articlebody, "^BISMARCK, N.D.")
  rawhtml <- generic_item_body(fixture_doc("item_generic_rawhtml.html"), "x")$body
  expect_match(rawhtml, "^WASHINGTON, D.C.")
  elementor <- generic_item_body(fixture_doc("item_elementor_hoeven.html"), "x")$body
  expect_match(elementor, "^MINOT, N.D.")

  for (cls in c("ArticleBody", "RawHTML", "elementor-widget-theme-post-content")) {
    doc <- rvest::read_html(sprintf("<html><body><div class='%s'><p>Release text.</p></div></body></html>", cls))
    expect_equal(generic_item_body(doc, "x")$body, "Release text.", info = cls)
  }
})

test_that("a bare section label is never the body (lahood, fischer)", {
  doc <- rvest::read_html(paste0(
    "<html><body><a class='category-press-releases' href='/c'>Press Releases</a>",
    "<main><p>Release text.</p></main></body></html>"
  ))
  expect_equal(generic_item_body(doc, "x")$body, "Release text.")
})
