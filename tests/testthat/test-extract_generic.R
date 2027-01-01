test_that("generic list_items extracts dated title links", {
  ex <- generic_extractor()
  handle <- paste0("https://frost.house.gov/media/press-releases", GENERIC_SEP, "PageNum_rs")
  items <- ex$list_items(fixture_doc("list_generic.html"), handle)

  expect_gt(nrow(items), 0)
  expect_named(items, c("date", "title", "url"))
  expect_s3_class(items$date, "Date")
  expect_true(all(!is.na(items$date)))
  expect_true(all(grepl("/media/press-releases/", items$url)))
  expect_false(any(grepl("/table/?$", items$url)))
  # Flat markup must not collapse every item onto one date.
  expect_gt(length(unique(items$date)), 1)
})

test_that("generic_find_pager detects the pagination parameter", {
  expect_equal(generic_find_pager(fixture_doc("list_generic.html")), "PageNum_rs")
})

test_that("generic_fetch_page stops paging when no pager param is known", {
  ex <- generic_extractor()
  handle <- paste0("https://x.house.gov/news/press-releases", GENERIC_SEP, "")
  expect_null(ex$fetch_page(handle, 1))
})

test_that("generic list_items takes sibling items under <a><h2> (collins.senate.gov)", {
  # Listing at /newsroom/press-releases, items at /newsroom/<slug>, title is an
  # <h2> inside the anchor rather than an anchor inside an <h2>.
  ex <- generic_extractor()
  handle <- paste0("https://www.collins.senate.gov/newsroom/press-releases", GENERIC_SEP, "pagenum_rs")
  items <- ex$list_items(fixture_doc("list_generic_collins.html"), handle)

  expect_equal(nrow(items), 20)
  expect_true(all(grepl("^https://www.collins.senate.gov/newsroom/[^/]+$", items$url)))
  expect_false(any(grepl("/newsroom/(press-releases|videos)", items$url)))
  expect_equal(items$date[1], as.Date("2026-10-17"))
  expect_false(is.unsorted(rev(items$date)))
})

test_that("generic_find_pager finds a pager outside the usual selectors", {
  # ".Pagination" (capitalised) doesn't match ".pagination", and <nav> holds only
  # menu links; the "Next" link carries the param.
  expect_equal(generic_find_pager(fixture_doc("list_generic_collins.html")), "pagenum_rs")
})

test_that("generic_try_listing packs a missing pager as single-page", {
  local_mocked_bindings(
    get_html = function(url, ...) rvest::read_html(
      '<html><body><h2><a href="https://x.house.gov/news/a-release">A release</a></h2>
       <p>October 1, 2026</p></body></html>'
    )
  )
  handle <- generic_try_listing("https://x.house.gov/news")
  expect_equal(handle, paste0("https://x.house.gov/news", GENERIC_SEP, ""))
})

test_that("generic sibling tier ignores a release permalink's related sidebar", {
  # A release page at /newsroom/<slug> linking other releases at /newsroom/<slug>
  # must not parse as a listing (only named sections like /press-releases do).
  related <- paste0(
    "<html><body>",
    paste(sprintf('<p>October %d, 2026</p><h2><a href="/newsroom/release-%d">Release %d</a></h2>',
                  1:5, 1:5, 1:5), collapse = ""),
    "</body></html>"
  )
  doc <- rvest::read_html(related)
  expect_equal(nrow(generic_list_items(doc, "https://x.senate.gov/newsroom/some-release")), 0)
  expect_equal(nrow(generic_list_items(doc, "https://x.senate.gov/newsroom/press-releases")), 5)
})

test_that("generic_list_url ranks a news-releases section above its landing page", {
  # grassley/crapo: the nav links /news (a teaser landing page) before
  # /news/news-releases; both parse, so the section must be tried first.
  home <- rvest::read_html(paste0(
    "<html><body><a href='https://x.senate.gov/news'>News</a>",
    "<a href='https://x.senate.gov/news/news-releases'>News Releases</a></body></html>"
  ))
  probed <- character(0)
  local_mocked_bindings(generic_try_listing = function(url) {
    probed <<- c(probed, url)
    paste0(url, GENERIC_SEP, "")
  })
  generic_list_url("https://x.senate.gov", home)
  expect_equal(probed[1], "https://x.senate.gov/news/news-releases")
})
