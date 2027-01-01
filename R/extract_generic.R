# Generic heuristic extractor for the long tail (~14%) that isn't Drupal,
# ASP.NET, or WordPress. Many of these run a common vendor template with
# heading-link titles, the publish date as the leading text of each item block,
# and "?PageNum_rs=N" style pagination. The extractor discovers the pagination
# parameter from the page's own pager rather than guessing it.

# Separator used to pack the listing URL and its pager param into one handle
# string (the interface passes a single character `list_url`).
GENERIC_SEP <- "PAGER"

generic_extractor <- function() {
  list(
    list_url   = generic_list_url,
    fetch_page = generic_fetch_page,
    list_items = generic_list_items,
    item_body  = generic_item_body
  )
}

generic_list_url <- function(home, home_doc) {
  href <- home_doc |> rvest::html_elements("a[href]") |> rvest::html_attr("href")
  txt <- home_doc |> rvest::html_elements("a[href]") |> rvest::html_text() |> trimws()
  href <- abs_urls(href, home)

  # Rank candidates: explicit press-releases paths first, then press/news/media.
  score <- rep(0L, length(href))
  # "news-releases"/"newsreleases" is the same section under another name
  # (grassley, crapo); without it the parent /news or /media landing page wins.
  score[grepl("press-release|news-?release", href, ignore.case = TRUE)] <- 3L
  score[grepl("press", txt, ignore.case = TRUE) & score == 0L] <- 2L
  score[grepl("/news|/media", href, ignore.case = TRUE) & score == 0L] <- 1L
  # A homepage teaser links individual releases (/press-releases/<slug>); those
  # permalinks are not listings, so try them only after the section links.
  score[grepl(GENERIC_PRESS_ITEM_RE, href, ignore.case = TRUE) & score > 1L] <- 1L
  cand <- unique(href[score > 0][order(-score[score > 0])])
  cand <- cand[!is.na(cand)]
  # Drop single-item permalinks (?ID=<GUID>): they parse as a 1-item "listing"
  # and would be wrongly accepted ahead of the real listing page.
  cand <- cand[!grepl(paste0("\\?id=", GUID_RE), cand, ignore.case = TRUE)]

  for (url in utils::head(cand, 6)) {
    h <- generic_try_listing(url)
    if (!is.null(h)) return(h)
  }

  # Fallback: common listing paths that may not be linked from the homepage
  # (e.g. a site whose nav points at a landing page while the real list lives
  # at /press-releases).
  for (path in c("/press-releases", "/newsroom", "/news/press-releases", "/media/press-releases")) {
    h <- generic_try_listing(paste0(home, path))
    if (!is.null(h)) return(h)
  }
  NULL
}

# Probe one URL as a listing: returns the packed handle if it yields items.
generic_try_listing <- function(url) {
  doc <- get_html(url)
  if (is.null(doc) || nrow(generic_list_items(doc, url)) == 0) return(NULL)
  param <- generic_find_pager(doc)
  # NA (no pager) must pack as "" so generic_fetch_page treats it as single-page
  # rather than paging "?NA=2".
  if (is.na(param)) param <- ""
  paste0(url, GENERIC_SEP, param)
}

# Discover the pagination query-parameter name from a listing page's pager.
generic_find_pager <- function(doc) {
  links <- rvest::html_elements(doc, ".pager a, .pagination a, nav a, a[rel='next']")
  param <- generic_pager_param(links)
  if (!is.na(param)) return(param)

  # The pager may not match the selectors above (class names are
  # case-sensitive: collins.senate.gov uses ".Pagination", and its <nav> holds
  # only menu links). Fall back to page-like links anywhere: a "next" label or
  # a page-ish parameter name, so an unrelated "?id=N" link isn't mistaken for
  # the pager.
  links <- rvest::html_elements(doc, "a[href]")
  href <- rvest::html_attr(links, "href")
  txt <- tolower(trimws(rvest::html_text(links)))
  pageish <- grepl("next", txt) | grepl("[?&][A-Za-z_]*page[A-Za-z0-9_]*=[0-9]+", href, ignore.case = TRUE)
  generic_pager_param(links[pageish])
}

# First "?param=<number>" name among pager links, trying "next"-labelled ones first.
generic_pager_param <- function(links) {
  href <- rvest::html_attr(links, "href")
  txt <- tolower(trimws(rvest::html_text(links)))
  ord <- order(!grepl("next", txt))
  for (h in href[ord]) {
    if (is.na(h)) next
    m <- regmatches(h, regexec("[?&]([A-Za-z_][A-Za-z0-9_]*)=[0-9]+", h))[[1]]
    if (length(m) == 2) return(m[2])
  }
  NA_character_
}

generic_fetch_page <- function(list_url, page) {
  parts <- strsplit(list_url, GENERIC_SEP, fixed = TRUE)[[1]]
  base <- parts[1]
  param <- if (length(parts) > 1) parts[2] else ""

  if (page == 0) return(get_html(base))
  if (!nzchar(param)) return(NULL)  # single-page site
  get_html(add_query(base, param, page + 1))
}

generic_list_items <- function(doc, list_url) {
  base <- strsplit(list_url, GENERIC_SEP, fixed = TRUE)[[1]][1]
  # Strip query and any trailing slash: a listing href like ".../press-releases/"
  # must still match item links ".../press-releases/<slug>" in the filter below.
  listing_path <- sub("/+$", "", sub("\\?.*$", "", sub("^https?://[^/]+", "", base)))

  # Primary: heading-link titles (clean, low false-positive).
  heading_links <- generic_heading_links(doc)
  out <- generic_items_from_links(heading_links, base, listing_path, min_title = 1)
  if (nrow(out) > 0) return(out)

  # Fallback: any in-listing link with substantial anchor text. Catches sites
  # whose item links aren't headings and/or use query-style item URLs.
  out <- generic_items_from_links(
    rvest::html_elements(doc, "a[href]"),
    base, listing_path, min_title = 25
  )
  if (nrow(out) > 0) return(out)

  # Date-path item links (/YYYY/M/slug). These live off the listing path so the
  # in-listing filter above misses them; the date is in the URL and adjacent
  # text. Shared with the press-releases vendor extractor.
  out <- datepath_list_items(doc, base)
  if (nrow(out) > 0) return(out)

  # Next: items that are siblings of the listing rather than children of
  # it. collins.senate.gov lists releases at /newsroom/press-releases but links
  # each one at /newsroom/<slug>; without this tier discovery fell through to the
  # /newsroom landing page, which shows only the newest three. Heading links
  # only, only under a non-root parent, so a top-level listing (/news) can't
  # widen to every dated link on the site, and only when the listing is a named
  # section: a release permalink (/newsroom/<slug>) probed during discovery
  # would otherwise pass off its "related releases" sidebar as a listing.
  parent_path <- sub("/[^/]*$", "", listing_path)
  section <- sub("^.*/", "", listing_path)
  if (nzchar(parent_path) && grepl(GENERIC_SECTION_RE, section, ignore.case = TRUE)) {
    out <- generic_items_from_links(heading_links, base, parent_path, min_title = 1)
    item_path <- sub("/+$", "", sub("\\?.*$", "", sub("^https?://[^/]+", "", out$url)))
    out <- out[item_path != listing_path, , drop = FALSE]
    if (nrow(out) > 0) return(out)
  }

  # Last resort: a separate press section. Some vendor templates list releases at
  # /news while the items live at /press-releases/<slug> or
  # /media/press-releases/<slug> (kaine.senate.gov, morrison.house.gov). Require
  # several items, and never treat a release permalink itself as the listing, so
  # a single release's "related" sidebar isn't taken for a list.
  if (grepl(GENERIC_PRESS_ITEM_RE, sub("\\?.*$", "", base))) return(empty_items())
  out <- generic_items_from_links(
    rvest::html_elements(doc, "h2 a, h3 a, h2.title a, h3.title a"),
    base, pattern = GENERIC_PRESS_ITEM_RE, min_title = 1
  )
  if (nrow(out) == 0) {
    out <- generic_items_from_links(
      rvest::html_elements(doc, "a[href]"),
      base, pattern = GENERIC_PRESS_ITEM_RE, min_title = 25
    )
  }
  if (nrow(out) >= 3) out else empty_items()
}

# Listing-section names that may link their items one level up.
GENERIC_SECTION_RE <- "^(press-?releases?|news-?releases?|releases|press|statements|news)$"

# Title anchors inside a heading (<h2><a>) or wrapping one (<a><h2>), in
# document order.
generic_heading_links <- function(doc) {
  rvest::html_elements(
    doc, xpath = "//h2//a[@href] | //h3//a[@href] | //a[@href][.//h2 or .//h3]"
  )
}


# Item permalinks under a press-release section: /press-releases/<slug>.
GENERIC_PRESS_ITEM_RE <- "/press-releases?/[^/?#]+/?$"

# Build an items tibble from candidate anchor nodes that descend from the
# listing path (by sub-path "/x" or query "?..."), excluding the "/table/" view.
# `pattern` overrides the listing-path match with an explicit URL regex.
generic_items_from_links <- function(links, base, listing_path = NULL, min_title,
                                     pattern = NULL) {
  if (length(links) == 0) return(empty_items())
  in_listing <- pattern %||% paste0(listing_path, "(/[^/]|\\?)")

  recs <- purrr::map(links, function(link) {
    href <- rvest::html_attr(link, "href")
    if (is.na(href)) return(NULL)
    url <- abs_urls(href, base)
    if (!grepl(in_listing, url) || grepl("/table/?$", url)) return(NULL)

    # Normalise whitespace and drop a leading date prefix some sites bake into
    # the title anchor (e.g. "06.18.2026  Senators Collins, Bennet ...").
    title <- strip_leading_date(trimws(gsub("\\s+", " ", rvest::html_text(link))))
    if (nchar(title) < min_title) return(NULL)

    date <- generic_item_date(link)
    if (is.na(date)) return(NULL)

    tibble::tibble(date = date, title = title, url = url)
  })
  recs <- purrr::compact(recs)
  if (length(recs) == 0) return(empty_items())
  out <- dplyr::bind_rows(recs)
  out[!duplicated(out$url), , drop = FALSE]
}

# Find a title link's publish date. Prefer the nearest date appearing *before*
# the title in document order (robust to flat markup where the date is a sibling
# rather than an ancestor); fall back to climbing ancestor blocks.
generic_item_date <- function(link) {
  preceding <- rvest::html_elements(link, xpath = "./preceding::text()")
  if (length(preceding) > 0) {
    txts <- rvest::html_text(preceding)
    for (t in rev(txts)) {
      d <- first_date_in_text(t)
      if (!is.na(d)) return(d)
    }
  }
  for (lvl in 1:6) {
    anc <- rvest::html_element(link, xpath = sprintf("./ancestor::*[%d]", lvl))
    if (is.na(anc)) break
    d <- first_date_in_text(rvest::html_text2(anc))
    if (!is.na(d)) return(d)
  }
  as.Date(NA)
}

generic_item_body <- function(doc, url) {
  body <- body_from_selectors(doc, c(
    ".evo-press-release__body",
    ".field--name-body",
    "[class*='press-release']",
    "article",
    "main",
    "#content",
    ".content"
  ))
  list(body = body, tags = NA_character_)
}
