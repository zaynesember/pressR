# Extractor for the ASP.NET "DocumentID" House template (~20% of sites).
# Listing lives at /news/documentquery.aspx?DocumentTypeID=27. Each page lists
# 10 releases as documentsingle.aspx?DocumentID=N links, each with its date in the
# same block; pagination is &Page=N (1-based).

aspx_extractor <- function() {
  list(
    list_url   = aspx_list_url,
    page_url   = aspx_page_url,
    fetch_page = function(list_url, page) get_html(aspx_page_url(list_url, page)),
    list_items = aspx_list_items,
    item_body  = aspx_item_body
  )
}

aspx_list_url <- function(home, home_doc) {
  # DocumentTypeID=27 is this vendor's usual press-release type, but some sites
  # use a different id (e.g. 2235), so fall back to discovery.
  canonical <- paste0(home, "/news/documentquery.aspx?DocumentTypeID=27")
  if (aspx_is_listing(canonical)) return(canonical)

  # Discover documentquery links from the homepage (case-insensitive: some sites
  # write "DocumentQuery.aspx"). Prefer ones labelled "press release".
  a <- rvest::html_elements(home_doc, "a[href]")
  href <- rvest::html_attr(a, "href")
  txt <- tolower(trimws(rvest::html_text(a)))
  isq <- !is.na(href) & grepl("documentquery\\.aspx", href, ignore.case = TRUE)
  if (any(isq)) {
    cand <- abs_urls(href[isq], home)
    ord <- order(!grepl("press release", txt[isq]))  # press-release links first
    for (u in unique(cand[ord])) {
      if (aspx_is_listing(u)) return(u)
    }
  }

  # Last resort: the bare, type-less listing. Some sites apply no DocumentTypeID
  # filter and link no documentquery from the homepage (e.g. chrissmith).
  bare <- paste0(home, "/news/documentquery.aspx")
  if (aspx_is_listing(bare)) return(bare)
  NULL
}

# TRUE if a URL fetches to a page containing documentsingle item links.
aspx_is_listing <- function(url) {
  doc <- get_html(url)
  !is.null(doc) && length(aspx_item_links(doc)) > 0
}

# Anchor nodes pointing at individual releases (documentsingle.aspx), matched
# case-insensitively since some sites capitalise the path.
aspx_item_links <- function(doc) {
  a <- rvest::html_elements(doc, "a[href]")
  href <- rvest::html_attr(a, "href")
  a[!is.na(href) & grepl("documentsingle\\.aspx", href, ignore.case = TRUE)]
}

aspx_page_url <- function(list_url, page) {
  if (page == 0) list_url else add_query(list_url, "Page", page + 1)
}

aspx_list_items <- function(doc, page_url) {
  a <- aspx_item_links(doc)
  txt <- trimws(rvest::html_text(a))
  href <- rvest::html_attr(a, "href")
  keep <- !is.na(href) & nzchar(txt) & !grepl("read more", txt, ignore.case = TRUE)
  a <- a[keep]
  titles <- txt[keep]
  urls <- abs_urls(href[keep], page_url)
  if (length(titles) == 0) return(empty_items())

  # The date printed in each entry's own block, with its year or without (e.g.
  # houlahan's "June 9"). Pairing the page's dates with its links by position
  # would shift every entry below a pinned item that prints no date (beyer); such
  # an item is dropped instead.
  own <- listing_item_dates(a, urls, free_text = FALSE, yearless = TRUE)
  inferred <- attr(own, "inferred")

  # Few labels and none yearless: also read dates from the text around each title
  # (e.g. chrissmith, "... on June 17, 2026").
  if (mean(!is.na(own)) < 0.5 && !any(inferred)) {
    own <- listing_item_dates(a, urls)
    inferred <- rep(FALSE, length(own))
  }

  dated <- !is.na(own)
  out <- tibble::tibble(date = as.Date(own[dated]), title = titles[dated], url = urls[dated])
  if (any(inferred)) out <- mark_inferred(out, inferred[dated])
  out
}

aspx_item_body <- function(doc, url) {
  body <- body_from_selectors(doc, c(
    ".bodycopy",
    "#news_text",
    ".news_content",
    "#ctl00_ContentCell"
  ))
  tags <- tags_from_selectors(doc, c(
    ".issues a",
    ".tags a",
    "a[href*='IssueID']"
  ))
  list(body = body, tags = tags)
}
