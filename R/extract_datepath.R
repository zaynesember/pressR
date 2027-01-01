# Shared parsing for the House "press-releases" vendor's date-path item links:
# /YYYY/M/slug URLs (e.g. /2026/5/bost-bill-...). Unlike the GUID variant, the
# publish date is printed in full ("M/D/YY") next to each title, so no year
# inference is needed; the URL's year/month is kept as a fallback.
#
# This layout is shared by two detection outcomes -- sites that also carry a
# ?ID=<GUID> widget on the homepage (routed to the guid extractor) and sites
# that do not (routed to the generic extractor) -- so both extractors call into
# this helper rather than duplicating the logic.

# A /YYYY/M/slug item path (month is 1-2 digits; slug starts alphanumeric).
DATEPATH_RE <- "/([0-9]{4})/([0-9]{1,2})/[a-z0-9][a-z0-9-]*"

datepath_list_items <- function(doc, base) {
  a <- rvest::html_elements(doc, "a[href]")
  href <- rvest::html_attr(a, "href")
  keep <- !is.na(href) & grepl(DATEPATH_RE, href, ignore.case = TRUE)
  a <- a[keep]
  href <- href[keep]
  if (length(a) == 0) return(empty_items())

  title <- vapply(a, listing_link_title, character(1))
  keep <- nchar(title) >= 10  # skip nav/category stubs
  if (!any(keep)) return(empty_items())
  a <- a[keep]
  url <- abs_urls(href[keep], base)

  # Prefer the full date the vendor prints beside the title; otherwise fall back
  # to the URL's year/month with day = 1.
  date <- listing_item_dates(a, url)
  miss <- is.na(date)
  date[miss] <- datepath_url_month(url[miss])

  out <- tibble::tibble(date = date, title = title[keep], url = url)
  out <- out[!is.na(out$date), , drop = FALSE]
  out[!duplicated(out$url), , drop = FALSE]
}

# First of the month named in a date-path URL, NA where there is none.
datepath_url_month <- function(url) {
  m <- regmatches(url, regexec(DATEPATH_RE, url, ignore.case = TRUE))
  ymd <- vapply(m, function(x) if (length(x) == 3) paste(x[2], x[3], "1", sep = "-") else NA_character_,
                character(1))
  as.Date(ymd, format = "%Y-%m-%d")
}
