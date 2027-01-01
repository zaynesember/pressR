# Year inference for listings that print dates without a year ("June 9").
# ---------------------------------------------------------------------
# Listings run newest-first, so an entry's year is the latest one that does not
# put it after the entry before it. That only works if the previous entry is
# known, including across listing pages: a page parsed on its own always starts
# again at the current year. Extractors therefore flag inferred dates with
# mark_inferred(), and walk_listing() resolves each page against the last date of
# the page before. Release pages that print a full date then get the final say
# (year_from_item_page()).

# Entries may be slightly out of order, so a date only counts as a new year when
# it is more than this many days after the previous entry. Too small is worse than
# too large: houlahan.house.gov has entries 15 days out of order, and one false
# year change shifts everything after it. Too large only misreads an office that
# went silent for about 11 months.
YEARLESS_SLACK <- 30

# A "Month Day" label without a year.
.yearless_regex <- paste0(
  "(?:January|February|March|April|May|June|July|August|September|October|",
  "November|December|Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Sept|Oct|Nov|Dec)",
  "\\.?\\s+\\d{1,2}(?:st|nd|rd|th)?"
)

# Latest date with the same month and day as `d` that is not after `limit`. Tries
# nine years so "February 29" always lands on a leap year.
latest_year_on_or_before <- function(d, limit) {
  if (is.na(d) || is.na(limit)) return(as.Date(NA))
  years <- as.integer(format(limit, "%Y")) - 0:8
  cand <- as.Date(paste0(years, format(d, "-%m-%d")), format = "%Y-%m-%d")
  cand <- cand[!is.na(cand) & cand <= limit]
  if (length(cand) == 0) as.Date(NA) else cand[1]
}

# Roll inferred dates back so the sequence runs newest-first. `prev` is the last
# date of the preceding listing page (NA on the first page).
roll_yearless <- function(dates, inferred, prev = as.Date(NA)) {
  for (i in seq_along(dates)) {
    if (inferred[i] && !is.na(prev) && dates[i] > prev + YEARLESS_SLACK) {
      dates[i] <- latest_year_on_or_before(dates[i], prev + YEARLESS_SLACK)
    }
    prev <- dates[i]
  }
  dates
}

# Order one page's dates and remember which were inferred, as an attribute so the
# extractor interface (date/title/url columns) is unchanged.
mark_inferred <- function(items, inferred) {
  items$date <- roll_yearless(items$date, inferred)
  attr(items, "date_inferred") <- inferred
  items
}

# The full date on a release's own page, if it falls on the same month and day as
# the listing's `date`; otherwise NA. The month-day check matters: some sites put
# one site-wide published_time on every page.
year_from_item_page <- function(doc, date) {
  meta <- rvest::html_attr(
    rvest::html_elements(doc, "meta[property='article:published_time']"), "content"
  )
  text <- rvest::html_text2(rvest::html_elements(doc, ".topnewstext, time, .date"))
  found <- c(parse_dates(substr(meta, 1, 10)),
             do.call(c, c(list(as.Date(character(0))), lapply(text, find_dates_in_text))))
  found <- found[!is.na(found) & format(found, "%m-%d") == format(date, "%m-%d")]
  if (length(found) == 0) as.Date(NA) else found[1]
}
