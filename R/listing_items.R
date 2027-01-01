# Reading one listing entry's own date and title.
# ------------------------------------------------
# A listing page repeats (title link, date, excerpt), and templates disagree on
# the order. Taking "the nearest date before the title" gives an entry its
# neighbour's date wherever the date follows the title (beyer, hamadeh, king,
# murphy), and pairing the page's dates with its links by position shifts every
# entry below one that prints no date (beyer's pinned item). So each entry is
# first confined to its own block: the ancestors of its link that hold no link
# to any other entry. Only flat markup, where title and date are bare siblings,
# has no such block; there the side the dates sit on is decided once for the
# whole page.

# Ancestor levels searched above a title link. Bounds the search on a page with
# a single entry, whose "block" is otherwise the whole document.
ITEM_BLOCK_LEVELS <- 6L

# Characters a text may hold besides the date and still count as a date label,
# e.g. "December 23, 2026 | Posted in Press Releases".
DATE_LABEL_EXTRA <- 30L

# Publish dates for the entries behind `links` (a nodeset) pointing at `urls`.
# NA where an entry shows no date of its own. `free_text = FALSE` accepts only
# date labels, not dates mentioned in running text. `yearless = TRUE` also accepts
# date elements reading "June 9", with the year inferred; the result then carries
# an "inferred" attribute saying which dates those are.
listing_item_dates <- function(links, urls, free_text = TRUE, yearless = FALSE) {
  n <- length(links)
  out <- as.Date(rep(NA, n))
  inferred <- logical(n)
  if (n == 0) return(if (yearless) structure(out, inferred = inferred) else out)

  key <- item_url_key(urls)
  link_path <- xml2::xml_path(links)
  title_path <- item_title_path(links, link_path)
  # Blocks are compared as node paths: "x contains y" is "y's path starts with x/".
  ancestors <- lapply(link_path, path_ancestors)
  block_key <- tapply(rep(key, lengths(ancestors)), unlist(ancestors),
                      function(k) if (length(unique(k)) == 1) k[1] else NA_character_)

  txt <- page_text_nodes(links)
  labels <- page_date_labels(links, txt, yearless)
  # The entry whose block holds each label; NA for a label outside every block.
  owner <- vapply(labels$path, function(p) {
    k <- block_key[path_ancestors(p)]
    unname(k[!is.na(k)][1])
  }, character(1))

  blocks <- lapply(seq_len(n), function(i) {
    a <- ancestors[[i]]
    utils::head(a[!is.na(block_key[a])], ITEM_BLOCK_LEVELS + 1L)
  })

  # 1. A date label inside the entry's own block, nearest level first.
  for (i in seq_len(n)) {
    usable <- !path_inside(labels$path, title_path[i]) | labels$bare
    for (b in blocks[[i]]) {
      hit <- which(usable & path_inside(labels$path, b))
      if (length(hit) > 0) {
        out[i] <- labels$date[hit[1]]
        inferred[i] <- labels$inferred[hit[1]]
        break
      }
    }
  }

  # 2. Flat markup: a label between this title and the next, or the previous.
  if (anyNA(out)) {
    flat <- flat_item_dates(link_path, key, txt, labels, owner)
    miss <- is.na(out) & !is.na(flat)
    out[miss] <- labels$date[flat[miss]]
    inferred[miss] <- labels$inferred[flat[miss]]
  }

  # 3. A title that opens with its date; then a date in the block's other text.
  if (free_text) {
    for (i in which(is.na(out))) {
      title <- paste(txt$text[path_inside(txt$path, title_path[i])], collapse = " ")
      if (!identical(strip_leading_date(title), trimws(title))) out[i] <- plausible_date(title)
      for (b in blocks[[i]]) {
        if (!is.na(out[i])) break
        own <- path_inside(txt$path, b) & !path_inside(txt$path, title_path[i])
        out[i] <- plausible_date(paste(txt$text[own], collapse = " "))
      }
    }
  }

  # 4. A dated permalink (/2026/09/11/slug).
  miss <- is.na(out)
  out[miss] <- permalink_date(urls[miss])
  if (yearless) structure(out, inferred = inferred) else out
}

# Index into `labels` for entries whose title and date are siblings. Looks at the
# label after each title (up to the next entry) and the one before it (back to the
# previous entry), and uses whichever side sits closer to the titles across the page. With
# no excerpts the two are equally close, so the side that dates more entries wins.
# A label in another entry's block (`owner`) is never used: an undated entry would
# otherwise take its neighbour's date.
flat_item_dates <- function(link_path, key, txt, labels, owner) {
  n <- length(link_path)
  none <- rep(NA_integer_, n)
  if (length(labels$path) == 0) return(none)
  pos <- vapply(link_path, function(p) {
    hit <- which(path_inside(txt$path, p))
    if (length(hit) == 0) c(NA_integer_, NA_integer_) else range(hit)
  }, integer(2))
  first <- pos[1, ]
  last <- pos[2, ]
  size <- cumsum(nchar(txt$text))

  after <- before <- none
  gap_after <- gap_before <- rep(Inf, n)
  for (i in which(!is.na(first))) {
    other <- which(key != key[i] & !is.na(first))
    nxt <- min(c(first[other][first[other] > last[i]], Inf))
    prv <- max(c(last[other][last[other] < first[i]], -Inf))
    mine <- is.na(owner) | owner == key[i]
    a <- which(mine & labels$pos > last[i] & labels$pos < nxt)
    b <- which(mine & labels$pos < first[i] & labels$pos > prv)
    if (length(a) > 0) {
      a <- a[which.min(labels$pos[a])]
      after[i] <- a
      gap_after[i] <- size[labels$pos[a]] - nchar(txt$text[labels$pos[a]]) - size[last[i]]
    }
    if (length(b) > 0) {
      b <- b[which.max(labels$pos[b])]
      before[i] <- b
      gap_before[i] <- size[first[i]] - nchar(txt$text[first[i]]) - size[labels$pos[b]]
    }
  }
  ga <- stats::median(gap_after)
  gb <- stats::median(gap_before)
  use_after <- if (ga != gb) ga < gb else sum(!is.na(after)) >= sum(!is.na(before))
  if (use_after) after else before
}

# Visible text nodes of the page holding `links`, in document order.
page_text_nodes <- function(links) {
  nodes <- xml2::xml_find_all(
    xml2::xml_root(links[[1]]),
    "//text()[normalize-space() and not(ancestor::script or ancestor::style or ancestor::noscript or ancestor::head)]"
  )
  list(path = xml2::xml_path(nodes), text = squish(xml2::xml_text(nodes)))
}

# Short texts that are essentially a date: date elements (which may split the
# date over child nodes, "<span>Dec</span> <span>18</span>") and plain text
# nodes. `bare` marks those with nothing but the date in them.
# With `yearless`, `time` and `.date` elements may omit the year (`inferred`).
page_date_labels <- function(links, txt, yearless = FALSE) {
  el <- xml2::xml_find_all(
    xml2::xml_root(links[[1]]),
    "//time | //*[contains(@class, 'date') or contains(@class, 'published')]"
  )
  path <- c(xml2::xml_path(el), txt$path)
  text <- c(squish(rvest::html_text2(el)), txt$text)
  may_infer <- yearless & path %in% xml2::xml_path(
    rvest::html_elements(xml2::xml_root(links[[1]]), "time, .date")
  )
  keep <- nchar(text) <= DATE_LABEL_EXTRA + 30L & grepl("[0-9]", text)
  path <- path[keep]
  text <- text[keep]
  may_infer <- may_infer[keep]

  date <- as.Date(vapply(text, function(t) as.numeric(plausible_date(t)), numeric(1)),
                  origin = "1970-01-01")
  inferred <- logical(length(text))
  for (i in which(may_infer & is.na(date))) {
    if (length(find_dates_in_text(text[i])) > 0) next
    date[i] <- guid_infer_yearless(text[i])
    inferred[i] <- !is.na(date[i])
  }
  pat <- paste(.date_regexes, collapse = "|")
  text <- gsub(pat, "", text, perl = TRUE, ignore.case = TRUE)
  text[inferred] <- sub(.yearless_regex, "", text[inferred], perl = TRUE, ignore.case = TRUE)
  rest <- gsub("[^[:alnum:]]", "", text)
  keep <- !is.na(date) & nchar(rest) <= DATE_LABEL_EXTRA
  path <- path[keep]
  pos <- vapply(path, function(p) {
    hit <- which(txt$path == p | path_inside(txt$path, p))
    if (length(hit) == 0) NA_integer_ else hit[1]
  }, integer(1))
  list(path = path, date = unname(date[keep]), bare = !nzchar(rest[keep]),
       pos = unname(pos), inferred = inferred[keep])
}

# TRUE for texts holding a date and nothing else.
is_bare_date <- function(text) {
  rest <- gsub(paste(.date_regexes, collapse = "|"), "", text, perl = TRUE, ignore.case = TRUE)
  rest != text & !grepl("[[:alnum:]]", rest)
}

# First date in `text` a release could carry; drops misreads such as year 0087
# and dates in the future.
plausible_date <- function(text) {
  d <- find_dates_in_text(text)
  d <- d[d >= as.Date("1995-01-01") & d <= Sys.Date() + 7]
  if (length(d) == 0) as.Date(NA) else d[1]
}

# Publish date spelled out in a permalink, "/2026/09/11/slug"; NA otherwise.
permalink_date <- function(url) {
  m <- regmatches(url, regexec("/((19|20)[0-9]{2})/([0-9]{1,2})/([0-9]{1,2})/[^/?#]", url))
  ymd <- vapply(m, function(x) if (length(x) == 5) paste(x[2], x[4], x[5], sep = "-") else NA_character_,
                character(1))
  as.Date(ymd, format = "%Y-%m-%d")
}

# A link's title. When the anchor wraps the entry's whole card (date, label,
# title, excerpt: cruz, hoeven, tillis), only its title element counts. Elementor
# gives the card's date a "title" class too (curtis, lee), so dates are passed over.
listing_link_title <- function(link) {
  text <- ""
  for (sel in c("h1, h2, h3, h4, h5, h6", "[class$='title'], [class*='title ']")) {
    cand <- trimws(rvest::html_text(rvest::html_elements(link, sel)))
    cand <- cand[nzchar(cand) & !is_bare_date(cand)]
    if (length(cand) > 0) {
      text <- cand[1]
      break
    }
  }
  if (!nzchar(text)) text <- rvest::html_text(link)
  text <- squish(text)
  text <- sub("^(read more|continue reading)( about)?[: ]+", "", text, ignore.case = TRUE)
  strip_leading_date(strip_dated_label(text))
}

# Drop a section label followed by a date from the front of a title, e.g.
# "News 05/22/2019 Blackburn ..." or "Press Releases 10/16/2026 Tillis ...". The
# label goes only when a date follows, so "News Conference on ..." is untouched.
strip_dated_label <- function(title) {
  pat <- paste0("^\\s*(?:news|press releases?|news releases?|statements?|in the news)\\s*[-:|]?\\s+(?=",
                paste(.date_regexes, collapse = "|"), ")")
  sub(pat, "", title, perl = TRUE, ignore.case = TRUE)
}

# Path of each link's title: the heading inside or around it, else the link.
item_title_path <- function(links, link_path) {
  vapply(seq_along(links), function(i) {
    h <- rvest::html_element(links[[i]], "h1, h2, h3, h4, h5, h6")
    if (!is.na(h)) return(xml2::xml_path(h))
    h <- xml2::xml_find_first(links[[i]], "ancestor::*[self::h1 or self::h2 or self::h3 or self::h4][1]")
    if (!is.na(h)) xml2::xml_path(h) else link_path[i]
  }, character(1))
}

# Collapse whitespace, non-breaking spaces included, and trim.
squish <- function(x) trimws(gsub("[\\s\u00a0]+", " ", x, perl = TRUE))

# A node path and its ancestors, innermost first.
path_ancestors <- function(path) {
  out <- path
  while (grepl("/[^/]+/[^/]+$", path)) {
    path <- sub("/[^/]+$", "", path)
    out <- c(out, path)
  }
  out
}

# TRUE where `path` is `block` or lies inside it.
path_inside <- function(path, block) path == block | startsWith(path, paste0(block, "/"))

# URL identity for telling entries apart: ignores scheme, www, case, fragment and
# trailing slash.
item_url_key <- function(url) {
  tolower(sub("/+$", "", strip_fragment(sub("^https?://(www\\.)?", "", url))))
}
