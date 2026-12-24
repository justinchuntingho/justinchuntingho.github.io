# Run from the repository root with R >= 4.2 and httr2.
headings <- c(
  JOURNALS = "Peer Reviewed Journals and Conference Proceedings",
  OTHERS = "Other Publications",
  PRESENTATIONS = "Conference Presentations"
)

fetch_page <- function(user, collection, offset, key) {
  url <- sprintf("https://api.zotero.org/users/%s/collections/%s/items/top", user, collection)
  response <- httr2::request(url) |>
    httr2::req_headers(`Zotero-API-Key` = key) |>
    httr2::req_url_query(v = 3, format = "json", include = "data,bib",
                         style = "apa", linkwrap = 1, sort = "date",
                         direction = "desc", limit = 100, start = offset) |>
    httr2::req_timeout(60) |>
    httr2::req_retry(max_tries = 4) |>
    httr2::req_error(is_error = function(resp) FALSE) |>
    httr2::req_perform()
  status <- httr2::resp_status(response)
  if (status != 200L) {
    detail <- substr(httr2::resp_body_string(response), 1, 300)
    stop("Zotero HTTP ", status, " — ", gsub(key, "[redacted]", detail, fixed = TRUE))
  }
  list(items = httr2::resp_body_json(response),
       total = as.integer(httr2::resp_header(response, "Total-Results")),
       version = httr2::resp_header(response, "Last-Modified-Version"))
}

get_publications <- function(user, collection, key, fetch = fetch_page) {
  refs <- ids <- dates <- character()
  repeat {
    page <- fetch(user, collection, length(refs), key)
    if (!length(refs)) {
      total <- page$total
      version <- page$version
    }
    if (!isTRUE(total > 0) || !length(page$items))
      stop("Empty or incomplete collection. Check the collection key and Zotero sync.")
    if (!identical(total, page$total) || !identical(version, page$version))
      stop("Zotero changed during pagination. Run again.")
    dates <- c(dates, vapply(page$items, function(x) {
      if (length(x$meta$parsedDate)) return(x$meta$parsedDate)
      date <- as.character(x$data$date)[1]
      if (is.na(date) || !grepl("[0-9]{4}", date)) return("")
      regmatches(date, regexpr("[0-9]{4}", date))
    }, character(1)))
    ids <- c(ids, vapply(page$items, function(x) x$key, character(1)))
    refs <- c(refs, vapply(page$items, function(x) x$bib, character(1)))
    if (anyDuplicated(ids) || length(ids) > total || any(!nzchar(trimws(refs))))
      stop("Invalid Zotero response. No page written.")
    if (length(refs) == total) break
  }
  data.frame(id = ids, date = dates, bib = refs, stringsAsFactors = FALSE)
}

render <- function(html, collections, user, key, fetch = fetch_page) {
  if (!grepl("^[0-9]+$", user) || !nzchar(key))
    stop("Set numeric ZOTERO_USER_ID and secret ZOTERO_API_KEY.")
  collections <- collections[nzchar(collections)]
  if (!length(collections) || anyDuplicated(collections) ||
      !all(grepl("^[A-Z0-9]{8}$", collections)))
    stop("Provide at least one distinct eight-character Zotero collection key.")
  nl <- if (grepl("\r\n", html, fixed = TRUE)) "\r\n" else "\n"
  if ("REVIEWS" %in% names(collections) && !"OTHERS" %in% names(collections))
    stop("Set ZOTERO_OTHERS too, so reviews do not replace all other publications.")
  for (name in setdiff(names(collections), "REVIEWS")) {
    heading <- headings[[name]]
    pattern <- paste0("<h3>", heading, "</h3>\\s*<ul>.*?</ul>")
    matches <- gregexpr(paste0("(?s)", pattern), html, perl = TRUE)
    old <- regmatches(html, matches)[[1]]
    if (length(old) != 1L) stop("Expected one list under ", heading)
    records <- get_publications(user, collections[[name]], key, fetch)
    if (name == "OTHERS" && "REVIEWS" %in% names(collections)) {
      records <- rbind(records, get_publications(user, collections[["REVIEWS"]], key, fetch))
      records <- records[!duplicated(records$id), ]
      records <- records[order(records$date, decreasing = TRUE), ]
    }
    refs <- records$bib
    message(heading, " — ", length(refs), " references")
    rows <- paste0("                             <li>", refs, "</li>")
    prefix <- substr(old, 1, regexpr("<ul>", old, fixed = TRUE)[1] + 3L)
    regmatches(html, matches) <- list(paste(c(prefix, rows, "                         </ul>"), collapse = nl))
  }
  html
}

if (sys.nframe() == 0L) {
  variables <- c(names(headings), "REVIEWS")
  collections <- setNames(trimws(Sys.getenv(paste0("ZOTERO_", variables))), variables)
  path <- "index.html"
  html <- readChar(path, file.info(path)$size, useBytes = TRUE)
  page <- render(html, collections, trimws(Sys.getenv("ZOTERO_USER_ID")),
                 trimws(Sys.getenv("ZOTERO_API_KEY")))
  writeBin(charToRaw(enc2utf8(page)), path)
}
