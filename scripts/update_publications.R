# Run from the repository root with R >= 4.2 and httr2.
headings <- c(
  JOURNALS = "Peer Reviewed Journals and Conference Proceedings",
  OTHERS = "Other Publications"
)

zotero_request <- function(user, collection, offset, key, size, include) {
  url <- sprintf("https://api.zotero.org/users/%s/collections/%s/items/top", user, collection)
  req <- httr2::request(url) |>
    httr2::req_headers(`Zotero-API-Key` = key) |>
    httr2::req_url_query(v = 3, format = "json", include = include,
                         sort = "date", direction = "desc", limit = size, start = offset)
  if (include != "data")
    req <- httr2::req_url_query(req, style = "apa", linkwrap = 1)
  response <- req |>
    httr2::req_timeout(60) |>
    httr2::req_retry(max_tries = 3, is_transient = function(r)
      httr2::resp_status(r) %in% c(429L, 500L, 502L, 503L, 504L)) |>
    httr2::req_error(is_error = function(resp) FALSE) |>
    httr2::req_perform()
  status <- httr2::resp_status(response)
  if (status != 200L) return(list(status = status))
  list(status = status, items = httr2::resp_body_json(response),
       total = as.integer(httr2::resp_header(response, "Total-Results")),
       version = httr2::resp_header(response, "Last-Modified-Version"))
}

fetch_page <- function(user, collection, offset, key, request_page = zotero_request) {
  context <- paste0("Zotero collection ", collection, ", start=", offset)
  for (size in c(25L, 5L, 1L)) {
    include <- "bib"
    message(context, ", limit=", size, ", include=", include)
    result <- request_page(user, collection, offset, key, size, include)
    if (result$status == 200L) return(result)
    if (!(result$status %in% c(500L, 502L, 504L)))
      stop(context, ": HTTP ", result$status, call. = FALSE)
    message("HTTP ", result$status, " after retries.")
    # A plain metadata request checks whether the collection itself is readable.
    if (size == 25L) {
      probe <- request_page(user, collection, offset, key, 1L, "data")
      if (probe$status != 200L)
        stop(context, ": metadata-only request also failed (HTTP ", probe$status,
             "). Retry later. No page written.", call. = FALSE)
      message("Metadata readable. Retrying smaller groups with include=bib.")
    }
  }
  item <- probe$items[[1]]$key
  stop(context, ": single APA reference failed (HTTP ", result$status,
       "). Metadata succeeded. Check item ", item,
       " or retry later. No page written.", call. = FALSE)
}

get_publications <- function(user, collection, key, fetch = fetch_page) {
  refs <- ids <- character()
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
    ids <- c(ids, vapply(page$items, function(x) x$key, character(1)))
    refs <- c(refs, vapply(page$items, function(x) x$bib, character(1)))
    if (anyDuplicated(ids) || length(ids) > total || any(!nzchar(trimws(refs))))
      stop("Invalid Zotero response. No page written.")
    if (length(refs) == total) break
  }
  refs
}

render <- function(html, collections, user, key, fetch = fetch_page) {
  if (!grepl("^[0-9]+$", user) || !nzchar(key))
    stop("Set numeric ZOTERO_USER_ID and secret ZOTERO_API_KEY.")
  collections <- collections[nzchar(collections)]
  if (!length(collections) || anyDuplicated(collections) ||
      !all(grepl("^[A-Z0-9]{8}$", collections)))
    stop("Provide at least one distinct eight-character Zotero collection key.")
  nl <- if (grepl("\r\n", html, fixed = TRUE)) "\r\n" else "\n"
  for (name in names(collections)) {
    heading <- headings[[name]]
    pattern <- paste0("<h3>", heading, "</h3>\\s*<ul>.*?</ul>")
    matches <- gregexpr(paste0("(?s)", pattern), html, perl = TRUE)
    old <- regmatches(html, matches)[[1]]
    if (length(old) != 1L) stop("Expected one list under ", heading)
    message("Fetching ", heading)
    refs <- get_publications(user, collections[[name]], key, fetch)
    message(heading, " — ", length(refs), " references")
    rows <- paste0("                             <li>", refs, "</li>")
    prefix <- substr(old, 1, regexpr("<ul>", old, fixed = TRUE)[1] + 3L)
    regmatches(html, matches) <- list(paste(c(prefix, rows, "                         </ul>"), collapse = nl))
  }
  html
}

if (sys.nframe() == 0L) {
  variables <- names(headings)
  collections <- setNames(trimws(Sys.getenv(paste0("ZOTERO_", variables))), variables)
  path <- "index.html"
  html <- readChar(path, file.info(path)$size, useBytes = TRUE)
  page <- render(html, collections, trimws(Sys.getenv("ZOTERO_USER_ID")),
                 trimws(Sys.getenv("ZOTERO_API_KEY")))
  writeBin(charToRaw(enc2utf8(page)), path)
}
