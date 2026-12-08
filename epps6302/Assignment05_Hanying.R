# EPPS 6302 | Assignment 5 | Hanying Bi
# Run locally from the extracted folder; never commit credentials or PDFs.
# install.packages(c("httr2", "jsonlite", "dplyr", "readr", "pdftools", "knitr"))
library(httr2)
library(jsonlite)
library(dplyr)
library(readr)
library(pdftools)

if (!nzchar(Sys.getenv("GOVINFO_API_KEY"))) readRenviron("~/.Renviron")
key <- Sys.getenv("GOVINFO_API_KEY")
if (!nzchar(key)) stop("Configure GOVINFO_API_KEY in .Renviron first.")
query <- 'collection:CHRG AND chamber:senate AND committee:"Foreign Relations"'
base <- "https://api.govinfo.gov"
private <- "assign05-private"
public <- "assign05-data"
dir.create(private, showWarnings = FALSE)
dir.create(public, showWarnings = FALSE)
ignore <- if (file.exists(".gitignore")) readLines(".gitignore", warn = FALSE) else character()
writeLines(unique(c(ignore, ".Renviron", ".Rhistory", ".RData", "assign05-private/", "govinfo_manual_search.csv")), ".gitignore")
now <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
val <- function(x, default = NA_character_) if (length(x) && !is.null(x[[1]])) as.character(x[[1]]) else default
# Only attach credentials to the official API host. Never print request URLs.
api_req <- function(url) {
  if (!startsWith(url, paste0(base, "/"))) stop("Unexpected API host.")
  request(url) |> req_url_query(api_key = key) |> req_timeout(120) |>
    req_retry(max_tries = 3) |> req_error(is_error = function(resp) FALSE)
}
get_json <- function(url, params = list(), body = NULL) {
  req <- api_req(url)
  if (length(params)) req <- do.call(req_url_query, c(list(req), params))
  if (!is.null(body)) req <- req_body_json(req, body)
  resp <- tryCatch(req_perform(req), error = function(e) NULL)
  if (is.null(resp)) stop("GovInfo connection failed; no credential was printed.")
  if (resp_status(resp) != 200L) stop(paste("GovInfo HTTP", resp_status(resp)))
  resp_body_json(resp, simplifyVector = FALSE)
}
# 0.c and 2.a: test and demonstrate the collection update endpoint.
collections <- get_json(paste0(base, "/collections"))
write_json(collections, file.path(private, "collections.json"), auto_unbox = TRUE, pretty = TRUE)
updates <- get_json(paste0(base, "/collections/CHRG/2026-01-01T00:00:00Z"),
                    list(pageSize = 10, offsetMark = "*"))
write_json(updates, file.path(private, "chrg_updates.json"), auto_unbox = TRUE, pretty = TRUE)
# 2.b/d: POST search, same query and date order as the website. Keep granule IDs
# to retrieve content; use the first hit per package (one hearing, not one volume).
started <- now()
found <- list(); offset <- "*"; search_pages <- 0L
repeat {
  body <- list(query = query, pageSize = 100, offsetMark = offset,
               sorts = list(list(field = "publishdate", sortOrder = "DESC")))
  res <- get_json(paste0(base, "/search"), body = body)
  search_pages <- search_pages + 1L
  write_json(res, file.path(private, sprintf("search_%03d.json", search_pages)), auto_unbox = TRUE, pretty = TRUE)
  if (!length(res$results)) break
  found <- c(found, res$results)
  ids <- vapply(found, function(x) val(x$packageId), character(1))
  if (length(unique(ids[grepl("^CHRG-[0-9]+shrg[0-9]+$", ids)])) >= 10L) break
  next_offset <- val(res$offsetMark, "")
  if (!nzchar(next_offset) || identical(offset, next_offset)) break
  offset <- next_offset
  if (search_pages >= 20L) stop("Search page safety limit reached; review query.")
  Sys.sleep(1)
}
if (!length(found)) stop("Search returned no results. Verify the query on GovInfo.")
ids <- vapply(found, function(x) val(x$packageId), character(1))
keep <- which(grepl("^CHRG-[0-9]+shrg[0-9]+$", ids) & !duplicated(ids))
selected <- found[head(keep, 10)]
if (length(selected) < 10) warning("Fewer than ten unique Senate hearings found.")
if (!length(selected)) stop("No Senate hearing package IDs were returned.")
api_list <- bind_rows(lapply(seq_along(selected), function(i) {
  x <- selected[[i]]; p <- val(x$packageId)
  tibble(rank = i, package_id = p, granule_id = val(x$granuleId, p),
         title = val(x$title), publication_date = val(x$dateIssued))
}))
write_csv(api_list, file.path(public, "api_hearings.csv"))
# 1: read the real website export in its original newest-first order.
# A CSV may include several volumes of a hearing, so deduplicate by package ID.
manual_file <- "govinfo_manual_search.csv"
manual_list <- tibble(rank = integer(), package_id = character(), granule_id = character())
if (file.exists(manual_file)) {
  manual <- read_csv(manual_file, col_types = cols(.default = col_character()), show_col_types = FALSE)
  pat <- "CHRG-[0-9]+shrg[0-9]+(?:-(?:vol|pt|err)[0-9]*)*"
  extract_row <- function(i) {
    s <- paste(unlist(manual[i, ], use.names = FALSE), collapse = " ")
    m <- regmatches(s, gregexpr(pat, s, perl = TRUE, ignore.case = TRUE))[[1]]
    if (!length(m)) return(NULL)
    # Prefer a complete granule identifier, when supplied by the export.
    g <- m[which.max(nchar(m))]
    g <- paste0("CHRG-", tolower(sub("^CHRG-", "", g, ignore.case = TRUE)))
    p <- sub("(-vol|-pt|-err).*$", "", g)
    tibble(package_id = p, granule_id = g)
  }
  extracted <- bind_rows(lapply(seq_len(nrow(manual)), extract_row))
  if (nrow(extracted)) manual_list <- extracted |> distinct(package_id, .keep_all = TRUE) |>
    slice_head(n = 10) |> mutate(rank = row_number(), .before = 1)
  if (nrow(manual_list) < 10L) warning("Manual CSV has fewer than ten identifiable Senate hearing packages. Export more rows or verify links.")
}
write_csv(manual_list, file.path(public, "manual_hearings.csv"))
# 3: Download and validate PDFs by two routes. Keep content outside public outputs.
# Each download attempt produces a log entry; existing valid PDFs are reused.
valid_pdf <- function(path) {
  if (!file.exists(path) || file.info(path)$size < 5) return(FALSE)
  con <- file(path, "rb"); on.exit(close(con))
  identical(readBin(con, "raw", n = 5), charToRaw("%PDF-"))
}
fetch_pdf <- function(url, target, use_api) {
  if (valid_pdf(target)) return(list(status = "cached", http = NA_integer_))
  tmp <- paste0(target, ".part"); on.exit(unlink(tmp))
  if (use_api) req <- api_req(url) else {
    if (!startsWith(url, "https://www.govinfo.gov/")) stop("Unexpected public download host.")
    req <- request(url) |> req_timeout(120) |> req_retry(max_tries = 3) |>
      req_error(is_error = function(resp) FALSE)
  }
  resp <- tryCatch(req_perform(req, path = tmp), error = function(e) NULL)
  if (is.null(resp)) return(list(status = "connection_error", http = NA_integer_))
  code <- resp_status(resp)
  if (code != 200L) return(list(status = "http_error", http = code))
  if (!valid_pdf(tmp)) return(list(status = "invalid_pdf", http = code))
  if (!file.copy(tmp, target, overwrite = TRUE)) return(list(status = "write_error", http = code))
  list(status = "downloaded", http = code)
}
inspect_pdf <- function(path) {
  if (!valid_pdf(path)) return(c(pages = NA_integer_, chars = NA_integer_, empty_pages = NA_integer_))
  tryCatch({
    pages <- pdf_text(path); sizes <- nchar(gsub("[[:space:]]", "", pages))
    c(pages = length(pages), chars = sum(sizes), empty_pages = sum(sizes == 0))
  }, error = function(e) c(pages = NA_integer_, chars = NA_integer_, empty_pages = NA_integer_))
}
log <- tibble(method = character(), rank = integer(), package_id = character(), granule_id = character(),
              title = character(), publication_date = character(), status = character(), http_status = integer(),
              pages = integer(), text_characters = integer(), empty_text_pages = integer(), bytes = numeric(),
              md5 = character(), text_available = logical(), mods_available = logical(), retrieved_utc = character())
write_csv(log, file.path(public, "download_log.csv"))
record <- function(method, row, title, pubdate, url, text_available = NA, mods_available = NA) {
  dir <- file.path(private, method); dir.create(dir, showWarnings = FALSE)
  path <- file.path(dir, paste0(row$granule_id, ".pdf"))
  result <- if (is.na(url) || !nzchar(url)) list(status = "missing_link", http = NA_integer_) else fetch_pdf(url, path, method == "api")
  ok <- result$status %in% c("cached", "downloaded")
  info <- if (ok) inspect_pdf(path) else c(pages = NA, chars = NA, empty_pages = NA)
  entry <- tibble(method = method, rank = row$rank, package_id = row$package_id, granule_id = row$granule_id,
                  title = title, publication_date = pubdate, status = result$status, http_status = result$http,
                  pages = as.integer(info[[1]]), text_characters = as.integer(info[[2]]), empty_text_pages = as.integer(info[[3]]),
                  bytes = if (ok) file.info(path)$size else NA_real_, md5 = if (ok) unname(tools::md5sum(path)) else NA_character_,
                  text_available = text_available, mods_available = mods_available, retrieved_utc = now())
  log <<- bind_rows(log, entry)
  write_csv(log, file.path(public, "download_log.csv"))
  message(method, " ", row$rank, ": ", result$status)
  Sys.sleep(1)
}
# 2.c: obtain package metadata; CHRG content itself often lives at granule level.
for (i in seq_len(nrow(api_list))) {
  row <- api_list[i, ]; p <- row$package_id; g <- row$granule_id
  summary <- tryCatch(get_json(paste0(base, "/packages/", p, "/summary")), error = function(e) NULL)
  if (!is.null(summary)) write_json(summary, file.path(private, paste0(p, "_summary.json")), auto_unbox = TRUE, pretty = TRUE)
  granule <- tryCatch(get_json(paste0(base, "/packages/", p, "/granules/", g, "/summary")), error = function(e) NULL)
  if (!is.null(granule)) write_json(granule, file.path(private, paste0(g, "_granule.json")), auto_unbox = TRUE, pretty = TRUE)
  links <- granule$download
  if (is.null(links$pdfLink)) links <- selected[[i]]$download
  if (is.null(links$pdfLink) && identical(p, g)) links <- summary$download
  pdf_url <- val(links$pdfLink)
  if (is.na(pdf_url)) pdf_url <- paste0(base, "/packages/", p, "/granules/", g, "/pdf")
  record("api", row, row$title, row$publication_date, pdf_url,
         !is.null(links$txtLink) || !is.null(links$htmLink), !is.null(links$modsLink) || !is.null(summary$download$modsLink))
}
if (nrow(manual_list)) for (i in seq_len(nrow(manual_list))) {
  row <- manual_list[i, ]
  url <- paste0("https://www.govinfo.gov/content/pkg/", row$package_id, "/pdf/", row$granule_id, ".pdf")
  record("website", row, NA_character_, NA_character_, url)
}
# Compare independently retrieved lists; identical IDs do not ensure identical volumes.
comparison <- full_join(api_list |> select(package_id, api_rank = rank, api_granule = granule_id),
                        manual_list |> select(package_id, website_rank = rank, website_granule = granule_id), by = "package_id") |>
  mutate(in_api = !is.na(api_rank), in_website = !is.na(website_rank),
         same_granule = if_else(in_api & in_website, api_granule == website_granule, NA))
write_csv(comparison, file.path(public, "comparison.csv"))
write_csv(tibble(query = query, api_search_started_utc = started, search_pages = search_pages,
                 collections_test = "HTTP 200", collection_update_test = "HTTP 200",
                 manual_export_present = file.exists(manual_file),
                 manual_file_modified_utc = if (file.exists(manual_file)) format(file.info(manual_file)$mtime, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC") else NA_character_),
          file.path(public, "run_metadata.csv"))
message("Finished. Review assign05-data/download_log.csv and comparison.csv; keep PDFs private.")
if (nrow(manual_list) < 10L) message("Manual comparison is incomplete: export website CSV and rerun the script.")
