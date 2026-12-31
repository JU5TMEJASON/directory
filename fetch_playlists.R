# fetch_playlists.R
# Pulls your public Spotify playlists and writes playlists/playlists.json
# Env vars: SPOTIFY_CLIENT_ID, SPOTIFY_CLIENT_SECRET, SPOTIFY_REFRESH_TOKEN,
#           SPOTIFY_USER_ID
# Optional: MAX_PLAYLISTS=10 for a quick test run; FETCH_TRACKS=1 for song previews (off by default)
# Packages: httr2, jsonlite, readxl
# Tags come from the Google Sheet's "000" tab (see load_taxonomy below)

library(httr2)
library(jsonlite)
library(readxl)

# ── Config ────────────────────────────────────────────────────────
client_id     <- Sys.getenv("SPOTIFY_CLIENT_ID")
client_secret <- Sys.getenv("SPOTIFY_CLIENT_SECRET")
refresh_token <- Sys.getenv("SPOTIFY_REFRESH_TOKEN")
user_id       <- Sys.getenv("SPOTIFY_USER_ID")
max_test      <- as.integer(Sys.getenv("MAX_PLAYLISTS", "0"))
fetch_tracks  <- Sys.getenv("FETCH_TRACKS", "0") == "1"   # set to "1" to add song previews
n_tracks      <- 5
out_file      <- "playlists/playlists.json"
exclude_names <- c("SCAN TO VIEW")

stopifnot(nzchar(client_id), nzchar(client_secret),
          nzchar(refresh_token), nzchar(user_id))

`%||%` <- function(a, b) if (is.null(a)) b else a

# ── Auth: swap the refresh token for a short-lived access token ───
token <- request("https://accounts.spotify.com/api/token") |>
  req_auth_basic(client_id, client_secret) |>
  req_body_form(grant_type = "refresh_token", refresh_token = refresh_token) |>
  req_perform() |>
  resp_body_json() |>
  (\(x) x$access_token)()

api_get <- function(url, query = list()) {
  request(url) |>
    req_auth_bearer_token(token) |>
    req_url_query(!!!query) |>
    req_retry(
      max_tries = 3,
      after = function(resp) {
        ra <- suppressWarnings(as.numeric(resp_header(resp, "Retry-After")))
        if (!is.na(ra) && ra > 120)
          stop("Spotify rate limit: asked us to wait ", ra,
               " seconds. Stopping; try again later.", call. = FALSE)
        ra
      }
    ) |>
    req_perform() |>
    resp_body_json()
}

# ── 1. Page through your playlists ────────────────────────────────
playlists <- list()
url   <- "https://api.spotify.com/v1/me/playlists"
query <- list(limit = 50)

repeat {
  page <- api_get(url, query)
  playlists <- c(playlists, page$items)
  if (is.null(page$`next`)) break
  url   <- page$`next`
  query <- list()
}
playlists <- Filter(Negate(is.null), playlists)

# keep only playlists you own that are public
playlists <- Filter(function(p) {
  identical(p$owner$id, user_id) && identical(p$public, TRUE)
}, playlists)
message("Found ", length(playlists), " public playlists you own")

if (max_test > 0) playlists <- head(playlists, max_test)

# ── Tags from the workbook's "000" tab ────────────────────────────
# 0-999   -> category from the range table in columns A:B (e.g. 255 -> Decades)
# 1000+   -> genre family (thousands) and subgenre (hundreds) from columns C onward
sheet_id   <- Sys.getenv("TAGS_SHEET_ID", "1vntYGc8vkKWE8zgmITgfVQAOVfrP4YNuiPhruhDJYhY")
local_copy <- "Track_List_II.xlsx"   # fallback copy kept in the repo

load_taxonomy <- function() {
  path <- tempfile(fileext = ".xlsx")
  ok <- tryCatch({
    request(paste0("https://docs.google.com/spreadsheets/d/", sheet_id,
                   "/export?format=xlsx")) |>
      req_perform(path = path)
    identical(readBin(path, "raw", 2), as.raw(c(0x50, 0x4b)))  # real xlsx starts with "PK"
  }, error = function(e) FALSE)

  if (!ok && file.exists(local_copy)) {
    message("Tags: Google download failed, using ", local_copy)
    path <- local_copy
    ok <- TRUE
  }
  if (!ok) {
    message("Tags: workbook unavailable; continuing without tags")
    return(NULL)
  }

  mat <- as.matrix(suppressMessages(
    read_excel(path, sheet = "000", col_names = FALSE, col_types = "text")
  ))

  cats <- list(); fams <- list(); subs <- list()
  for (r in seq_len(nrow(mat))) {
    # columns A:B -> category ranges for 0-999
    a <- trimws(mat[r, 1]); b <- mat[r, 2]
    if (!is.na(a) && !is.na(b) && nzchar(trimws(b))) {
      rng <- NULL
      if (grepl("^[0-9]+\\s*-\\s*[0-9]+$", a)) {
        rng <- as.integer(strsplit(a, "\\s*-\\s*")[[1]])
      } else if (grepl("^[0-9]+(\\.0+)?$", a)) {
        n <- as.integer(as.numeric(a)); rng <- c(n, n + 99L)  # lone 300 = 300-399
      }
      if (!is.null(rng))
        cats[[length(cats) + 1]] <- list(lo = rng[1], hi = rng[2], name = trimws(b))
    }
    # columns C onward -> (number, label) pairs for the genre tree
    if (ncol(mat) >= 4) for (j in seq(3, ncol(mat) - 1, by = 2)) {
      num <- suppressWarnings(as.numeric(mat[r, j])); lab <- mat[r, j + 1]
      if (is.na(num) || is.na(lab) || !nzchar(trimws(lab))) next
      num <- as.integer(num)
      if (num %% 1000 == 0)     fams[[as.character(num %/% 1000)]] <- trimws(lab)
      else if (num %% 100 == 0) subs[[as.character(num %/% 100)]]  <- trimws(lab)
    }
  }
  message("Tags: ", length(cats), " categories, ", length(fams), " genre families, ",
          length(subs), " subgenres loaded")
  list(cats = cats, fams = fams, subs = subs)
}
taxonomy <- load_taxonomy()

tags_for <- function(name) {
  none <- list(kind = NA_character_, group = NA_character_, sub = NA_character_)
  if (is.null(taxonomy)) return(none)
  m <- regmatches(name, regexec("\\[\\s*([0-9 ]+?)\\s*\\]", name))[[1]]
  if (length(m) < 2) return(none)
  n <- suppressWarnings(as.integer(gsub(" ", "", m[2])))
  if (is.na(n)) return(none)

  if (n >= 1000) {
    fam <- taxonomy$fams[[as.character(n %/% 1000)]]
    if (is.null(fam)) return(none)
    sb <- if (n %% 1000 >= 100) taxonomy$subs[[as.character(n %/% 100)]] else NULL
    return(list(kind = "genre", group = fam, sub = sb %||% NA_character_))
  }
  for (cc in taxonomy$cats)
    if (n >= cc$lo && n <= cc$hi)
      return(list(kind = "category", group = cc$name, sub = NA_character_))
  none
}

# ── 2. Preview tracks (tries the newer /items endpoint first) ─────
track_errors <- 0
get_preview <- function(id) {
  Sys.sleep(0.3)  # pace requests
  base <- paste0("https://api.spotify.com/v1/playlists/", id)
  res <- tryCatch(api_get(paste0(base, "/items"), list(limit = n_tracks)),
                  error = function(e) if (grepl("rate limit", conditionMessage(e))) stop(e) else NULL)
  if (is.null(res))
    res <- tryCatch(api_get(paste0(base, "/tracks"), list(limit = n_tracks)),
                    error = function(e) if (grepl("rate limit", conditionMessage(e))) stop(e) else NULL)
  if (is.null(res)) { track_errors <<- track_errors + 1; return(list()) }

  out <- list()
  for (i in res$items) {
    obj <- i$item %||% i$track
    if (is.null(obj) || is.null(obj$name)) next
    out[[length(out) + 1]] <- list(
      title   = obj$name,
      artists = paste(vapply(obj$artists, function(a) a$name, ""), collapse = ", ")
    )
  }
  out
}

records <- list()
for (p in playlists) {
  if (p$name %in% exclude_names) next
  tg <- tags_for(p$name)
  records[[length(records) + 1]] <- list(
    id          = p$id,
    name        = p$name,
    description = p$description %||% "",
    image       = if (length(p$images) > 0) p$images[[1]]$url else NA,
    url         = p$external_urls$spotify,
    kind        = tg$kind,
    group       = tg$group,
    sub         = tg$sub,
    tracks      = if (fetch_tracks) get_preview(p$id) else list()
  )
  if (length(records) %% 100 == 0) message("  ...", length(records), " done")
}

if (track_errors > 0)
  message("Note: track previews failed for ", track_errors,
          " playlists (Spotify may restrict this endpoint). Cards will show without songs.")

# ── 3. Write JSON ─────────────────────────────────────────────────
dir.create(dirname(out_file), showWarnings = FALSE, recursive = TRUE)
write_json(records, out_file, auto_unbox = TRUE, pretty = TRUE, na = "null")
message("Wrote ", length(records), " playlists to ", out_file)
