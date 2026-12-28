# fetch_playlists.R
# Pulls your public Spotify playlists and writes playlists/playlists.json
# Env vars: SPOTIFY_CLIENT_ID, SPOTIFY_CLIENT_SECRET, SPOTIFY_REFRESH_TOKEN,
#           SPOTIFY_USER_ID
# Optional: MAX_PLAYLISTS=10 for a quick test run; FETCH_TRACKS=1 for song previews (off by default)
# Packages: httr2, jsonlite

library(httr2)
library(jsonlite)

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
  records[[length(records) + 1]] <- list(
    id          = p$id,
    name        = p$name,
    description = p$description %||% "",
    image       = if (length(p$images) > 0) p$images[[1]]$url else NA,
    url         = p$external_urls$spotify,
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
