# =============================================================================
# christmas_my_artists.R
#
# Goal: one long playlist, "Christmas × My artists", with EVERY Christmas song
# by the artists in your playlists (Everything everything Part 1/2 and the
# Christmas edition), whatever the genre, except songs you already have.
# Each run adds the songs it found, so the playlist keeps growing until all
# of them are in it.
#
# Each run:
#   1. Your music (free): the artists in Everything everything (from the
#      new-releases script's saved copies) and in your Christmas edition, and
#      the songs you already have (left out).
#   2. LAST.FM (free): each artist's top songs, keeping those with a
#      Christmas word or song title in the title (CHRISTMAS_WORDS). Each
#      artist is looked up once (again after RECHECK_ARTIST_DAYS), and the
#      songs found are saved in christmas/state/my_artists_candidates.csv.
#      The first run looks up all ~5,300 artists (about 45-60 minutes);
#      later runs only new artists, so they take a few minutes.
#   3. SPOTIFY (max 50 requests per run): one search per song, artists you
#      have more songs by first. Every result is saved in searches.csv
#      (shared with the other Christmas scripts), so nothing is searched twice.
#   4. SPOTIFY: create the playlist (first run) and add the songs found
#      this run (1 request per 100 songs).
# Run it again on later days until the log says "All songs are in the
# playlist". New artists you add later are picked up by the next run.
#
# Started by hand from the Actions tab ("Christmas: My artists"). No weekday
# block; run it after the daily run (~11:00).
#
# Needs: SPOTIFY_CLIENT_ID, SPOTIFY_CLIENT_SECRET, SPOTIFY_REFRESH_TOKEN and
# LASTFM_API_KEY (the same secrets as the other Christmas scripts).
# =============================================================================

# Load the packages, without their start-up messages.
#   httr2 - web requests to Last.fm and Spotify
#   dplyr - filtering and combining tables
#   purrr - map() for working with lists from the APIs
#   tibble - the table format used throughout
suppressPackageStartupMessages({
  library(httr2)
  library(dplyr)
  library(purrr)
  library(tibble)
})

# ---- Settings ---------------------------------------------------------------

# The playlist this script makes and keeps adding to.
PLAYLIST_NAME <- "Christmas × My artists"

# Your playlists (exact names, as in Spotify). Their artists are "your
# artists"; their songs are left out.
CHRISTMAS_PLAYLIST <- "Everything everything - Christmas edition"
MAIN_PLAYLISTS     <- c("Everything everything - Part 1", "Everything everything - Part 2")

# How many top songs per artist are looked through for Christmas songs, and
# after how many days an artist is looked up on Last.fm again (to catch new
# Christmas songs next year).
TOP_TRACKS_PER_ARTIST <- 500
RECHECK_ARTIST_DAYS   <- 300

# A song counts as a Christmas song if its title contains one of these
# (lowercase; whole words or phrases). Same list as christmas_my_taste.R.
CHRISTMAS_WORDS <- c("christmas", "xmas", "x-mas", "santa", "jingle", "mistletoe",
                     "noel", "sleigh", "reindeer", "rudolph", "frosty", "nativity",
                     "bethlehem", "silent night", "holy night", "little drummer",
                     "let it snow", "winter wonderland", "joy to the world",
                     "away in a manger", "hark the herald", "o come all ye",
                     "o little town", "deck the hall", "go tell it on the mountain",
                     "mary did you know", "feliz navidad", "carol of the bells",
                     "happy holidays", "the holidays", "holiday season",
                     "baby it's cold outside", "auld lang syne")

MAX_SPOTIFY_REQUESTS <- 50     # per run; keeps the day's total below the quota
RETRY_AFTER_DAYS     <- 365    # songs not found on Spotify are searched again after this
PLAYLIST_PUBLIC      <- FALSE  # the playlist is private
STATE_DIR            <- "christmas/state"

# Base addresses of the two APIs.
LASTFM <- "https://ws.audioscrobbler.com/2.0/"
SP     <- "https://api.spotify.com/v1"

# Log this run in state/spotify_request_log.csv when it ends (shared helper).
source("spotify_log.R")
spotify_log_start("christmas-my-artists", function() SPOTIFY_USED)

# ---- Helpers and state files --------------------------------------------------

# "a %||% b" returns a, unless a is missing (NULL or empty), then it returns b.
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# The same song keys as the other Christmas scripts, so they share their
# search results:
#   norm_key()  - loose key: title without brackets/" - ..." endings and
#                 punctuation, plus the main artist (lowercase)
#   exact_key() - strict key: exact title and full artist list (lowercase),
#                 used for "songs you already have"
clean_title <- function(x) {
  x <- tolower(x)
  x <- gsub("\\s*[\\(\\[][^\\)\\]]*[\\)\\]]", "", x)
  x <- sub("\\s+-\\s+.*$", "", x)
  trimws(gsub("[^[:alnum:] ]", "", x))
}
main_artist <- function(x) trimws(tolower(sub(",.*$", "", x)))
norm_key    <- function(title, artist) paste(clean_title(title), main_artist(artist), sep = "|")
exact_key   <- function(title, artists) paste(tolower(trimws(title)), tolower(trimws(artists)), sep = "|")

# is_christmas(): TRUE for titles containing a Christmas word or phrase
# (whole words only, so "Santana" or "Noelle" don't count).
xmas_pattern <- paste0("\\b(", paste(gsub("([.'-])", "\\\\\\1", CHRISTMAS_WORDS), collapse = "|"), ")\\b")
is_christmas <- function(title) grepl(xmas_pattern, tolower(title), perl = TRUE)

# The state folder (shared with the other Christmas scripts) and its files:
#   searches.csv          - every Spotify search done (shared)
#   christmas_known.csv   - the saved copy of your Christmas edition (shared)
#   my_artists_checked.csv - NEW: which artists were looked up on Last.fm,
#                           when, and how many Christmas songs they had
#   my_artists_candidates.csv - NEW: every Christmas song found by your
#                           artists (kept across runs and years)
#   my_artists_picks.csv  - NEW: the songs found on Spotify for the
#                           playlist, and when each was added
#   my_artists_playlist.csv - NEW: the playlist's Spotify ID
dir.create(STATE_DIR, recursive = TRUE, showWarnings = FALSE)
state_path <- function(f) file.path(STATE_DIR, f)
read_state <- function(f, cols) {
  if (!file.exists(state_path(f))) {
    return(as_tibble(setNames(rep(list(character()), length(cols)), cols)))
  }
  df <- as_tibble(read.csv(state_path(f), colClasses = "character", na.strings = "",
                           encoding = "UTF-8"))
  for (c in setdiff(cols, names(df))) df[[c]] <- NA_character_
  df[cols]
}
write_state <- function(df, f) {
  write.csv(df, state_path(f), row.names = FALSE, na = "", fileEncoding = "UTF-8")
}

SEARCHES   <- read_state("searches.csv", c("key", "title", "artist", "uri", "searched_on"))
XMAS_KNOWN <- read_state("christmas_known.csv", c("uri", "key", "exact", "snapshot"))
CHECKED    <- read_state("my_artists_checked.csv", c("artist", "checked_on", "n_found"))
CANDS      <- read_state("my_artists_candidates.csv", c("key", "title", "artist", "found_on"))
PICKS      <- read_state("my_artists_picks.csv", c("key", "uri", "title", "artist", "added_on"))
MADE       <- read_state("my_artists_playlist.csv", c("name", "playlist_id", "n_songs", "made_on"))

# save_all(): write the files this script changes.
save_all <- function() {
  write_state(SEARCHES, "searches.csv")
  write_state(XMAS_KNOWN, "christmas_known.csv")
  write_state(CHECKED, "my_artists_checked.csv")
  write_state(CANDS, "my_artists_candidates.csv")
  write_state(PICKS, "my_artists_picks.csv")
  write_state(MADE, "my_artists_playlist.csv")
}

# ---- Last.fm ------------------------------------------------------------------

# Read the Last.fm key and stop with a clear message if it's missing.
LASTFM_KEY <- Sys.getenv("LASTFM_API_KEY")
if (LASTFM_KEY == "") stop("Set LASTFM_API_KEY (a GitHub secret).", call. = FALSE)

# lfm(): one Last.fm request: waits 0.25 s, retries up to 3 times on
# temporary errors, returns NULL if Last.fm has no data.
lfm <- function(method, ...) {
  for (attempt in 1:3) {
    Sys.sleep(0.25)
    resp <- tryCatch(
      request(LASTFM) |>
        req_url_query(method = method, api_key = LASTFM_KEY, format = "json", ...) |>
        req_error(is_error = function(r) FALSE) |>
        req_perform(),
      error = function(e) NULL)
    if (!is.null(resp) && resp_status(resp) == 200) {
      body <- resp_body_json(resp)
      if (is.null(body$error)) return(body)
      if (!body$error %in% c(8, 11, 16, 29)) return(NULL)
    }
    Sys.sleep(5)
  }
  NULL
}

# christmas_songs(): an artist's Christmas songs from their top songs on
# Last.fm (one request), as a table of title and artist.
christmas_songs <- function(artist) {
  tr <- lfm("artist.gettoptracks", artist = artist, limit = TOP_TRACKS_PER_ARTIST,
            autocorrect = 1)$toptracks$track %||% list()
  tibble(title  = map_chr(tr, function(t) t$name %||% ""),
         artist = map_chr(tr, function(t) t$artist$name %||% artist)) |>
    filter(nzchar(title), is_christmas(title))
}

# ---- Spotify ------------------------------------------------------------------

# Log in to Spotify without a browser (refresh token + app ID and secret).
get_access_token <- function() {
  id      <- Sys.getenv("SPOTIFY_CLIENT_ID")
  secret  <- Sys.getenv("SPOTIFY_CLIENT_SECRET")
  refresh <- Sys.getenv("SPOTIFY_REFRESH_TOKEN")
  if (any(c(id, secret, refresh) == "")) {
    stop("Set SPOTIFY_CLIENT_ID, SPOTIFY_CLIENT_SECRET and SPOTIFY_REFRESH_TOKEN.", call. = FALSE)
  }
  resp <- request("https://accounts.spotify.com/api/token") |>
    req_auth_basic(id, secret) |>
    req_body_form(grant_type = "refresh_token", refresh_token = refresh) |>
    req_perform()
  resp_body_json(resp)$access_token
}

# SPOTIFY_USED counts this run's requests; budget_left() is what remains.
SPOTIFY_USED <- 0
budget_left  <- function() MAX_SPOTIFY_REQUESTS - SPOTIFY_USED

# sp(): the one place where Spotify requests are made, as in
# christmas_genres.R: refuses when the budget is used up, waits 0.5 s, and
# stops the run (saving first) on "too many requests" (429).
sp <- function(path, method = "GET", query = list(), body = NULL) {
  if (budget_left() <= 0) return(NULL)
  SPOTIFY_USED <<- SPOTIFY_USED + 1
  Sys.sleep(0.5)
  url <- if (startsWith(path, "http")) path else paste0(SP, path)
  req <- request(url) |>
    req_auth_bearer_token(TOKEN) |>
    req_method(method) |>
    req_error(is_error = function(r) FALSE)
  if (length(query) > 0) req <- req_url_query(req, !!!query)
  if (!is.null(body)) req <- req_body_json(req, body)
  resp <- req_perform(req)
  if (resp_status(resp) == 429) {
    spotify_log_429(resp_header(resp, "Retry-After"))
    save_all()
    stop("Spotify said 'too many requests'. Progress is saved; try again on another day.",
         call. = FALSE)
  }
  resp
}

# sp_ok(): stop with Spotify's error message if a request failed.
sp_ok <- function(resp) {
  if (resp_status(resp) >= 400) {
    stop("Spotify error ", resp_status(resp), ": ", resp_body_string(resp), call. = FALSE)
  }
  resp_body_json(resp)
}

# sp_all(): follow "next" links to get every item of a list; NULL if the
# budget runs out, so a half-read list is never used.
sp_all <- function(path, query = list(limit = 50)) {
  items <- list()
  url <- path
  while (!is.null(url)) {
    resp <- sp(url, query = if (identical(url, path)) query else list())
    if (is.null(resp)) return(NULL)
    page  <- sp_ok(resp)
    items <- c(items, page$items %||% list())
    url   <- page[["next"]]
  }
  items
}

# create_playlist() and add_songs(): as in christmas_genres.R (new address
# first, the old one if Spotify doesn't know it).
create_playlist <- function(body) {
  resp <- sp("/me/playlists", method = "POST", body = body)
  if (resp_status(resp) %in% c(404, 405)) {
    me   <- sp_ok(sp("/me"))
    resp <- sp(sprintf("/users/%s/playlists", me$id), method = "POST", body = body)
  }
  sp_ok(resp)$id
}
add_songs <- function(pid, uris) {
  resp <- sp(sprintf("/playlists/%s/items", pid), method = "POST", body = list(uris = I(uris)))
  if (resp_status(resp) %in% c(404, 405)) {
    resp <- sp(sprintf("/playlists/%s/tracks", pid), method = "POST", body = list(uris = I(uris)))
  }
  sp_ok(resp)
}

# find_on_spotify(): one search, keeping the first result whose artists
# include the Last.fm artist; saved in searches.csv. Returns the ID, NA if
# not found, or NULL if the budget is used up.
find_on_spotify <- function(title, artist, key) {
  q <- sprintf('track:"%s" artist:"%s"', gsub('"', "", title), gsub('"', "", artist))
  resp <- sp("/search", query = list(q = q, type = "track", limit = 5))
  if (is.null(resp)) return(NULL)
  items <- sp_ok(resp)$tracks$items %||% list()
  hit <- detect(items, function(t) {
    tolower(artist) %in% tolower(map_chr(t$artists, function(a) a$name %||% ""))
  })
  uri <- if (is.null(hit)) NA_character_ else hit$uri
  SEARCHES <<- bind_rows(SEARCHES, tibble(key = key, title = title, artist = artist,
                                          uri = uri, searched_on = as.character(Sys.Date())))
  uri
}


# ---- 1. Your music --------------------------------------------------------------
message("== 1. Your music")

# Everything everything Part 1/2 from the new-releases script's saved copies
# (free): the songs you have, and your artists with how many of your songs
# each is on (main or featured).
meta <- read.csv("state/playlists_meta.csv", colClasses = "character")
main <- map_dfr(meta$playlist_id[meta$name %in% MAIN_PLAYLISTS], function(id) {
  read.csv(sprintf("state/playlist_%s.csv", id), colClasses = "character", encoding = "UTF-8")
})
known_exact <- exact_key(main$title, main$artists)
known_uris  <- main$uri
my_artists <- tibble(artist = unlist(strsplit(main$artist_names[!is.na(main$artist_names)],
                                              "|", fixed = TRUE))) |>
  filter(nzchar(artist)) |>
  count(artist, name = "your_songs")

# Your Christmas edition: read from Spotify only if it changed (a few
# requests), as in the other Christmas scripts. Its artists count as yours too.
TOKEN <- get_access_token()
my_pl <- sp_all("/me/playlists")
if (is.null(my_pl)) stop("Spotify budget used up while reading your playlists.", call. = FALSE)
xmas <- detect(my_pl, function(p) identical(p$name, CHRISTMAS_PLAYLIST))
xmas_artists <- character()
if (!is.null(xmas)) {
  items <- sp_all(sprintf("/playlists/%s/items", xmas$id))
  if (!is.null(items)) {
    tracks <- keep(compact(map(items, function(it) it$item %||% it$track)), function(t) !is.null(t$uri))
    xmas_artists <- unlist(map(tracks, function(t) map_chr(t$artists, function(a) a$name %||% "")))
    XMAS_KNOWN <- tibble(
      uri      = map_chr(tracks, "uri"),
      key      = norm_key(map_chr(tracks, function(t) t$name %||% ""),
                          map_chr(tracks, function(t) t$artists[[1]]$name %||% "")),
      exact    = exact_key(map_chr(tracks, function(t) t$name %||% ""),
                           map_chr(tracks, function(t) paste(map_chr(t$artists, function(a) a$name %||% ""),
                                                              collapse = ", "))),
      snapshot = xmas$snapshot_id %||% NA_character_
    )
  }
}
known_exact <- unique(c(known_exact, XMAS_KNOWN$exact))
known_uris  <- unique(c(known_uris, XMAS_KNOWN$uri))

# Add the Christmas edition's artists (counted as 1 song if not in Part 1/2).
xmas_only <- setdiff(unique(xmas_artists[nzchar(xmas_artists)]), my_artists$artist)
my_artists <- bind_rows(my_artists, tibble(artist = xmas_only, your_songs = 1L)) |>
  arrange(desc(your_songs))
message(nrow(my_artists), " artists in your playlists; ", length(known_exact),
        " songs you already have will be left out.")
save_all()

# ---- 2. Last.fm: Christmas songs by your artists --------------------------------
message("== 2. Looking for Christmas songs by your artists on Last.fm")

# Artists not looked up yet, or not for RECHECK_ARTIST_DAYS days. Progress
# is saved every 200 artists, so a stopped run loses little.
last <- as.Date(CHECKED$checked_on[match(my_artists$artist, CHECKED$artist)])
due  <- my_artists$artist[is.na(last) | last <= Sys.Date() - RECHECK_ARTIST_DAYS]
message(length(due), " artist(s) to look up (about ", ceiling(length(due) * 0.6 / 60), " minutes).")
for (i in seq_along(due)) {
  songs <- christmas_songs(due[i])
  if (nrow(songs) > 0) {
    new_c <- songs |>
      mutate(key = norm_key(title, artist)) |>
      filter(!key %in% CANDS$key) |>
      distinct(key, .keep_all = TRUE) |>
      transmute(key, title, artist, found_on = as.character(Sys.Date()))
    CANDS <- bind_rows(CANDS, new_c)
  }
  CHECKED <- bind_rows(CHECKED[CHECKED$artist != due[i], ],
                       tibble(artist = due[i], checked_on = as.character(Sys.Date()),
                              n_found = as.character(nrow(songs))))
  if (i %% 200 == 0) {
    save_all()
    message("  looked up ", i, " of ", length(due))
  }
}
save_all()

# The songs to search, in order: artists you have more songs by first;
# without songs you already have and songs already in the playlist.
cand <- CANDS |>
  mutate(your_songs = my_artists$your_songs[match(tolower(artist), tolower(my_artists$artist))]) |>
  filter(!exact_key(title, artist) %in% known_exact, !key %in% PICKS$key) |>
  arrange(desc(coalesce(your_songs, 0L)))
message(nrow(CANDS), " Christmas songs by your artists found so far; ",
        nrow(cand), " not in the playlist yet.")

# ---- 3. Spotify: find the songs -----------------------------------------------
message("== 3. Finding the songs on Spotify (budget: ", budget_left(), " requests)")

# Search in order while the budget lasts, keeping 3 requests for the
# playlist. Songs searched before cost nothing; a song not found is searched
# again after RETRY_AFTER_DAYS.
for (i in seq_len(nrow(cand))) {
  key   <- cand$key[i]
  prev  <- which(SEARCHES$key == key)
  uri   <- SEARCHES$uri[prev][1]
  stale <- length(prev) > 0 && is.na(uri) &&
    isTRUE(as.Date(SEARCHES$searched_on[prev[1]]) <= Sys.Date() - RETRY_AFTER_DAYS)
  if (length(prev) == 0 || stale) {
    if (budget_left() <= 3) break
    if (stale) SEARCHES <- SEARCHES[-prev, ]
    uri <- find_on_spotify(cand$title[i], cand$artist[i], key)
  }
  if (is.null(uri) || is.na(uri) || uri %in% known_uris || uri %in% PICKS$uri) next
  PICKS <- bind_rows(PICKS, tibble(key = key, uri = uri, title = cand$title[i],
                                   artist = cand$artist[i], added_on = NA_character_))
}
save_all()

# ---- 4. Spotify: add the new songs to the playlist ------------------------------
message("== 4. Adding the songs")

# Create the playlist the first time, then add the songs found (100 per
# request). The playlist grows with every run.
new <- which(is.na(PICKS$added_on))
if (length(new) > 0 && budget_left() >= 1 + ceiling(length(new) / 100)) {
  pid <- MADE$playlist_id[1]
  if (is.na(pid)) {
    pid <- create_playlist(list(name = PLAYLIST_NAME, public = PLAYLIST_PUBLIC,
                                description = "Christmas songs by the artists in your playlists."))
    MADE <- tibble(name = PLAYLIST_NAME, playlist_id = pid, n_songs = "0",
                   made_on = as.character(Sys.Date()))
    message("Made '", PLAYLIST_NAME, "'.")
  }
  for (rows in split(new, ceiling(seq_along(new) / 100))) {
    add_songs(pid, PICKS$uri[rows])
    PICKS$added_on[rows] <- as.character(Sys.Date())
  }
  MADE$n_songs <- as.character(sum(!is.na(PICKS$added_on)))
  message("Added ", length(new), " song(s); the playlist now has ", MADE$n_songs, ".")
} else if (length(new) > 0) {
  message("No requests left to add the ", length(new), " song(s) found; they are added next run.")
} else {
  message("No new songs to add this run.")
}

# ---- Summary --------------------------------------------------------------------
save_all()
left <- sum(!cand$key %in% c(SEARCHES$key, PICKS$key))
message(sprintf("Spotify requests used this run: %d of %d.", SPOTIFY_USED, MAX_SPOTIFY_REQUESTS))
if (left > 0) {
  message(left, " song(s) still to search; run again on another day.")
} else {
  message("All songs are in the playlist (until you add new artists).")
}
spotify_log_done()
