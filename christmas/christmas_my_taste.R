# =============================================================================
# christmas_my_taste.R
#
# Goal: a second Country Christmas playlist, "Christmas × Country (my taste)",
# with songs picked to fit YOUR music instead of the genre's most popular
# Christmas songs. The first playlist ("Christmas × Country") is not touched.
# Since 15 Dec 2026 your OWN artists are left out here (Linn): their
# Christmas songs go in "Christmas × My artists" (christmas_my_artists.R),
# so this playlist is for artists you don't have yet.
#
# Order in which songs are picked (the first 35 found on Spotify are used):
#   1. "your artist"    - Christmas songs by the country artists you already
#                         have. Off since 15 Dec 2026 (INCLUDE_OWN_ARTISTS).
#   2. "similar artist" - Christmas songs by country artists that Last.fm calls
#                         similar to your country artists (artists similar to
#                         more of yours come first).
#   3. "country tag"    - songs listeners tagged "country christmas" or
#                         "christmas country" (already collected by
#                         christmas_genres.R in christmas/state/candidates.csv).
#   4. "artist genre"   - the old filler: popular Christmas songs whose ARTIST
#                         is tagged country. Off by default (USE_FILLER).
# Left out: songs you already have (exact title and artists, or the same
# Spotify song), every song in the first Country playlist, every song in
# "Christmas × My artists", and (with INCLUDE_OWN_ARTISTS off) every song
# whose main artist is in your playlists.
#
# How it finds things (all on Last.fm, free; no Spotify requests):
#   - Your artists' tags: one Last.fm request per artist in Everything
#     everything, saved in christmas/state/artist_tags.csv (shared with
#     christmas_genres.R), so only the first run is slow (~30-40 minutes).
#   - An artist's Christmas songs: their top songs on Last.fm whose title
#     contains a Christmas word or a known Christmas song title
#     (CHRISTMAS_WORDS below).
# Spotify (max 50 requests per run): reading your playlist list and, if it
# changed, your Christmas edition (a few), one search per song, and 2 to make
# the playlist. If 35 songs aren't found within one run, the next run
# continues; the playlist is made once it has 35 songs (or every candidate
# has been searched and it has at least MIN_SONGS).
#
# Started by hand from the Actions tab ("Christmas: Country my taste").
# Runs on any day (no weekday block since 10 Dec 2026); run it after the
# daily run (~11:00).
#
# Needs: SPOTIFY_CLIENT_ID, SPOTIFY_CLIENT_SECRET, SPOTIFY_REFRESH_TOKEN and
# LASTFM_API_KEY (the same secrets as christmas_genres.R).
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

# The new playlist, and the genre of the first playlist (its songs are left
# out, and its "country christmas" candidates are reused).
PLAYLIST_NAME <- "Christmas × Country (my taste)"
OLD_GENRE     <- "Country"

# Your playlists (exact names, as in Spotify).
CHRISTMAS_PLAYLIST <- "Everything everything - Christmas edition"
MAIN_PLAYLISTS     <- c("Everything everything - Part 1", "Everything everything - Part 2")

# Last.fm tags that make an artist "country" (lowercase), and how strongly
# (0-100) an artist must be tagged, the same as in christmas_genres.R.
COUNTRY_TAGS   <- c("country", "alt-country", "americana", "country pop",
                    "modern country", "outlaw country", "red dirt", "texas country",
                    "country rock", "country folk")
MIN_ARTIST_TAG <- 20

# How many top songs per artist are looked through for Christmas songs, and
# how many similar artists are used (those similar to most of yours first).
TOP_TRACKS_PER_ARTIST <- 500
SIMILAR_PER_ARTIST    <- 20   # Last.fm similar artists asked per artist of yours
MAX_SIMILAR_ARTISTS   <- 80   # similar country artists used in total

# The old filler (popular Christmas songs by country-tagged artists, whatever
# the song sounds like). Off (Linn, 9 Dec 2026). TRUE = use it at the very
# end, only if the other groups don't give enough songs.
USE_FILLER <- FALSE

# Your own artists' Christmas songs (group 1). Off (Linn, 15 Dec 2026): they
# are in "Christmas × My artists" instead. TRUE = put them first again.
INCLUDE_OWN_ARTISTS <- FALSE

# A song counts as a Christmas song if its title contains one of these
# (lowercase; whole words or phrases). Add more if you notice songs missing.
CHRISTMAS_WORDS <- c("christmas", "xmas", "x-mas", "santa", "jingle", "mistletoe",
                     "noel", "sleigh", "reindeer", "rudolph", "frosty", "nativity",
                     "bethlehem", "silent night", "holy night", "little drummer",
                     "let it snow", "winter wonderland", "joy to the world",
                     "away in a manger", "hark the herald", "o come all ye",
                     "o little town", "deck the hall", "go tell it on the mountain",
                     "mary did you know", "feliz navidad", "carol of the bells",
                     "happy holidays", "the holidays", "holiday season",
                     "baby it's cold outside", "auld lang syne")

SONGS_PER_PLAYLIST   <- 35     # songs in the playlist
MIN_SONGS            <- 10     # made anyway with this many, if every candidate was searched
MAX_SPOTIFY_REQUESTS <- 50     # per run; keeps the day's total below the quota
RETRY_AFTER_DAYS     <- 365    # songs not found on Spotify are searched again after this
PLAYLIST_PUBLIC      <- FALSE  # the playlist is private
STATE_DIR            <- "christmas/state"

# Base addresses of the two APIs.
LASTFM <- "https://ws.audioscrobbler.com/2.0/"
SP     <- "https://api.spotify.com/v1"

# Log this run in state/spotify_request_log.csv when it ends (shared helper).
source("spotify_log.R")
spotify_log_start("christmas-my-taste", function() SPOTIFY_USED)

# ---- Helpers and state files --------------------------------------------------

# "a %||% b" returns a, unless a is missing (NULL or empty), then it returns b.
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# The same song keys as christmas_genres.R, so the two scripts share their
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

# The state folder (shared with christmas_genres.R) and the files used:
#   searches.csv       - every Spotify search done (shared: no song is searched twice)
#   artist_tags.csv    - Last.fm tags per artist (shared cache)
#   christmas_known.csv - the saved copy of your Christmas edition (shared)
#   candidates.csv     - read only: the first Country playlist's candidates
#   picks.csv          - read only: the songs in the first Country playlist
#   my_taste_picks.csv - NEW: the songs chosen for this playlist, why, and
#                        when they were added (empty = not added yet)
#   my_taste_playlist.csv - NEW: this playlist's Spotify ID, songs, date
#   my_taste_artists.csv  - NEW: your country artists and the similar ones,
#                        with their scores, so you can see who was used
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
ART_TAGS   <- read_state("artist_tags.csv", c("artist", "tags"))
XMAS_KNOWN <- read_state("christmas_known.csv", c("uri", "key", "exact", "snapshot"))
CANDS      <- read_state("candidates.csv", c("genre", "key", "title", "artist", "source", "first_seen"))
OLD_PICKS  <- read_state("picks.csv", c("genre", "key", "uri", "title", "artist", "source", "added_on"))
MY_ART_PICKS <- read_state("my_artists_picks.csv", c("key", "uri", "title", "artist", "added_on"))
PICKS      <- read_state("my_taste_picks.csv", c("key", "uri", "title", "artist", "source", "added_on"))
MADE       <- read_state("my_taste_playlist.csv", c("name", "playlist_id", "n_songs", "made_on"))

# save_all(): write the files this script changes.
save_all <- function() {
  write_state(SEARCHES, "searches.csv")
  write_state(ART_TAGS, "artist_tags.csv")
  write_state(XMAS_KNOWN, "christmas_known.csv")
  write_state(PICKS, "my_taste_picks.csv")
  write_state(MADE, "my_taste_playlist.csv")
}

# ---- Last.fm ------------------------------------------------------------------

# Read the Last.fm key and stop with a clear message if it's missing.
LASTFM_KEY <- Sys.getenv("LASTFM_API_KEY")
if (LASTFM_KEY == "") stop("Set LASTFM_API_KEY (a GitHub secret).", call. = FALSE)

# lfm(): one Last.fm request, as in christmas_genres.R: waits 0.25 s, retries
# up to 3 times on temporary errors, returns NULL if Last.fm has no data.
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

# artist_tags(): an artist's strong Last.fm tags (lowercase), cached in
# artist_tags.csv so each artist is asked only once (shared with
# christmas_genres.R, which uses the same rule).
artist_tags <- function(artist) {
  hit <- ART_TAGS$tags[ART_TAGS$artist == artist]
  if (length(hit) > 0) return(strsplit(hit[1] %||% "", "|", fixed = TRUE)[[1]])
  tg <- lfm("artist.gettoptags", artist = artist)$toptags$tag %||% list()
  tags <- tolower(map_chr(keep(tg, function(t) as.numeric(t$count %||% 0) >= MIN_ARTIST_TAG),
                          function(t) t$name %||% ""))
  ART_TAGS <<- bind_rows(ART_TAGS, tibble(artist = artist, tags = paste(tags, collapse = "|")))
  tags
}
is_country <- function(artist) any(artist_tags(artist) %in% COUNTRY_TAGS)

# christmas_songs(): an artist's Christmas songs from their top songs on
# Last.fm (one request), as a table of title and artist.
christmas_songs <- function(artist) {
  tr <- lfm("artist.gettoptracks", artist = artist, limit = TOP_TRACKS_PER_ARTIST,
            autocorrect = 1)$toptracks$track %||% list()
  tibble(title  = map_chr(tr, function(t) t$name %||% ""),
         artist = map_chr(tr, function(t) t$artist$name %||% artist)) |>
    filter(nzchar(title), is_christmas(title))
}

# similar_artists(): Last.fm's similar artists for one artist (names only).
similar_artists <- function(artist) {
  sa <- lfm("artist.getsimilar", artist = artist, limit = SIMILAR_PER_ARTIST,
            autocorrect = 1)$similarartists$artist %||% list()
  map_chr(sa, function(a) a$name %||% "")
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

# ---- 1. Your music: songs you have and your country artists -------------------
message("== 1. Your music")

# Everything everything Part 1/2 from the new-releases script's saved copies
# (free). Songs you have are left out later.
meta <- read.csv("state/playlists_meta.csv", colClasses = "character")
main <- map_dfr(meta$playlist_id[meta$name %in% MAIN_PLAYLISTS], function(id) {
  read.csv(sprintf("state/playlist_%s.csv", id), colClasses = "character", encoding = "UTF-8")
})
known_exact <- exact_key(main$title, main$artists)
known_uris  <- main$uri

# Your artists, with how many of your songs each is on (main or featured).
# More songs = you like them more, so their Christmas songs come first.
my_artists <- tibble(artist = unlist(strsplit(main$artist_names[!is.na(main$artist_names)],
                                              "|", fixed = TRUE))) |>
  filter(nzchar(artist)) |>
  count(artist, name = "your_songs") |>
  arrange(desc(your_songs))
message(nrow(my_artists), " artists in Everything everything.")

# Which of them are country (Last.fm tags; slow only the first time, then
# cached). Progress is saved every 250 artists.
n_new <- sum(!my_artists$artist %in% ART_TAGS$artist)
message("Looking up Last.fm tags for ", n_new, " artist(s) not seen before (about ",
        ceiling(n_new * 0.3 / 60), " minutes).")
my_artists$country <- FALSE
for (i in seq_len(nrow(my_artists))) {
  my_artists$country[i] <- is_country(my_artists$artist[i])
  if (i %% 250 == 0) save_all()
}
my_country <- my_artists |> filter(country)
message(nrow(my_country), " of your artists are tagged country.")
save_all()

# ---- 2. Last.fm: the candidate songs, in order --------------------------------
message("== 2. Collecting candidates from Last.fm")

# 2a. Christmas songs by your country artists (most songs in your library first).
yours <- if (INCLUDE_OWN_ARTISTS) map_dfr(my_country$artist, christmas_songs) else tibble(title = character(), artist = character())
yours <- yours |> mutate(source = rep("your artist", nrow(yours)))
if (INCLUDE_OWN_ARTISTS) message(nrow(yours), " Christmas songs by your country artists.")

# 2b. Similar country artists: ask Last.fm for artists similar to each of
# your country artists, keep those you don't have yet that are tagged
# country, and rank them by how many of your artists they are similar to.
sim <- map_dfr(my_country$artist, function(a) tibble(similar = similar_artists(a), to = a)) |>
  filter(nzchar(similar), !similar %in% my_artists$artist) |>
  count(similar, name = "similar_to_yours") |>
  arrange(desc(similar_to_yours))
sim <- sim[map_lgl(sim$similar, is_country), ] |> head(MAX_SIMILAR_ARTISTS)
similar <- map_dfr(sim$similar, christmas_songs) |>
  mutate(source = "similar artist")
message(nrow(sim), " similar country artists; ", nrow(similar), " Christmas songs by them.")
save_all()

# 2c. Songs tagged "country christmas" / "christmas country", and the old
# filler, both from christmas_genres.R's saved candidates for Country.
old_c  <- CANDS |> filter(genre == OLD_GENRE)
tagged <- old_c |> filter(source == "combined tag") |> select(title, artist, source) |>
  mutate(source = "country tag")
filler <- old_c |> filter(source == "artist genre") |> select(title, artist, source)
if (!USE_FILLER) filler <- filler[0, ]

# 2d. All candidates in that order, one per song, without songs you have and
# without anything in the first Country playlist.
old_keys <- c(OLD_PICKS$key[OLD_PICKS$genre == OLD_GENRE], MY_ART_PICKS$key)
old_uris <- c(OLD_PICKS$uri[OLD_PICKS$genre == OLD_GENRE], MY_ART_PICKS$uri)
mine     <- tolower(my_artists$artist)
cand <- bind_rows(yours, similar, tagged, filler) |>
  mutate(key = norm_key(title, artist)) |>
  filter(nzchar(key), !exact_key(title, artist) %in% known_exact, !key %in% old_keys,
         INCLUDE_OWN_ARTISTS | !main_artist(artist) %in% mine) |>
  distinct(key, .keep_all = TRUE)
message(nrow(cand), " candidates in total: ",
        paste(sprintf("%d %s", as.integer(table(cand$source)[unique(cand$source)]), unique(cand$source)),
              collapse = ", "), ".")

# Save who was used, so you can see why songs were picked.
write_state(bind_rows(
  my_country |> transmute(artist, kind = "your artist", score = as.character(your_songs)),
  sim |> transmute(artist = similar, kind = "similar artist", score = as.character(similar_to_yours))
), "my_taste_artists.csv")

# ---- 3. Spotify: your Christmas edition and the searches ----------------------
TOKEN <- get_access_token()
message("== 3. Finding the songs on Spotify (budget: ", budget_left(), " requests)")

# Your Christmas edition: read again only if it changed (same as
# christmas_genres.R), so songs you have there are left out too.
my_pl <- sp_all("/me/playlists")
if (is.null(my_pl)) stop("Spotify budget used up while reading your playlists.", call. = FALSE)
xmas <- detect(my_pl, function(p) identical(p$name, CHRISTMAS_PLAYLIST))
if (!is.null(xmas) && (nrow(XMAS_KNOWN) == 0 || !identical(XMAS_KNOWN$snapshot[1], xmas$snapshot_id))) {
  items <- sp_all(sprintf("/playlists/%s/items", xmas$id))
  if (!is.null(items)) {
    tracks <- keep(compact(map(items, function(it) it$item %||% it$track)), function(t) !is.null(t$uri))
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
known_uris <- unique(c(known_uris, XMAS_KNOWN$uri, old_uris))
cand <- cand |> filter(!exact_key(title, artist) %in% XMAS_KNOWN$exact)

# Search the candidates in order until there are SONGS_PER_PLAYLIST songs.
# Songs searched before (by either Christmas script) cost nothing; a song not
# found is searched again after RETRY_AFTER_DAYS. 4 requests are kept for
# making the playlist.
for (i in seq_len(nrow(cand))) {
  if (nrow(PICKS) >= SONGS_PER_PLAYLIST) break
  key <- cand$key[i]
  if (key %in% PICKS$key) next
  prev  <- which(SEARCHES$key == key)
  uri   <- SEARCHES$uri[prev][1]
  stale <- length(prev) > 0 && is.na(uri) &&
    isTRUE(as.Date(SEARCHES$searched_on[prev[1]]) <= Sys.Date() - RETRY_AFTER_DAYS)
  if (length(prev) == 0 || stale) {
    if (budget_left() <= 4) break
    if (stale) SEARCHES <- SEARCHES[-prev, ]
    uri <- find_on_spotify(cand$title[i], cand$artist[i], key)
  }
  if (is.null(uri) || is.na(uri) || uri %in% known_uris || uri %in% PICKS$uri) next
  PICKS <- bind_rows(PICKS, tibble(key = key, uri = uri, title = cand$title[i],
                                   artist = cand$artist[i], source = cand$source[i],
                                   added_on = NA_character_))
}
message(nrow(PICKS), " of ", SONGS_PER_PLAYLIST, " songs found: ",
        paste(sprintf("%d %s", as.integer(table(PICKS$source)), names(table(PICKS$source))),
              collapse = ", "), ".")
save_all()

# ---- 4. Spotify: make the playlist ----------------------------------------------
message("== 4. Making the playlist")

# Finished when it has SONGS_PER_PLAYLIST songs, or every candidate has been
# searched and it has at least MIN_SONGS. Then create it (once) and add the
# songs not added yet, in the order they were picked.
searched_all <- all(cand$key %in% c(SEARCHES$key, PICKS$key))
finished <- nrow(PICKS) >= SONGS_PER_PLAYLIST || (searched_all && nrow(PICKS) >= MIN_SONGS)
new <- which(is.na(PICKS$added_on))
if (!finished) {
  message("Not enough songs yet; run again on another day to continue.")
} else if (length(new) > 0 && budget_left() >= 2) {
  pid <- MADE$playlist_id[1]
  if (is.na(pid)) {
    pid <- create_playlist(list(name = PLAYLIST_NAME, public = PLAYLIST_PUBLIC,
                                description = "Country Christmas songs by artists similar to yours."))
    MADE <- tibble(name = PLAYLIST_NAME, playlist_id = pid, n_songs = "0",
                   made_on = as.character(Sys.Date()))
    message("Made '", PLAYLIST_NAME, "'.")
  }
  add_songs(pid, PICKS$uri[new])
  PICKS$added_on[new] <- as.character(Sys.Date())
  MADE$n_songs <- as.character(sum(!is.na(PICKS$added_on)))
  message("Added ", length(new), " song(s). The playlist is done.")
} else if (length(new) == 0) {
  message("The playlist is already made; nothing to add.")
} else {
  message("No requests left to make the playlist; run again to finish.")
}

# ---- Summary --------------------------------------------------------------------
save_all()
message(sprintf("Spotify requests used this run: %d of %d.", SPOTIFY_USED, MAX_SPOTIFY_REQUESTS))
spotify_log_done()
