# =============================================================================
# spotify_new_releases.R  (Friday-playlist version)
#
# Goal: a finished "New releases week X YYYY" playlist every Friday morning,
# with the work spread over the week so Spotify's small quota is enough.
#
# Every day:
#   1. SPOTIFY (few requests): update the local copies of your playlists in
#      state/. Only newly added songs are fetched.
#   2. DEEZER (free, no quota): match new artists to Deezer (once per artist).
#   3. DEEZER: check ALL matched artists for releases from the last 14 days.
#   4. SPOTIFY: look up the new releases on Spotify and save their songs in
#      state/staged_tracks.csv - NOT in Spotify, so nothing appears in your
#      library during the week.
# Thursdays:
#   5a. SPOTIFY: create "New releases week X YYYY (in progress)" and add all
#       songs staged so far, leaving out songs whose exact title AND artist(s)
#       already exist in your check playlists.
# Fridays (or Saturday/Sunday, if Friday's run failed):
#   5b. SPOTIFY: add the songs staged since Thursday (mainly Friday's
#       releases), then rename the playlist to "New releases week X YYYY" -
#       the name without "(in progress)" means the playlist is finished.
# Saturday-Wednesday, with Spotify requests left over:
#   6. SPOTIFY: check artists that Deezer couldn't match directly on Spotify.
#
# Muting artists you never save (checked every day, after step 1):
#   - When you delete a finished weekly playlist, the script notices it is gone
#     from your library and judges that week from its own record
#     (state/week_songs.csv), once per artist for the whole week: if you
#     saved at least one song from that week with the artist on it (main or
#     featured), their strikes go back to 0; if you saved none, +1 strike.
#   - After MUTE_AFTER_MISSES strikes in a row, the artist is muted: it is no
#     longer checked for new releases (steps 3 and 6). Muted artists are
#     listed in state/muted_artists.csv.
#   - A muted artist is unmuted when more of their songs appear in your source
#     playlists than when they were muted (i.e. you saved one from elsewhere).
#
# Artists you delete (checked every day, after step 1; added 9 Dec 2026):
#   - An artist who no longer appears on ANY song in your source playlists
#     (as main or featured artist) is listed in state/deleted_artists.csv.
#   - Their songs are left out of every new weekly playlist (step 5), and
#     removed from the "New releases week ..." playlists still in your
#     library (step 4b, not on Thursdays and Fridays).
#
# Progress is saved in state/ and committed back to the repository by the
# workflow, so a run that stops early continues on the next run.
#
# Changes after a code review (29 Dec 2026): Deezer outages end the run red
# instead of looking like a quiet day; more Spotify errors are retried; songs are never sent twice after
# an error; a weekly playlist is only judged when it has been gone two days
# in a row; a full re-read keeps the old copy until the new one is complete;
# artists whose Deezer page keeps giving other artists' releases are sent to
# the ISRC matching; releases not found on Spotify are saved and tried once
# more a week later; songs already added in an earlier week are not added
# again; and each run writes a short summary on its page in GitHub.
#
# Needs: SPOTIFY_CLIENT_ID, SPOTIFY_CLIENT_SECRET, SPOTIFY_REFRESH_TOKEN
# Optional: FULL_REFRESH=true to read the playlists again from scratch.
# =============================================================================

# Load the packages. suppressPackageStartupMessages() hides their start-up
# messages so the log stays readable.
#   httr2     - sends web requests to Spotify and Deezer
#   dplyr     - filtering, combining and de-duplicating tables
#   purrr     - map()/keep()/detect() for working with lists from the APIs
#   lubridate - dates, weekdays, time zones and ISO week numbers
#   tibble    - the table format used throughout
suppressPackageStartupMessages({
  library(httr2)
  library(dplyr)
  library(purrr)
  library(lubridate)
  library(tibble)
})

# ---- Settings ---------------------------------------------------------------
# Everything you are likely to want to change is in this section.

# Playlists whose artists you want to follow (exact names, case-sensitive).
SOURCE_PLAYLISTS <- c("Everything everything - Part 1", "Everything everything - Part 2")

# Playlists used for the duplicate check (exact names). A new song is left out
# if a song with exactly the same title and artist(s) exists in any of these.
# By default the two source playlists; add more names inside c() if you like.
CHECK_PLAYLISTS <- SOURCE_PLAYLISTS

# Muting: an artist is no longer checked for new releases after this many
# weekly playlists in a row with a strike, i.e. where you saved none of the
# songs they were on (see "Muting artists" further down).
MUTE_AFTER_MISSES <- 5

# Deleted artists (see "Deleted artists" further down): playlists whose name
# starts with this text are cleaned of songs by artists you deleted.
RELEASE_PLAYLIST_PREFIX <- "New releases week"
# Safety stop: if more artists than this seem to disappear from your source
# playlists in ONE run, nothing is recorded (it is more likely a bad read than
# a real clean-up). Raise it if you really delete that many at once.
MAX_NEW_DELETED <- 300

# What counts as a new release.
INCLUDE_TYPES       <- c("album", "single", "ep") # Deezer types; add "compile" for compilations
MAIN_ARTISTS_ONLY   <- FALSE   # TRUE = ignore featured artists (fewer artists to check)
CHECK_UNCERTAIN     <- FALSE   # TRUE = use "uncertain" Deezer matches as if they were certain
RELEASE_WINDOW_DAYS <- 14      # look for releases from the last N days (incl. today)

# Weekdays are numbered 1 = Monday ... 7 = Sunday.
BUILD_DAY              <- 4         # Thursday: the playlist is created ("in progress")
PUBLISH_DAY            <- 5         # Friday: the playlist is finished and renamed
CATCH_UP_DAYS          <- c(6, 7)   # Sat/Sun: finish it then if Friday's run failed
# Paused 2-17 Nov 2026 for the Christmas and mood runs; switched back on
# 17 Nov 2026 (Linn). To pause it again, use: FALLBACK_DAYS <- integer(0)
FALLBACK_DAYS          <- c(6, 7, 1, 2, 3) # Sat-Wed: check unmatched artists on Spotify
# Check each unmatched artist at most once per this many days. 13 (changed
# from 7 on 29 Dec 2026, T3 review) still catches everything inside the
# 14-day release window, at about half the requests.
FALLBACK_INTERVAL_DAYS <- 13
# Extra pause (seconds) before each unmatched artist in step 6, on top of
# SPOTIFY_PACE. Added 25 Nov 2026 as a TEST: the Spotify blocks on 18 and
# 25 Nov both came during step 6 after ~145-150 requests, so the guess is
# that Spotify reacts to many quick requests in a row. If step 6 runs
# without blocks for a few weeks, the guess was probably right. Set to 0 to
# turn the pause off again. Costs about 5 s x 50 artists = 4 minutes a run.
FALLBACK_PACE          <- 5

PLAYLIST_PUBLIC <- FALSE           # the weekly playlist is private
TIMEZONE        <- "Europe/Oslo"   # used for "today", the weekday and the week number

# Limits that keep the script within Spotify's quota and GitHub's time limit.
MAX_SPOTIFY_REQUESTS <- 200    # per run; Spotify's quota size is not published
SPOTIFY_RESERVE      <- 10     # requests always kept free at the end of a phase
SPOTIFY_PACE         <- 0.5    # seconds between Spotify requests
DEEZER_PACE          <- 0.1    # seconds between Deezer requests (limit: 50 per 5 s)
MAX_WAIT             <- 120    # stop instead of waiting longer than this (seconds)
SERVER_ERROR_TRIES   <- 6      # tries on a Spotify server error (500/502/503) before
                               # giving up; waits 5, 10, 20, 40, 60 s in between
                               # (about 2 minutes in all). Added 10 Dec 2026.
BLOCK_WAIT_MAX       <- 900    # on a Spotify block (429) asking for at most this many
                               # seconds (15 min), wait it out and carry on
                               # instead of stopping. Added 28 Dec 2026.
BLOCK_WAITS_MAX      <- 2      # wait out at most this many blocks per run;
                               # the next block stops the run as before
MAX_RUNTIME_MIN      <- 300    # stop and save progress after this many minutes
MAX_ATTEMPTS         <- 3      # give up on a release not found on Spotify after N tries
RETRY_NOT_FOUND_DAYS <- 7      # ...then try it once more after this many days
                               # (state/not_on_spotify.csv). Added 29 Dec 2026.
DEEZER_FAIL_LIMIT    <- 10     # after this many Deezer requests in a row that fail
                               # completely, Deezer counts as down for this run:
                               # the Deezer steps stop, no artist is marked as
                               # checked or not found, and the run ends red.
SKIPS_BEFORE_UNCERTAIN <- 10   # after this many releases in a row from an artist's
                               # Deezer page that turn out to be by someone else
                               # on Spotify (with none kept in between), the
                               # match is changed to "uncertain" so the ISRC
                               # matching can fix it. Artists confirmed by the
                               # ISRC matching are never changed. Added 29 Dec 2026.
REQUEST_TIMEOUT      <- 60     # seconds before a Spotify request is given up
STATE_DIR            <- "state" # folder where progress and playlist copies are saved

# Artists matched before this date are matched once more (except "manual" ones).
# Matches made before 2026-10-06 used a Deezer search format that returned no
# confirming songs, so none could be "matched"; this redoes them with the fixed
# search. Set it to a later date to force another full rematch.
REMATCH_BEFORE <- as.Date("2026-10-06")

# Read the FULL_REFRESH environment variable (set by the checkbox when you run
# the workflow manually). TRUE means: ignore the saved playlist copies and read
# the playlists again from the start.
FULL_REFRESH <- tolower(Sys.getenv("FULL_REFRESH", "false")) == "true"

# Base addresses of the two APIs. Request paths are added to the end of these.
API <- "https://api.spotify.com/v1"
DZ  <- "https://api.deezer.com"

# Today's date and weekday in Oslo time (GitHub's servers use UTC), the time
# the script started (for the time limit), and this week's playlist names:
#   PL_NAME          - the final name, e.g. "New releases week 42 2026"
#   PL_NAME_BUILDING - the name while it's being built (Thursday to Friday),
#                      e.g. "New releases week 42 2026 (in progress)"
# ISO weeks run Monday-Sunday, as used in Norway; isoyear() gives the right
# year for weeks that cross New Year.
TODAY            <- as_date(with_tz(now(), TIMEZONE))
WEEKDAY          <- wday(TODAY, week_start = 1)
IS_PUBLISH_DAY   <- WEEKDAY == PUBLISH_DAY
START            <- Sys.time()
PL_NAME          <- sprintf("New releases week %d %d", isoweek(TODAY), isoyear(TODAY))
PL_NAME_BUILDING <- paste(PL_NAME, "(in progress)")

# ---- General helpers --------------------------------------------------------

# "a %||% b" returns a, unless a is missing (NULL or empty), then it returns b.
# Used everywhere to supply a default when an API leaves out a field.
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# "a %|na|% b" returns a single value a, unless it is NA, then b. Used by the
# muting step for counts that may be empty in the state files.
`%|na|%` <- function(a, b) if (length(a) == 0 || is.na(a[1])) b else unname(a[1])

# norm(): lowercase and trim spaces, so names can be compared loosely when
#   matching artists and albums between Deezer and Spotify.
# clean_q(): remove double quotes from text before putting it inside a
#   search query like artist:"Name", where quotes would break the query.
# dup_key(): join title and artist into one string, used for the EXACT
#   duplicate check. The separator is an invisible character that never appears
#   in titles, so "A" + "B C" can't accidentally equal "A B" + "C".
# as_day(): turn "2026-10-02" into a date. With an explicit format, invalid
#   values like "0000-00-00" become NA instead of causing an error.
norm    <- function(x) tolower(trimws(x))
clean_q <- function(x) gsub('"', "", x, fixed = TRUE)
dup_key <- function(title, artists) paste(title, artists, sep = "\u001F")
as_day  <- function(x) as.Date(x, format = "%Y-%m-%d")

# id_chr(): turn a numeric ID from Deezer into text without scientific
# notation (as.character(100000) would give "1e+05", which isn't a valid ID).
id_chr <- function(x) if (is.null(x) || length(x) == 0) NA_character_ else format(x, scientific = FALSE, trim = TRUE)

# The first day of the release window: releases from this date until today
# count as new (a 14-day window by default).
SINCE <- TODAY - RELEASE_WINDOW_DAYS + 1

# stop_run(): stop the current phase with a special, named type of error.
# The run_phase() function further down recognises these types
# ("spotify_stop" and "time_stop") and handles them calmly: progress is saved
# and the script moves on or finishes, instead of crashing.
stop_run <- function(msg, class) {
  stop(structure(class = c(class, "error", "condition"),
                 list(message = msg, call = NULL)))
}

# check_time(): called regularly inside long loops. If the script has run
# longer than MAX_RUNTIME_MIN minutes, it stops the phase with a "time_stop",
# so the workflow still has time to save progress before GitHub's limit.
check_time <- function() {
  if (as.numeric(difftime(Sys.time(), START, units = "mins")) > MAX_RUNTIME_MIN) {
    stop_run("Time limit for this run reached; progress is saved and continues next run.",
             "time_stop")
  }
}

# ---- State files ------------------------------------------------------------
# The state/ folder is the script's memory between runs. All files are plain
# CSV, so you can open and edit them (e.g. fix an artist match by hand).

# Create the state/ folder if it doesn't exist yet (first run).
dir.create(STATE_DIR, showWarnings = FALSE, recursive = TRUE)

# state_path(): build the full path to a file in the state/ folder.
state_path <- function(file) file.path(STATE_DIR, file)

# read_state(): read a CSV file from state/ as a table where every column is
# text. If the file doesn't exist yet, return an empty table with the right
# columns. If a column is missing (e.g. after a script update), it's added
# with empty values, so older files keep working.
read_state <- function(file, cols) {
  path <- state_path(file)
  if (!file.exists(path)) {
    return(as_tibble(setNames(rep(list(character()), length(cols)), cols)))
  }
  df <- read.csv(path, colClasses = "character", na.strings = "",
                 fileEncoding = "UTF-8", check.names = FALSE)
  for (cl in setdiff(cols, names(df))) df[[cl]] <- rep(NA_character_, nrow(df))
  as_tibble(df[cols])
}

# write_state(): save a table as a CSV file in state/. Empty values are
# written as empty cells, and UTF-8 keeps names like "Røyksopp" intact.
write_state <- function(df, file) {
  write.csv(df, state_path(file), row.names = FALSE, na = "", fileEncoding = "UTF-8")
}

# The columns of each state file:
#   TRACK_COLS     - a saved copy of one playlist: one row per song
#                    (artist_ids/artist_names hold all artists, separated by "|";
#                    isrc is the recording's international code, used to find
#                    the exact song on Deezer)
#   META_COLS      - one row per saved playlist: Spotify's version code
#                    ("snapshot"), how many items are read so far, and the last
#                    song read (used to check that the list hasn't changed)
#   ARTIST_COLS    - one row per artist: the Deezer match, how it was matched,
#                    when it was last checked on Deezer, (for artists Deezer
#                    couldn't match) when it was last checked on Spotify, and
#                    for muting: misses in a row, when last judged, when muted
#                    (empty = not muted) and how many of their songs were in
#                    your source playlists at that moment
#   PEND_COLS      - releases found on Deezer, not yet looked up on Spotify
#                    (deezer_artist_id: which of your Deezer artists it came from)
#   SKIPPED_COLS   - releases skipped because their Spotify artists aren't the
#                    artist you have (e.g. a different singer with the same name)
#   SEEN_COLS      - releases already handled, so none is added twice
#                    (IDs start with "dz:" for Deezer or "sp:" for Spotify)
#   STAGED_COLS    - songs waiting to be added to the next weekly playlist
#                    (with the artists' IDs, so muting can find them later)
#   WEEK_SONG_COLS - the script's record of every song added to a weekly
#                    playlist, kept until that week has been judged for muting
#   PUBLISHED_COLS - one row per weekly playlist: its Spotify ID, its status
#                    ("building" from Thursday, "done" when finished and
#                    renamed), when it was created and finished, how many
#                    songs were added, and when the week was judged for muting
#                    (after you deleted the playlist)
#   DELETED_COLS   - one row per artist you deleted from your source
#                    playlists: when the script noticed, and (if you added
#                    them back later) when they returned
#   CLEANUP_COLS   - one row per release playlist checked for deleted
#                    artists: when, and how many songs were removed in total
#   NOT_FOUND_COLS - releases given up on because they weren't on Spotify
#                    after MAX_ATTEMPTS tries: tried once more after
#                    RETRY_NOT_FOUND_DAYS days ("retried" = yes); kept 180 days
#   ADDED_COLS     - title and artists of every song added to a weekly
#                    playlist, kept for a year, so a song that was already in
#                    an earlier week (e.g. a single that is now on the album)
#                    isn't added again
# Columns added 29 Dec 2026: artists.csv "skips" (releases in a row skipped
# as another artist), "flagged_on" (date the match was changed to uncertain
# because of that) and "isrc_confirmed" (date the ISRC matching confirmed the
# match); published.csv "missing_since" (first day the playlist was missing
# from your library); playlists_meta.csv "partial_n"/"partial_last" (progress
# of a full re-read that hasn't finished yet); pending_releases.csv "retried".
TRACK_COLS     <- c("uri", "title", "artists", "artist_ids", "artist_names", "isrc")
META_COLS      <- c("playlist_id", "name", "snapshot", "n_items", "last_uri",
                    "partial_n", "partial_last")
ARTIST_COLS    <- c("spotify_id", "name", "deezer_id", "deezer_name", "match",
                    "matched_on", "last_checked", "sp_last_checked",
                    "misses", "last_judged", "muted_on", "songs_at_mute",
                    "skips", "flagged_on", "isrc_confirmed")
PEND_COLS      <- c("deezer_album_id", "title", "artist", "release_date", "upc",
                    "record_type", "nb_tracks", "first_track_id", "found_on", "attempts",
                    "deezer_artist_id", "retried")
SKIPPED_COLS   <- c("skipped_on", "artist", "title", "release_date", "your_artist",
                    "spotify_artists", "deezer_album_id")
SEEN_COLS      <- c("release_id", "found_on")
STAGED_COLS    <- c("uri", "title", "artists", "artist_ids", "release_id",
                    "release_date", "staged_on")
WEEK_SONG_COLS <- c("week", "playlist_id", "uri", "title", "artists", "artist_ids",
                    "release_id", "release_date")
PUBLISHED_COLS <- c("week", "playlist_id", "status", "created_on", "finished_on",
                    "n_songs", "judged_on", "missing_since")
DELETED_COLS   <- c("spotify_id", "name", "noticed_on", "returned_on")
CLEANUP_COLS   <- c("playlist_id", "name", "cleaned_on", "removed")
NOT_FOUND_COLS <- c(PEND_COLS, "dropped_on")
ADDED_COLS     <- c("added_on", "week", "title", "artists")

# Load the saved state from the previous run (empty tables on the first run).
META      <- read_state("playlists_meta.csv", META_COLS)
ARTISTS   <- read_state("artists.csv", ARTIST_COLS)
PENDING   <- read_state("pending_releases.csv", PEND_COLS)
SKIPPED   <- read_state("skipped_releases.csv", SKIPPED_COLS)
STAGED    <- read_state("staged_tracks.csv", STAGED_COLS)
WEEK_SONGS <- read_state("week_songs.csv", WEEK_SONG_COLS)
DELETED   <- read_state("deleted_artists.csv", DELETED_COLS)
CLEANED   <- read_state("release_cleanup.csv", CLEANUP_COLS)
NOT_FOUND <- read_state("not_on_spotify.csv", NOT_FOUND_COLS)
ADDED     <- read_state("added_songs.csv", ADDED_COLS)

# The first time this version runs, added_songs.csv doesn't exist yet: fill it
# from the record of the weekly playlists that haven't been judged yet.
if (nrow(ADDED) == 0 && nrow(WEEK_SONGS) > 0) {
  ADDED <- WEEK_SONGS |> distinct(week, title, artists) |>
    mutate(added_on = as.character(TODAY), .before = 1)
}

# ONE-TIME (29 Dec 2026, can be removed after the first run): on 7 Dec 2026
# Deezer refused every request while the 60-day rematch ran, so the artists
# rematched that day were wrongly marked "not_found". Clearing their date
# makes step 2 match them again (free, Deezer only).
bad_rematch <- which(ARTISTS$match %in% "not_found" & ARTISTS$matched_on %in% "2026-12-07")
if (length(bad_rematch) > 0) {
  ARTISTS$matched_on[bad_rematch] <- NA_character_
  message(length(bad_rematch), " artist(s) marked not_found during the 7 Dec Deezer outage will be matched again.")
}

# ONE-TIME (29 Dec 2026, can be removed after the first run): note which
# artists the ISRC matching confirmed on 18 Nov 2026 (from its report), so
# they are never flagged as uncertain automatically (see SKIPS_BEFORE_UNCERTAIN).
if (all(is.na(ARTISTS$isrc_confirmed)) && file.exists("matching/isrc_report.csv")) {
  rep_isrc <- read.csv("matching/isrc_report.csv", colClasses = "character",
                       na.strings = "", fileEncoding = "UTF-8")
  rep_isrc <- rep_isrc[rep_isrc$result %in% "matched", ]
  i <- match(rep_isrc$spotify_id, ARTISTS$spotify_id)
  ok <- !is.na(i) & ARTISTS$deezer_id[i] %in% rep_isrc$deezer_id
  ARTISTS$isrc_confirmed[i[ok]] <- "2026-11-18"
}

# Load the seen releases. The previous version of the script stored Deezer IDs
# in a column called deezer_album_id; those are converted to the new "dz:" form.
SEEN <- read_state("seen_releases.csv", c("release_id", "deezer_album_id", "found_on"))
# as.character() keeps the column as text even when the file is empty (ifelse()
# on an empty table returns a logical column, which bind_rows() can't combine).
SEEN$release_id <- as.character(ifelse(is.na(SEEN$release_id) & !is.na(SEEN$deezer_album_id),
                                       paste0("dz:", SEEN$deezer_album_id), SEEN$release_id))
SEEN <- SEEN[SEEN_COLS]

# Load the list of weekly playlists. Rows from the previous version of the
# script (which had no status column) are treated as finished.
PUBLISHED <- read_state("published.csv", c(PUBLISHED_COLS, "published_on"))
old_rows  <- is.na(PUBLISHED$status)
PUBLISHED$status[old_rows]      <- "done"
PUBLISHED$finished_on[old_rows] <- PUBLISHED$published_on[old_rows]
PUBLISHED <- PUBLISHED[PUBLISHED_COLS]

# save_state(): write all changing state files to disk. Called often, so little
# is lost if a run stops. Details:
#   - artists.csv is written sorted so problems come first: "not_found", then
#     artists not matched yet, "uncertain", and finally the successful matches
#     ("name", "matched", "manual"), each group alphabetically. Only the saved
#     file is sorted, not the table in memory, so loops over row numbers in
#     the script aren't disturbed.
#   - seen releases older than 180 days are dropped, so the file stays small.
#   - not_on_spotify.csv and added_songs.csv are pruned (180 days / about a
#     year), and about_to_be_muted.csv lists artists with 1-2 strikes left.
#   - muted_artists.csv is a read-only overview of the muted artists, newest
#     first. To unmute someone by hand, clear their muted_on (and misses) in
#     artists.csv instead - this file is rewritten on every save.
save_state <- function() {
  rank <- match(ifelse(is.na(ARTISTS$match), "(none)", ARTISTS$match),
                c("not_found", "(none)", "uncertain", "name", "matched", "manual"))
  write_state(ARTISTS[order(rank, tolower(ARTISTS$name)), ], "artists.csv")
  write_state(PENDING, "pending_releases.csv")
  write_state(SKIPPED, "skipped_releases.csv")
  write_state(STAGED, "staged_tracks.csv")
  write_state(WEEK_SONGS, "week_songs.csv")
  write_state(PUBLISHED, "published.csv")
  write_state(DELETED[order(DELETED$noticed_on, decreasing = TRUE), ], "deleted_artists.csv")
  write_state(CLEANED, "release_cleanup.csv")
  NOT_FOUND <<- NOT_FOUND |> filter(is.na(as_day(dropped_on)) | as_day(dropped_on) > TODAY - 180)
  write_state(NOT_FOUND, "not_on_spotify.csv")
  ADDED <<- ADDED |> filter(is.na(as_day(added_on)) | as_day(added_on) > TODAY - 365)
  write_state(ADDED, "added_songs.csv")
  # Artists close to being muted (one or two strikes left), for the run summary.
  near <- ARTISTS[is.na(ARTISTS$muted_on) &
                    (suppressWarnings(as.integer(ARTISTS$misses)) %in% (MUTE_AFTER_MISSES - 2):(MUTE_AFTER_MISSES - 1)),
                  c("spotify_id", "name", "misses", "last_judged")]
  write_state(near[order(near$misses, decreasing = TRUE), ], "about_to_be_muted.csv")
  muted <- ARTISTS[!is.na(ARTISTS$muted_on), c("spotify_id", "name", "muted_on", "misses")]
  write_state(muted[order(muted$muted_on, decreasing = TRUE), ], "muted_artists.csv")
  SEEN <<- SEEN |> filter(is.na(as_day(found_on)) | as_day(found_on) > TODAY - 180)
  write_state(SEEN, "seen_releases.csv")
}

# upsert_meta(): replace (or add) one playlist's row in the playlist info
# table and save it. "<<-" updates the shared META table, not a local copy.
upsert_meta <- function(row) {
  META <<- bind_rows(META[META$playlist_id != row$playlist_id, ], row)
  write_state(META, "playlists_meta.csv")
}

# pl_file(): the file name for a playlist's saved copy, based on its Spotify ID.
pl_file <- function(pid) sprintf("playlist_%s.csv", pid)

# empty_tracks(): an empty song table with the right columns. Used as a
# starting point and when there is nothing to return.
empty_tracks <- function() {
  as_tibble(setNames(rep(list(character()), length(TRACK_COLS)), TRACK_COLS))
}

# stage_tracks(): add a release's songs to the staging list for the next
# weekly playlist, skipping songs that are already staged. The artists' IDs
# are kept, so the muting step knows whose release each song was.
stage_tracks <- function(tr, release_id, release_date) {
  if (is.null(tr) || nrow(tr) == 0) return(invisible())
  new <- tr |>
    filter(!uri %in% STAGED$uri) |>
    transmute(uri, title, artists, artist_ids, release_id = release_id,
              release_date = release_date, staged_on = as.character(TODAY))
  STAGED <<- bind_rows(STAGED, new)
}

# mark_seen(): remember that a release has been handled.
mark_seen <- function(release_id) {
  SEEN <<- bind_rows(SEEN, tibble(release_id = release_id, found_on = as.character(TODAY)))
}

# ---- Spotify ----------------------------------------------------------------

# get_access_token(): log in to Spotify without a browser. The refresh token
# (from get_spotify_token.R) plus the app's ID and secret are exchanged for
# a short-lived access token (valid 1 hour), which every request then uses.
# Stops with a clear message if one of the three secrets is missing.
get_access_token <- function() {
  id      <- Sys.getenv("SPOTIFY_CLIENT_ID")
  secret  <- Sys.getenv("SPOTIFY_CLIENT_SECRET")
  refresh <- Sys.getenv("SPOTIFY_REFRESH_TOKEN")
  if (any(c(id, secret, refresh) == "")) {
    stop("Set SPOTIFY_CLIENT_ID, SPOTIFY_CLIENT_SECRET and SPOTIFY_REFRESH_TOKEN.",
         call. = FALSE)
  }
  resp <- request("https://accounts.spotify.com/api/token") |>
    req_auth_basic(id, secret) |>
    req_body_form(grant_type = "refresh_token", refresh_token = refresh) |>
    req_perform()
  resp_body_json(resp)$access_token
}

# Get the access token, and set up two counters:
#   SPOTIFY_USED - number of Spotify requests made in this run
#   BLOCKED      - becomes TRUE if Spotify refuses requests (HTTP 429)
# TOKEN_TIME remembers when the token was fetched, so sp_req() can get a
# fresh one before it runs out (a run can last several hours, mostly on
# Deezer, but each access token only works for 1 hour).
TOKEN        <- get_access_token()
TOKEN_TIME   <- Sys.time()
SPOTIFY_USED <- 0
BLOCKED      <- FALSE
TOO_MANY_DELETED <- FALSE  # set if MAX_NEW_DELETED is hit (the run then ends red)
SERVER_ERROR     <- FALSE  # set if Spotify kept giving server errors (the run then ends red)

# Log this run in state/spotify_request_log.csv when it ends (shared helper,
# see spotify_log.R), to learn Spotify's limit over time.
source("spotify_log.R")
spotify_log_start("new releases (daily)", function() SPOTIFY_USED)

# refresh_token(): get a new access token and note the time. Called by
# sp_req() when the token is older than 50 minutes, or when Spotify answers
# 401 ("expired access token"). This talks to Spotify's login service, not
# the music API, so it doesn't count towards the request budget.
refresh_token <- function() {
  TOKEN      <<- get_access_token()
  TOKEN_TIME <<- Sys.time()
  message("Got a new Spotify access token.")
}

# spotify_reason(): read the "reason" field Spotify includes in its error
# replies, e.g. "QUOTA_EXCEEDED", so the log shows why requests were refused.
# Looks in a few possible places, and returns "unknown" if there is none.
spotify_reason <- function(resp) {
  j <- tryCatch(resp_body_json(resp), error = function(e) NULL)
  if (is.null(j)) return("unknown")
  as.character(j$reason %||% j$error$reason %||% j$error$message %||% "unknown")
}

# budget_left(): how many Spotify requests remain in this run's budget.
budget_left <- function() MAX_SPOTIFY_REQUESTS - SPOTIFY_USED

# BLOCK_WAITS counts how many short Spotify blocks this run has waited out.
BLOCK_WAITS <- 0

# The HTTP codes that mean "Spotify's own server had a problem, try again".
SERVER_ERRORS <- c(500, 502, 503, 504)

# sp_failed(): TRUE if a reply from sp_req(..., retry = FALSE) means the
# request may or may not have gone through: no reply at all (dropped
# connection or timeout) or a server error.
sp_failed <- function(resp) is.null(resp) || resp_status(resp) %in% SERVER_ERRORS

# sp_req(): the ONE place where every Spotify request is made. It:
#   1. stops the phase if this run's request budget is used up,
#   2. counts the request and waits SPOTIFY_PACE seconds (steady pace),
#   3. sends the request with the access token,
#   4. retries automatically on temporary errors (server errors 500/502/503/
#      504, a dropped connection or a request that takes longer than
#      REQUEST_TIMEOUT, or a short "wait N seconds" 429) - but NOT on quota
#      errors or waits longer than MAX_WAIT. Server errors are tried
#      SERVER_ERROR_TRIES times, waiting longer each time (5 s up to 60 s, also
#      if Spotify asks for a longer wait). Every retry counts as a request.
#      With retry = FALSE nothing is retried automatically: used for requests
#      that change something (adding songs, creating a playlist), where a
#      retry could do it twice; the caller checks and decides instead,
#   5. if Spotify still refuses (429) but asks for a wait of at most
#      BLOCK_WAIT_MAX seconds, waits that long plus 1 minute and sends the
#      same request again (at most BLOCK_WAITS_MAX times per run; each wait
#      is noted in the request log),
#   5b. otherwise marks BLOCKED and stops the phase with a message showing
#      Spotify's reason and requested wait,
#   6. if Spotify still gives a server error or can't be reached, marks
#      SERVER_ERROR and stops the Spotify work for this run calmly (progress
#      is saved, the rest continues next run) instead of crashing. With
#      retry = FALSE, a server error is returned to the caller instead, and
#      a dropped connection is returned as NULL (see sp_failed()).
# Other errors (like 404) are returned to the caller to handle.
# path_or_url can be a path like "/me/playlists" or a full URL (Spotify gives
# full URLs for "next page"). body is sent as JSON; query adds ?a=b&c=d.
sp_req <- function(path_or_url, method = "GET", body = NULL, query = list(), retry = TRUE) {
  if (SPOTIFY_USED >= MAX_SPOTIFY_REQUESTS) {
    stop_run(sprintf("Used the %d Spotify requests allowed per run; continuing next run.",
                     MAX_SPOTIFY_REQUESTS), "spotify_stop")
  }
  SPOTIFY_USED <<- SPOTIFY_USED + 1
  Sys.sleep(SPOTIFY_PACE)
  # Renew the access token if it is close to its 1-hour limit.
  if (difftime(Sys.time(), TOKEN_TIME, units = "mins") > 50) refresh_token()
  url <- if (startsWith(path_or_url, "http")) path_or_url else paste0(API, path_or_url)
  req <- request(url) |>
    req_auth_bearer_token(TOKEN) |>
    req_method(method) |>
    req_timeout(REQUEST_TIMEOUT) |>
    req_error(is_error = function(r) FALSE)
  if (retry) {
    req <- req |> req_retry(
      max_tries = SERVER_ERROR_TRIES,
      retry_on_failure = TRUE,   # also retry a dropped connection or timeout
      backoff = function(i) min(60, 5 * 2^(i - 1)),
      is_transient = function(r) {
        st <- resp_status(r)
        again <- if (st == 429) {
          wait <- suppressWarnings(as.numeric(resp_header(r, "Retry-After") %||% "0"))
          !is.na(wait) && wait <= MAX_WAIT && spotify_reason(r) != "QUOTA_EXCEEDED"
        } else {
          st %in% SERVER_ERRORS
        }
        # Count the retry that follows as a request (the last try may be
        # counted once too many, which errs on the safe side).
        if (again) SPOTIFY_USED <<- SPOTIFY_USED + 1
        again
      },
      after = function(r) {
        ra <- suppressWarnings(as.numeric(resp_header(r, "Retry-After") %||% NA))
        if (is.na(ra)) return(NA)
        # A server error that asks for a long wait gets at most 60 s, so the
        # whole retry still takes about 2 minutes at most.
        if (resp_status(r) == 429) ra + 1 else min(ra + 1, 60)
      }
    )
  }
  if (length(query)) req <- req_url_query(req, !!!query)
  if (!is.null(body)) req <- req_body_json(req, body, auto_unbox = TRUE)
  # perform(): send the request; a connection that can't be made (after the
  # retries) gives NULL instead of crashing the script.
  perform <- function(r) tryCatch(req_perform(r), error = function(e) {
    message("  Spotify could not be reached: ", conditionMessage(e))
    NULL
  })
  resp <- perform(req)
  # Safety net: if Spotify still says the token is invalid or expired (401),
  # get a new token and send the same request once more with it.
  if (!is.null(resp) && resp_status(resp) == 401) {
    refresh_token()
    resp <- perform(req_auth_bearer_token(req, TOKEN))
  }
  # Without automatic retries, the caller handles server errors and dropped
  # connections (NULL) itself.
  if (!retry && sp_failed(resp)) return(resp)
  if (is.null(resp)) {
    SERVER_ERROR <<- TRUE
    stop_run("Spotify could not be reached for about 2 minutes; the Spotify work stops for this run and continues next run.",
             "spotify_stop")
  }
  if (resp_status(resp) %in% SERVER_ERRORS) {
    SERVER_ERROR <<- TRUE
    stop_run(sprintf("Spotify kept giving a server error (HTTP %d) for about 2 minutes; the Spotify work stops for this run and continues next run.",
                     resp_status(resp)), "spotify_stop")
  }
  # A short block: wait it out and send the same request again (this counts
  # as one more request), as long as this run hasn't used up its waits.
  if (resp_status(resp) == 429) {
    ra <- suppressWarnings(as.numeric(resp_header(resp, "Retry-After") %||% NA))
    # Also only if the wait still fits within MAX_RUNTIME_MIN, so the
    # workflow's own time limit can never cut the run off before it saves.
    mins_used <- as.numeric(difftime(Sys.time(), START, units = "mins"))
    if (!is.na(ra) && ra <= BLOCK_WAIT_MAX && BLOCK_WAITS < BLOCK_WAITS_MAX &&
        mins_used + (ra + 60) / 60 < MAX_RUNTIME_MIN) {
      BLOCK_WAITS <<- BLOCK_WAITS + 1
      message(sprintf("Spotify blocked for %d s (HTTP 429, reason: %s); waiting %.1f min and trying again (wait %d of %d this run).",
                      as.integer(ra), spotify_reason(resp), (ra + 60) / 60, BLOCK_WAITS, BLOCK_WAITS_MAX))
      spotify_log_note(sprintf("waited %.0f min after 429 (%s, Retry-After %d s)",
                               (ra + 60) / 60, spotify_reason(resp), as.integer(ra)))
      Sys.sleep(ra + 60)
      return(sp_req(path_or_url, method = method, body = body, query = query, retry = retry))
    }
  }
  if (resp_status(resp) == 429) {
    BLOCKED <<- TRUE
    spotify_log_429(resp_header(resp, "Retry-After"), spotify_reason(resp))
    stop_run(sprintf("Spotify refused more requests (HTTP 429, reason: %s, Retry-After: %s s).",
                     spotify_reason(resp), resp_header(resp, "Retry-After") %||% "?"),
             "spotify_stop")
  }
  resp
}

# check_resp(): if a reply is an error (status 400 or higher), stop the
# script with the status code, the address and Spotify's error text, so the
# log shows exactly what went wrong. Otherwise, pass the reply through.
check_resp <- function(resp) {
  if (resp_status(resp) >= 400) {
    body <- tryCatch(resp_body_string(resp), error = function(e) "")
    stop(sprintf("Spotify API error %s for %s\n%s", resp_status(resp), resp$url, body),
         call. = FALSE)
  }
  resp
}

# sp_first(): get the FIRST page of a list from Spotify, with two fallbacks:
#   - paths can hold several addresses (new and old endpoint names, since
#     Spotify renamed some in 2026); if one gives 404/405 "not found", the
#     next is tried.
#   - if Spotify rejects the page size (status 400), it retries with 10.
sp_first <- function(paths, query = list()) {
  query$limit <- query$limit %||% 50
  resp <- NULL
  for (p in paths) {
    resp <- sp_req(p, query = query)
    if (resp_status(resp) == 400 && query$limit > 10) {
      query$limit <- 10
      resp <- sp_req(p, query = query)
    }
    if (!(resp_status(resp) %in% c(404, 405))) break
  }
  check_resp(resp)
}

# page_of(): read one page from a Spotify reply. Most replies have "items"
# at the top; some wrap the page in an extra layer (e.g. {"albums": {...}}),
# in which case the first element is used.
page_of <- function(resp) {
  j <- resp_body_json(resp)
  if (!is.null(j$items)) j else j[[1]]
}

# sp_get_all(): get ALL pages of a list (e.g. all your playlists, or all
# tracks on an album) by following Spotify's "next" link until there is none.
# compact() removes empty entries. Returns one combined list of items.
sp_get_all <- function(paths, query = list()) {
  pg  <- page_of(sp_first(paths, query))
  out <- list()
  repeat {
    out <- c(out, compact(pg$items))
    if (is.null(pg$`next`)) break
    pg <- page_of(check_resp(sp_req(pg$`next`)))
  }
  out
}

# sp_call(): send one request (e.g. POST to add songs) trying each address in
# paths until one isn't "not found" (404/405), then check for errors.
sp_call <- function(paths, ...) {
  resp <- NULL
  for (i in seq_along(paths)) {
    resp <- sp_req(paths[i], ...)
    if (!(resp_status(resp) %in% c(404, 405))) break
  }
  check_resp(resp)
}

# playlist_paths(): the two possible addresses for a playlist's songs - the
# new name (/items) first, then the old one (/tracks) as a fallback.
playlist_paths <- function(pid) {
  c(sprintf("/playlists/%s/items", pid), sprintf("/playlists/%s/tracks", pid))
}

# tracks_to_tibble(): turn a list of Spotify track objects into a table with
# one row per song. Skips empty entries, podcast episodes and local files.
# Columns:
#   uri          - Spotify's ID for the song, used to add it to a playlist
#   title        - the song title, exactly as on Spotify
#   artists      - all artists joined as "Artist A, Artist B" (used for the
#                  exact duplicate check)
#   artist_ids   - all artist IDs joined with "|" (used to find your artists)
#   artist_names - all artist names joined with "|" ("|" inside a name is
#                  replaced by "/" so it can't break the splitting later)
#   isrc         - the recording's international code (empty if Spotify
#                  doesn't send one, e.g. for album track lists)
tracks_to_tibble <- function(tracks) {
  tracks <- keep(tracks, function(t) {
    !is.null(t) && !is.null(t$uri) && identical(t$type %||% "track", "track") &&
      !isTRUE(t$is_local)
  })
  if (length(tracks) == 0) return(empty_tracks())
  art_names <- function(t) map_chr(t$artists, function(a) a$name %||% "")
  tibble(
    uri          = map_chr(tracks, "uri"),
    title        = map_chr(tracks, function(t) t$name %||% ""),
    artists      = map_chr(tracks, function(t) paste(art_names(t), collapse = ", ")),
    artist_ids   = map_chr(tracks, function(t) {
      paste(map_chr(t$artists, function(a) a$id %||% ""), collapse = "|")
    }),
    artist_names = map_chr(tracks, function(t) {
      paste(gsub("|", "/", art_names(t), fixed = TRUE), collapse = "|")
    }),
    isrc         = map_chr(tracks, function(t) t$external_ids$isrc %||% "")
  )
}

# item_track(): a playlist entry wraps the song in a field called "item"
# (newer API) or "track" (older API); this returns whichever exists.
# raw_uri(): the Spotify ID of a playlist entry, or "" if it has none.
# Used to remember the last song read, for the overlap check in sync_playlist().
item_track <- function(it) it$item %||% it$track
raw_uri    <- function(it) item_track(it)$uri %||% ""

# fetch_my_playlists(): get a list of all your playlists - one request per
# 50 playlists. For each: ID, name, Spotify's version code ("snapshot", which
# changes whenever the playlist changes) and the number of songs ("total").
# The snapshot is what lets the script skip unchanged playlists cheaply.
fetch_my_playlists <- function() {
  items <- sp_get_all("/me/playlists")
  tibble(
    id       = map_chr(items, "id"),
    name     = map_chr(items, function(p) p$name %||% ""),
    snapshot = map_chr(items, function(p) p$snapshot_id %||% NA_character_),
    total    = map_int(items, function(p) {
      as.integer((p$tracks %||% p$items)$total %||% NA_integer_)
    })
  )
}

# sync_playlist(): bring the saved copy of one playlist up to date, using as
# few Spotify requests as possible:
#   - If the saved version code equals Spotify's, nothing has changed:
#     zero requests.
#   - Otherwise it continues reading from where the saved copy ends (n songs
#     read so far). It first re-reads the LAST saved song (one-item overlap);
#     if that song is still in the same place, the earlier part is assumed
#     unchanged and only the new songs at the end are fetched.
#   - If the overlap doesn't match (songs removed or reordered), the list
#     has fewer songs than saved, or FULL_REFRESH is on, it reads the whole
#     playlist again from the start. A full re-read costs ~120 requests per
#     6,000 songs, so on Thursdays and Fridays it is postponed
#     (allow_full = FALSE) and the saved copy is used, keeping the budget for
#     the playlist.
#   - Progress is saved every 20 pages, and also if the Spotify budget runs
#     out, so a big first read can be spread over several runs.
#   - The version code is only saved once the whole list is read, so an
#     unfinished copy is never mistaken for a complete one.
#   - A full re-read of a playlist that already has a complete copy is read
#     into playlist_<id>.partial.csv (progress in partial_n/partial_last of
#     playlists_meta.csv), over several runs if needed. The old copy is kept
#     and used until the new one is finished, then replaced (29 Dec 2026).
#     Before that change, a re-read that stopped halfway left only part of
#     the playlist, so the duplicate check missed songs for a few days.
sync_playlist <- function(pl, allow_full = TRUE) {

  # Load the saved copy and its info row (if any). has_copy = there is a
  # complete copy (read to the end at least once), which a re-read must not
  # overwrite until the new copy is finished.
  file     <- pl_file(pl$id)
  part     <- sub("\\.csv$", ".partial.csv", file)
  m        <- META[META$playlist_id == pl$id, ]
  has_copy <- nrow(m) == 1 && !is.na(m$snapshot)
  cache    <- read_state(file, TRACK_COLS)

  # Decide where to start:
  #   - unchanged since the last read: return at once (0 requests),
  #   - a re-read was started earlier and isn't finished: continue it,
  #   - otherwise continue from the end of the saved copy ("append"), or read
  #     from scratch ("rebuild") if the playlist has fewer songs than saved or
  #     FULL_REFRESH is on.
  # A rebuild of an existing copy is postponed on Thursdays and Fridays. A
  # playlist that has never been read is always read, even then.
  rebuild <- FALSE
  n <- 0L
  last_uri <- ""
  if (has_copy && !FULL_REFRESH && identical(m$snapshot, pl$snapshot)) return(invisible())
  if (nrow(m) == 1 && !is.na(m$partial_n %||% NA)) {
    rebuild  <- TRUE
    cache    <- read_state(part, TRACK_COLS)
    n        <- as.integer(m$partial_n)
    last_uri <- m$partial_last %||% ""
  } else if (nrow(m) == 1) {
    n <- as.integer(m$n_items %||% "0")
    last_uri <- m$last_uri %||% ""
    if (FULL_REFRESH || is.na(n) || (!is.na(pl$total) && n > pl$total)) {
      rebuild <- TRUE
      n <- 0L
      last_uri <- ""
      cache <- empty_tracks()
    }
  }
  if (rebuild && has_copy && !allow_full) {
    message("  '", pl$name, "' needs a full re-read; postponed until Saturday.")
    return(invisible())
  }
  # Without a complete copy there is nothing to protect: read straight into
  # the real file, as before.
  if (!has_copy) rebuild <- FALSE

  # save_progress(): write the copy and its info row.
  #   - complete = TRUE: the whole list is read. The copy is written to the
  #     real file and Spotify's version code is stored, marking it finished
  #     and up to date (a finished re-read replaces the old copy here, and
  #     its .partial file is deleted).
  #   - complete = FALSE while re-reading: only the .partial file and the
  #     partial_n/partial_last columns change; the old copy stays as it is
  #     and is still used by the duplicate check.
  #   - complete = FALSE while continuing an existing copy: the songs read so
  #     far are saved and the OLD version code is kept, so the copy still
  #     counts as complete (it is the old list plus some new songs), and the
  #     next run continues from here.
  save_progress <- function(complete) {
    if (rebuild && !complete) {
      write_state(cache, part)
      upsert_meta(m |> mutate(partial_n = as.character(n), partial_last = last_uri))
      return(invisible())
    }
    write_state(cache, file)
    if (complete && file.exists(state_path(part))) file.remove(state_path(part))
    upsert_meta(tibble(playlist_id = pl$id, name = pl$name,
                       snapshot = if (complete) pl$snapshot else m$snapshot[1] %||% NA_character_,
                       n_items = as.character(n), last_uri = last_uri,
                       partial_n = NA_character_, partial_last = NA_character_))
  }

  # start_over(): begin a re-read from the first song (into the .partial file
  # if there is a complete copy).
  start_over <- function() {
    n <<- 0L
    last_uri <<- ""
    cache <<- empty_tracks()
    rebuild <<- has_copy
    page_of(sp_first(paths, list(offset = 0)))
  }

  # Everything that talks to Spotify is inside tryCatch(), so that if the
  # budget runs out or Spotify blocks, progress is saved before stopping.
  tryCatch({
    paths <- playlist_paths(pl$id)
    skip <- 0
    postponed <- FALSE

    # Get the first page: either from the last song read (overlap check) or
    # from the start of the playlist. If the overlap doesn't match (songs
    # removed or reordered earlier in the list), the playlist must be read
    # from the start - unless that's postponed (Thu/Fri).
    if (n > 0) {
      pg <- page_of(sp_first(paths, list(offset = n - 1)))
      if (length(pg$items) > 0 && identical(raw_uri(pg$items[[1]]), last_uri)) {
        skip <- 1  # the overlap matched: skip the song we already have
      } else if (!allow_full && has_copy) {
        message("  '", pl$name, "' changed earlier in the list; full re-read postponed until Saturday.")
        postponed <- TRUE
      } else {
        message("  '", pl$name, "' changed earlier in the list; reading it from the start",
                if (has_copy) " (the old copy is used until the new one is finished)." else ".")
        pg <- start_over()
      }
    } else {
      pg <- page_of(sp_first(paths, list(offset = 0)))
    }

    # Read page after page: add the songs to the copy, update the position
    # (n counts ALL entries, including local files, so it matches Spotify's
    # positions), and follow the "next" link until the end of the playlist.
    # Then save the copy as complete.
    if (!postponed) {
      pages <- 0
      repeat {
        items <- pg$items
        if (skip > 0) items <- items[-seq_len(skip)]
        skip <- 0
        if (length(items) > 0) {
          cache <- bind_rows(cache, tracks_to_tibble(map(items, item_track)))
          n <- n + length(items)
          last_uri <- raw_uri(items[[length(items)]])
        }
        pages <- pages + 1
        if (pages %% 20 == 0) {
          save_progress(FALSE)
          message("  '", pl$name, "': ", n, " songs read so far")
        }
        if (is.null(pg$`next`)) break
        pg <- page_of(check_resp(sp_req(pg$`next`)))
      }
      save_progress(TRUE)
      message("  '", pl$name, "' is up to date (", nrow(cache), " songs).")
    }
  }, spotify_stop = function(e) {
    # Budget used up or blocked: save what we have, then pass the stop on.
    save_progress(FALSE)
    stop(e)
  })
  invisible()
}

# sp_search(): search Spotify. type is "album" or "track"; q is a query such
# as "upc:0123456789012", "isrc:NOX001234567" or 'album:"Title" artist:"Name"'.
# Returns the albums or tracks found.
sp_search <- function(q, type, limit = 5) {
  j <- resp_body_json(check_resp(
    sp_req("/search", query = list(q = q, type = type, limit = limit))
  ))
  compact(j[[paste0(type, "s")]]$items %||% list())
}

# upc_variants(): barcodes are written with 12 digits (UPC) or 13 (EAN) - the
# same barcode with or without a leading zero. Deezer and Spotify don't always
# use the same form, so this returns both versions to try. Non-digits are
# removed; an empty or missing barcode gives nothing to try.
upc_variants <- function(u) {
  if (is.null(u) || is.na(u)) return(character())
  u <- gsub("\\D", "", u)
  if (!nzchar(u)) return(character())
  v <- u
  if (nchar(u) == 12) v <- c(u, paste0("0", u))
  if (nchar(u) == 13 && startsWith(u, "0")) v <- c(u, substring(u, 2))
  unique(v)
}

# find_spotify_album(): find the Spotify album for a release found on Deezer.
#   1. Search by barcode (exact - the same release on both services).
#   2. If that finds nothing, search by album title and artist, and accept a
#      result only if both the title and one of the artists match (ignoring
#      upper/lower case).
# Returns the Spotify album ID, or NA if it isn't (yet) on Spotify.
find_spotify_album <- function(row) {
  for (u in upc_variants(row$upc)) {
    hits <- sp_search(paste0("upc:", u), "album", limit = 1)
    if (length(hits) > 0) return(hits[[1]]$id)
  }
  hits <- sp_search(sprintf('album:"%s" artist:"%s"',
                            clean_q(row$title), clean_q(row$artist)), "album", limit = 5)
  hit <- detect(hits, function(a) {
    norm(a$name %||% "") == norm(row$title) &&
      any(norm(map_chr(a$artists, function(x) x$name %||% "")) == norm(row$artist))
  })
  if (is.null(hit)) NA_character_ else hit$id
}

# lookup_release(): get the Spotify songs for one release found on Deezer,
# using as few Spotify requests as possible:
#   - One-song releases (most singles): get the song's ISRC (the song's
#     international recording code) from Deezer for free, then find that
#     exact recording on Spotify with ONE search. Saves a request per single.
#   - Everything else, or if the ISRC search finds nothing: find the album
#     (find_spotify_album) and get its track list - usually two requests.
# Returns a song table, or NULL if the release isn't (yet) on Spotify.
lookup_release <- function(row) {
  if (identical(row$nb_tracks, "1") && !is.na(row$first_track_id)) {
    isrc <- dz_get(sprintf("/track/%s", row$first_track_id))$isrc %||% NA_character_
    if (!is.na(isrc) && nzchar(isrc)) {
      hits <- sp_search(paste0("isrc:", isrc), "track", limit = 1)
      if (length(hits) > 0) return(tracks_to_tibble(hits[1]))
    }
  }
  sid <- find_spotify_album(row)
  if (is.na(sid)) return(NULL)
  tracks_to_tibble(sp_get_all(sprintf("/albums/%s/tracks", sid)))
}

# is_your_artist(): check that a release found on Spotify really is by (or
# features) one of your artists. Deezer sometimes puts several artists with
# the same name on one artist page (e.g. two singers called Patricia), so a
# release from that page can be by someone else. The release is kept if any
# of its songs has, among its artists, the Spotify ID of one of your artists
# that is matched to the Deezer artist the release came from. Costs no extra
# requests: the artist IDs come with the songs. Releases found before this
# check existed have no deezer_artist_id and are kept, as before.
is_your_artist <- function(tr, row) {
  did <- row$deezer_artist_id
  if (is.null(did) || is.na(did) || !nzchar(did)) return(TRUE)
  yours <- ARTISTS$spotify_id[ARTISTS$deezer_id %in% did]
  if (length(yours) == 0) return(TRUE)
  ids <- unlist(strsplit(tr$artist_ids, "|", fixed = TRUE))
  any(ids %in% yours)
}

# create_playlist(): create a new playlist in your library and return its ID.
# Tries the newer address (/me/playlists) first, then the older one
# (/users/{your id}/playlists) if Spotify doesn't recognise it.
# Creating is never retried automatically (a retry after an error that
# Spotify had actually carried out would make two playlists). After an error,
# it waits 10 s and looks in your playlist list: if the playlist is there, it
# is used; if not, it tries once more.
create_playlist <- function(name, description) {
  body <- list(name = name, public = PLAYLIST_PUBLIC, description = description)
  path <- "/me/playlists"
  send <- function() sp_req(path, method = "POST", body = body, retry = FALSE)
  resp <- send()
  if (!sp_failed(resp) && resp_status(resp) %in% c(404, 405)) {
    me   <- resp_body_json(check_resp(sp_req("/me")))
    path <- sprintf("/users/%s/playlists", me$id)
    resp <- send()
  }
  if (sp_failed(resp)) {
    message("  Spotify gave an error while creating the playlist; checking whether it was made.")
    Sys.sleep(10)
    found <- fetch_my_playlists()
    id <- found$id[found$name == name][1]
    if (!is.na(id)) {
      message("Created playlist '", name, "' (found after an error).")
      return(id)
    }
    resp <- send()
    if (sp_failed(resp)) {
      SERVER_ERROR <<- TRUE
      stop_run("Spotify kept failing while creating the playlist; continuing next run.", "spotify_stop")
    }
  }
  id <- resp_body_json(check_resp(resp))$id
  message("Created playlist '", name, "'.")
  id
}

# playlist_tail_uris(): the Spotify IDs of the last n songs in a playlist
# (about 2-4 requests). Used to check whether songs arrived after an error.
playlist_tail_uris <- function(pid, n) {
  first <- page_of(sp_first(playlist_paths(pid), list(limit = 1)))
  total <- as.integer(first$total %||% 0L)
  if (is.na(total) || total == 0) return(character())
  pg  <- page_of(sp_first(playlist_paths(pid), list(offset = max(0, total - n), limit = 50)))
  out <- character()
  repeat {
    out <- c(out, map_chr(compact(pg$items), raw_uri))
    if (is.null(pg$`next`)) break
    pg <- page_of(check_resp(sp_req(pg$`next`)))
  }
  out
}

# add_songs(): add up to 100 songs to the end of a playlist. Never retried
# automatically, since a retry after an error that Spotify had actually
# carried out would add every song twice. After an error it waits 10 s,
# reads the end of the playlist, and sends again only the songs that aren't
# there. If that fails too, the Spotify work stops for this run.
add_songs <- function(pid, uris) {
  uris <- unname(uris)
  path <- playlist_paths(pid)[1]
  send <- function(u) sp_req(path, method = "POST", body = list(uris = I(u)), retry = FALSE)
  resp <- send(uris)
  if (!sp_failed(resp) && resp_status(resp) %in% c(404, 405)) {
    path <- playlist_paths(pid)[2]
    resp <- send(uris)
  }
  if (sp_failed(resp)) {
    message("  Spotify gave an error while adding songs; checking which ones arrived.")
    Sys.sleep(10)
    missing <- setdiff(uris, playlist_tail_uris(pid, length(uris) + 50))
    if (length(missing) == 0) return(invisible())
    resp <- send(missing)
    if (sp_failed(resp)) {
      SERVER_ERROR <<- TRUE
      stop_run("Spotify kept failing while adding songs; continuing next run.", "spotify_stop")
    }
  }
  check_resp(resp)
  invisible()
}

# add_staged(): add the staged songs to a playlist, after removing duplicates:
#   1. within the staged songs (same Spotify song twice, or the same title
#      and artists twice, e.g. a single that is also on an album),
#   2. songs whose exact title AND artists exist in a check playlist (these
#      are listed in the log),
#   3. if read_existing is TRUE: songs already in the playlist (e.g. added on
#      Thursday, or by a run that stopped halfway),
#   4. songs with exactly the same title AND artists as a song added to an
#      EARLIER weekly playlist (added_songs.csv), e.g. a single that now
#      comes again on the album (added 29 Dec 2026).
# Songs are added 100 at a time, the most Spotify accepts per request; I()
# makes sure even a single song is sent as a list. After each successful
# request, those songs are recorded in week_songs.csv (used for muting once
# you delete the playlist). Returns the number added.
add_staged <- function(pid, read_existing) {
  check_tr   <- bind_rows(PL_DATA[CHECK_PLAYLISTS])
  check_keys <- unique(dup_key(check_tr$title, check_tr$artists))
  pub <- STAGED |>
    distinct(uri, .keep_all = TRUE) |>
    distinct(title, artists, .keep_all = TRUE) |>
    mutate(key = dup_key(title, artists))
  dups <- pub |> filter(key %in% check_keys)
  if (nrow(dups) > 0) {
    message("Leaving out ", nrow(dups), " song(s) already in your playlists:")
    walk2(dups$title, dups$artists, function(t, a) message("  - ", t, " (", a, ")"))
  }
  pub <- pub |> filter(!key %in% check_keys)
  earlier <- ADDED[!ADDED$week %in% PL_NAME, ]
  again <- pub$key %in% dup_key(earlier$title, earlier$artists)
  if (any(again)) {
    message("Leaving out ", sum(again), " song(s) already added in an earlier week.")
    pub <- pub[!again, ]
  }
  gone <- has_deleted_artist(pub$artist_ids)
  if (any(gone)) {
    message("Leaving out ", sum(gone), " song(s) with an artist you deleted from your playlists.")
    pub <- pub[!gone, ]
  }
  if (read_existing && nrow(pub) > 0) {
    # The songs already in the playlist come from the script's own record
    # (week_songs.csv), not from reading the playlist on Spotify. Reading costs
    # one request per 50 songs, which is too many for a big week.
    existing <- WEEK_SONGS[WEEK_SONGS$playlist_id == as.character(pid), ]
    pub <- pub |>
      filter(!uri %in% existing$uri,
             !key %in% dup_key(existing$title, existing$artists))
  }
  if (nrow(pub) > 0) {
    chunks <- split(seq_len(nrow(pub)), ceiling(seq_len(nrow(pub)) / 100))
    walk(chunks, function(rows) {
      ch <- pub[rows, ]
      add_songs(pid, ch$uri)
      WEEK_SONGS <<- bind_rows(WEEK_SONGS, ch |>
        transmute(week = PL_NAME, playlist_id = as.character(pid), uri, title,
                  artists, artist_ids, release_id, release_date))
      write_state(WEEK_SONGS, "week_songs.csv")
      ADDED <<- bind_rows(ADDED, ch |>
        transmute(added_on = as.character(TODAY), week = PL_NAME, title, artists))
      write_state(ADDED, "added_songs.csv")
      N_ADDED <<- N_ADDED + nrow(ch)
    })
  }
  message("Added ", nrow(pub), " song(s).")
  nrow(pub)
}

# set_week_status(): update this week's row in published.csv (and save it):
# the playlist ID, the status ("building" or "done"), the date it was created
# (kept from the first time) and finished, and the running total of songs
# added ("added" is added to the previous total).
set_week_status <- function(pid, status, added = 0) {
  row  <- PUBLISHED[PUBLISHED$week == PL_NAME, ]
  prev <- if (nrow(row) > 0) suppressWarnings(as.integer(row$n_songs[1])) else 0L
  if (is.na(prev)) prev <- 0L
  new <- tibble(
    week        = PL_NAME,
    playlist_id = as.character(pid),
    status      = status,
    created_on  = if (nrow(row) > 0 && !is.na(row$created_on[1])) row$created_on[1] else as.character(TODAY),
    finished_on = if (status == "done") as.character(TODAY) else NA_character_,
    n_songs     = as.character(prev + added)
  )
  PUBLISHED <<- bind_rows(PUBLISHED[PUBLISHED$week != PL_NAME, ], new)
  write_state(PUBLISHED, "published.csv")
}

# ---- Deezer -----------------------------------------------------------------

# dz_get(): the one place where Deezer requests are made. Deezer needs no
# login. It waits DEEZER_PACE seconds before each request and tries up to
# 5 times:
#   - network problems, server errors or 429: wait 5 s and retry,
#   - Deezer's own speed-limit error (code 4, "Quota limit exceeded" - Deezer
#     allows about 50 requests per 5 seconds): wait 6 s and retry,
#   - other Deezer errors (e.g. "no data"): return NULL.
# On success it returns the reply as a list.
# If all 5 tries fail, it also returns NULL, but counts the failure
# (DZ_FAILS). After DEEZER_FAIL_LIMIT complete failures in a row, Deezer
# counts as down for the rest of the run (DEEZER_DOWN): the current step is
# stopped with a "deezer_stop", later calls return NULL at once, and the run
# ends red. The callers use DZ_FAILS to avoid marking an artist as checked or
# "not_found" when Deezer failed for them (added 29 Dec 2026, after the
# outages of 23 Nov and 7 Dec looked like quiet days).
DZ_FAILS    <- 0
DZ_STREAK   <- 0
DEEZER_DOWN <- FALSE
dz_get <- function(path, query = list()) {
  # Deezer already counted as down: don't try, but count it as a failure so
  # the caller doesn't take the NULL for "no data".
  if (DEEZER_DOWN) {
    DZ_FAILS <<- DZ_FAILS + 1
    return(NULL)
  }
  for (attempt in 1:5) {
    Sys.sleep(DEEZER_PACE)
    req <- request(paste0(DZ, path)) |>
      req_timeout(30) |>
      req_error(is_error = function(r) FALSE)
    if (length(query)) req <- req_url_query(req, !!!query)
    resp <- tryCatch(req_perform(req), error = function(e) NULL)
    if (is.null(resp) || resp_status(resp) >= 500 || resp_status(resp) == 429) {
      Sys.sleep(5)
      next
    }
    j <- tryCatch(resp_body_json(resp, check_type = FALSE), error = function(e) NULL)
    if (is.null(j)) {
      Sys.sleep(5)
      next
    }
    if (!is.null(j$error)) {
      if (identical(as.integer(j$error$code %||% 0), 4L)) {  # "Quota limit exceeded"
        Sys.sleep(6)
        next
      }
      DZ_STREAK <<- 0
      return(NULL)                                           # e.g. no data
    }
    DZ_STREAK <<- 0
    return(j)
  }
  DZ_FAILS  <<- DZ_FAILS + 1
  DZ_STREAK <<- DZ_STREAK + 1
  if (DZ_STREAK >= DEEZER_FAIL_LIMIT) {
    DEEZER_DOWN <<- TRUE
    stop_run(sprintf("Deezer failed %d times in a row; it seems to be down. The Deezer steps stop for this run.",
                     DZ_STREAK), "deezer_stop")
  }
  NULL
}

# match_artist(): find the Deezer artist that corresponds to one of your
# Spotify artists. Done once per artist; the result is saved in artists.csv.
#   1. Search Deezer's artists for the name (plain text: Deezer's field syntax,
#      like artist:"Name", often returns nothing) and keep only EXACT name
#      matches (ignoring upper/lower case). None -> "not_found".
#   2. Confirm the match: search Deezer's songs for "<artist> <one of your songs
#      by this artist>". If a result's artist is one of the candidates ->
#      "matched" (most reliable, also tells apart artists with the same name).
#   3. If not confirmed but there is only one artist with that name -> "name".
#   4. Several same-named artists and no confirmation -> pick the one with
#      most fans, but mark it "uncertain" (checked on Spotify instead, unless
#      CHECK_UNCERTAIN is TRUE).
match_artist <- function(name, sample_title) {
  res   <- dz_get("/search/artist", list(q = clean_q(name), limit = 25))
  cands <- keep(res$data %||% list(), function(a) norm(a$name %||% "") == norm(name))
  if (length(cands) == 0) {
    return(list(deezer_id = NA_character_, deezer_name = NA_character_, match = "not_found"))
  }
  ids <- map_chr(cands, function(a) id_chr(a$id))

  # Confirm with one of your own songs by this artist
  if (nzchar(sample_title)) {
    tr  <- dz_get("/search/track", list(q = paste(clean_q(name), clean_q(sample_title)), limit = 25))
    hit <- detect(tr$data %||% list(), function(t) id_chr(t$artist$id) %in% ids)
    if (!is.null(hit)) {
      return(list(deezer_id = id_chr(hit$artist$id), deezer_name = hit$artist$name,
                  match = "matched"))
    }
  }

  # Not confirmed: accept a single exact name, otherwise mark as uncertain
  if (length(cands) == 1) {
    return(list(deezer_id = ids[1], deezer_name = cands[[1]]$name, match = "name"))
  }
  fans <- map_dbl(cands, function(a) as.numeric(a$nb_fan %||% 0))
  i <- which.max(fans)
  list(deezer_id = ids[i], deezer_name = cands[[i]]$name, match = "uncertain")
}

# deezer_new_releases(): get an artist's releases from Deezer (up to 5 pages
# of 100, enough even for very prolific artists) and keep only those that:
#   - were released between SINCE and today, and
#   - are one of the types in INCLUDE_TYPES (album/single/ep).
deezer_new_releases <- function(did) {
  out <- list()
  idx <- 0
  for (page in 1:5) {
    j <- dz_get(sprintf("/artist/%s/albums", did), list(limit = 100, index = idx))
    items <- j$data %||% list()
    out <- c(out, items)
    if (is.null(j$`next`) || length(items) == 0) break
    idx <- idx + length(items)
  }
  keep(out, function(a) {
    d <- as_day(a$release_date %||% NA_character_)
    !is.na(d) && d >= SINCE && d <= TODAY && (a$record_type %||% "") %in% INCLUDE_TYPES
  })
}

# ---- Muting artists ---------------------------------------------------------

# song_artist_ids(): the Spotify artist IDs of each song, as a list (one entry
# per song). Songs staged before the muting update have no artist_ids; for
# those, the "Artist A, Artist B" text is split and the names are looked up
# among your artists (my_names -> my_ids), which works unless a name itself
# contains ", ".
song_artist_ids <- function(artist_ids, artists, my_ids, my_names) {
  map2(artist_ids, artists, function(ids, nms) {
    if (!is.na(ids) && nzchar(ids)) return(strsplit(ids, "|", fixed = TRUE)[[1]])
    if (is.na(nms)) return(character())
    found <- my_ids[match(strsplit(nms, ", ", fixed = TRUE)[[1]], my_names)]
    found[!is.na(found)]
  })
}

# source_song_counts(): how many songs each artist has in your source
# playlists, as a named vector (name = Spotify artist ID). Used to notice when
# you save a muted artist's song from somewhere else.
source_song_counts <- function(src) {
  ids <- unlist(strsplit(src$artist_ids[!is.na(src$artist_ids)], "|", fixed = TRUE))
  c(table(ids[nzchar(ids)]))
}

# judge_deleted_weeks(): judge every finished weekly playlist that is no
# longer in your library (deleted = unfollowed in Spotify) and hasn't been
# judged yet. Weeks are judged oldest first, so "in a row" follows time.
# Each week counts ONCE per artist, however many songs they had in it:
#   1. a song is saved if it is in your source playlists (same Spotify song,
#      or exactly the same title and artists - e.g. you saved the album
#      version of a single),
#   2. "your artists" = artists that appear in your source playlists, as
#      main or featured artist on a song,
#   3. for each of your artists on the week: any song with them saved ->
#      strikes back to 0; nothing saved -> +1 strike. When an artist
#      reaches MUTE_AFTER_MISSES, they are muted, and
#      the number of their songs in your source playlists is noted for the
#      unmute check.
# (The strikes are kept in the "misses" column of state/artists.csv.)
# Artists that are already muted are left as they are. Afterwards the week's
# record is removed from week_songs.csv and the judging date is noted in
# published.csv. Weeks from before this feature have no record and are only
# marked as judged.
# A week is only judged once it has been missing from your library on two
# different days (missing_since is set the first day), so a one-off glitch
# in Spotify's playlist list can't mute artists (added 29 Dec 2026). If the
# playlist is back, missing_since is cleared.
judge_deleted_weeks <- function(src, art) {
  back <- !is.na(PUBLISHED$missing_since) & PUBLISHED$playlist_id %in% MY_PL$id
  PUBLISHED$missing_since[back] <<- NA_character_
  gone <- PUBLISHED |>
    filter(status == "done", is.na(judged_on),
           is.na(playlist_id) | !playlist_id %in% MY_PL$id) |>
    arrange(created_on)
  new_missing <- PUBLISHED$week %in% gone$week & is.na(PUBLISHED$missing_since)
  if (any(new_missing)) {
    PUBLISHED$missing_since[new_missing] <<- as.character(TODAY)
    message("Weekly playlist(s) missing for the first time (judged next run if still gone): ",
            paste(PUBLISHED$week[new_missing], collapse = ", "))
  }
  gone <- gone |> filter(week %in% PUBLISHED$week[!is.na(as_day(PUBLISHED$missing_since)) &
                                                   as_day(PUBLISHED$missing_since) < TODAY])
  if (nrow(gone) == 0) return(invisible())

  # Your saved songs (by Spotify ID and by exact title + artists), and how many
  # songs each artist has, both taken from the source playlists.
  saved_uris <- src$uri
  saved_keys <- dup_key(src$title, src$artists)
  counts     <- source_song_counts(src)

  for (w in seq_len(nrow(gone))) {
    wk    <- gone$week[w]
    songs <- WEEK_SONGS |> filter(week == wk)

    # For each song: who is on it and was it saved.
    songs$ids   <- song_artist_ids(songs$artist_ids, songs$artists, art$spotify_id, art$name)
    songs$saved <- songs$uri %in% saved_uris | dup_key(songs$title, songs$artists) %in% saved_keys

    # One row per song and artist (only your artists), then one row per
    # artist for the whole week: was any song with them saved?
    per_artist <- tibble(spotify_id = as.character(unlist(songs$ids)),
                         saved      = rep(songs$saved, lengths(songs$ids))) |>
      filter(spotify_id %in% art$spotify_id) |>
      group_by(spotify_id) |>
      summarise(saved = any(saved), .groups = "drop")

    # Update the strikes: saved -> 0, not saved -> +1. Already muted artists
    # are skipped.
    n_muted <- 0; n_strike <- 0; n_reset <- 0
    for (a in seq_len(nrow(per_artist))) {
      sid <- per_artist$spotify_id[a]
      i <- which(ARTISTS$spotify_id == sid)[1]
      if (is.na(i) || !is.na(ARTISTS$muted_on[i])) next
      misses <- if (per_artist$saved[a]) 0L else (suppressWarnings(as.integer(ARTISTS$misses[i])) %|na|% 0L) + 1L
      if (per_artist$saved[a]) n_reset <- n_reset + 1 else n_strike <- n_strike + 1
      ARTISTS$misses[i]      <<- as.character(misses)
      ARTISTS$last_judged[i] <<- as.character(TODAY)
      if (misses >= MUTE_AFTER_MISSES) {
        ARTISTS$muted_on[i]      <<- as.character(TODAY)
        ARTISTS$songs_at_mute[i] <<- as.character(counts[sid] %|na|% 0L)
        n_muted <- n_muted + 1
        MUTED_TODAY <<- c(MUTED_TODAY, ARTISTS$name[i])
        message("  muted: ", ARTISTS$name[i], " (", misses, " weekly playlists in a row with nothing saved)")
      }
    }

    # Log the result, forget the week's record and mark the week as judged.
    message(sprintf("Judged '%s': %d song(s), %d saved; %d artist(s) back to 0, %d got a strike, %d muted.",
                    wk, nrow(songs), sum(songs$saved), n_reset, n_strike, n_muted))
    WEEK_SONGS <<- WEEK_SONGS |> filter(week != wk)
    PUBLISHED$judged_on[PUBLISHED$week == wk] <<- as.character(TODAY)
  }
}

# unmute_returning(): unmute artists you have saved again. If a muted artist
# now has MORE songs in your source playlists than when they were muted, you
# added one from another source, so they are unmuted and start again at 0
# misses. If they have fewer (you removed songs), the noted number is lowered,
# so that the next song you add still counts. An artist you muted by hand
# (muted_on filled in, songs_at_mute empty) gets today's number noted.
unmute_returning <- function(src) {
  counts <- source_song_counts(src)
  for (i in which(!is.na(ARTISTS$muted_on))) {
    now    <- counts[ARTISTS$spotify_id[i]] %|na|% 0L
    before <- suppressWarnings(as.integer(ARTISTS$songs_at_mute[i]))
    if (is.na(before)) {
      ARTISTS$songs_at_mute[i] <<- as.character(now)
    } else if (now > before) {
      ARTISTS$muted_on[i]      <<- NA_character_
      ARTISTS$songs_at_mute[i] <<- NA_character_
      ARTISTS$misses[i]        <<- "0"
      message("  unmuted: ", ARTISTS$name[i], " (you saved one of their songs)")
    } else if (now < before) {
      ARTISTS$songs_at_mute[i] <<- as.character(now)
    }
  }
}

# ---- Deleted artists ---------------------------------------------------------

# deleted_ids(): the Spotify IDs of the artists you have deleted (and not
# added back since).
deleted_ids <- function() DELETED$spotify_id[is.na(DELETED$returned_on)]

# has_deleted_artist(): for each song (its "|"-joined artist IDs), TRUE if
# any of its artists, main or featured, is a deleted artist.
has_deleted_artist <- function(artist_ids) {
  del <- deleted_ids()
  if (length(artist_ids) == 0 || length(del) == 0) return(rep(FALSE, length(artist_ids)))
  ids <- strsplit(ifelse(is.na(artist_ids), "", artist_ids), "|", fixed = TRUE)
  map_lgl(ids, function(v) any(v %in% del))
}

# update_deleted_artists(): compare the artists in your source playlists now
# with every artist the script has ever seen there (state/artists.csv keeps
# them all). Anyone no longer on any song, as main or featured artist, is
# added to state/deleted_artists.csv with today's date. Anyone on that list
# who is back in your playlists gets today's date as returned_on, so they
# are no longer treated as deleted. Only called when the source playlists
# are fully read and up to date, so a half-read copy can't make artists
# look deleted; MAX_NEW_DELETED is an extra safety stop.
update_deleted_artists <- function(src) {
  now_ids <- unique(unlist(strsplit(src$artist_ids[!is.na(src$artist_ids)], "|", fixed = TRUE)))
  now_ids <- now_ids[nzchar(now_ids)]
  if (length(now_ids) == 0) return(invisible())
  known <- ARTISTS$spotify_id[!is.na(ARTISTS$spotify_id) & nzchar(ARTISTS$spotify_id)]
  new   <- setdiff(setdiff(known, now_ids), deleted_ids())
  if (length(new) > MAX_NEW_DELETED) {
    message("Deleted artists: ", length(new), " artists seem to have disappeared at once ",
            "(more than MAX_NEW_DELETED = ", MAX_NEW_DELETED, "); nothing recorded. ",
            "Raise MAX_NEW_DELETED if this is right.")
    TOO_MANY_DELETED <<- TRUE
    return(invisible())
  }

  # Artists you added back: mark them as returned.
  back <- DELETED$spotify_id %in% now_ids & is.na(DELETED$returned_on)
  if (any(back)) {
    DELETED$returned_on[back] <<- as.character(TODAY)
    message("Back in your playlists (no longer deleted): ", paste(DELETED$name[back], collapse = ", "))
  }

  # Newly deleted artists: add them (replacing an older "returned" row).
  if (length(new) > 0) {
    DELETED <<- bind_rows(DELETED[!DELETED$spotify_id %in% new, ],
                          tibble(spotify_id  = new,
                                 name        = ARTISTS$name[match(new, ARTISTS$spotify_id)],
                                 noticed_on  = as.character(TODAY),
                                 returned_on = NA_character_))
    message(length(new), " artist(s) deleted from your playlists: ",
            paste(ARTISTS$name[match(new, ARTISTS$spotify_id)], collapse = ", "))
  }
}

# remove_from_playlist(): remove songs (Spotify URIs) from one playlist, 100
# per request, the most Spotify accepts. Tries the new address (/items) and
# falls back to the old one (/tracks), which uses a different field name.
# Returns FALSE if Spotify rejects the request (status 400), e.g. if it
# refuses songs that are no longer in the playlist.
remove_from_playlist <- function(pid, uris) {
  uris <- unique(uris)
  for (rows in split(seq_along(uris), ceiling(seq_along(uris) / 100))) {
    ch   <- map(uris[rows], function(u) list(uri = u))
    resp <- sp_req(sprintf("/playlists/%s/items", pid), method = "DELETE", body = list(items = ch))
    if (resp_status(resp) %in% c(404, 405)) {
      resp <- sp_req(sprintf("/playlists/%s/tracks", pid), method = "DELETE", body = list(tracks = ch))
    }
    if (resp_status(resp) == 400) return(FALSE)
    check_resp(resp)
  }
  TRUE
}

# read_playlist_songs(): read a playlist's songs from Spotify (one request
# per 50 songs). Used for release playlists the script has no record of.
read_playlist_songs <- function(pid) {
  tracks_to_tibble(map(sp_get_all(playlist_paths(pid)), item_track))
}

# clean_release_playlists(): remove songs by deleted artists from every
# playlist in your library whose name starts with RELEASE_PLAYLIST_PREFIX.
#   - A playlist is checked if it was never checked, or was last checked
#     before the newest deleted artist was noticed.
#   - The songs come from the script's own record (week_songs.csv: no
#     requests) when it has one; older playlists are read from Spotify.
#   - If Spotify rejects a removal based on the record (e.g. you already
#     removed a song yourself), the playlist is read and only the songs
#     still in it are removed.
#   - Removed songs are also taken out of week_songs.csv, so they don't
#     count for muting when you later delete the playlist.
#   - Stops (and continues next run) when the request budget runs low.
#   - A playlist that can't be changed (an error) is logged and marked as
#     checked, so it isn't retried every day.
clean_release_playlists <- function() {
  del <- deleted_ids()
  if (length(del) == 0 || is.null(MY_PL)) return(invisible())
  newest <- max(as_day(DELETED$noticed_on[is.na(DELETED$returned_on)]), na.rm = TRUE)
  rel    <- MY_PL[startsWith(MY_PL$name, RELEASE_PLAYLIST_PREFIX), ]
  last   <- as_day(CLEANED$cleaned_on[match(rel$id, CLEANED$playlist_id)])
  rel    <- rel[is.na(last) | last < newest, ]
  if (nrow(rel) == 0) {
    message("No release playlists need checking.")
    return(invisible())
  }
  message(nrow(rel), " release playlist(s) to check.")

  for (k in seq_len(nrow(rel))) {
    check_time()
    pid <- rel$id[k]
    rec <- WEEK_SONGS[WEEK_SONGS$playlist_id %in% pid, ]

    # Enough requests left? Reading costs one per 50 songs; removing one
    # per 100 songs (a few kept spare).
    need <- if (nrow(rec) > 0) 3 else ceiling((rel$total[k] %|na|% 500) / 50) + 3
    if (budget_left() <= SPOTIFY_RESERVE + need) {
      message("Stopping to keep requests free; the rest are checked next run.")
      break
    }

    removed <- tryCatch({
      songs <- if (nrow(rec) > 0) rec else read_playlist_songs(pid)
      hit   <- songs$uri[has_deleted_artist(songs$artist_ids)]
      if (length(hit) > 0 && !remove_from_playlist(pid, hit)) {
        now <- read_playlist_songs(pid)
        hit <- intersect(hit, now$uri)
        if (length(hit) > 0 && !remove_from_playlist(pid, hit)) {
          stop("Spotify rejected the removal.", call. = FALSE)
        }
      }
      WEEK_SONGS <<- WEEK_SONGS[!(WEEK_SONGS$playlist_id %in% pid & WEEK_SONGS$uri %in% hit), ]
      if (length(hit) > 0) message("  '", rel$name[k], "': removed ", length(hit), " song(s).")
      as.character(length(hit))
    },
    spotify_stop = function(e) stop(e),
    time_stop    = function(e) stop(e),
    error        = function(e) {
      message("  '", rel$name[k], "': could not be cleaned (", conditionMessage(e), ").")
      "failed"
    })

    # Note the check, adding to the earlier total of removed songs.
    prev <- suppressWarnings(as.integer(CLEANED$removed[CLEANED$playlist_id == pid][1])) %|na|% 0L
    CLEANED <<- bind_rows(CLEANED[CLEANED$playlist_id != pid, ],
                          tibble(playlist_id = pid, name = rel$name[k],
                                 cleaned_on  = as.character(TODAY),
                                 removed     = if (removed == "failed") "failed"
                                               else as.character(prev + as.integer(removed))))
    save_state()
  }
}

# ---- Running the phases -----------------------------------------------------

# Flags that record why a run stopped early:
#   SPOTIFY_STOPPED - Spotify budget used up or blocked: skip later Spotify work
#   TIME_STOPPED    - time limit reached: skip the remaining phases
SPOTIFY_STOPPED <- FALSE
TIME_STOPPED    <- FALSE

# run_phase(): run one block of the script. If it stops with a "spotify_stop",
# "time_stop" or "deezer_stop" (see stop_run), print the reason, set the
# matching flag and carry on, instead of crashing. Any other error still stops the script, so
# real bugs are visible. The block runs in the main script's environment, so
# changes it makes (e.g. to ARTISTS or PENDING) are kept.
run_phase <- function(expr) {
  tryCatch({
    force(expr)
    invisible(TRUE)
  }, spotify_stop = function(e) {
    message("Spotify: ", conditionMessage(e))
    SPOTIFY_STOPPED <<- TRUE
    invisible(FALSE)
  }, time_stop = function(e) {
    message(conditionMessage(e))
    TIME_STOPPED <<- TRUE
    invisible(FALSE)
  }, deezer_stop = function(e) {
    message(conditionMessage(e))
    invisible(FALSE)
  })
}

# spotify_ok(): TRUE if Spotify can still be used in this run.
spotify_ok <- function() !SPOTIFY_STOPPED && !TIME_STOPPED && !is.null(MY_PL)

# Your list of Spotify playlists; filled in phase 1. Stays NULL if Spotify
# can't be reached, in which case the saved copies are used.
MY_PL <- NULL

# playlist_id_for(): find a playlist's Spotify ID from its name. Uses your
# current playlist list if it was fetched (stopping with an error if the name
# doesn't exist, so a typo in the settings is caught). If Spotify couldn't be
# reached, it falls back to the names saved from earlier runs.
playlist_id_for <- function(nm) {
  if (!is.null(MY_PL)) {
    ids <- MY_PL$id[MY_PL$name == nm]
    if (length(ids) == 0) stop(sprintf("No playlist named '%s' found.", nm), call. = FALSE)
    if (length(ids) > 1) warning(sprintf("Several playlists named '%s'; using the first.", nm))
    return(ids[1])
  }
  ids <- META$playlist_id[META$name == nm]
  if (length(ids) > 0) ids[1] else NA_character_
}

# What should happen to this week's playlist today? WEEK_STATUS is "none"
# (not created yet), "building" (created, "(in progress)") or "done".
#   BUILD_DUE  - Thursday, and not created yet: create it with the songs
#                staged so far.
#   FINISH_DUE - not finished yet, and it's Friday - or Saturday/Sunday if
#                Friday's run failed. On the weekend this only happens if the
#                playlist was started on Thursday or there are songs staged on
#                or before this week's Friday, so starting the script on a
#                weekend doesn't create a playlist right away.
this_friday <- TODAY - (WEEKDAY - PUBLISH_DAY)
week_row    <- PUBLISHED[PUBLISHED$week == PL_NAME, ]
WEEK_STATUS <- if (nrow(week_row) > 0) week_row$status[1] else "none"
BUILD_DUE   <- WEEK_STATUS == "none" && WEEKDAY == BUILD_DAY
FINISH_DUE  <- WEEK_STATUS != "done" && (
  IS_PUBLISH_DAY ||
    (WEEKDAY %in% CATCH_UP_DAYS &&
       (WEEK_STATUS == "building" ||
          any(as_day(STAGED$staged_on) <= this_friday, na.rm = TRUE)))
)
PLAYLIST_DUE <- BUILD_DUE || FINISH_DUE

# publish_reserve(): how many Spotify requests must be kept free on days when
# the playlist is built or finished: creating it (up to 2), reading what's
# already in it (a few), renaming it (1), and one "add" request per 100 songs
# (with room for some more songs).
publish_reserve <- function() {
  if (PLAYLIST_DUE) SPOTIFY_RESERVE + 8 + ceiling((nrow(STAGED) + 100) / 100) else SPOTIFY_RESERVE
}

message(sprintf("Today: %s (weekday %d). This week's playlist: '%s' (status: %s)%s",
                TODAY, WEEKDAY, PL_NAME, WEEK_STATUS,
                if (BUILD_DUE) " - to be created today." else
                  if (FINISH_DUE) " - to be finished today." else "."))

# count_skip(): a release by one of your artists was skipped because Spotify
# says it's by someone else. Adds 1 to the artist's skip count. After
# SKIPS_BEFORE_UNCERTAIN skips in a row (with no kept release in between),
# the Deezer match is probably wrong (a namesake): the match is changed to
# "uncertain" (flagged_on = today), so the artist isn't checked for releases
# until the ISRC matching (matching/isrc_match.R, run by hand) has fixed or
# confirmed it. Artists the ISRC matching has confirmed (isrc_confirmed) are
# never flagged automatically.
FLAGGED <- character()
count_skip <- function(did) {
  rows <- which(ARTISTS$deezer_id %in% did)
  if (length(rows) == 0) return(invisible())
  n <- suppressWarnings(as.integer(ARTISTS$skips[rows]))
  n[is.na(n)] <- 0L
  ARTISTS$skips[rows] <<- as.character(n + 1L)
  flag <- rows[(n + 1L) >= SKIPS_BEFORE_UNCERTAIN & is.na(ARTISTS$isrc_confirmed[rows])]
  if (length(flag) > 0) {
    ARTISTS$match[flag]      <<- "uncertain"
    ARTISTS$flagged_on[flag] <<- as.character(TODAY)
    ARTISTS$skips[flag]      <<- "0"
    FLAGGED <<- c(FLAGGED, ARTISTS$name[flag])
    message("  ", paste(ARTISTS$name[flag], collapse = ", "), ": ", SKIPS_BEFORE_UNCERTAIN,
            " releases in a row were by someone else on Spotify; the match is set to",
            " uncertain until the ISRC matching is run.")
  }
  invisible()
}

# Counters for the run summary at the end (see write_run_summary()).
N_NEW <- 0; N_ADDED <- 0; N_SKIPPED <- 0; N_DROPPED <- 0; N_RETRIED <- 0
MUTED_TODAY <- character()

# write_run_summary(): a short summary of the run, shown at the top of the
# run's page on GitHub (Actions > the run > Summary). GitHub gives the file
# to write to in GITHUB_STEP_SUMMARY; when the script runs on your own
# computer there is no such file and nothing is written (added 29 Dec 2026).
write_run_summary <- function() {
  out <- Sys.getenv("GITHUB_STEP_SUMMARY")
  if (!nzchar(out)) return(invisible())
  near <- read_state("about_to_be_muted.csv", c("spotify_id", "name", "misses", "last_judged"))
  wk   <- PUBLISHED[PUBLISHED$week %in% PL_NAME, ]
  list_or_none <- function(x) if (length(x) == 0) "none" else paste(x, collapse = ", ")
  lines <- c(
    sprintf("## New releases run, %s", TODAY),
    "",
    "| | |", "|---|---|",
    sprintf("| Spotify requests used | %d of %d |", SPOTIFY_USED, MAX_SPOTIFY_REQUESTS),
    sprintf("| Short Spotify blocks waited out | %d |", BLOCK_WAITS),
    sprintf("| New releases found on Deezer | %d |", N_NEW),
    sprintf("| Songs added to the weekly playlist | %d |", N_ADDED),
    sprintf("| Songs staged for the weekly playlist | %d |", nrow(STAGED)),
    sprintf("| Releases still waiting for a Spotify lookup | %d |", nrow(PENDING)),
    sprintf("| Skipped (by another artist on Spotify) | %d |", N_SKIPPED),
    sprintf("| Not on Spotify: dropped / retried | %d / %d |", N_DROPPED, N_RETRIED),
    sprintf("| Deezer requests that failed or were skipped | %d%s |", DZ_FAILS, if (DEEZER_DOWN) " (Deezer was down)" else ""),
    sprintf("| This week's playlist | %s |", if (nrow(wk) > 0) wk$status[1] else "not started"),
    "",
    sprintf("**Muted today:** %s", list_or_none(MUTED_TODAY)),
    "",
    sprintf("**Match set to uncertain today (run the ISRC matching):** %s", list_or_none(FLAGGED)),
    "",
    sprintf("**About to be muted (%d or %d weekly playlists in a row with nothing saved):** %s",
            MUTE_AFTER_MISSES - 2, MUTE_AFTER_MISSES - 1,
            list_or_none(sprintf("%s (%s)", near$name, near$misses)))
  )
  if (BLOCKED)      lines <- c(lines, "", "**Spotify blocked further requests.** The next run continues.")
  if (SERVER_ERROR) lines <- c(lines, "", "**Spotify kept giving server errors.** The next run continues.")
  cat(lines, file = out, sep = "\n", append = TRUE)
  invisible()
}

# The main script. Everything is inside tryCatch(..., finally = ...), so the
# state is always saved at the end - even if a real error stops the script.
tryCatch({

  # == 1. Spotify: bring the local copies of your playlists up to date ========

  # Get your list of playlists (with version codes and song counts).
  message("== 1. Updating local copies of your playlists")
  run_phase(MY_PL <- fetch_my_playlists())

  # Look up the IDs of all playlists the script needs, and update each saved
  # copy (skipped if Spotify is unreachable or the budget is used up). On
  # Thursdays and Fridays, full re-reads are postponed so the budget goes to
  # the playlist.
  needed <- unique(c(SOURCE_PLAYLISTS, CHECK_PLAYLISTS))
  pl_ids <- setNames(map_chr(needed, playlist_id_for), needed)
  for (nm in needed) {
    if (is.na(pl_ids[[nm]]) || !spotify_ok()) next
    run_phase(sync_playlist(MY_PL[MY_PL$id == pl_ids[[nm]], ][1, ],
                            allow_full = !(WEEKDAY %in% c(BUILD_DAY, PUBLISH_DAY)) ||
                              FULL_REFRESH))
  }

  # Load the saved copies, and note which copies are complete (fully read at
  # least once). Only complete copies are trusted for the duplicate check.
  PL_DATA  <- map(needed, function(nm) {
    if (is.na(pl_ids[[nm]])) empty_tracks() else read_state(pl_file(pl_ids[[nm]]), TRACK_COLS)
  }) |> setNames(needed)
  complete <- map_lgl(needed, function(nm) {
    m <- META[META$playlist_id %in% pl_ids[[nm]], ]
    nrow(m) == 1 && !is.na(m$snapshot)
  }) |> setNames(needed)

  # == 2. Deezer: match new artists ============================================
  message("== 2. Matching artists to Deezer")

  # Build a table of all artists in the source playlists: split each song's
  # "|"-joined artist IDs and names into one row per artist. pos is the
  # artist's position on the song (1 = main artist), used for
  # MAIN_ARTISTS_ONLY. sample_title is one of your songs by that artist, used
  # to confirm the Deezer match. Songs where IDs and names don't line up are
  # skipped. Each artist is kept once.
  src <- bind_rows(PL_DATA[SOURCE_PLAYLISTS])
  if (nrow(src) > 0) {
    ids <- strsplit(src$artist_ids, "|", fixed = TRUE)
    nms <- strsplit(src$artist_names, "|", fixed = TRUE)
    ok  <- lengths(ids) == lengths(nms)
    art <- tibble(
      spotify_id   = unlist(ids[ok]),
      name         = unlist(nms[ok]),
      pos          = unlist(map(ids[ok], seq_along)),
      sample_title = rep(src$title[ok], lengths(ids[ok]))
    ) |>
      filter(nzchar(spotify_id))
    if (MAIN_ARTISTS_ONLY) art <- filter(art, pos == 1)
    art <- distinct(art, spotify_id, .keep_all = TRUE)
  } else {
    art <- tibble(spotify_id = character(), name = character(), sample_title = character())
  }
  message(nrow(art), " unique artists in your source playlists.")

  # Add artists not seen before to the artist table (without a match yet), and
  # make a lookup from artist ID to one of your songs by that artist.
  new_art <- art |> filter(!spotify_id %in% ARTISTS$spotify_id)
  if (nrow(new_art) > 0) {
    ARTISTS <- bind_rows(ARTISTS, tibble(spotify_id = new_art$spotify_id, name = new_art$name))
  }
  sample_titles <- setNames(art$sample_title, art$spotify_id)

  # == Muting: judge deleted weekly playlists, unmute returning artists =======
  # Only done when your source playlists were read completely AND are up to
  # date in this run (their saved version code equals Spotify's), so a song
  # you saved just before deleting a weekly playlist is never missed. If not,
  # it simply waits for a later run.
  src_ids <- pl_ids[SOURCE_PLAYLISTS]
  src_fresh <- !is.null(MY_PL) && all(complete[SOURCE_PLAYLISTS]) &&
    all(map_lgl(src_ids, function(id) {
      identical(META$snapshot[META$playlist_id %in% id][1], MY_PL$snapshot[MY_PL$id %in% id][1])
    }))
  if (src_fresh) {
    message("== Muting: checking for deleted weekly playlists")
    judge_deleted_weeks(src, art)
    unmute_returning(src)
    message("== Deleted artists: checking your source playlists")
    update_deleted_artists(src)
    save_state()
  } else {
    message("Muting and deleted-artist checks postponed: your source playlists are not up to date in this run.")
  }
  message(length(deleted_ids()), " artist(s) on the deleted list.")
  muted <- ARTISTS$spotify_id[!is.na(ARTISTS$muted_on)]
  message(length(muted), " artist(s) muted.")

  # Decide which artists need matching:
  #   - those never matched,
  #   - those that were "not_found" or "uncertain" more than 60 days ago
  #     (Deezer's catalogue changes, so they get another try), and
  #   - any non-manual match made before REMATCH_BEFORE (a one-time redo after
  #     the search fix; it happens once, since the new match gets today's date).
  # "manual" rows are never touched.
  # Artists flagged by SKIPS_BEFORE_UNCERTAIN are left for the ISRC matching
  # (a plain rematch would probably pick the same wrong Deezer artist again).
  matched_on <- as_day(ARTISTS$matched_on)
  to_match <- which(
    ARTISTS$spotify_id %in% art$spotify_id & is.na(ARTISTS$flagged_on) & (
      is.na(ARTISTS$match) |
        (ARTISTS$match %in% c("not_found", "uncertain") &
           (is.na(matched_on) | matched_on <= TODAY - 60)) |
        (ARTISTS$match %in% c("not_found", "uncertain", "name", "matched") &
           !is.na(matched_on) & matched_on < REMATCH_BEFORE)
    )
  )
  message(length(to_match), " artists to match.")

  # Match them one by one, saving progress every 200 artists. Stops calmly if
  # the time limit is reached; the rest are matched in the next run.
  run_phase({
    for (k in seq_along(to_match)) {
      check_time()
      i <- to_match[k]
      fails_before <- DZ_FAILS
      m <- match_artist(ARTISTS$name[i], sample_titles[[ARTISTS$spotify_id[i]]] %||% "")
      if (DZ_FAILS > fails_before) next   # Deezer failed: keep the old match, try again next run
      ARTISTS$deezer_id[i]   <- m$deezer_id
      ARTISTS$deezer_name[i] <- m$deezer_name
      ARTISTS$match[i]       <- m$match
      ARTISTS$matched_on[i]  <- as.character(TODAY)
      if (k %% 200 == 0) {
        save_state()
        message("  matched ", k, " of ", length(to_match))
      }
    }
  })

  # Save, and print how many artists have each match type.
  save_state()
  print(table(ARTISTS$match, useNA = "ifany"))

  # == 3. Deezer: look for new releases ========================================
  if (!TIME_STOPPED && !DEEZER_DOWN) {
    message("== 3. Checking artists for new releases on Deezer (since ", SINCE, ")")

    # Find the artists to check: in your source playlists, matched to Deezer
    # with an accepted match type, and not already checked today (in case the
    # workflow runs twice in a day). Muted artists are skipped. Several Spotify
    # artists can share one Deezer artist, so each Deezer ID is checked once.
    ok_types <- c("matched", "name", "manual", if (CHECK_UNCERTAIN) "uncertain")
    due <- ARTISTS |>
      filter(spotify_id %in% art$spotify_id, !spotify_id %in% muted,
             !is.na(deezer_id), match %in% ok_types, is.na(flagged_on)) |>
      group_by(deezer_id) |>
      summarise(done_today = any(last_checked %in% as.character(TODAY)), .groups = "drop") |>
      filter(!done_today)
    message(nrow(due), " artists to check.")

    # Check each artist. For each release in the window that hasn't been seen
    # before, get its details from Deezer (barcode, main artist, number of
    # songs and the first song's ID) and add it to the pending list, to be
    # looked up on Spotify in phase 4. Then record today as the artist's last
    # check. Progress is saved every 250 artists.
    run_phase({
      for (k in seq_len(nrow(due))) {
        check_time()
        did <- due$deezer_id[k]
        fails_before <- DZ_FAILS
        for (a in deezer_new_releases(did)) {
          rid <- paste0("dz:", id_chr(a$id))
          if (rid %in% SEEN$release_id) next
          det <- dz_get(sprintf("/album/%s", id_chr(a$id)))
          if (is.null(det)) next   # details not available now: found again next run
          N_NEW <- N_NEW + 1
          PENDING <- bind_rows(PENDING, tibble(
            deezer_album_id = id_chr(a$id),
            title          = a$title %||% "",
            artist         = det$artist$name %||% "",
            release_date   = a$release_date %||% "",
            upc            = as.character(det$upc %||% NA_character_),
            record_type    = a$record_type %||% "",
            nb_tracks      = as.character(det$nb_tracks %||% NA_character_),
            first_track_id = id_chr(pluck(det, "tracks", "data", 1, "id")),
            found_on       = as.character(TODAY),
            attempts       = "0",
            deezer_artist_id = did
          ))
          mark_seen(rid)
          message("  new: ", det$artist$name %||% "?", " - ", a$title %||% "?",
                  " (", a$release_date %||% "?", ")")
        }
        # Only mark the artist as checked if Deezer answered every request.
        if (DZ_FAILS == fails_before) {
          ARTISTS$last_checked[ARTISTS$deezer_id %in% did] <- as.character(TODAY)
        }
        if (k %% 250 == 0) {
          save_state()
          message("  checked ", k, " of ", nrow(due))
        }
      }
    })
    save_state()
    message(nrow(PENDING), " releases waiting to be looked up on Spotify.")
  }

  # == 4. Spotify: look up new releases and stage their songs ==================
  message("== 4. Looking up new releases on Spotify")

  # Go through the pending releases, oldest first, while enough of the budget
  # is left (on Thursdays and Fridays, enough is kept free for the playlist).
  # Each release found is staged for the next weekly playlist and removed from
  # the pending list. A release not found is tried again in later runs, and
  # dropped after MAX_ATTEMPTS tries (some releases never come to Spotify).
  # done/gave_up are filled during the loop and applied afterwards, so even if
  # the phase stops halfway, finished lookups aren't repeated.
  done    <- character()
  gave_up <- character()

  # Releases given up on at least RETRY_NOT_FOUND_DAYS ago, and not retried
  # before, go back to the pending list for one last try (some releases come
  # to Spotify a week or two after Deezer). They get MAX_ATTEMPTS - 1 tries
  # already, so one miss drops them for good.
  retry_now <- NOT_FOUND |>
    filter(is.na(retried), !is.na(as_day(dropped_on)),
           as_day(dropped_on) <= TODAY - RETRY_NOT_FOUND_DAYS,
           !deezer_album_id %in% PENDING$deezer_album_id)
  if (nrow(retry_now) > 0) {
    NOT_FOUND$retried[NOT_FOUND$deezer_album_id %in% retry_now$deezer_album_id] <- "yes"
    PENDING <- bind_rows(PENDING, retry_now |>
      select(all_of(PEND_COLS)) |>
      mutate(attempts = as.character(MAX_ATTEMPTS - 1), retried = "yes",
             found_on = as.character(TODAY)))
    N_RETRIED <- nrow(retry_now)
    message(nrow(retry_now), " release(s) not found earlier are tried once more.")
  }

  if (!spotify_ok()) {
    message("Skipped: no Spotify requests available in this run.")
  } else {
    run_phase({
      for (i in order(PENDING$found_on, PENDING$release_date)) {
        if (budget_left() <= publish_reserve() + 4) {
          message("Stopping lookups to keep requests free; the rest continue next run.")
          break
        }
        check_time()
        row <- PENDING[i, ]
        tr  <- lookup_release(row)
        if (!is.null(tr) && !is_your_artist(tr, row)) {
          # Found, but by a different artist on Spotify: not added, but listed
          # in skipped_releases.csv so you can check what was left out.
          message("  skipped (different artist on Spotify): ", row$artist, " - ", row$title)
          SKIPPED <- bind_rows(SKIPPED, tibble(
            skipped_on      = as.character(TODAY),
            artist          = row$artist,
            title           = row$title,
            release_date    = row$release_date,
            your_artist     = paste(ARTISTS$name[ARTISTS$deezer_id %in% row$deezer_artist_id],
                                    collapse = ", "),
            spotify_artists = paste(unique(unlist(strsplit(tr$artists, ", ", fixed = TRUE))),
                                    collapse = ", "),
            deezer_album_id = row$deezer_album_id
          ))
          done <- c(done, row$deezer_album_id)
          N_SKIPPED <- N_SKIPPED + 1
          count_skip(row$deezer_artist_id)
        } else if (!is.null(tr)) {
          stage_tracks(tr, paste0("dz:", row$deezer_album_id), row$release_date)
          done <- c(done, row$deezer_album_id)
          # A release that was kept resets the artist's skip count.
          ARTISTS$skips[ARTISTS$deezer_id %in% row$deezer_artist_id] <- "0"
          NOT_FOUND <- NOT_FOUND |> filter(deezer_album_id != row$deezer_album_id)
        } else {
          tries <- as.integer(row$attempts %||% "0") + 1
          PENDING$attempts[i] <- as.character(tries)
          if (tries >= MAX_ATTEMPTS) {
            message("  not found on Spotify, skipped: ", row$artist, " - ", row$title)
            gave_up <- c(gave_up, row$deezer_album_id)
            N_DROPPED <- N_DROPPED + 1
            # Note it in not_on_spotify.csv (once), so it can be tried once
            # more after RETRY_NOT_FOUND_DAYS days.
            if (!row$deezer_album_id %in% NOT_FOUND$deezer_album_id) {
              NOT_FOUND <- bind_rows(NOT_FOUND, PENDING[i, ] |>
                mutate(attempts = as.character(tries), dropped_on = as.character(TODAY)))
            }
          }
        }
      }
    })
  }
  PENDING <- PENDING |>
    filter(!deezer_album_id %in% c(done, gave_up),
           is.na(as_day(found_on)) | as_day(found_on) > TODAY - 30)
  save_state()
  message(length(done), " release(s) looked up; ", nrow(STAGED),
          " song(s) staged for the next playlist; ", nrow(PENDING), " release(s) still pending.")

  # == 4b. Spotify: remove deleted artists' songs from release playlists =====
  # Uses the requests left after the lookups. Not on Thursdays and Fridays,
  # or when the weekly playlist is due, to keep the budget for the playlist.
  if (spotify_ok() && !PLAYLIST_DUE && !(WEEKDAY %in% c(BUILD_DAY, PUBLISH_DAY)) &&
      length(deleted_ids()) > 0) {
    message("== 4b. Removing deleted artists' songs from release playlists")
    run_phase(clean_release_playlists())
    save_state()
  }

  # == 5. Spotify: build (Thursday) or finish (Friday) this week's playlist ==
  if (PLAYLIST_DUE) {
    message("== 5. ", if (BUILD_DUE) "Creating '" else "Finishing '", PL_NAME, "'")

    # Only continue if Spotify is usable and the duplicate-check playlists have
    # been fully read at least once (so no duplicates slip through).
    # Otherwise the songs stay staged and the next run tries again.
    if (!spotify_ok()) {
      message("Postponed: no Spotify requests available; the next run will try again.")
    } else if (!all(complete[CHECK_PLAYLISTS])) {
      message("Postponed: the duplicate-check playlists are not fully read yet.")
    } else {
      run_phase({

        # Find this week's playlist, if it exists: first from published.csv,
        # otherwise by name in your library (in case an earlier run created it
        # but stopped before saving its ID).
        pid <- PUBLISHED$playlist_id[PUBLISHED$week == PL_NAME][1]
        if (is.na(pid)) pid <- MY_PL$id[MY_PL$name %in% c(PL_NAME, PL_NAME_BUILDING)][1]
        existed <- !is.na(pid)

        if (BUILD_DUE) {
          # Thursday: create the playlist with the "(in progress)" name and
          # add everything staged so far. If nothing is staged yet, wait -
          # Friday's run then creates it.
          if (!existed && nrow(STAGED) == 0) {
            message("Nothing staged yet; the playlist will be created on Friday.")
          } else {
            if (!existed) {
              pid <- create_playlist(PL_NAME_BUILDING,
                                     "Being built - the last songs are added on Friday.")
              set_week_status(pid, "building")
            }
            n <- add_staged(pid, read_existing = existed)
            STAGED <- STAGED[0, ]
            set_week_status(pid, "building", added = n)
          }
        } else {
          # Friday (or the weekend, if Friday failed): add the songs staged
          # since Thursday, then rename the playlist to its final name. If
          # Thursday's run didn't create it, it's created now. If there are
          # no songs at all this week, no playlist is made.
          if (!existed && nrow(STAGED) == 0) {
            message("No new songs this week; no playlist created.")
            set_week_status(NA_character_, "done")
          } else {
            if (!existed) {
              pid <- create_playlist(PL_NAME_BUILDING, "Being built.")
              set_week_status(pid, "building")
            }
            n <- add_staged(pid, read_existing = existed)
            STAGED <- STAGED[0, ]
            set_week_status(pid, "building", added = n)
            total <- PUBLISHED$n_songs[PUBLISHED$week == PL_NAME][1]
            sp_call(sprintf("/playlists/%s", pid), method = "PUT",
                    body = list(name = PL_NAME,
                                description = sprintf("Complete: %s new songs. Finished %s.",
                                                      total, TODAY)))
            set_week_status(pid, "done")
            message("Finished and renamed to '", PL_NAME, "' (", total, " songs).")
          }
        }
      })
      save_state()
    }
  }

  # == 6. Spotify: check artists Deezer couldn't match (Sat-Wed) ==============
  # With requests left over, artists that Deezer couldn't match ("not_found",
  # and "uncertain" unless CHECK_UNCERTAIN) are checked directly on Spotify,
  # those checked longest ago first, each at most once a week. Muted artists
  # are skipped. Not on Thursdays and Fridays, to keep Spotify's quota free for
  # Friday's playlist.
  if (WEEKDAY %in% FALLBACK_DAYS && spotify_ok() && !PLAYLIST_DUE) {
    message("== 6. Checking unmatched artists on Spotify (with leftover requests)")
    fb_types <- c("not_found", if (!CHECK_UNCERTAIN) "uncertain")
    fb <- ARTISTS |>
      filter(spotify_id %in% art$spotify_id, !spotify_id %in% muted, match %in% fb_types) |>
      mutate(sl = as_day(sp_last_checked)) |>
      filter(is.na(sl) | sl <= TODAY - FALLBACK_INTERVAL_DAYS) |>
      arrange(!is.na(sl), sl)
    message(nrow(fb), " unmatched artists due for a Spotify check.")
    n_fb <- 0

    # For each artist: get the newest singles and the newest albums (one
    # request each, 10 per request - Spotify lists the newest first). Keep
    # releases from the window with an exact release day that haven't been
    # seen, get their songs and stage them. Then record today's check.
    run_phase({
      for (k in seq_len(nrow(fb))) {
        if (budget_left() <= SPOTIFY_RESERVE + 4) break
        check_time()
        Sys.sleep(FALLBACK_PACE)   # slow down step 6 (see FALLBACK_PACE)
        sid <- fb$spotify_id[k]
        for (grp in c("single", "album")) {
          pg <- page_of(sp_first(sprintf("/artists/%s/albums", sid),
                                 list(include_groups = grp, limit = 10)))
          for (al in compact(pg$items)) {
            if (!identical(al$release_date_precision, "day")) next
            d <- as_day(al$release_date)
            if (is.na(d) || d < SINCE || d > TODAY) next
            rid <- paste0("sp:", al$id)
            if (rid %in% SEEN$release_id) next
            stage_tracks(tracks_to_tibble(sp_get_all(sprintf("/albums/%s/tracks", al$id))),
                         rid, al$release_date)
            mark_seen(rid)
            message("  new (via Spotify): ", fb$name[k], " - ", al$name %||% "?",
                    " (", al$release_date, ")")
          }
        }
        ARTISTS$sp_last_checked[ARTISTS$spotify_id == sid] <- as.character(TODAY)
        n_fb <- n_fb + 1
      }
    })
    message(n_fb, " unmatched artist(s) checked on Spotify.")
    save_state()
  }

}, finally = {
  # Always runs last: save the state and report how much of the Spotify
  # budget this run used.
  save_state()
  message(sprintf("Spotify requests used this run: %d of %d.", SPOTIFY_USED, MAX_SPOTIFY_REQUESTS))
  tryCatch(write_run_summary(), error = function(e) message("Run summary not written: ", conditionMessage(e)))
})

# If Spotify blocked requests, end with an error status, so the run shows as
# failed (red) in GitHub and you notice. Progress is saved either way, and the
# workflow's "Save progress" step still commits it.
if (BLOCKED) {
  message("Spotify blocked further requests. Progress is saved; the next run will continue.")
  quit(save = "no", status = 1)
}

# If Spotify kept giving server errors, also end with an error status, so
# the run shows as failed (red). Everything is saved; the next run continues.
if (SERVER_ERROR) {
  message("Spotify kept giving server errors (its own problem, not a block). ",
          "Progress is saved; the next run will continue.")
  quit(save = "no", status = 1)
}

# If too many artists seemed deleted at once (MAX_NEW_DELETED), also end with
# an error status, so the run shows as failed (red) and you get GitHub's
# email. Everything else in the run has finished and is saved; only the
# deleted-artists list was left unchanged.
if (TOO_MANY_DELETED) {
  message("WARNING: more than MAX_NEW_DELETED artists seemed deleted at once; the deleted-artists ",
          "list was not updated. Check your playlists, or raise MAX_NEW_DELETED if it is right.")
  spotify_log_done()
  quit(save = "no", status = 1)
}

# If Deezer was down (DEEZER_FAIL_LIMIT failures in a row), also end with an
# error status, so the run shows as failed (red). No artist was marked as
# checked or "not_found" because of the failures; the next run tries again.
if (DEEZER_DOWN) {
  message("Deezer seemed to be down (", DEEZER_FAIL_LIMIT, " failures in a row). ",
          "Nothing was marked as checked because of it; the next run tries again.")
  spotify_log_done()
  quit(save = "no", status = 1)
}

# Mark the run as finished in the Spotify request log (reached only when
# Spotify didn't block).
spotify_log_done()
