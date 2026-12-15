# Christmas × genre playlists

This makes 11 private playlists, such as "Christmas × Country" and "Christmas × Soul", with Christmas songs you don't have yet. The genres are country, bluegrass, folk, soul, blues, jazz, reggae, Celtic, indie, rock and lo-fi.

## How it works

1. **Last.fm (free).** For each genre, it collects songs that listeners have tagged with a combined tag, such as "country christmas" or "christmas country". These are the strongest matches, so they're used first. It then fills up with the most popular "christmas" songs whose artist is tagged with that genre.
2. **Leaving out what you have.** It skips anything already in Everything everything Part 1/2, read for free from the new-releases script's saved copies. It also skips your Christmas edition, which it reads from Spotify only when that playlist has changed.
3. **Spotify search.** It finds each song on Spotify, at one request per song. Every result is saved, so no song is searched twice.
4. **Making the playlists.** Once a genre has 35 songs, it creates the playlist and adds the songs, which takes 2 requests.

Each run uses at most **50 Spotify requests** and then stops, saving its progress in `christmas/state/`. All 11 playlists need about 400 requests, so **expect about eight runs**. The log ends with "Still to make: …" or "All playlists are made".

Since 10 December 2026 the scripts run on any day (the old Wednesday–Friday block was removed). Start them after the daily 10:17 run has finished. The workflow also shares a queue with the daily new-releases run, so the two never use Spotify at the same time.

## Setup (once)

All of this is done on github.com in the **new-realeases-playlist** repository.

1. **Last.fm key.**
   - Go to https://www.last.fm/api/account/create and log in, or create a free account.
   - Fill in any application name; the callback URL can stay empty.
   - Copy the **API key**. The shared secret isn't needed.
2. **Add the key as a secret.** In the repository, go to **Settings**, then **Secrets and variables**, then **Actions**. Click **New repository secret**, name it `LASTFM_API_KEY`, and paste the key.
3. **Add the script.**
   - Click **Add file**, then **Create new file**, and type the name `christmas/christmas_genres.R`. Typing the `/` creates the folder.
   - Paste the contents of [christmas_genres.R](christmas_genres.R).
   - Check `CHRISTMAS_PLAYLIST` near the top. It must be the exact name of your Christmas edition. I guessed `Everything everything - Christmas edition`.
   - Commit.
4. **Add the workflow.** Click **Add file**, then **Create new file**, name it `.github/workflows/christmas-genres.yml`, paste [christmas-genres.yml](christmas-genres.yml), and commit.
## Running it

**Don't start yet.** I'll remind you when the new-releases backlog has cleared.

When the time comes:
1. Go to **Actions**, then **Christmas genre playlists**, then **Run workflow**.
2. Start it after the daily 10:17 run has finished (after about 11:00). Do one run per day.
3. Repeat on the following Mondays and Tuesdays until the log says "All playlists are made".

If a genre ends with "only N songs found", add more Last.fm tags for it in `GENRES` and run again. For example, you could add "americana" for Country.

## Expanding a playlist later

To add more songs to a playlist that's already made, set a bigger number for its genre in `MORE_SONGS` near the top of the script, then run the workflow again. For example:

```r
MORE_SONGS <- c("Country" = 60, "Soul" = 50)
```

The script picks up where it left off in that genre's Last.fm list and adds only songs that aren't already in the playlist. It also skips songs you've since saved to your Christmas edition.

## Files in christmas/state/

- `picks.csv`: the songs chosen for each genre, why each was chosen (`combined tag` or `artist genre`), and when it was added to the playlist.
- `playlists.csv`: the playlists made so far.
- `searches.csv`, `artist_tags.csv` and `christmas_known.csv`: caches, so nothing is looked up twice.

To redo one genre, delete its rows from `picks.csv` and `playlists.csv` and delete the playlist in Spotify.

The code has only been checked for syntax. It hasn't been run against Last.fm or Spotify yet, so please send me the log if the first run shows an error.

## Choosing genres in Excel (added 2 November 2026)

Each run writes `christmas/genre_overview.xlsx`: one row per Last.fm tag found in the Christmas pool.

| Column | Meaning |
|---|---|
| decision | You fill it in: `include` or `exclude`. Blank = not looked at yet (these rows are at the top). |
| playlist | Optional. The playlist name for an included tag. Tags with the same name share one playlist (e.g. `americana` with playlist `Bluegrass`). Blank = the tag gets its own playlist. |
| tag | The Last.fm tag. |
| available_songs | Songs you don't have yet: combined tags ("christmas jazz") and pool songs whose artist has the tag, counted together. |
| from_combined_tags | How many of those come from the combined tags. |
| pool_artists | How many artists in the pool have the tag. |
| status | The playlist's state: made, searching, or waiting for more candidates. |

- **include:** the tag becomes (part of) a genre. Its songs are saved in `christmas/state/candidates.csv` and kept across runs and years. A genre is searched on Spotify only once it has 45 candidates (`MIN_CANDIDATES`); until then it costs no Spotify requests.
- **exclude:** the tag's songs go into the random "Christmas × Mix" playlist (only songs that aren't candidates for an included genre).
- To make the pool bigger later (e.g. next year), raise `CHRISTMAS_POOL_PAGES` (10 = 1,000 songs). New candidates are added to the saved ones.
- Songs not found on Spotify are searched again after a year (`RETRY_AFTER_DAYS`).

**Editing the file:** pull the latest version first, edit and save it in Excel, then commit and push. Don't push it while a Christmas run is going, or the run's own save can clash with yours.

## Christmas × My artists

Added 15 December 2026. One long playlist with every Christmas song by the artists in your playlists (Everything everything Part 1/2 and the Christmas edition), whatever the genre, except songs you already have. Script: [christmas_my_artists.R](christmas_my_artists.R), workflow: [christmas-my-artists.yml](christmas-my-artists.yml) ("Christmas: My artists" in the Actions tab).

**How it works:**
1. **Last.fm (free).** For each of your artists, it looks through their top songs for titles with a Christmas word or song title (`CHRISTMAS_WORDS`). Each artist is looked up once, and again after `RECHECK_ARTIST_DAYS`. The first run looks up all ~5,300 artists, about 45–60 minutes. Later runs only look up new artists.
2. **Spotify search.** It searches for the songs, at one request per song, with artists you have more songs by first. Each run uses at most 50 requests.
3. **Adding.** The first run creates the playlist. Every run adds the songs it found, so the playlist keeps growing.

**Run it again on later days until the log says "All songs are in the playlist".** Artists you add later are picked up by the next run. Files in `christmas/state/`: `my_artists_candidates.csv` (all Christmas songs found), `my_artists_picks.csv` (songs in the playlist), `my_artists_checked.csv` (artists looked up) and `my_artists_playlist.csv`.

## Christmas × Country (my taste)

Added 9 December 2026, changed 15 December 2026. A second Country playlist with Country Christmas songs by artists you don't have yet. Your own artists' Christmas songs are in "Christmas × My artists" instead. It doesn't change the first Country playlist. Script: [christmas_my_taste.R](christmas_my_taste.R), workflow: [christmas-my-taste.yml](christmas-my-taste.yml) ("Christmas: Country my taste" in the Actions tab). **Run "My artists" first**, so songs already in that playlist are left out here.

**How it picks songs**, in this order, until it has 35:
1. Christmas songs by country artists that Last.fm calls similar to your country artists. Artists similar to more of yours come first.
2. Songs tagged "country christmas" or "christmas country" on Last.fm (reused from the first script's candidates).

It leaves out songs you already have, songs by your own artists, songs in "Christmas × My artists", and every song in the first Country playlist. The old filler (popular Christmas songs by artists tagged country) is off; set `USE_FILLER <- TRUE` to use it last. To put your own artists back in first, set `INCLUDE_OWN_ARTISTS <- TRUE`.

**How it knows what's country and what's Christmas:**
- An artist is country if Last.fm tags them with one of `COUNTRY_TAGS`. The tags are saved in `christmas/state/artist_tags.csv`, so only the first run is slow (about 30–40 minutes for all your artists).
- A song is a Christmas song if its title has a word or phrase from `CHRISTMAS_WORDS`.

**Spotify:** at most 50 requests per run. If it doesn't find 35 songs in one run, run it again another day.

**Files it writes** in `christmas/state/`: `my_taste_picks.csv` (the songs and why each was picked), `my_taste_artists.csv` (your country artists and the similar ones it used) and `my_taste_playlist.csv`.
