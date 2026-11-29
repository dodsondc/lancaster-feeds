# Lancaster community feeds

An R collector for Lancaster Township news, intended for personal reading in NetNewsWire.

## Local use

Install the four dependencies once:

```r
install.packages(c("httr2", "rvest", "xml2", "jsonlite"))
```

Run from anywhere:

```sh
Rscript '/Users/David/Documents/Codex/RSS/Feed Maker.R'
```

Or source `Feed Maker.R` in RStudio. Do not run the helper `R/news.R` by itself.

## What the feed contains

The township’s [News Listings](https://www.twp.lancaster.pa.us/newslist.php) builds its cards from a public JSON file. The collector reads the page’s configuration, uses the same data for page one (currently 10 cards), and follows each Read More link on that page. It uses the article page’s title and body, keeps document and image links usable, and removes scripts and administration controls.

The listing’s month and day are authoritative for this feed. Each date independently gets the most recent year in which that date is on or before today in Lancaster. The date appears immediately under the headline (for example, **Oct 09, 2026**) and is used as the RSS publication date, at local midnight. The feed lists newest dates first; articles sharing a date retain their page-one order in the XML.

Every successful refresh replaces the feed with the current page-one articles. URLs remain the story GUIDs, so existing stories retain their identities. NetNewsWire may keep its own copies of items that have already left the feed. If a date or an article cannot be retrieved, the previous XML stays in place. The township news collector no longer needs its old collection state; leave the repository’s state directory in place for the other collectors.

## Publish through GitHub, using your browser

1. Create a **public** repository named `lancaster-feeds`, using `main` as the default branch. Initialize it with a README. The code, feed and state will be publicly readable.
2. Upload `Feed Maker.R`, `R/`, `tests/`, `state/`, `lancaster_township_news.xml`, this README and `.gitignore` to the repository root. Upload their contents at the root, not inside an extra RSS folder. Do not upload `.Rhistory` or `.RData`.
3. Use Add file > Create new file. Name it `.github/workflows/refresh-news.yml`. Paste the supplied workflow YAML and commit it to `main`. (Uploading the `.github` directory with Git also works.)
4. In Settings > Actions > General, allow GitHub Actions and the actions used by the workflow. The workflow requests Contents write permission so it can commit the generated XML and state. If repository policy prevents that, enable Read and write permissions under Workflow permissions. No personal access token is needed.
5. In Actions, choose **Refresh township news**, then **Run workflow** on `main`. Check that its run is green, including the Publish step. The first run may spend several minutes installing R and dependencies.
6. Open `lancaster_township_news.xml` in the repository and click **Raw**. Copy the resulting URL. It normally looks like:

   `https://raw.githubusercontent.com/YOUR-USERNAME/lancaster-feeds/main/lancaster_township_news.xml`

   This is the subscription URL. GitHub Pages is not needed.
7. On your iPhone, open NetNewsWire, choose Add Feed, and paste the raw URL. Verify that it shows Lancaster Township News and opens article/document links correctly.

The workflow checks once daily at 11:17 UTC: 7:17 AM Eastern daylight time, or 6:17 AM Eastern standard time. GitHub scheduling and reader refreshes can be delayed. It can also be run manually. Each successful run commits collection state, recording activity even when there is no new story. GitHub can disable schedules in public repositories after 60 days without repository activity; re-enable under Actions if needed.

Keep GitHub failure notifications enabled. No failure emails are sent by this code itself. A green local test does not prove that the GitHub workflow has run; verify the first cloud run and the public URL.

## Checks

From the repository root:

```sh
Rscript tests/test-news.R
```

These offline checks cover page-one requests and removal, article titles and content, independent year inference, Eastern midnight and RSS sort dates, stable URLs, and retention of the last good feed on failure.

## Future source types

- News: title, publication date (or labeled first-collection date), text, source URL.
- Event: title, description, date/time, location, price.
- Engagement: title, description, start/end dates, location, price; one item per run of a production.

Only news is implemented so far.

## Meeting-document feed

`R/meetings.R` creates a second feed, `lancaster_township_meetings.xml`, with independent state in `state/township-meetings.json`. It covers Board of Supervisors, Planning Commission, Zoning Hearing Board, and Traffic Committee pages. It includes one item per Agenda, Minutes, or Packet PDF for meetings within the past six calendar months, including the cutoff date, plus future meetings listed by the township. There is a one-time backlog on first subscription (58 PDFs in the initial local run). It ignores video links and canceled-meeting rows without PDFs.

Each title includes document type, body and the explicit meeting date. The item date is first detection, because meeting dates are not document publication dates. Links open the township's PDFs; files are not downloaded, archived, or text-extracted. URLs honor each page's HTML base element and encode spaces. Query timestamps do not change document identity; an altered link updates the existing item's target. Revisions to PDF bytes at an unchanged URL are not detected. NetNewsWire controls whether changes to an existing item appear unread.

The existing workflow runs and tests both collectors. If a source fails, its collector preserves its last good output and reports a failed run; successful output from the other collector can still be committed. GitHub failure notifications remain useful.

### Update an existing GitHub repository

Upload the new `Feed Maker.R`, `R` and `tests` folders, and README to the root. Keep the folder hierarchy (including `tests/fixtures`). Do not replace your existing news state with a local copy. Replace `.github/workflows/refresh-news.yml` with the supplied updated workflow, using GitHub's editor; this adds the meeting test and commits the new XML and state automatically. Run the workflow manually after all files are uploaded and confirm a green result.

Then add this second subscription to NetNewsWire:

`https://raw.githubusercontent.com/dodsondc/lancaster-feeds/main/lancaster_township_meetings.xml`

No change to the existing news subscription is needed. Local test command: `Rscript tests/test-meetings.R`.

## County Commissioners’ meeting documents

`R/county-commissioners.R` follows the county’s [Public Meetings and Work Sessions](https://www.co.lancaster.pa.us/agendacenter) on the hostname that serves direct document links. It writes `lancaster_county_commissioners.xml`, separate from the township feed, with one entry per agenda or minutes PDF. Minutes appear as new entries when the county links them. An amended agenda keeps its ID and moves forward when its listed amendment changes; whether it appears unread is up to the reader. Documents from the past six calendar months and future meetings with links are included. Both categories must succeed before the feed is replaced. No PDFs are rehosted.

After the workflow publishes the file, subscribe to:

`https://raw.githubusercontent.com/dodsondc/lancaster-feeds/main/lancaster_county_commissioners.xml`

## Display dates

Feed titles and article date labels use English abbreviated months, two-digit days and four-digit years, for example **Oct 09, 2026**. Times remain Eastern where shown. The machine-readable RSS dates and calendar fields retain their standard formats; NetNewsWire controls how it displays RSS dates in its own interface.

## Feed ordering

The meeting-document feed sorts by Eastern day of first detection, then meeting date, both descending. Its RSS publication time encodes that order; the actual meeting date and detection timestamp are in the item and saved state. The township news feed instead uses the listing date directly. Set NetNewsWire to show newest first.

## Lancaster Conservancy events and calendar links

`R/conservancy.R` creates `lancaster_conservancy_events.xml`, `state/conservancy-events.json`, and individual iCalendar files under `docs/calendar/`. Each RSS item links to the event's registration/details page and its own `.ics` file. GitHub Pages serves those files at `https://dodsondc.github.io/lancaster-feeds/calendar/`.

Collection starts from the Conservancy's own event listing. Public Eventbrite JSON-LD supplies complete start/end dates, locations and prices for linked events without signing into an account. The workflow setting `CONSERVANCY_EVENTBRITE: 'true'` controls this: set it to `'false'` to make no requests to Eventbrite. The source-only mode still includes registration links, titles, descriptions, month/day dates and listed times; years are inferred from nearby matching month/day/weekday values, and unavailable addresses/prices are labeled. Clicking registration links still visits the linked service.

The collector lists events on or after today's Eastern date. Registration detail failures leave the previous feed/calendar files in place rather than silently inventing details. Structured dates override estimated years; mismatched month/day dates stop publication. Calendar UIDs and RSS identifiers stay stable for Eventbrite events; meaningful detail changes increment the calendar SEQUENCE and update LAST-MODIFIED. Imported calendar entries are individual copies: they do not automatically stay synchronized or register you. Missing-time events are explicitly labeled tentative date reminders, with a transparent all-day placeholder and an exclusive next-day end date. Listing-only times/years remain tentative and labeled. There are no default alarms or attendee invitations.

At the end of a full refresh, generated calendar files that ended more than 30
days ago are removed if no published feed still links to them.

Calendar files follow RFC 5545: CRLF line endings, UTF-8 octet-aware folding, text escaping, stable UIDs, UTC start/end times converted from Eastern time, and separate date-only reminders. A review/confirmation step in Calendar is expected. iPhone/Safari handling of a hosted `.ics` link still needs an end-to-end test after deployment; valid calendar files alone do not guarantee every browser opens the same import UI.

### GitHub update for Conservancy

1. Upload the new `Feed Maker.R`, `R`, `tests` (including fixtures), `docs`, and README to the repository root. Do not replace existing GitHub state or township XML files with local copies.
2. In repository Settings > Pages, choose **GitHub Actions** as Source and save if prompted. This is one-time setup for the calendar-file URLs; the RSS feeds keep using their existing raw URLs.
3. Replace `.github/workflows/refresh-news.yml` with the supplied updated workflow. It adds the Conservancy tests/collector, commits generated output, and deploys `docs` using official Pages actions. The workflow requests Pages write and OIDC permissions for deployment; no personal token or account credential is needed.
4. Commit, let the automatic run finish, and check the Deploy calendar files step is green. If the Pages environment prompts for deployment approval, approve it in GitHub. If a run starts before all files/settings are ready, run it again once setup is complete.
5. Add `https://raw.githubusercontent.com/dodsondc/lancaster-feeds/main/lancaster_conservancy_events.xml` to NetNewsWire.
6. Test one Add to Calendar link. Verify date, time and location in the import preview before saving. On Mac, a browser may download the `.ics` file; open that file in Calendar. On iPhone, report whether the link opens Calendar or shows/downloads a file so we can verify the delivery behavior.

Offline checks: `Rscript tests/test-conservancy.R`. All scraping and calendar generation remains R; Python's icalendar package was used only as an independent development-time file-format check and is not required by the workflow.

## Lancaster Discoveries (city, county, and libraries)

`lancaster_discoveries.xml` is a separate, personal-interest feed. `R/discoveries.R`
reads Visit Lancaster City's Tockify RSS schedule, LancasterPA's public Events
Calendar API, Discover Lancaster’s county events calendar, and the shared Lancaster County Library Calendar through `R/libraries.R`. The latter is paginated completely for the next 90 days. Latest RSS
post IDs supplement that window to find ongoing runs that started earlier. This
is a discovery aid, not a complete Lancaster calendar: sources omit events, the
ongoing-event supplement covers only their latest 100 RSS posts, and dates and
prices can be incomplete or incorrect.

Discover Lancaster uses the public search behind its events page, limiting results
to the Discovery date window and interest filters. History, exhibitions, nature
and selected art workshops can qualify. The index sometimes reports a single
range for repeating dates, so its listings link to the event page for individual
times and do not generate calendar imports on their own.

Edit **`R/discovery-preferences.R`** to change the horizon, interest patterns,
exclusions, preferred/omitted venues, description patterns, title overrides, or venue aliases. Patterns are case-insensitive R
regular expressions. Titles/categories use `interests`; descriptions use the more
specific `description_interests`. Both can qualify a listing. Descriptions never
trigger venue rules or dance exclusions. Preferred venues (Fulton Theatre, Ware
Center, Demuth Museum, LancasterHistory) bypass ordinary keyword and dance-title
rules. Omitted venues are listed in `excluded_venues`, including the recurring
markets/attractions and restaurants David chose to omit. Venue patterns match
normalized location names or titles, so recognizable venue names can still work
when the location field is missing. Source misspellings such as "Demuth Musuem"
and encoded apostrophes in Root's are handled.

Precedence: explicit title exclusion, explicit title inclusion, omitted venue,
preferred venue, dance-title exclusion, then title/category or description interests.
Thus a title inclusion can allow a one-off exception at an otherwise omitted venue.
Use empty strings to disable title overrides. `discovery-review.csv` records every
source listing's decision, including those outside the date window. Review this
file before broadening terms. No location/radius or age restrictions are inferred.

Deduplication is conservative: the same source series, or the same normalized title
at a known matching venue. Cross-source merges also require overlapping dates.
Verified venue aliases are editable. Different titles and unknown/differently named
venues can still leave duplicates; fuzzy guesses are deliberately avoided. All
matched source URLs survive a merge. Identical performance times are collapsed;
a precise timed occurrence is preferred over a same-day all-day duplicate.

Three or more occurrences, or an explicitly advertised range longer than 24 hours,
become one **Engagement**. The original known dates and gaps remain visible. The
range may reflect only dates returned within the 90-day window; a continuous
multi-day listing does not establish daily performance times. One or two dates
are listed as **Events**. Each verified timed occurrence lasting at most 24 hours
has an individual Add to Calendar link; date-only and multi-day spans have source
links instead of misleading continuous calendar reservations. Imported calendar
items do not update automatically, and calendar imports do not reserve tickets.

State is kept in `state/discoveries.json`: series membership, stable GUIDs,
first-detection dates, and revisions. History lasts one year. Existing story GUIDs
survive rolling occurrences and additional matching sources. RSS ordering follows
our existing detection-day / event-date convention; displayed schedules are real
source dates, while RSS seconds after midnight are synthetic ordering values.
A broken source uses its last good records when available and fails visibly.
A successful collection with zero matches legitimately creates an empty feed.

The scheduled workflow builds this feed and its calendar files alongside the three
existing feeds. Subscribe after the first successful run:

`https://raw.githubusercontent.com/dodsondc/lancaster-feeds/main/lancaster_discoveries.xml`

Run just this collector locally with:

```r
source('R/news.R')
source('R/conservancy.R')
source('R/discovery-preferences.R')
source('R/discoveries.R')
source('R/libraries.R')
source('R/direct-sources.R')
collect_discoveries(getwd())  # working directory must be this project
```

Run `Rscript tests/test-discoveries.R` from the project root for offline checks.
Lancaster County libraries are now included in this same feed; no new subscription
URL is needed. `R/libraries.R` requests the calendar's Adults (54), Seniors (231),
and Everyone (55) filters, paginates its chronological upcoming listings through
our 90-day window, and follows age-eligible entries for full structured descriptions,
exact timezone-aware dates, addresses, and age/program metadata. The listing date
icons are used only to bound pagination; published event times come from detail
pages' JSON-LD. Individual event details and full descriptions are cached
for 12 hours, so scheduled runs can reuse details without excessive requests.

Edit the `libraries` section of `R/discovery-preferences.R`:

- `include_everyone = TRUE`: all-ages events may qualify through interests.
- `on_site_only = TRUE`: explicitly marked off-site locations are omitted, even
  when organized by a selected branch. The source must identify them as off-site;
  location metadata is not independently geocoded.
- `excluded_age_groups`: Babies, Toddlers, Children, Tweens, Teens. Any of these
  tags excludes the listing, even if it is also tagged Adults/Seniors. Age rules
  take precedence over preferred venues and explicit title inclusions.
- `included_libraries`: currently Lancaster, Manheim Township, and Strasburg-Heisler.
  Empty means all county branches; otherwise use exact
  calendar branch names, e.g. `c("Lancaster", "Lititz")`.
- `excluded_program_types`: exact calendar program names to omit.
- `preferred_program_types`: Music and Movie & Film qualify eligible events even
  if their titles have no recognizable keyword. Other programs use library-specific
  `interests` against titles, categories, and full descriptions, followed by the
  shared discovery rules. These broader library topics catch local history talks,
  genealogy, botany, plants/gardening, arts/crafts, and music without depending on
  particular phrases such as "history lecture".
- `exclude_youth_title`: catches obviously youth-oriented Everyone listings;
  editable because source tagging and titles are imperfect.

Closures and room reservations are not collected (only event cards). Listings with
missing age tags are excluded. The configured branches are Lancaster (Lancaster Public Library), Manheim
Township, and Strasburg-Heisler. Shuts Environmental Library is also desired,
but is not a branch option in this shared calendar and is **not covered** by this
collector. Its official page https://www.lancastercountyparks.org/252/Shuts-Environmental-Library
currently reports a temporary closure beginning June 1, 2026; separately organized
events would require another source. This is a coverage gap, not evidence that no
events are held there. The branch query and local branch checks both enforce the
three supported selections. The review CSV now includes
age groups and program types, alongside keep/reject reasons. Repeated title/branch
occurrences join the same engagement rules and cross-source deduplication as other
discoveries. Calendar links are created using our existing individual .ics writer.
No price is assumed to be free when the source omits it.

The first library collection can take several minutes. `state/library-details.json`
is a disposable detail cache; `state/discoveries.json` preserves reader identities.
A source/parsing failure uses that source’s last successful records and reports a
failure, while healthy sources continue to update. All other independent
collectors still run. Test with `Rscript tests/test-libraries.R`.


## Lancaster Performing Arts

Subscribe after the workflow has published both feeds:

`https://raw.githubusercontent.com/dodsondc/lancaster-feeds/main/lancaster_performing_arts.xml`

Performing companies (Fulton Theatre, Prima Theatre, Ephrata Performing Arts
Center, Servant Stage, Lancaster Symphony Orchestra, Allegro Orchestra Lancaster,
Susquehanna Stage, Lancaster Shakespeare Theatre, Dutch Apple Dinner Theatre,
and Gretna Theatre) contribute dated upcoming
productions from their public listings.
Presenting venues (Ware/Millersville, Mickey's Black Box, American Music
Theatre, and West Art) contribute upcoming
and ongoing events within the 90-day window. Demuth Museum events and the Lancaster County Bird Club stay in Discoveries. Discoveries suppresses listings attributed to a followed company or venue,
even when the event titles differ. West Art contributes its Events and Concerts
categories only. Its tourism listings are moved when their events match the
venue calendar. Other tourism listings still follow the usual Discoveries filters. Matching listings can enrich Performing Arts
items. An individual program link can match a differently titled listing when
their dates overlap. Both feeds share identity history.

Choose sources using `direct_sources` in `R/discovery-preferences.R`. The direct
source registry in `R/direct-sources.R` sets the role, city, and refresh interval
for each arts source. The workflow refreshes performing companies and venues
every seven days and rebuilds both feeds daily from available records. Scheduled
venue API requests include one extra week so events can enter the 90-day RSS
window on days between refreshes. In GitHub Actions, select **Refresh performing
companies and venues now** when starting a manual run to bypass the schedule.
Locally, set `REFRESH_PERFORMING_ARTS=true` before running the collector.

Titles identify the company (🎭) or venue (📍). When both list the same
performance, the company supplies the title label and both source links remain.
The article can show a source-provided poster, ticket link, and season link when
available. Existing calendar-link rules apply. Each feed links to its own GitHub
Pages home page, which declares a separate favicon. Those icons may take time to
appear in a reader that already has a cached icon.

In NetNewsWire, open the **Performing Arts Season Grid** article in the Performing
Arts subscription to read the table. The article keeps the same RSS identifier
across refreshes. Individual listings attributed to a followed company are suppressed, including
listings from venue or tourism calendars. Other presenting-venue events appear
individually.

The Performing Arts home page also links to a season grid
(`docs/performing-arts/seasons.html`). The workflow builds it from the same
collected company listings, without extra requests. One table shows months from the current
month through the last listed engagement, with a column per enabled company. Programs link to their source pages,
and runs spanning months appear in each applicable row. The grid includes
engagements ending today or later. Presenting venues remain in RSS.

Direct sources are eligible without a keyword match, subject to explicit
exclusions, venue exclusions, and the dance-title rule (preferred venues still
override that rule). Private-event listings are omitted. Youth performances are
public theatre productions; library youth audience restrictions apply only to
library programs.

Ware RSS supplies discovery links; each event page supplies its actual date,
start time, description, venue, and price. Announcements beyond the window are
excluded. Ware’s gallery description can supply an exhibition range instead of
only opening night. Prima/Demuth use public Squarespace calendar JSON;
Mickey’s/Bird Club use their public Events Calendar API. West Art uses the data
embedded in its public calendar, including manual dates and weekly repeats.
Fulton uses its explicit
season years; EPAC uses advertised season/special-event ranges. Servant Stage
uses performance dates, excluding rehearsal and camp-only notices. Touring
locations and individual show times remain in the description/source when a
single reliable structured itinerary is unavailable. No ticket purchase platform
account is needed. Prices omitted by a source remain unknown.

Dutch Apple uses the Main Stage, Concerts, and Children's Theatre calendars.
The Shakespeare adapter can infer a missing year when the published weekday
and date establish it.

Matching titles and known venue aliases with overlapping dates merge across
sources. A few documented title variations (FREE suffix, First Friday prefix,
and a matching venue suffix) are normalized; there is no general fuzzy matching.
Direct source details take priority, all source links remain, and an existing
story’s GUID/detection date is retained when it gains a new source. Deduplication
cannot resolve every differently named event. Repeated dates/runs become one
engagement, with discrete calendar links only for published timed occurrences.
Ware often publishes a start time without an end; those .ics files omit DTEND,
and the reader is told their calendar may apply a default duration. Multiweek
runs never become continuous calendar blocks. Calendar files imported earlier
do not automatically update.

`state/sources/*.json` preserves each source’s last successful parsed records;
`source-health.csv` reports ok/stale/failed and collection errors. A failed source
uses its last good records, while healthy sources still publish; the workflow
reports failure so the problem is visible. On a first run without any source
history, an unavailable new source contributes no items. Public HTTP responses
are cached for 18 hours under ignored `.cache/direct-http/`; this disposable
cache is not uploaded. The daily workflow runs at 11:17 UTC. Do not replace
GitHub’s `state/` directory with an older local copy when uploading this update.

Run all seven scripts under `tests/test-*.R`, including
`Rscript tests/test-direct-sources.R`, for offline regression checks.

### Regional performing arts

Performing Arts West follows York, Harrisburg, Hershey, Lebanon, and the
West Shore. Performing Arts East follows Reading, Phoenixville, Pottstown,
Coatesville, and West Chester. Both feeds use a weekly refresh, a grid of
upcoming company productions, and a 90-day window for venue events sorted by
descending end date. When a production is listed by a company and a host
venue, the company grid takes precedence.

The source list is in `R/regional-arts.R`. Check
`regional-arts-source-health.csv` for blocked or changed calendars and sources
with no dated listings. A failed source keeps its last successful schedule.
Subscribe to `lancaster_performing_arts_west.xml` or
`lancaster_performing_arts_east.xml` after the GitHub refresh publishes them.
