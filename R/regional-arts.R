regional_arts_sources <- function() {
  source <- function(region, role, name, urls, adapter, venue = name, ...) {
    list(region = region, arts_role = role, name = name, urls = urls, url = urls[1],
      adapter = adapter, venue = venue, ...)
  }
  west <- function(...) source("west", ...)
  east <- function(...) source("east", ...)
  list(
    appell = west("venue", "Appell Center", "https://appellcenter.org/wp-json/tribe/events/v1/events", "tec"),
    theatre_hbg = west("company", "Theatre Harrisburg", "https://theatreharrisburg.com/", "cards",
      "Harrisburg", rows = ".shows-slider article", title = ".show-title", date = ".show-details, p",
      link = ".show-title a, a[href*='/shows/']"),
    open_stage = west("company", "Open Stage", "https://www.openstagehbg.com/shows", "open_stage"),
    hershey_theatre = west("venue", "Hershey Theatre", "https://www.hersheyentertainment.com/hershey-theatre/", "hershey"),
    giant = west("venue", "GIANT Center", "https://www.hersheyentertainment.com/giant-center/", "hershey"),
    hershey_stadium = west("venue", "Hersheypark Stadium", "https://www.hersheyentertainment.com/hersheypark-stadium/", "hershey"),
    york_symphony = west("company", "York Symphony Orchestra", "https://yorksymphony.org/wp-json/tribe/events/v1/events",
      "tec", "Appell Center", aliases = "York Symphony"),
    hbg_symphony = west("company", "Harrisburg Symphony Orchestra",
      c("https://harrisburgsymphony.org/concerts/masterworks/", "https://harrisburgsymphony.org/concerts/pops-2/"),
      "cards", "Forum Auditorium", rows = ".concerts-list__info-ctr", title = "h2, h3, h4",
      date = ".concerts-list__date", link = "a[href]", season = TRUE, aliases = "Harrisburg Symphony"),
    hershey_symphony = west("company", "Hershey Symphony Orchestra", "https://hersheysymphony.org/wp-json/tribe/events/v1/events",
      "tec", "Hershey Theatre", aliases = "Hershey Symphony"),
    lebanon_theatre = west("company", "Lebanon Community Theatre", "https://www.lebanoncommunitytheatre.org/", "lebanon"),
    lebanon_concerts = west("company", "Lebanon County Community Concert Association",
      "https://www.lccca.net/copy-of-2025-26-season", "lebanon_concerts", "William Starr Auditorium, Lebanon High School"),
    keystone = west("company", "Keystone Theatrics", "https://keystonetheatrics.com/", "keystone"),
    mechanicsburg = west("company", "Little Theatre of Mechanicsburg",
      "https://www.onthestage.tickets/little-theatre-of-mechanicsburg", "linked"),
    oyster = west("company", "Oyster Mill Playhouse", "https://www.oystermillplayhouse.com/", "oyster"),
    west_shore = west("venue", "West Shore Theatre", "https://www.westshoretheatre.org/", "cards",
      rows = ".dica-item:has(a[href*='/tickets/'])", title = ".item-title",
      date = ".content, .item-content, .dica-item-content", link = "a[href*='/tickets/']"),
    santander = east("venue", "Santander Arena and Performing Arts Center", "https://www.santander-arena.com/events",
      "cards", rows = ".eventItem", title = "h3.title", date = ".date", link = "h3 a", location = ".location"),
    miller = east("venue", "Miller Center for the Arts", "https://millercenter.racc.edu/events", "miller"),
    reading_symphony = east("company", "Reading Symphony Orchestra",
      "https://readingsymphony.org/wp-json/tribe/events/v1/events", "tec", "Santander Performing Arts Center"),
    genesius = east("company", "Genesius Theatre", "https://genesiusdifference.org/category/all-shows/upcoming-shows/", "genesius"),
    colonial = east("venue", "Colonial Theatre", "https://thecolonialtheatre.com/events/", "cards",
      rows = ".eventrow-info", title = "h2 a, h3 a, h4 a", date = ".eventrow-date",
      link = "h2 a, h3 a, h4 a"),
    steel_river = east("company", "Steel River Playhouse", "https://www.steelriver-playhouse.org/", "steel_river"),
    uptown = east("venue", "Uptown! Knauer Performing Arts Center", "https://uptownwestchester.org/", "cards",
      rows = ".portfolio-item.music-event, .portfolio-item.theatre-event, .portfolio-item.comedy-event, .portfolio-item.dance-event",
      title = ".title", date = ".subtitle", link = "a[href*='/pf/']"),
    wcu_live = east("venue", "WCU Live!", "https://www.wcupa.edu/OCA/wcu-Live/default.aspx", "wcu_live"),
    wcu_theatre = east("company", "WCU Theatre & Dance",
      "https://www.wcupa.edu/communications/newsroom/2026/08.31Theatre.aspx", "wcu_theatre", "West Chester University"),
    revival = east("company", "Revival Productions", "https://revival-productions.com/", "revival", "Coatesville")
  )
}

regional_text <- function(node, selector) {
  text_value(html_text2(html_element(node, selector)))
}

regional_link <- function(node, selector, base) {
  direct_public_url(html_attr(html_element(node, selector), "href"), base)
}

regional_performance <- function(title) {
  !grepl(paste0("hershey bears|reading royals|public skat|bare knuckle|wwe|hockey|basketball|",
    "wrestling|harlem globetrotters|monster jam|private event|youth theatre classes|",
    "^capfilm|family film:|^knitflix|^dance lab:|^family workshop:|gift cards|",
    "the hunger games|moulin rouge.*anniversary|12 days of christmas"),
    title, ignore.case = TRUE)
}

regional_range <- function(value, today, season_start = NULL, year = NULL) {
  value <- gsub("(?:Mon|Tues|Wednes|Thurs|Fri|Satur|Sun)day,? +", "", value, perl = TRUE)
  value <- trimws(gsub("[[:space:]]+", " ", value))
  for (i in seq_along(month.abb)) {
    value <- gsub(paste0("\\b", month.abb[i], "\\b\\.?"), month.name[i], value, perl = TRUE)
  }
  value <- gsub("\\bSept\\b\\.?", "September", value, perl = TRUE)
  first_month <- regmatches(value, regexpr(paste(month.name, collapse = "|"), value, ignore.case = TRUE))
  if (!length(first_month)) return(NULL)
  if (is.null(year)) {
    month <- match(tolower(first_month), tolower(month.name))
    if (!is.null(season_start)) {
      year <- season_start + as.integer(month < 8L)
    } else {
      current <- as.integer(format(today, "%Y"))
      year <- current + as.integer(month < as.integer(format(today, "%m")) - 6L)
    }
  }
  tryCatch(direct_date_range(value, year), error = function(e) NULL)
}

regional_program <- function(cfg, title, url, range, description = "", venue = cfg$venue) {
  if (!nzchar(title) || !nzchar(url) || is.null(range) || !regional_performance(title)) return(NULL)
  result <- direct_event(cfg$name, paste(url, discovery_key(title)), title, url, description,
    range$start, range$end, venue)
  result$arts_role <- cfg$arts_role
  result$series <- result$source_id
  result
}

regional_cards <- function(cfg, get, today) {
  records <- list()
  for (url in cfg$urls) {
    page <- get(url)
    rows <- html_elements(page, cfg$rows)
    if (!length(rows)) stop("Calendar cards missing: ", url)
    season <- NULL
    if (isTRUE(cfg$season)) {
      label <- regmatches(html_text2(html_element(page, "main")), regexpr("20[0-9]{2}-20[0-9]{2}", html_text2(html_element(page, "main"))))
      if (!length(label)) stop("Season year missing: ", url)
      season <- as.integer(substr(label, 1, 4))
    }
    for (row in rows) {
      title <- regional_text(row, cfg$title)
      date <- regional_text(row, cfg$date)
      link <- regional_link(row, cfg$link, url)
      venue <- if (is.null(cfg$location)) cfg$venue else regional_text(row, cfg$location)
      event <- regional_program(cfg, title, link, regional_range(date, today, season), date, venue)
      if (!is.null(event)) records[[length(records) + 1L]] <- event
    }
  }
  company_require_programs(records, cfg)
}

# The public Events page responds to command-line curl's default request.
# Reuse the weekly source cache, and reject challenge pages as source failures.
regional_miller_page <- function(url) {
  path <- tempfile()
  on.exit(unlink(path), add = TRUE)
  status <- system2("curl", c("--fail", "--silent", "--show-error", "--location",
    "--compressed", "--max-time", "30", "--output", shQuote(path), shQuote(url)))
  if (status != 0L) stop("Could not retrieve Miller Center Events page (curl status ", status, ")")
  read_html(path)
}

regional_miller <- function(cfg, page, today) {
  dates <- html_elements(page, ".views-field-field-event-date-view")
  if (!length(dates)) stop("Miller Center event cards missing")
  records <- lapply(dates, function(date) {
    card <- xml_parent(date)
    poster <- html_element(card, ".views-field-field-event-banner img")
    title <- text_value(html_attr(poster, "alt"))
    if (!nzchar(title)) title <- regional_text(card, ".views-field-field-event-title h3")
    url <- regional_link(card, ".views-field-view-node a", cfg$url)
    value <- html_text2(date)
    event <- regional_program(cfg, title, url, regional_range(value, today), value)
    if (!is.null(event)) event$poster <- direct_public_url(html_attr(poster, "src"), cfg$url)
    event
  })
  company_require_programs(Filter(Negate(is.null), records), cfg)
}

regional_hershey <- function(cfg, get, today) {
  rows <- html_elements(get(cfg$url), ".new-item .event-info")
  if (!length(rows)) stop("Venue calendar missing: ", cfg$url)
  records <- lapply(rows, function(row) {
    title <- regional_text(row, "h4")
    value <- html_text2(row)
    dates <- regmatches(value, gregexpr("[0-9]{1,2}/[0-9]{1,2}/20[0-9]{2}", value))[[1]]
    if (!length(dates)) return(NULL)
    days <- as.Date(dates, "%m/%d/%Y")
    regional_program(cfg, title, regional_link(row, "a.info-btn", cfg$url),
      company_range_from_days(days), value)
  })
  Filter(Negate(is.null), records)
}

regional_season_pages <- function(cfg, get, today, type) {
  home <- get(cfg$url)
  if (type == "lebanon") return(regional_lebanon(cfg, home, get, today))
  href <- html_attr(html_elements(home, "a[href]"), "href")
  pattern <- if (type == "keystone") "/20[0-9]{2}season/?$" else "/20[0-9]{2}-season/?$"
  urls <- unique(xml2::url_absolute(href[grepl(pattern, href)], cfg$url))
  urls <- urls[as.integer(sub(".*?(20[0-9]{2})[^/]*/*$", "\\1", urls)) >= as.integer(format(today, "%Y"))]
  if (!length(urls)) stop("Current season link missing: ", cfg$url)
  records <- list()
  for (url in urls) {
    page <- get(url)
    year <- as.integer(sub(".*?(20[0-9]{2})[^/]*/*$", "\\1", url))
    if (type == "keystone") {
      rows <- html_elements(page, ".et_pb_text_inner:has(h4)")
      for (row in rows) {
        title <- trimws(regional_text(row, "h4 strong"))
        heading <- regional_text(row, "h4")
        date_text <- trimws(sub(title, "", heading, fixed = TRUE))
        text <- strsplit(date_text, "\n", fixed = TRUE)[[1]]
        days <- unlist(lapply(text, function(line) {
          year <- regmatches(line, regexpr("20[0-9]{2}(?= at)", line, perl = TRUE))
          if (!length(year)) return(character())
          pattern <- paste0("(", paste(month.name, collapse = "|"), ") [0-9, ]+")
          schedule <- sub(paste0(", ", year, ".*"), "", line)
          blocks <- regmatches(schedule, gregexpr(pattern, schedule))[[1]]
          unlist(lapply(blocks, function(block) {
            month <- sub(" .*", "", block)
            fields <- strsplit(sub("^[[:alpha:]]+ ", "", block), ",", fixed = TRUE)[[1]]
            nums <- as.integer(Filter(nzchar, trimws(fields)))
            sprintf("%s-%02d-%02d", year, match(month, month.name), nums)
          }), use.names = FALSE)
        }))
        if (!length(days)) next
        venue <- sub("^Performances will take place at (the )?", "", grep("^Performances will take place", text, value = TRUE)[1])
        if (is.na(venue)) venue <- cfg$venue
        ticket <- regional_link(xml_parent(xml_parent(row)), "a[href*='ticket'], a[href*='showtime']", url)
        if (!nzchar(ticket)) ticket <- url
        event <- regional_program(cfg, title, ticket, company_range_from_days(as.Date(days)),
          paste(text, collapse = " "), venue)
        if (!is.null(event)) records[[length(records) + 1L]] <- event
      }
    } else if (type == "oyster") {
      rows <- html_elements(page, ".column:has(.component_content p):has(a[href*='/production/'])")
      for (row in rows) {
        dates <- trimws(html_text2(html_elements(row, ".component_content p")))
        parsed <- lapply(dates[grepl("^[[:alpha:]]+ [0-9]", dates)], regional_range, today = today, year = year)
        parsed <- Filter(Negate(is.null), parsed)
        if (!length(parsed)) next
        links <- html_elements(row, ".component_content a")
        detail_link <- links[html_text2(links) == "Learn More"]
        if (!length(detail_link)) next
        detail <- direct_public_url(html_attr(detail_link[1], "href"), url)
        title <- tools::toTitleCase(gsub("-", " ", basename(detail)))
        event <- regional_program(cfg, title, detail, parsed[[1]])
        if (!is.null(event)) records[[length(records) + 1L]] <- event
      }
    }
  }
  company_require_programs(records, cfg)
}

regional_linked_events <- function(cfg, get, today) {
  page <- get(cfg$url)
  if (cfg$adapter == "revival") {
    # An official home page with no public performance calendar is a valid empty source.
    if (!grepl("Revival Productions", regional_text(page, "title"), fixed = TRUE)) stop("Unrecognized Revival Productions page")
  }
  rows <- switch(cfg$adapter,
    open_stage = html_elements(page, "main a[href*='/shows/']"),
    linked = html_elements(page, "a[href*='/show/']"),
    genesius = html_elements(page, "article h2 a"),
    revival = html_elements(page, "a[href*='/upcoming-shows/'], a[href*='/event/'], a[href*='/production/']"),
    html_elements(page, "a[href*='/show/'], a[href*='/events/']"))
  urls <- unique(vapply(html_attr(rows, "href"), direct_public_url, "", base = cfg$url))
  urls <- urls[nzchar(urls) & !grepl("/(warnings|flyer|auditions)/?$", urls)]
  if (!length(urls) && cfg$adapter == "revival") return(list())
  if (!length(urls)) stop("Production links missing: ", cfg$url)
  records <- lapply(urls, function(url) {
    row <- rows[match(url, xml2::url_absolute(html_attr(rows, "href"), cfg$url))]
    if (cfg$adapter == "linked") {
      title <- html_text2(row)
      date <- sub(title, "", html_text2(xml_parent(row)), fixed = TRUE)
      if (grepl("Comedy Nights & Special Performances", title, fixed = TRUE)) return(NULL)
    } else {
      detail <- get(url)
      title <- regional_text(detail, "main h1, article h1, h1")
      date <- ""
      if (cfg$adapter == "open_stage") {
        card <- xml_parent(xml_parent(row))
        date <- html_text2(html_element(card, "h4"))
        if (!nzchar(text_value(date))) date <- strsplit(html_text2(card), "\n", fixed = TRUE)[[1]][1]
        date <- sub("^Next Show: ", "", text_value(date))
      } else if (cfg$adapter == "genesius") {
        date <- regional_genesius_date(detail, url, get)
      } else if (cfg$adapter == "revival") {
        dates <- html_text2(html_elements(detail, "main time, article time, main .event-date"))
        date <- text_value(dates[grepl("20[0-9]{2}", dates)][1])
      }
    }
    range <- regional_range(text_value(date), today)
    if (!is.null(range) && startsWith(date, "Now") && range$end >= publication_time(as.character(today))) {
      range$start <- publication_time(as.character(today))
    }
    regional_program(cfg, trimws(title), url, range, text_value(date))
  })
  records <- Filter(Negate(is.null), records)
  if (cfg$adapter == "revival") records else company_require_programs(records, cfg)
}

regional_genesius_date <- function(detail, url, get) {
  # Use a labeled performance date. The site also displays audition dates,
  # comments, and old social posts on production pages.
  find_date <- function(page) {
    nodes <- html_elements(page, "article p, article strong, article img")
    dates <- c(html_text2(nodes), html_attr(nodes, "alt"))
    dates <- dates[!is.na(dates) & grepl("performances?[: ]", dates, ignore.case = TRUE)]
    dates <- sub(".*[Pp]erformances?[: ]+", "", dates)
    dates <- dates[grepl(paste0("^(?:", paste(month.name, collapse = "|"), ") +[0-9]"),
      trimws(dates), ignore.case = TRUE, perl = TRUE)]
    text_value(dates[1])
  }
  date <- find_date(detail)
  if (nzchar(date)) return(date)
  alternatives <- c("the-hobbit" = "open-auditions-the-hobbit", "lesmiserables" = "open-auditions-les-miserables")
  alternate <- text_value(alternatives[basename(sub("/$", "", url))])
  if (!nzchar(alternate)) return("")
  page <- get(xml2::url_absolute(paste0("/", alternate, "/"), url))
  date <- find_date(page)
  if (nzchar(date)) return(date)
  alts <- html_attr(html_elements(page, "article img, main img"), "alt")
  alts <- alts[!is.na(alts) & grepl("performance dates", alts, ignore.case = TRUE)]
  text_value(alts[1])
}


regional_lebanon <- function(cfg, home, get, today) {
  links <- html_elements(home, "a[href$='-auditions']")
  paths <- unique(html_attr(links, "href"))
  records <- lapply(paths, function(path) {
    url <- direct_public_url(path, cfg$url)
    page <- get(url)
    labels <- trimws(html_text2(html_elements(page, "main h2, main h3, main h4")))
    title <- sub(" +Auditions$", "", labels[grepl(" +Auditions$", labels, ignore.case = TRUE)][1], ignore.case = TRUE)
    lines <- trimws(html_text2(html_elements(page, "main p, main h3, main h4")))
    date <- text_value(lines[grepl("^performances:", lines, ignore.case = TRUE)][1])
    regional_program(cfg, text_value(title), url, regional_range(date, today), date)
  })
  Filter(Negate(is.null), records)
}


regional_lebanon_concerts <- function(cfg, get, today) {
  page <- get(cfg$url)
  links <- html_elements(page, "a[href*='dreamboats']")
  records <- lapply(links, function(link) {
    url <- direct_public_url(html_attr(link, "href"), cfg$url)
    detail <- get(url)
    title <- html_text2(link)
    nodes <- html_elements(detail, "main h1, main h2, main h3, main h4, main p, main img")
    dates <- html_text2(nodes)
    dates <- dates[grepl("^(Sunday,? +)?[[:alpha:]]+ [0-9]{1,2}, 20[0-9]{2}$", dates)]
    for (date in dates[!is.na(dates)]) {
      range <- regional_range(date, today)
      if (!is.null(range)) return(regional_program(cfg, title, url, range, date))
    }
    NULL
  })
  Filter(Negate(is.null), records)
}

regional_wcu <- function(cfg, get, today) {
  page <- get(cfg$url)
  if (cfg$adapter == "wcu_live") {
    records <- lapply(html_elements(page, ".grid12 h4"), function(heading) {
      following <- xml_find_first(heading, "following-sibling::*[1]")
      value <- html_text2(following)
      regional_program(cfg, html_text2(heading), cfg$url, regional_range(text_value(value), today), text_value(value))
    })
    return(company_require_programs(Filter(Negate(is.null), records), cfg))
  }
  page_year <- as.integer(regmatches(cfg$url, regexpr("20[0-9]{2}", cfg$url)))
  nodes <- html_elements(page, ".grid12 address")
  records <- lapply(nodes, function(node) {
    lines <- strsplit(html_text2(node), "\n", fixed = TRUE)[[1]]
    if (!length(lines) || !grepl("[0-9].*[ap]\\.m\\.", lines[1])) return(NULL)
    previous <- xml_find_first(node, "preceding-sibling::*[1]")
    title <- sub(": (By|Music,).*", "", text_value(html_text2(previous)), ignore.case = TRUE)
    clauses <- strsplit(lines[1], ";", fixed = TRUE)[[1]]
    month <- regmatches(clauses[1], regexpr(paste(month.name, collapse = "|"), clauses[1]))
    if (!length(month)) return(NULL)
    ranges <- lapply(clauses, function(clause) {
      clause <- trimws(sub(" at.*", "", clause))
      if (grepl("^[0-9]", clause)) clause <- paste(month, clause)
      regional_range(gsub(" and ", "-", clause, fixed = TRUE), today, season_start = page_year)
    })
    ranges <- Filter(Negate(is.null), ranges)
    if (!length(ranges)) return(NULL)
    range <- ranges[[1]]
    range$end <- max(vapply(ranges, `[[`, numeric(1), "end"))
    venue <- if (length(lines) > 1L) lines[2] else cfg$venue
    regional_program(cfg, title, cfg$url, range, lines[1], venue)
  })
  company_require_programs(Filter(Negate(is.null), records), cfg)
}

regional_steel_river <- function(cfg, get, today) {
  page <- get(cfg$url)
  heading <- html_elements(page, "main h3")
  next_show <- heading[grepl("thru|through", html_text2(heading), ignore.case = TRUE)]
  if (!length(next_show)) return(list())
  value <- html_text2(next_show[1])
  title <- trimws(strsplit(value, ":", fixed = TRUE)[[1]][1])
  date <- sub("^.*:\\s*", "", value, perl = TRUE)
  date <- gsub(" +(?:thru|through) +", "-", date, ignore.case = TRUE, perl = TRUE)
  event <- regional_program(cfg, title, cfg$url, regional_range(date, today), value)
  if (is.null(event)) list() else list(event)
}


fetch_regional_arts_source <- function(cfg, get, today, through) {
  records <- switch(cfg$adapter,
    tec = {
      json <- function(url) get(url, json = TRUE)
      if (cfg$arts_role == "company") through <- NULL
      events <- fetch_direct_tec(cfg, today, through, json)
      events <- Filter(function(e) regional_performance(e$title), events)
      lapply(events, function(e) {
        if (!nzchar(e$location)) e$location <- cfg$venue
        e$arts_role <- cfg$arts_role
        e
      })
    },
    cards = regional_cards(cfg, get, today),
    miller = regional_miller(cfg, regional_miller_page(cfg$url), today),
    hershey = regional_hershey(cfg, get, today),
    open_stage = regional_linked_events(cfg, get, today),
    linked = regional_linked_events(cfg, get, today),
    genesius = regional_linked_events(cfg, get, today),
    revival = regional_linked_events(cfg, get, today),
    keystone = regional_season_pages(cfg, get, today, "keystone"),
    oyster = regional_season_pages(cfg, get, today, "oyster"),
    lebanon = regional_season_pages(cfg, get, today, "lebanon"),
    lebanon_concerts = regional_lebanon_concerts(cfg, get, today),
    steel_river = regional_steel_river(cfg, get, today),
    wcu_live = regional_wcu(cfg, get, today),
    wcu_theatre = regional_wcu(cfg, get, today))
  unique(records)
}

regional_company_overlap <- function(venue, programs, companies) {
  title <- paste0(discovery_key(venue$title), " ")
  any(vapply(programs, function(program) {
    if (program$start > venue$end || venue$start > program$end) return(FALSE)
    cfg <- companies[[program$source]]
    billing <- c(cfg$name, cfg$aliases)
    any(vapply(billing, function(name) startsWith(title, paste0(discovery_key(name), " ")), logical(1)))
  }, logical(1)))
}

collect_regional_arts <- function(root, now = as.numeric(Sys.time()),
    force = tolower(Sys.getenv("REFRESH_PERFORMING_ARTS", "false")) == "true") {
  today <- as.Date(as.POSIXct(now, origin = "1970-01-01", tz = "America/New_York"), tz = "America/New_York")
  prefs <- discovery_preferences
  # Regional calendars already scope the listings; Lancaster's discovery interests
  # and title exclusions do not apply to these curated sources.
  prefs$exclude_title <- ""
  prefs$always_exclude_title <- ""
  prefs$excluded_venues <- character()
  sources <- regional_arts_sources()
  get <- direct_http(root, now, force)
  health <- list()
  for (region in c("west", "east")) {
    configs <- Filter(function(cfg) identical(cfg$region, region), sources)
    results <- lapply(names(configs), function(id) {
      cfg <- configs[[id]]
      collect_source_safely(paste("arts", region, id, sep = "-"), cfg$name, root, now,
        function() fetch_regional_arts_source(cfg, get, today, today + prefs$horizon_days + 7L),
        refresh_days = 7L, force = force)
    })
    health <- c(health, lapply(results, `[[`, "health"))
    if (all(vapply(results, function(result) result$health$status == "failed", logical(1)))) next

    records <- unlist(lapply(results, `[[`, "events"), recursive = FALSE)
    slug <- paste0("performing-arts-", region)
    path <- file.path(root, "state", paste0(slug, ".json"))
    old <- if (file.exists(path)) read_json(path, simplifyVector = FALSE)$items else list()
    built <- build_discoveries(records, prefs, now, old)
    companies <- Filter(function(cfg) identical(cfg$arts_role, "company"), configs)
    company_names <- vapply(companies, `[[`, "", "name")
    names(companies) <- company_names
    company_programs <- Filter(function(e) identical(e$arts_role, "company"), records)
    grid_path <- file.path(root, "docs", slug, "seasons.html")
    title <- paste("Performing Arts", tools::toTitleCase(region))
    grid <- write_company_season_grid(records, sort(company_names), prefs, today, grid_path,
      feed_title = title, assets = "../performing-arts/")
    venues <- Filter(function(e) {
      identical(e$arts_role, "venue") && !isTRUE(e$covered_company) &&
        !regional_company_overlap(e, company_programs, companies)
    }, built$events)
    rss <- file.path(root, paste0("lancaster_", gsub("-", "_", slug), ".xml"))
    temp <- tempfile(tmpdir = root)
    on.exit(unlink(temp), add = TRUE)
    write_discovery_rss(venues, temp, root, performing = TRUE, season_table = grid, now = now,
      page = paste0(slug, "/"), feed_title = title)
    if (!file.rename(temp, rss)) stop("Cannot publish ", rss)
    for (id in names(built$events)) old[[id]] <- built$events[[id]]
    old <- Filter(function(e) e$end >= publication_time(as.character(today - 365L)), old)
    atomic_json(list(items = old), path)
  }
  report <- do.call(rbind, health)
  write.csv(report, file.path(root, "regional-arts-source-health.csv"), row.names = FALSE)
  unavailable <- report$source[report$status != "ok" | report$records == 0L]
  if (length(unavailable)) message("Regional arts sources with no fresh listings; see regional-arts-source-health.csv: ",
    paste(unavailable, collapse = ", "))
  invisible(report)
}
