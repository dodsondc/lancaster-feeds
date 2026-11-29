# Requires news.R (HTTP/XML helpers), conservancy.R (individual calendar writer),
# discovery-preferences.R, and libraries.R. No credentials or paid services.
discovery_city_url <- "https://tockify.com/api/feeds/rss/visitlancastercity"
discover_lancaster_url <- "https://www.discoverlancaster.com/events/"
discovery_pa_api <- "https://lancasterpa.com/wp-json/tribe/events/v1/events"

# Normalize source descriptions to plain text before building our own article HTML.
discovery_text <- function(x) {
  if (is.null(x) || !length(x) || is.na(x[1])) return("")
  # Some source fields are double-encoded (e.g. Root&amp;#8217;s).
  x <- x[1]
  for (i in seq_len(3L)) {
    doc <- read_html(paste0("<div>", x, "</div>"))
    xml_remove(html_elements(doc,"script, style, noscript"))
    decoded <- html_text2(doc)
    if (identical(decoded,x)) break
    x <- decoded
    if (!grepl("&(#?[a-zA-Z0-9]+);",x)) break
  }
  trimws(gsub("[[:space:]]+", " ", x))
}
discovery_key <- function(x) {
  x <- gsub("['’‘]", "", discovery_text(x))
  x <- tolower(iconv(x, to="ASCII//TRANSLIT", sub=""))
  trimws(gsub("[^a-z0-9]+", " ", x))
}
discovery_url <- function(x) sub("[?#].*$", "", trimws(x))
discovery_venue <- function(x, prefs) {
  x <- discovery_key(sub(",.*$", "", x))
  aliases <- prefs$venue_aliases
  if (x %in% names(aliases)) unname(aliases[[x]]) else x
}
discovery_match <- function(e, prefs) {
  if(identical(e$source,"Lancaster Libraries")) {
    policy<-library_policy(e,prefs)
    if(!is.null(policy))return(policy)
  }
  matches <- function(pattern, text) nzchar(pattern) && grepl(pattern, text, ignore.case=TRUE, perl=TRUE)
  if(isTRUE(e$direct)&&matches("^private event$|^closed (to the public|event)$",trimws(e$title)))return(list(keep=FALSE,reason="Private event"))
  if (matches(prefs$always_exclude_title,e$title)) return(list(keep=FALSE,reason="Explicit exclusion"))
  if (matches(prefs$always_include_title,e$title)) return(list(keep=TRUE,reason="Explicit inclusion"))
  venue_text <- paste(discovery_key(e$location), discovery_key(e$title))
  venue_hits <- function(patterns) names(patterns)[vapply(patterns,matches,logical(1),text=venue_text)]
  excluded <- venue_hits(prefs$excluded_venues)
  if(length(excluded))return(list(keep=FALSE,reason=paste("Excluded venue:",paste(excluded,collapse=", "))))
  if (identical(e$source, "West Art") && identical(e$arts_role, "venue")) {
    return(list(keep=TRUE, reason="West Art calendar"))
  }
  preferred <- venue_hits(prefs$preferred_venues)
  if(length(preferred))return(list(keep=TRUE,reason=paste("Preferred venue:",paste(preferred,collapse=", "))))
  if (matches(prefs$exclude_title,e$title)) return(list(keep=FALSE,reason="Excluded title: dance"))
  if(identical(e$source,"Lancaster Libraries")) {
    types<-intersect(unlist(e$program_types),prefs$libraries$preferred_program_types)
    if(length(types))return(list(keep=TRUE,reason=paste("Library program:",paste(types,collapse=", "))))
    topics<-prefs$libraries$interests
    text<-paste(e$title,e$categories,e$description)
    found<-names(topics)[vapply(topics,matches,logical(1),text=text)]
    if(length(found))return(list(keep=TRUE,reason=paste("Library topic:",paste(found,collapse=", "))))
  }
  if(isTRUE(e$direct))return(list(keep=TRUE,reason=paste("Selected direct source:",e$source)))
  primary <- paste(e$title, e$categories)
  hits <- names(prefs$interests)[vapply(prefs$interests,matches,logical(1),text=primary)]
  description_hits <- names(prefs$description_interests)[vapply(prefs$description_interests,matches,logical(1),text=e$description)]
  if (identical(e$source, "Discover Lancaster")) {
    if (matches("\\b(heritage|history)\\b", e$categories)) hits <- union(hits, "History")
    if (matches("Art Exhibits, Museums", e$categories)) hits <- union(hits, "Arts")
    if (matches("\\b(wildlife|snowshoe hares?|birding|native plants?|nature)\\b", e$title)) hits <- union(hits, "Environment")
    if (matches("Classes & Workshops", e$categories) &&
        matches("\\b(watercolor|painting|pottery|glassblowing|printmaking|sculpture|photography)\\b", e$title)) {
      hits <- union(hits, "Arts")
    }
  }
  reasons <- c(if(length(hits))paste("Title/category:",paste(hits,collapse=", ")),
    if(length(description_hits))paste("Description:",paste(description_hits,collapse=", ")))
  if (!length(reasons)) return(list(keep=FALSE,reason="No interest or preferred-venue match"))
  list(keep=TRUE,reason=paste(reasons,collapse="; "))
}

parse_discovery_city <- function(doc) {
  items <- xml_find_all(doc,"/rss/channel/item")
  if (!length(items)) stop("City calendar contains no RSS items; retaining previous feed")
  lapply(items,function(n) {
    val <- function(name) trimws(xml_text(xml_find_first(n,paste0("./*[local-name()='",name,"']"))))
    start <- publication_time(val("startdate")); end <- publication_time(val("enddate"))
    if (!is.finite(start) || !is.finite(end) || end < start) stop("Invalid city event dates: ",val("title"))
    url <- discovery_url(val("link"))
    raw_location <- text_value(val("location"))
    location_url <- regmatches(raw_location, regexpr("https?://[^ ,]+", raw_location))
    # Tockify detail ID identifies the series; trailing number identifies a date.
    series <- sub("/detail/([0-9]+)/.*$","/detail/\\1",url)
    list(source="Visit Lancaster City",source_id=val("guid"),series=series,
      title=sub("^: *","",gsub("\\,",",",discovery_text(val("title")),fixed=TRUE)),
      description=discovery_text(val("description")),categories="",url=url,
      location=discovery_text(sub(", *https?://.*$","",raw_location)),
      organizers=text_value(val("organizer")), website=text_value(location_url),
      price="Not supplied by this calendar; check event details",start=start,end=end,
      # City RSS does not identify all-day items reliably. Times are as supplied.
      all_day=FALSE,status="CONFIRMED")
  })
}

parse_discovery_pa <- function(events) {
  lapply(events,function(e) {
    # Use UTC fields rather than guessing the venue's timezone or DST offset.
    start <- publication_time(paste0(e$utc_start_date,"Z"))
    end <- publication_time(paste0(e$utc_end_date,"Z"))
    if (!is.finite(start)||!is.finite(end)||end<start) stop("Invalid LancasterPA dates: ",e$title)
    venue <- e$venue
    location <- if (is.list(venue)) paste(unique(Filter(nzchar,vapply(
      c("venue","address","city","state","zip"),function(k)text_value(venue[[k]]),character(1)))),collapse=", ") else ""
    organizers <- Filter(is.list, e$organizer)
    organizer_names <- vapply(organizers, function(o) text_value(o$organizer), "")
    url <- discovery_url(e$url)
    list(source="LancasterPA",source_id=as.character(e$id),
      series=sub("/[0-9]{4}-[0-9]{2}-[0-9]{2}/?$","/",url),
      title=discovery_text(e$title),description=discovery_text(e$description),
      categories=paste(vapply(e$categories,function(c)discovery_text(c$name),character(1)),collapse=", "),
      url=url,location=discovery_text(location), organizers=unname(organizer_names), website=text_value(e$website),price=if(nzchar(text_value(e$cost)))discovery_text(e$cost) else "Not supplied by this calendar; check event details",
      start=start,end=end,all_day=isTRUE(e$all_day),status="CONFIRMED")
  })
}

fetch_discovery_pa <- function(today, through, get_json=function(url) resp_body_json(fetch_page(url),simplifyVector=FALSE),
  get_rss=function() resp_body_xml(fetch_page("https://lancasterpa.com/events-calendar/feed/"))) {
  build <- function(page, include=NULL) {
    r <- request(discovery_pa_api) |> req_url_query(per_page=50,page=page)
    if (is.null(include)) r <- req_url_query(r,start_date=as.character(today),end_date=as.character(through)) else r <- req_url_query(r,include=paste(include,collapse=","))
    r$url
  }
  fetch_set <- function(include=NULL) {
    first <- get_json(build(1L,include))
    if (is.null(first$events)||is.null(first$total_pages)) stop("Unrecognized LancasterPA API response")
    pages <- as.integer(first$total_pages)
    if (is.na(pages)||pages<0L||pages>40L) stop("Unexpected LancasterPA pagination; refusing a partial feed")
    events <- first$events
    if(pages>1L)for(i in seq.int(2L,pages)) {
      next_page <- get_json(build(i,include))
      if(is.null(next_page$events)||!length(next_page$events))stop("Missing LancasterPA page ",i)
      events <- c(events,next_page$events)
      Sys.sleep(0.15)
    }
    if(length(events)!=as.integer(first$total))stop("LancasterPA pagination count changed; retry collection")
    events
  }
  events <- fetch_set()
  # Date-window queries can omit long-running events that began in the past.
  # Supplement with the latest 100 RSS post IDs; include= disables API date filters.
  rss <- get_rss()
  guids <- xml_text(xml_find_all(rss,"/rss/channel/item/guid"))
  ids <- unique(sub(".*[?&]p=([0-9]+).*$","\\1",guids))
  ids <- ids[grepl("^[0-9]+$",ids)]
  ids <- setdiff(ids,vapply(events,function(e)as.character(e$id),character(1)))
  if(length(ids))for(batch in split(ids,ceiling(seq_along(ids)/50L))) events <- c(events,fetch_set(batch))
  if(!length(events))stop("No LancasterPA records returned; retaining previous feed")
  events[!duplicated(vapply(events,function(e)as.character(e$id),character(1)))]
}

fetch_discover_lancaster <- function(today, through,
    get_page = function(url) resp_body_html(fetch_page(url)),
    search = function(req) resp_body_json(req_perform(req), simplifyVector = FALSE)) {
  listing <- html_element(get_page(discover_lancaster_url), "[data-listings][data-info][data-config]")
  info <- fromJSON(html_attr(listing, "data-info"))
  config <- fromJSON(html_attr(listing, "data-config"))
  if (!grepl("^[A-Za-z0-9]+$", text_value(info$appId)) ||
      !grepl("^[A-Za-z0-9_-]+$", text_value(info$index)) ||
      !nzchar(text_value(info$apiKey)) || !nzchar(text_value(config$filters))) {
    stop("Discover Lancaster calendar search configuration is missing or invalid")
  }
  # The page supplies a public, search-only browser key. Use its calendar
  # filter and add a bounded date window to the same read-only search.
  endpoint <- paste0("https://", tolower(info$appId), "-dsn.algolia.net/1/indexes/", info$index, "/query")
  filters <- c(paste("endDate >=", sprintf("%.0f", publication_time(as.character(today)))),
    paste("startDate <", sprintf("%.0f", publication_time(as.character(through + 1L)))))
  fields <- c("id", "title", "uri", "address", "website", "startDate", "endDate",
    "eventCategories", "readableRepeatRule", "content")
  hits <- list()
  page <- 0L
  repeat {
    req <- request(endpoint) |>
      req_headers(`X-Algolia-Application-Id` = info$appId, `X-Algolia-API-Key` = info$apiKey) |>
      req_body_json(list(query = "", filters = config$filters, numericFilters = filters,
        hitsPerPage = 250L, page = page, attributesToRetrieve = fields)) |>
      req_timeout(30) |> req_retry(max_tries = 3)
    result <- search(req)
    if (!is.list(result$hits) || length(result$nbPages) != 1L ||
        !is.numeric(result$nbPages) || !is.finite(result$nbPages) || result$nbPages < 0 ||
        result$nbPages > 20L || length(result$nbHits) != 1L ||
        !is.numeric(result$nbHits) || !is.finite(result$nbHits) || result$nbHits < 0) {
      stop("Unexpected Discover Lancaster search response")
    }
    hits <- c(hits, result$hits)
    page <- page + 1L
    if (page >= result$nbPages) break
  }
  if (length(hits) < as.integer(result$nbHits)) stop("Incomplete Discover Lancaster search results")
  arts_tags <- c("Art Exhibits, Museums", "Heritage & History", "Outdoor", "Classes & Workshops",
    "Music & Dance", "Theatre, Film, Performances")
  hits <- Filter(function(e) any(unlist(e$eventCategories) %in% arts_tags), hits)
  events <- lapply(hits, function(e) {
    slug <- text_value(e$uri)
    title <- discovery_text(e$title)
    if (!grepl("^/(events/)?[\\p{L}\\p{M}\\p{N}_%-]+/?$", slug, perl = TRUE) || !nzchar(title) ||
        length(e$startDate) != 1L || length(e$endDate) != 1L ||
        !is.numeric(e$startDate) || !is.numeric(e$endDate) ||
        !is.finite(e$startDate) || !is.finite(e$endDate) || e$endDate < e$startDate) {
      stop("Unrecognized Discover Lancaster event: ", title)
    }
    slug <- sub("/$", "", sub("^/(events/)?", "", slug))
    url <- paste0(discover_lancaster_url, URLencode(enc2utf8(slug), reserved = TRUE), "/")
    # The index can combine multiple occurrences into one range. Use the
    # advertised dates and send readers to the event page for exact times.
    list(source = "Discover Lancaster", source_id = as.character(e$id), series = url,
      title = title, url = url, website = text_value(e$website),
      description = paste(discovery_text(e$content), text_value(e$readableRepeatRule)),
      categories = paste(unlist(e$eventCategories), collapse = ", "),
      location = discovery_text(paste(unlist(e$address), collapse = ", ")),
      start = e$startDate, end = e$endDate, all_day = TRUE,
      status = "CONFIRMED", price = "Not supplied by this calendar; check event details")
  })
  unique(events)
}

# Merge only exact normalized titles at a known matching venue. A single-source
# series ID also joins occurrences. No fuzzy title or geographic inference.
discovery_title_key <- function(e,prefs) {
  title<-discovery_key(e$title)
  title<-sub("^we the people first friday +","",title)
  title<-sub(" +free$","",title)
  title <- sub(" with (the )?lancaster symphony orchestra( (and )?choir)?$", "", title)
  title <- sub(" with lso and the fulton theatre$", "", title)
  if (title == "messiah by candelight") title <- "messiah by candlelight"
  if (title == "from solitude to triumph") title <- "solitude to triumph"
  venue<-discovery_venue(e$location,prefs)
  if (venue == "west art") title <- sub("^west art( and wxpn)? (presents|welcomes) ", "", title)
  suffix<-paste0(" at ",venue)
  if(nzchar(venue)&&endsWith(title,suffix))title<-substr(title,1,nchar(title)-nchar(suffix))
  title
}
discovery_program_link <- function(url) {
  url <- sub("^https?://(?:www[.])?", "", discovery_url(text_value(url)),
    ignore.case = TRUE, perl = TRUE)
  url <- sub("/+$", "", url)
  # A calendar, ticket landing page, or home page can be shared by many programs.
  if (!grepl("^[^/]+/.+", url) || grepl("/(events|shows|tickets|calendar|upcoming-events|[0-9]{4}-?season)$", url,
    ignore.case = TRUE)) return("")
  url
}

group_discoveries <- function(events,prefs) {
  groups <- list()
  for(e in events) {
    e$venue_key <- discovery_venue(e$location,prefs)
    e$group_title_key <- discovery_title_key(e,prefs)
    e$program_link <- discovery_program_link(e$url)
    e$website_link <- discovery_program_link(e$website)
    candidates <- which(vapply(groups,function(g) {
      same_series <- any(vapply(g,function(x) identical(x$source,e$source)&&identical(x$series,e$series),logical(1)))
      same_named <- nzchar(e$venue_key)&&identical(g[[1]]$group_title_key,e$group_title_key)&&identical(g[[1]]$venue_key,e$venue_key)
      # Different sources must have overlapping advertised dates to merge.
      overlap <- any(vapply(g,function(x)x$start<=e$end&&e$start<=x$end,logical(1)))
      shared_program <- any(vapply(g, function(x) {
        if (identical(x$source, e$source) || x$start > e$end || e$start > x$end) return(FALSE)
        if (!is.null(x$arts_role) && is.null(e$arts_role)) {
          return(nzchar(x$program_link) && x$program_link %in% c(e$program_link, e$website_link))
        }
        !is.null(e$arts_role) && is.null(x$arts_role) && nzchar(e$program_link) &&
          e$program_link %in% c(x$program_link, x$website_link)
      }, logical(1)))
      same_series || shared_program ||
        (same_named && (overlap || all(vapply(g,function(x)identical(x$source,e$source),logical(1)))))
    },logical(1)))
    if(length(candidates)) {
      k<-candidates[1];groups[[k]]<-c(groups[[k]],list(e))
      # Bridge records can join two previously separate groups.
      if(length(candidates)>1L)for(j in rev(candidates[-1])) {groups[[k]]<-c(groups[[k]],groups[[j]]);groups[[j]]<-NULL}
    } else groups[[length(groups)+1L]]<-list(e)
  }
  groups
}

# Use explicit attribution, not incidental mentions in event descriptions.
performing_arts_affiliations <- function(sources, prefs) {
  name_key <- function(value) sub("\\btheater\\b", "theatre", discovery_venue(value, prefs))
  site_host <- function(url) {
    if (!grepl("^https?://", url, ignore.case = TRUE)) return("")
    sub("^www[.]", "", tolower(sub("^https?://([^/:?#]+).*$", "\\1", url, ignore.case = TRUE)))
  }
  lookup <- lapply(sources, function(cfg) {
    names <- c(cfg$name, cfg$venue, cfg$aliases)
    names <- unique(vapply(names, name_key, ""))
    list(names = names[nzchar(names)], host = site_host(text_value(cfg$url)),
      company = identical(cfg$arts_role, "company"))
  })
  function(event) {
    attribution <- c(event$source, event$location, unlist(event$organizers))
    names <- vapply(attribution, name_key, "")
    hosts <- vapply(c(event$url, event$website), site_host, "")
    title <- sub("\\btheater\\b", "theatre", discovery_key(
      gsub("['’]s\\b", " presents", event$title, ignore.case = TRUE)))
    venue <- name_key(event$location)
    any(vapply(lookup, function(source) {
      any(names %in% source$names) ||
        any(vapply(source$names, function(name) {
          grepl(paste0(" (at|in) (the )?", name, "$"), venue, perl = TRUE)
        }, logical(1))) ||
        (nzchar(source$host) && source$host %in% hosts) ||
        (source$company && any(vapply(source$names, function(name) {
          grepl(paste0(" (with |presented by |featuring )(the )?", name, " "), paste0(" ", title, " "), perl = TRUE) ||
            startsWith(title, paste0(name, " presents "))
        }, logical(1))))
    }, logical(1)))
  }
}

build_discoveries <- function(events,prefs,now,old=list(),arts_sources=list()) {
  today <- as.Date(format(as.POSIXct(now,origin="1970-01-01",tz="America/New_York"),"%Y-%m-%d"))
  lower <- publication_time(as.character(today)); upper <- publication_time(as.character(today+prefs$horizon_days+1L))
  audit <- list(); selected<-list()
  # Scoped venue calendars move only matched programs out of Discoveries.
  covered_by_arts <- performing_arts_affiliations(
    Filter(function(cfg) !isTRUE(cfg$event_matches_only), arts_sources), prefs)
  company_sources <- Filter(function(cfg) identical(cfg$arts_role, "company"), arts_sources)
  covered_by_company <- performing_arts_affiliations(company_sources, prefs)
  for(e in events) {
    m<-discovery_match(e,prefs)
    in_window <- e$end >= lower && (identical(e$arts_role, "company") || e$start < upper)
    if (!in_window) m <- list(keep=FALSE,reason="Outside date window")
    tourism <- e$source %in% c("Visit Lancaster City", "LancasterPA", "Discover Lancaster")
    can_enrich <- tourism && e$end >= lower &&
      !m$reason %in% c("Explicit exclusion", "Excluded title: dance") &&
      !startsWith(m$reason, "Excluded venue:")
    covered <- in_window && is.null(e$arts_role) && covered_by_arts(e)
    if (covered && m$keep) m <- list(keep=FALSE, reason="Covered by Performing Arts")
    audit[[length(audit)+1L]]<-data.frame(source=e$source,title=e$title,start=format(as.POSIXct(e$start,origin="1970-01-01",tz="America/New_York"),"%Y-%m-%d %H:%M"),location=e$location,age_groups=paste(unlist(e$age_groups),collapse=", "),program_types=paste(unlist(e$program_types),collapse=", "),kept=m$keep,reason=m$reason,url=e$url,stringsAsFactors=FALSE)
    if (m$keep || can_enrich) {
      e$interest <- m$reason
      e$enrichment_only <- !m$keep
      selected[[length(selected)+1L]] <- e
    }
  }
  groups<-group_discoveries(selected,prefs); result<-list()
  for(g in groups) {
    companies <- Filter(function(e) identical(e$arts_role, "company"), g)
    venues <- Filter(function(e) identical(e$arts_role, "venue"), g)
    arts <- c(companies, venues)
    if (!length(arts)) g <- Filter(function(e) !e$enrichment_only, g)
    if (!length(g)) next
    g <- lapply(g, function(e) {
      e$group_title_key <- NULL
      e$program_link <- NULL
      e$website_link <- NULL
      e$enrichment_only <- NULL
      e
    })
    # Stable key for a source series. Preserve prior identity when an additional
    # source appears or a source's current occurrence rolls forward.
    member_keys<-unique(vapply(g,function(e)paste(e$source,e$series,sep="|"),character(1)))
    previous<-Filter(function(e)length(intersect(unlist(e$member_keys),member_keys))>0L,old)
    # A production run may match several older occurrence groups. Reuse the
    # earliest existing story rather than create another identity.
    if(length(previous)>1L)previous<-previous[order(vapply(previous,`[[`,numeric(1),"first_seen"),names(previous))]
    id<-if(length(previous))previous[[1]]$id else {
      key<-sort(member_keys)[1]
      # Base R's MD5 utility avoids another dependency and has stable UTF-8 input.
      f<-tempfile();writeBin(charToRaw(enc2utf8(key)),f);h<-unname(tools::md5sum(f));unlink(f);paste0("discovery-",h)
    }
    starts<-vapply(g,`[[`,numeric(1),"start");ends<-vapply(g,`[[`,numeric(1),"end")
    # Prefer the richer source for description, but retain all original links.
    rank<-order(vapply(g,function(e)isTRUE(e$direct),logical(1)),vapply(g,function(e)nchar(e$description),integer(1)),decreasing=TRUE);e<-g[[rank[1]]]
    # Deduplicate identical performances reported by two sources.
    ordered_g<-g[order(vapply(g,`[[`,logical(1),"all_day"),-as.integer(vapply(g,function(x)isTRUE(x$direct),logical(1))),-vapply(g,function(x)nchar(x$description),integer(1)))]
    occurrences<-list()
    for(o in ordered_g) {
      duplicate<-any(vapply(occurrences,function(x) {
        if(identical(x$source,o$source))return(x$start==o$start && x$end==o$end)
        same_day<-format(as.POSIXct(x$start,origin="1970-01-01",tz="America/New_York"),"%Y-%m-%d")==format(as.POSIXct(o$start,origin="1970-01-01",tz="America/New_York"),"%Y-%m-%d")
        x$start==o$start || (same_day && (x$all_day||o$all_day) && x$end-x$start<=86400 && o$end-o$start<=86400)
      },logical(1)))
      if(!duplicate)occurrences[[length(occurrences)+1L]]<-o
    }
    occurrences<-occurrences[order(vapply(occurrences,`[[`,numeric(1),"start"))]
    prices<-unique(vapply(g,`[[`,character(1),"price"));known<-prices[!startsWith(prices,"Not supplied")]
    if(length(known)&&(!isTRUE(e$direct)||startsWith(e$price,"Not supplied")))e$price<-paste(known,collapse="; ")
    span<-any(ends-starts>24*3600)
    kind<-if(span||length(occurrences)>=3L)"Engagements" else "Events"
    # Two performances stay separate selectable dates within one short listing.
    if (length(arts)) {
      e$arts_role <- arts[[1]]$arts_role
      e$arts_organization <- arts[[1]]$source
      for (field in c("poster", "ticket_url", "season_url")) {
        values <- vapply(arts, function(x) text_value(x[[field]]), "")
        if (any(nzchar(values))) e[[field]] <- values[nzchar(values)][1]
      }
    }
    e$covered_company <- length(companies) > 0L || any(vapply(g, covered_by_company, logical(1)))
    e$id<-id;e$member_keys<-as.list(unique(c(member_keys,unlist(lapply(previous,`[[`,"member_keys")))))
    e$kind<-kind;e$start<-min(starts);e$end<-max(ends)
    e$occurrences<-occurrences;e$sources<-lapply(g,function(x)list(name=x$source,url=x$url))
    e$sources<-e$sources[!duplicated(vapply(e$sources,`[[`,character(1),"url"))]
    e$first_seen<-if(length(previous))min(vapply(previous,`[[`,numeric(1),"first_seen")) else now
    e$interest<-paste(unique(vapply(g,`[[`,character(1),"interest")),collapse="; ")
    # Keep exact dates separately from synthetic RSS ordering dates.
    signature<-as.character(toJSON(list(title=e$title,description=e$description,occurrences=e$occurrences,sources=e$sources,price=e$price),auto_unbox=TRUE,null="null",digits=NA))
    prev<-if(length(previous))previous[[1]] else NULL
    changed<-is.null(prev)||!identical(prev$signature,signature)
    e$updated_at<-if(changed)now else prev$updated_at;e$sequence<-if(is.null(prev))0L else prev$sequence+as.integer(changed);e$signature<-signature
    result[[id]]<-e
  }
  list(events=result,audit=if(length(audit))do.call(rbind,audit) else data.frame())
}

discovery_when <- function(e) {
  if (e$all_day) paste(feed_display_date(e$start), "— date listed; check opening/performance times")
  else if (identical(e$end_known, FALSE)) paste(feed_display_date(e$start), "·", feed_display_clock(e$start), "— end time not published")
  else feed_display_interval(e$start, e$end)
}

community_feed_base_url <- "https://dodsondc.github.io/lancaster-feeds/"

order_events_by_end_date <- function(events, now) {
  if (!length(events)) return(events)
  ends <- vapply(events, `[[`, numeric(1), "end")
  ids <- vapply(events, `[[`, character(1), "id")
  indices <- order(ends, ids, decreasing = TRUE)

  # NetNewsWire discards publication dates too far ahead. Shift all event
  # dates back equally, with extra room when an engagement outlasts the window.
  day <- 86400
  offset <- max((discovery_preferences$horizon_days + 2) * day,
    ceiling((max(ends) - now) / day) * day)
  ordered <- events[indices]
  for (i in seq_along(ordered)) ordered[[i]]$feed_sort_time <- ends[indices[i]] - offset
  ordered
}

write_discovery_rss <- function(events,path,root,performing=FALSE,
                                season_table=NULL, now=as.numeric(Sys.time()), page=NULL, feed_title=NULL) {
  old_locale<-Sys.getlocale("LC_TIME")
  on.exit(Sys.setlocale("LC_TIME",old_locale),add=TRUE)
  Sys.setlocale("LC_TIME","C")
  rss<-xml_new_root("rss",version="2.0");channel<-xml_add_child(rss,"channel")
  title <- if (performing) "Lancaster Performing Arts" else "Lancaster Discoveries — Events & Engagements"
  if (!is.null(feed_title)) title <- feed_title
  if (is.null(page)) page <- if (performing) "performing-arts/" else "discoveries/"
  description <- if (performing) {
    "A season grid for performing companies and individual events at presenting venues."
  } else {
    "Library programs, nature, visual art, and selected events from Lancaster-area calendars."
  }
  xml_add_child(channel,"title",title)
  xml_add_child(channel,"link",paste0(community_feed_base_url,page))
  xml_add_child(channel,"description",description)
  xml_add_child(channel,"language","en-us")
  ordered <- order_events_by_end_date(events, now)
  if (performing && !is.null(season_table)) {
    grid_url <- paste0(community_feed_base_url, page, "seasons.html")
    item <- xml_add_child(channel, "item")
    xml_add_child(item, "title", "🎭 Performing Arts Season Grid")
    xml_add_child(item, "link", grid_url)
    xml_add_child(item, "guid", paste0("lancaster:", sub("/$", "", page), "-season-grid"), isPermaLink = "false")
    latest <- vapply(ordered, `[[`, numeric(1), "feed_sort_time")
    xml_add_child(item, "pubDate", rss_date(max(now, latest + 1)))
    body <- xml_new_root("div")
    xml_add_child(xml_add_child(body, "p"), "a", "Open the grid in your browser", href = grid_url)
    region <- xml_add_child(body, "div", style = "overflow-x:auto; max-width:100%;")
    table <- xml_add_child(region, season_table)
    xml_set_attr(table, "style", "border-collapse:collapse; text-align:left;")
    for (cell in xml_find_all(table, ".//th | .//td")) {
      xml_set_attr(cell, "style", "border:1px solid; padding:0.4em; vertical-align:top; min-width:8em;")
    }
    for (items in xml_find_all(table, ".//ul")) xml_set_attr(items, "style", "margin:0; padding-left:1em;")
    xml_add_child(xml_add_child(item, "description"), xml_cdata(as.character(body)))
  }
  for(e in ordered) {
    item<-xml_add_child(channel,"item");body<-xml_new_root("div")
    day<-function(t)format(as.POSIXct(t,origin="1970-01-01",tz="America/New_York"),"%Y-%m-%d")
    first<-feed_display_date(e$start);last<-feed_display_date(e$end)
    range<-if(first==last)first else paste(first,last,sep=" to ")
    title <- e$title
    if (performing) {
      label <- if (identical(e$arts_role, "company")) "🎭" else "📍"
      title <- paste(label, e$arts_organization, "·", title)
      if (nzchar(text_value(e$poster))) {
        poster <- xml_add_child(body, "p")
        xml_add_child(poster, "img", src = e$poster, alt = paste("Poster for", e$title))
      }
    }
    xml_add_child(item,"title",paste(range,title,sep=" — "));xml_add_child(item,"link",e$url)
    xml_add_child(item,"guid",paste0("lancaster:",e$id),isPermaLink="false")
    xml_add_child(item,"pubDate",rss_date(e$feed_sort_time));xml_add_child(item,"category",e$kind)
    if (performing) xml_add_child(item, "category",
      if (identical(e$arts_role, "company")) "Performing Company" else "Presenting Venue")
    for(t in c(paste(e$kind,range,sep=": "),paste("Location:",if(nzchar(e$location))e$location else "Check source"),paste("Price:",e$price),e$description))xml_add_child(body,"p",t)
    if(all(vapply(e$occurrences,function(o)identical(o$status,"CANCELLED"),logical(1))))xml_add_child(body,"p","CANCELLED — the source lists these dates as cancelled.")
    if(length(e$age_groups))xml_add_child(body,"p",paste("Library age groups:",paste(unlist(e$age_groups),collapse=", ")))
    if(e$kind=="Engagements")xml_add_child(body,"p","This is an advertised run or a group of repeated dates, not a continuous activity. The range may be clipped to the discovery window. Check the source for the complete performance schedule.")
    for(i in seq_along(e$occurrences)) {
      o<-e$occurrences[[i]];p<-xml_add_child(body,"p",discovery_when(o))
      # Never offer a multi-week calendar block, nor interpret 'all day' as a
      # verified performance time. Only explicit, <=24h timings get calendar links.
      if(!o$all_day && (o$end>o$start||identical(o$end_known,FALSE)) && o$end-o$start<=24*3600) {
        stamp<-format(as.POSIXct(o$start,origin="1970-01-01",tz="UTC"),"%Y%m%dT%H%M%S")
        o$id<-paste0(e$id,"-",stamp);o$first_seen<-e$first_seen;o$updated_at<-e$updated_at;o$sequence<-e$sequence
        o$event_date<-day(o$start);o$raw_date<-discovery_when(o);o$date_source<-paste("Schedule supplied by",o$source)
        write_event_ics(o,file.path(root,"docs","calendar",paste0(o$id,".ics")))
        xml_add_child(p,"a"," Add to Calendar (.ics)",href=paste0(calendar_base_url,o$id,".ics"))
      }
    }
    if (performing) {
      for (field in c("ticket_url", "season_url")) {
        if (!nzchar(text_value(e[[field]]))) next
        p <- xml_add_child(body, "p")
        xml_add_child(p, "a", if (field == "ticket_url") "Tickets" else "Full season", href = e[[field]])
      }
    }
    for(s in e$sources) {p<-xml_add_child(body,"p");xml_add_child(p,"a",paste("Details:",s$name),href=s$url)}
    xml_add_child(body,"p",paste("Matched interests:",e$interest))
    xml_add_child(body,"p",paste("First detected:",feed_display_date(e$first_seen),"· Adding a calendar item does not book a ticket. Imported calendar items do not automatically update."))
    xml_add_child(xml_add_child(item,"description"),xml_cdata(as.character(body)))
  }
  tmp<-tempfile(tmpdir=dirname(path));on.exit(unlink(tmp),add=TRUE);write_xml(rss,tmp,options="format");read_xml(tmp)
  if(!file.rename(tmp,path))stop("Cannot replace discovery RSS")
}

write_company_season_grid <- function(records, companies, prefs, today, path,
    feed_title = "Lancaster Performing Arts", assets = "") {
  local_day <- function(time) as.Date(as.POSIXct(time, origin = "1970-01-01",
    tz = "America/New_York"), tz = "America/New_York")
  month_label <- function(date) paste(month.abb[as.integer(format(date, "%m"))],
    as.integer(format(date, "%d")))
  date_label <- function(first, last) {
    if (first == last) return(month_label(first))
    if (format(first, "%Y") != format(last, "%Y")) {
      return(paste(feed_display_date(as.character(first)), feed_display_date(as.character(last)), sep = "–"))
    }
    if (format(first, "%Y-%m") == format(last, "%Y-%m")) {
      return(paste0(month_label(first), "–", as.integer(format(last, "%d"))))
    }
    paste(month_label(first), month_label(last), sep = "–")
  }

  records <- Filter(function(e) identical(e$arts_role, "company") &&
    e$source %in% companies && local_day(e$end) >= today &&
    discovery_match(e, prefs)$keep, records)
  programs <- lapply(records, function(e) list(
    title = e$title, source = e$source, url = e$url,
    first = local_day(e$start), last = local_day(e$end)
  ))
  programs <- unique(programs)
  last_days <- vapply(programs, function(e) as.numeric(e$last), numeric(1))
  last_day <- as.Date(max(as.numeric(today), last_days), origin = "1970-01-01")
  first_month <- as.Date(format(today, "%Y-%m-01"))
  last_month <- as.Date(format(last_day, "%Y-%m-01"))
  months <- seq(first_month, last_month, by = "month")

  html <- xml_new_root("html", lang = "en")
  head <- xml_add_child(html, "head")
  xml_add_child(head, "meta", charset = "utf-8")
  xml_add_child(head, "meta", name = "viewport", content = "width=device-width, initial-scale=1")
  xml_add_child(head, "title", "Performing Arts Season Grid")
  xml_add_child(head, "link", rel = "stylesheet", href = paste0(assets, "seasons.css"))
  xml_add_child(head, "link", rel = "icon", type = "image/png", href = paste0(assets, "icon.png"))
  main <- xml_add_child(xml_add_child(html, "body"), "main")
  xml_add_child(xml_add_child(main, "p"), "a", feed_title, href = "./")
  xml_add_child(main, "h1", "Performing Arts Season Grid")
  xml_add_child(main, "p", "Blank cells have no listed program. Runs spanning months appear in each month.")
  region <- xml_add_child(main, "div", class = "grid-scroll", tabindex = "0",
    role = "region", `aria-label` = "Company schedules by month")
  table <- xml_add_child(region, "table")
  headings <- xml_add_child(xml_add_child(table, "thead"), "tr")
  for (label in c("Month", companies)) xml_add_child(headings, "th", label, scope = "col")
  body <- xml_add_child(table, "tbody")
  for (month in seq_along(months)) {
    month_start <- months[month]
    month_end <- seq(month_start, by = "month", length.out = 2L)[2L] - 1
    label <- paste(month.name[as.integer(format(month_start, "%m"))], format(month_start, "%Y"))
    row <- xml_add_child(body, "tr")
    xml_add_child(row, "th", label, scope = "row")
    active <- Filter(function(e) e$first <= month_end && e$last >= month_start, programs)
    for (company in companies) {
      cell <- xml_add_child(row, "td")
      listings <- Filter(function(e) identical(e$source, company), active)
      if (!length(listings)) next
      order_by_date <- order(vapply(listings, function(e) as.numeric(e$first), numeric(1)),
        vapply(listings, `[[`, "", "title"))
      list_node <- xml_add_child(cell, "ul")
      for (e in listings[order_by_date]) {
        item <- xml_add_child(list_node, "li")
        label <- paste(e$title, "·", date_label(e$first, e$last))
        if (grepl("^https?://[^/]+", e$url, ignore.case = TRUE)) {
          xml_add_child(item, "a", label, href = e$url)
        } else {
          xml_set_text(item, label)
        }
      }
    }
  }

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(tmp), add = TRUE)
  writeLines(c("<!doctype html>", as.character(html)), tmp, useBytes = TRUE)
  if (!file.rename(tmp, path)) stop("Cannot replace Performing Arts Season Grid")
  invisible(table)
}

collect_discoveries <- function(root,now=as.numeric(Sys.time()),
    force_arts=tolower(Sys.getenv("REFRESH_PERFORMING_ARTS","false"))=="true") {
  prefs<-discovery_preferences
  today<-as.Date(format(as.POSIXct(now,origin="1970-01-01",tz="America/New_York"),"%Y-%m-%d"))
  path<-file.path(root,"state","discoveries.json")
  history<-if(file.exists(path))read_json(path,simplifyVector=FALSE) else list()
  old<-if(is.null(history$items))list() else history$items
  checked_at<-if(is.null(history$last_checked))now else history$last_checked
  for(pair in list(c("city","Visit Lancaster City"),c("pa","LancasterPA"),c("discover_lancaster","Discover Lancaster"),c("libraries","Lancaster Libraries")))seed_source_cache(pair[1],pair[2],root,old,checked_at)
  # Each source keeps its own last successful records. A failed source cannot
  # freeze healthy sources or silently erase its previously known upcoming items.
  safe<-function(id,name,fn)collect_source_safely(id,name,root,now,fn)
  source_results<-list(
    city=safe("city","Visit Lancaster City",function()parse_discovery_city(resp_body_xml(fetch_page(discovery_city_url)))),
    pa=safe("pa","LancasterPA",function()parse_discovery_pa(fetch_discovery_pa(today,today+prefs$horizon_days))),
    discover_lancaster=safe("discover_lancaster","Discover Lancaster",
      function()fetch_discover_lancaster(today,today+prefs$horizon_days)),
    libraries=safe("libraries","Lancaster Libraries",function()fetch_library_events(root,today,today+prefs$horizon_days,prefs,now=now)))
  source_results<-c(source_results,collect_direct_sources(root,today,today+prefs$horizon_days,now,force=force_arts))
  records<-unlist(lapply(source_results,`[[`,"events"),recursive=FALSE)
  health<-do.call(rbind,lapply(source_results,`[[`,"health"))
  write.csv(health,file.path(root,"source-health.csv"),row.names=FALSE,na="")
  if(!length(records))stop("No source data available; previous feed retained")
  registry <- direct_source_registry()
  enabled <- registry[intersect(names(registry), prefs$direct_sources)]
  arts_sources <- Filter(function(cfg) !is.null(cfg$arts_role), enabled)
  built <- build_discoveries(records, prefs, now, old, arts_sources)
  performing <- vapply(built$events, function(e) !is.null(e$arts_role), logical(1))
  companies <- Filter(function(cfg) identical(cfg$arts_role, "company"), arts_sources)
  season_table <- NULL
  covered <- vapply(built$events, function(e) isTRUE(e$covered_company), logical(1))
  if (length(companies)) {
    grid_path <- file.path(root, "docs", "performing-arts", "seasons.html")
    company_health <- health[health$source_id %in% names(companies), ]
    if (any(company_health$status %in% c("ok", "stale")) || !file.exists(grid_path)) {
      company_names <- sort(vapply(companies, `[[`, "", "name"))
      season_table <- write_company_season_grid(records, company_names, prefs, today, grid_path)
    } else {
      previous_table <- html_element(read_html(grid_path), "table")
      if (!inherits(previous_table, "xml_missing")) season_table <- previous_table
    }
  }
  discovery_path <- file.path(root, "lancaster_discoveries.xml")
  performing_path <- file.path(root, "lancaster_performing_arts.xml")
  discovery_tmp <- tempfile(tmpdir = root)
  performing_tmp <- tempfile(tmpdir = root)
  on.exit(unlink(c(discovery_tmp, performing_tmp)), add = TRUE)
  write_discovery_rss(built$events[!performing], discovery_tmp, root, now = now)
  write_discovery_rss(built$events[performing & !covered], performing_tmp, root,
    performing = TRUE, season_table = season_table, now = now)
  if (!file.rename(performing_tmp, performing_path)) stop("Cannot replace Performing Arts RSS")
  if (!file.rename(discovery_tmp, discovery_path)) stop("Cannot replace Discoveries RSS")
  write.csv(built$audit,file.path(root,"discovery-review.csv"),row.names=FALSE,na="")
  # Retain identity history for a year, including temporarily missing listings.
  cache<-old;for(id in names(built$events))cache[[id]]<-built$events[[id]]
  cache<-Filter(function(e)e$end>=publication_time(as.character(today-365L)),cache)
  atomic_json(list(version=1L,last_checked=now,items=cache),path)
  message("Discoveries: ",length(records)," source records → ",length(built$events)," filtered listings")
  failed<-health$source[health$status!="ok"]
  if(length(failed))stop("Feed published with source failures (see source-health.csv): ",paste(failed,collapse=", "))
  invisible(built)
}
