#' AISStream.io websocket connector
#'
#' Streams live AIS messages for a bounding box and writes them to the local
#' store. The service is beta and drops connections; the client here assumes
#' that and reconnects with exponential backoff rather than dying.
#'
#' @source <https://aisstream.io/documentation> and `DATA_SOURCES.md` section 1.
#' @name ingest_ais
NULL

ais_endpoint <- function() "wss://stream.aisstream.io/v0/stream"

# ---- AIS sentinel values -----------------------------------------------------
#
# AIS encodes "not available" as in-range numbers rather than nulls. Left
# untouched, a heading of 511 degrees or a speed of 102.3 knots sails straight
# into a mean. These are recoded to NA at parse time, once, here.

#' Recode AIS "not available" sentinels to `NA`
#'
#' @param x Numeric vector.
#' @param field One of `"heading"` (511), `"cog"` (360), `"sog"` (102.3),
#'   `"lat"` (91), `"lon"` (181), `"timestamp"` (>= 60), `"rot"` (-128).
#' @return `x`, with sentinel values replaced by `NA`.
#' @export
#' @examples
#' ais_na_sentinel(c(17, 511, 200), "heading")
#' ais_na_sentinel(c(0, 102.3, 12.4), "sog")
ais_na_sentinel <- function(x, field) {
  x <- as.numeric(x)
  sentinel <- switch(field,
    heading = 511,
    cog = 360,
    sog = 102.3,
    lat = 91,
    lon = 181,
    rot = -128,
    timestamp = NULL,
    cli::cli_abort("Unknown AIS field {.val {field}}.")
  )
  if (field == "timestamp") {
    x[!is.na(x) & x >= 60] <- NA_real_
    return(x)
  }
  x[!is.na(x) & x == sentinel] <- NA_real_
  x
}

# ---- message parsers ---------------------------------------------------------
#
# Kept pure and separate from the socket so they can be tested against captured
# messages with no network. Each takes one already-parsed message (a list, from
# jsonlite::fromJSON(simplifyVector = FALSE)) and returns a one-row tibble.

#' Parse an AIS `PositionReport`
#'
#' @param msg A parsed AISStream message, as a list.
#' @param ingested_at POSIXct. Receipt time, for latency diagnostics.
#' @return A one-row tibble in the `ais_positions` schema, or a zero-row tibble
#'   if the message is not a position report.
#' @export
#' @examples
#' msg <- list(
#'   MessageType = "PositionReport",
#'   MetaData = list(MMSI = 366123456, time_utc = "2026-08-13 16:12:00.1 +0000 UTC"),
#'   Message = list(PositionReport = list(
#'     Latitude = 47.6, Longitude = -122.4, Sog = 12.1, Cog = 180,
#'     TrueHeading = 511, NavigationalStatus = 0, UserID = 366123456
#'   ))
#' )
#' parse_position_report(msg)
parse_position_report <- function(msg, ingested_at = Sys.time()) {
  if (!identical(msg$MessageType, "PositionReport")) return(ais_empty_positions())

  p <- msg$Message$PositionReport
  if (is.null(p)) return(ais_empty_positions())

  tibble::tibble(
    mmsi = ais_mmsi(msg$MetaData$MMSI %||% p$UserID),
    time_utc = ais_parse_time(msg$MetaData$time_utc),
    lat = ais_na_sentinel(p$Latitude %||% NA, "lat"),
    lon = ais_na_sentinel(p$Longitude %||% NA, "lon"),
    sog_kn = ais_na_sentinel(p$Sog %||% NA, "sog"),
    cog_deg = ais_na_sentinel(p$Cog %||% NA, "cog"),
    heading_deg = ais_na_sentinel(p$TrueHeading %||% NA, "heading"),
    nav_status = as.integer(p$NavigationalStatus %||% NA),
    msg_type = "PositionReport",
    ingested_at = as.POSIXct(ingested_at, tz = "UTC")
  )
}

#' Parse an AIS `ShipStaticData` message
#'
#' Vessel identity and dimensions. These arrive roughly every six minutes per
#' vessel, far less often than positions, which is why they live in their own
#' slowly-changing table rather than being merged into every position row.
#'
#' Dimensions A/B/C/D are distances in metres from the position-reporting
#' antenna to bow, stern, port, and starboard respectively; length is A + B and
#' beam is C + D.
#'
#' @param msg A parsed AISStream message, as a list.
#' @param ingested_at POSIXct. Receipt time.
#' @return A one-row tibble in the `vessel_static` schema.
#' @export
#' @examples
#' msg <- list(
#'   MessageType = "ShipStaticData",
#'   MetaData = list(MMSI = 366123456, time_utc = "2026-08-13 16:12:00.1 +0000 UTC"),
#'   Message = list(ShipStaticData = list(
#'     Name = "WENATCHEE@@@@@@@@@@@", CallSign = "WDD1234@", ImoNumber = 9086801,
#'     Type = 60, MaximumStaticDraught = 5.2, Destination = "SEATTLE@@@@@@@@@@@@",
#'     Dimension = list(A = 60, B = 60, C = 12, D = 12)
#'   ))
#' )
#' parse_ship_static(msg)
parse_ship_static <- function(msg, ingested_at = Sys.time()) {
  if (!identical(msg$MessageType, "ShipStaticData")) return(ais_empty_static())

  s <- msg$Message$ShipStaticData
  if (is.null(s)) return(ais_empty_static())

  dim <- s$Dimension %||% list()

  tibble::tibble(
    mmsi = ais_mmsi(msg$MetaData$MMSI %||% s$UserID),
    time_utc = ais_parse_time(msg$MetaData$time_utc),
    ship_name = ais_clean_text(s$Name),
    call_sign = ais_clean_text(s$CallSign),
    imo = ais_imo(s$ImoNumber),
    ship_type = as.integer(s$Type %||% NA),
    length_m = ais_sum_dim(dim$A, dim$B),
    beam_m = ais_sum_dim(dim$C, dim$D),
    draught_m = ais_zero_to_na(s$MaximumStaticDraught),
    destination = ais_clean_text(s$Destination),
    ingested_at = as.POSIXct(ingested_at, tz = "UTC")
  )
}

# ---- small helpers -----------------------------------------------------------

# MMSI stays character throughout: leading zeros are meaningful, and the values
# exceed what an R integer holds.
ais_mmsi <- function(x) {
  if (is.null(x) || is.na(x)) return(NA_character_)
  formatC(as.numeric(x), format = "d", width = 9, flag = "0")
}

ais_imo <- function(x) {
  if (is.null(x) || is.na(x) || identical(as.numeric(x), 0)) return(NA_character_)
  as.character(x)
}

# AIS pads six-bit text with "@" to a fixed width, and operators pad further
# with spaces. Both are noise.
ais_clean_text <- function(x) {
  if (is.null(x)) return(NA_character_)
  out <- trimws(gsub("@+$", "", as.character(x)))
  if (!nzchar(out)) NA_character_ else out
}

# AISStream reports times like "2022-12-29 18:22:32.318353 +0000 UTC".
ais_parse_time <- function(x) {
  if (is.null(x) || is.na(x)) return(as.POSIXct(NA, tz = "UTC"))
  cleaned <- sub(" \\+0000 UTC$", "", as.character(x))
  cleaned <- sub("\\.[0-9]+$", "", cleaned)
  as.POSIXct(cleaned, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
}

# Dimension fields are 0 when unknown, so a zero-length ship is a missing
# ship, not a point.
ais_sum_dim <- function(a, b) {
  a <- ais_zero_to_na(a)
  b <- ais_zero_to_na(b)
  if (is.na(a) && is.na(b)) return(NA_real_)
  sum(c(a, b), na.rm = TRUE)
}

ais_zero_to_na <- function(x) {
  if (is.null(x)) return(NA_real_)
  x <- suppressWarnings(as.numeric(x))
  if (is.na(x) || x == 0) NA_real_ else x
}

ais_empty_positions <- function() {
  tibble::tibble(
    mmsi = character(), time_utc = as.POSIXct(character(), tz = "UTC"),
    lat = numeric(), lon = numeric(), sog_kn = numeric(), cog_deg = numeric(),
    heading_deg = numeric(), nav_status = integer(), msg_type = character(),
    ingested_at = as.POSIXct(character(), tz = "UTC")
  )
}

ais_empty_static <- function() {
  tibble::tibble(
    mmsi = character(), time_utc = as.POSIXct(character(), tz = "UTC"),
    ship_name = character(), call_sign = character(), imo = character(),
    ship_type = integer(), length_m = numeric(), beam_m = numeric(),
    draught_m = numeric(), destination = character(),
    ingested_at = as.POSIXct(character(), tz = "UTC")
  )
}

# ---- subscription ------------------------------------------------------------

#' Build an AISStream subscription message
#'
#' @param api_key Character. Your AISStream API key.
#' @param bbox Numeric, `c(lat_min, lat_max, lon_min, lon_max)`. Defaults to
#'   the Puget Sound working extent.
#' @param message_types Character vector of AIS message types to receive.
#' @param mmsi Optional character vector of MMSIs to restrict to. AISStream
#'   accepts at most 50.
#' @return A JSON string, ready to send on the socket.
#' @export
#' @examples
#' cat(ais_subscription("DEMO-KEY"))
ais_subscription <- function(api_key,
                             bbox = psound_bbox(),
                             message_types = c("PositionReport", "ShipStaticData"),
                             mmsi = NULL) {
  if (!is.character(api_key) || length(api_key) != 1L || !nzchar(api_key)) {
    cli::cli_abort(c(
      "{.arg api_key} must be a single non-empty string.",
      "i" = "Get one at {.url https://aisstream.io/} and put it in {.file .Renviron} as {.envvar AISSTREAM_API_KEY}.",
      "i" = "Never commit the key - {.file .Renviron} is gitignored for this reason."
    ))
  }
  if (!is.null(mmsi) && length(mmsi) > 50L) {
    cli::cli_abort(c(
      "AISStream accepts at most 50 MMSI filters.",
      "x" = "You supplied {length(mmsi)}.",
      "i" = "Filter the rest after ingestion instead."
    ))
  }

  payload <- list(
    APIKey = jsonlite::unbox(api_key),
    # [[lat_min, lon_min], [lat_max, lon_max]]
    BoundingBoxes = list(list(
      c(bbox[["lat_min"]], bbox[["lon_min"]]),
      c(bbox[["lat_max"]], bbox[["lon_max"]])
    ))
  )
  # FilterMessageTypes is optional. Omitting it entirely means "send everything",
  # which is different from sending an empty array.
  if (!is.null(message_types)) payload$FilterMessageTypes <- message_types
  if (!is.null(mmsi)) payload$FiltersShipMMSI <- as.character(mmsi)

  jsonlite::toJSON(payload, auto_unbox = FALSE, digits = 8)
}


#' A whole-world bounding box
#'
#' For diagnostics only. A worldwide subscription delivers 300+ messages per
#' second, which is the point: if a worldwide box returns nothing, the problem
#' is the key or the connection, not your geography.
#'
#' @return A named numeric vector in the same form as [psound_bbox()].
#' @export
#' @examples
#' ais_bbox_world()
ais_bbox_world <- function() {
  c(lat_min = -90, lat_max = 90, lon_min = -180, lon_max = 180)
}

# ---- the stream --------------------------------------------------------------

#' Stream live AIS into the local store
#'
#' Opens a websocket, subscribes, and buffers incoming messages, flushing to the
#' store every `flush_every` seconds. Runs until `duration` elapses or the
#' session is interrupted. Designed to be run unattended from cron, `launchd`,
#' or `systemd`.
#'
#' Disconnects are expected — AISStream is beta and offers no SLA — so the loop
#' reconnects with exponential backoff and logs each attempt. A run that
#' reconnects is a normal run, not a failed one.
#'
#' @param api_key Character. Defaults to the `AISSTREAM_API_KEY` environment
#'   variable.
#' @param bbox Numeric bounding box. Defaults to [psound_bbox()].
#' @param duration Numeric. Seconds to run. `Inf` runs until interrupted.
#' @param flush_every Numeric. Seconds between writes to the store.
#' @param root Character. Store root. See [store_root()].
#' @param max_backoff Numeric. Cap on reconnect delay, in seconds.
#' @param quiet Logical. Suppress progress logging.
#'
#' @return Invisibly, a tibble logging each connection attempt: `attempt`,
#'   `opened_at`, `closed_at`, `messages`, `reason`.
#'
#' @source <https://aisstream.io/documentation>
#' @export
#' @examples
#' \dontrun{
#' # Ten minutes of Puget Sound traffic
#' stream_ais(duration = 600)
#'
#' # Unattended, until killed
#' stream_ais(duration = Inf, flush_every = 60)
#' }
stream_ais <- function(api_key = Sys.getenv("AISSTREAM_API_KEY"),
                       bbox = psound_bbox(),
                       duration = 600,
                       flush_every = 30,
                       root = store_root(),
                       max_backoff = 300,
                       quiet = FALSE) {
  # Both are needed: websocket opens the connection, later drives the event
  # loop that delivers messages to the callbacks.
  rlang::check_installed(c("websocket", "later"), "to stream AIS.")

  if (!nzchar(api_key)) {
    cli::cli_abort(c(
      "No AISStream API key.",
      "i" = "Add {.code AISSTREAM_API_KEY=...} to {.file .Renviron} and restart R."
    ))
  }

  deadline <- Sys.time() + duration
  subscription <- ais_subscription(api_key, bbox)

  positions <- list()
  statics <- list()
  log <- list()
  attempt <- 0L
  n_msgs <- 0L
  last_flush <- Sys.time()

  flush <- function() {
    if (length(positions) > 0) {
      store_append(do.call(rbind, positions), "ais_positions", root, quiet = quiet)
      positions <<- list()
    }
    if (length(statics) > 0) {
      store_append(do.call(rbind, statics), "vessel_static", root, quiet = quiet)
      statics <<- list()
    }
    last_flush <<- Sys.time()
  }

  while (Sys.time() < deadline) {
    attempt <- attempt + 1L
    opened_at <- Sys.time()
    reason <- NA_character_

    ws <- websocket::WebSocket$new(ais_endpoint(), autoConnect = FALSE)

    ws$onOpen(function(event) {
      # AISStream closes the socket if no subscription arrives within 3 seconds.
      ws$send(subscription)
      if (!quiet) cli::cli_inform("Connected (attempt {attempt}); subscribed.")
    })

    ws$onMessage(function(event) {
      msg <- tryCatch(
        jsonlite::fromJSON(event$data, simplifyVector = FALSE),
        error = function(e) NULL
      )
      if (is.null(msg)) return(invisible(NULL))

      now <- Sys.time()
      n_msgs <<- n_msgs + 1L

      if (identical(msg$MessageType, "PositionReport")) {
        positions[[length(positions) + 1L]] <<- parse_position_report(msg, now)
      } else if (identical(msg$MessageType, "ShipStaticData")) {
        statics[[length(statics) + 1L]] <<- parse_ship_static(msg, now)
      }
    })

    ws$onError(function(event) {
      reason <<- paste("error:", event$message)
    })

    ws$onClose(function(event) {
      reason <<- reason %||% paste0("closed (", event$code, ")")
    })

    ws$connect()

    # Service the socket, flushing on schedule, until it closes or time is up.
    repeat {
      later::run_now(0.2)
      if (ws$readyState() > 1L) break
      if (Sys.time() >= deadline) {
        ws$close()
        reason <- "duration reached"
        break
      }
      if (as.numeric(difftime(Sys.time(), last_flush, units = "secs")) >= flush_every) {
        flush()
      }
    }

    flush()

    log[[attempt]] <- tibble::tibble(
      attempt = attempt, opened_at = opened_at, closed_at = Sys.time(),
      messages = n_msgs, reason = reason %||% NA_character_
    )

    if (Sys.time() >= deadline) break

    backoff <- min(2^attempt, max_backoff)
    if (!quiet) {
      cli::cli_inform(
        "Disconnected ({reason %||% 'unknown'}). Reconnecting in {backoff}s."
      )
    }
    Sys.sleep(backoff)
  }

  out <- do.call(rbind, log)
  if (!quiet) {
    cli::cli_inform(
      "Stream finished: {n_msgs} message{?s} over {nrow(out)} connection{?s}."
    )
  }
  invisible(tibble::as_tibble(out))
}

#' Diagnose an AIS stream connection
#'
#' Connects, subscribes, and reports exactly what comes back — without parsing,
#' filtering, or storing anything. Use this when `stream_ais()` runs cleanly but
#' nothing lands in the store, which can mean any of four quite different
#' things:
#'
#' 1. **The socket never opened.** Network, TLS, or the endpoint is down.
#' 2. **It opened but nothing arrived.** Usually a rejected API key or a
#'    bounding box covering empty water. AISStream does not always say so.
#' 3. **Messages arrived but none were position reports.** A filter problem.
#' 4. **Position reports arrived but parsing produced nothing.** A parser
#'    problem — the message shape changed.
#'
#' The printed output distinguishes all four.
#'
#' @param api_key Character. Defaults to `AISSTREAM_API_KEY`.
#' @param bbox Numeric bounding box. Defaults to [psound_bbox()].
#' @param duration Numeric. Seconds to listen. Default 45.
#' @param show_first Integer. How many raw messages to print verbatim.
#'
#' @return Invisibly, a list with `opened`, `n_raw`, `types` (a table of
#'   `MessageType`), `first` (the raw messages printed), and `parsed` (the
#'   result of running the first position report through the parser).
#' @export
#' @examples
#' \dontrun{
#' ais_diagnose()
#' }
ais_diagnose <- function(api_key = Sys.getenv("AISSTREAM_API_KEY"),
                         bbox = psound_bbox(),
                         message_types = c("PositionReport", "ShipStaticData"),
                         duration = 45,
                         show_first = 2) {
  rlang::check_installed(c("websocket", "later"), "to diagnose the AIS stream.")

  if (!nzchar(api_key)) {
    cli::cli_abort("No AISSTREAM_API_KEY set.")
  }

  # A key with stray whitespace or quotes is transmitted verbatim and rejected
  # silently by the server, which looks exactly like an inactive key. Check the
  # client side first so it can be ruled out.
  raw_key <- api_key
  trimmed <- trimws(gsub("^[\"']|[\"']$", "", raw_key))
  cat("Key: ", nchar(raw_key), " characters", sep = "")
  if (!identical(trimmed, raw_key)) {
    cat(" - PROBLEM: has surrounding whitespace or quotes\n")
    cli::cli_warn(c(
      "The key has {nchar(raw_key) - nchar(trimmed)} stray character{?s}.",
      "i" = "In {.file .Renviron}, write {.code AISSTREAM_API_KEY=abc123} with no \\
             quotes, no spaces around {.code =}, and a newline at the end of the file.",
      "i" = "Using the trimmed key for this run."
    ))
    api_key <- trimmed
  } else if (grepl("\\s", raw_key)) {
    cat(" - PROBLEM: contains internal whitespace\n")
  } else {
    cat(" - looks clean\n")
  }

  # message_types = NULL omits FilterMessageTypes entirely, so the server sends
  # every AIS message type. Useful for telling "my filter is wrong" apart from
  # "nothing is arriving at all".
  sub <- ais_subscription(api_key, bbox, message_types = message_types)
  # cli treats {} as glue expressions, and this string is JSON, which is all
  # braces. cat() it instead - anything containing user or API data should not
  # be passed to cli as a template.
  cli::cli_inform("Endpoint: {ais_endpoint()}")
  cli::cli_inform("Subscription (key redacted):")
  cat("  ", gsub(api_key, "<KEY>", sub, fixed = TRUE), "\n", sep = "")

  raw <- list()
  opened <- FALSE
  closed_reason <- NA_character_

  ws <- websocket::WebSocket$new(ais_endpoint(), autoConnect = FALSE)
  ws$onOpen(function(event) {
    opened <<- TRUE
    ws$send(sub)
    # readyState 1 = OPEN. If the send had failed the socket would not still be
    # open here, which rules out "the subscription never left the client".
    cat("Socket open; subscription sent. readyState = ", ws$readyState(), "\n",
        sep = "")
  })
  ws$onMessage(function(event) {
    raw[[length(raw) + 1L]] <<- event$data
  })
  ws$onError(function(event) {
    closed_reason <<- paste("error:", event$message)
    cat("Socket error: ", event$message, "\n", sep = "")
  })
  ws$onClose(function(event) {
    closed_reason <<- paste0("closed (", event$code, "): ", event$reason)
    # Server-supplied text, so cat() rather than a cli template.
    cat("Socket closed: code ", event$code, " ", event$reason, "\n", sep = "")
  })

  ws$connect()

  deadline <- Sys.time() + duration
  while (Sys.time() < deadline && ws$readyState() <= 1L) {
    later::run_now(0.2)
  }
  if (ws$readyState() <= 1L) ws$close()
  later::run_now(0.5)

  n_raw <- length(raw)
  cli::cli_inform(c(
    "v" = "Listened {duration}s.",
    "*" = "Socket opened: {opened}",
    "*" = "Raw messages received: {n_raw}",
    "*" = "Close reason: see above"
  ))
  cat("  close reason: ", closed_reason %||% "still open", "\n", sep = "")

  if (n_raw == 0L) {
    held_open <- is.na(closed_reason) || !grepl("closed", closed_reason)
    cli::cli_inform(c(
      "!" = "Nothing arrived.",
      "i" = if (held_open) {
        "The server held the connection open for the full {duration}s. It closes \\
         unsubscribed sockets after 3 seconds, so your subscription was received \\
         and accepted - the problem is not the JSON."
      } else {
        "The server closed the connection early, which usually means the \\
         subscription was rejected."
      },
      "i" = "Next, isolate it. A worldwide box with no filter should deliver \\
             hundreds of messages a second:",
      " " = "ais_diagnose(bbox = ais_bbox_world(), message_types = NULL, duration = 20)",
      "*" = "Traffic worldwide but not in Puget Sound: the bounding box.",
      "*" = "Nothing worldwide either: the API key. Check it is active at \\
             {.url https://aisstream.io/apikeys} - a key that exists but has not \\
             been activated behaves exactly like this."
    ))
    return(invisible(list(opened = opened, n_raw = 0L, types = NULL,
                          first = NULL, parsed = NULL,
                          closed_reason = closed_reason)))
  }

  parsed_msgs <- lapply(raw, function(x) {
    tryCatch(jsonlite::fromJSON(x, simplifyVector = FALSE),
             error = function(e) NULL)
  })
  types <- table(vapply(
    parsed_msgs,
    function(m) if (is.null(m$MessageType)) "<unparseable>" else m$MessageType,
    character(1)
  ))

  cli::cli_inform("Message types received:")
  print(types)

  n_show <- min(show_first, n_raw)
  cli::cli_inform("First {n_show} raw message{?s}:")
  for (i in seq_len(n_show)) cat(raw[[i]], "\n\n")

  pos <- Filter(function(m) identical(m$MessageType, "PositionReport"), parsed_msgs)
  parsed <- NULL
  if (length(pos) > 0) {
    parsed <- parse_position_report(pos[[1]])
    cli::cli_inform("First position report, parsed:")
    print(parsed)
    if (nrow(parsed) == 0L) {
      cli::cli_warn("Parser returned zero rows for a valid position report - parser bug.")
    }
  } else {
    cli::cli_warn(c(
      "No PositionReport messages in {n_raw} message{?s}.",
      "i" = "Check FilterMessageTypes in the subscription above."
    ))
  }

  invisible(list(opened = opened, n_raw = n_raw, types = types,
                 first = raw[seq_len(n_show)], parsed = parsed,
                 closed_reason = closed_reason))
}
