### Automatic jump-data updater (runs headless, e.g. on GitHub Actions) ###
### Pulls recent activities from Catapult and saves any NEW jumps to Supabase.
### Safe to run as often as you like: the unique constraint on the jumps table
### means a jump already stored is never duplicated.
###
### Needs these environment variables (set as GitHub Actions secrets):
###   CATAPULT_TOKEN, SUPABASE_HOST, SUPABASE_PORT, SUPABASE_DB,
###   SUPABASE_USER, SUPABASE_PASSWORD
### Optional: LOOKBACK_DAYS (default 7) - how far back to re-check each run
###   (negative = player load only).
### Optional, for history backfills:
###   FROM_DATE / TO_DATE (YYYY-MM-DD, TO_DATE inclusive) - an exact window instead of LOOKBACK_DAYS.
###   ATHLETE_NAME - only fetch this athlete (e.g. "Thomas Hodges"); nothing is deleted in this mode.
###   RUN_MODE - "full" (default: every jump + per-session summary + player load) or
###              "summary" (per-session summary + player load only - keeps the database small).

library(httr)
library(jsonlite)
library(dplyr)
library(tidyr)
library(DBI)
library(RPostgres)

BASE_URL <- "https://connect-au.catapultsports.com/api/v6"
# Sessions are dated, and days/weeks are cut, in Adelaide time (not UTC) so an
# early-morning session lands on the right day, and Monday starts the week locally.
LOCAL_TZ <- "Australia/Adelaide"
today_local <- function() as.Date(format(Sys.time(), "%Y-%m-%d", tz = LOCAL_TZ))
to_local_date <- function(epoch_seconds) as.Date(format(as.POSIXct(epoch_seconds, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%d", tz = LOCAL_TZ))

DB_COLUMNS <- c("activity_id", "activity_name", "athlete_id", "athlete_name",
                "start_time", "end_time", "jump_attribute", "basketball_load", "period_name", "ima_height")

get_db_con <- function() {
  DBI::dbConnect(
    RPostgres::Postgres(),
    host = Sys.getenv("SUPABASE_HOST"),
    port = as.integer(Sys.getenv("SUPABASE_PORT", "5432")),
    dbname = Sys.getenv("SUPABASE_DB", "postgres"),
    user = Sys.getenv("SUPABASE_USER", "postgres"),
    password = Sys.getenv("SUPABASE_PASSWORD")
  )
}

# Reads everything already stored - this is what makes opening the app not
# require an API call. Returns NULL (not an error) if the DB isn't reachable
# or isn't configured yet, so the rest of the app can degrade gracefully.
load_stored_data <- function() {
  if (!nzchar(Sys.getenv("SUPABASE_HOST"))) return(NULL)
  con <- tryCatch(get_db_con(), error = function(e) NULL)
  if (is.null(con)) return(NULL)
  on.exit(DBI::dbDisconnect(con))
  d <- tryCatch(DBI::dbGetQuery(con, "SELECT * FROM jumps"), error = function(e) NULL)
  if (is.null(d) || nrow(d) == 0) return(NULL)
  d$start_time <- as.numeric(d$start_time)
  d$end_time <- as.numeric(d$end_time)
  as_tibble(d)
}

# Syncs the store with what Catapult currently has for a date window:
#  1. adds new jumps and refreshes jumps already stored (names, coding, values);
#  2. removes stored jumps Catapult no longer has - athletes taken out of an
#     activity, jumps that were re-processed, and activities that were deleted
#     or replaced (e.g. an auto-named "Activity 2026..." copy left behind when a
#     session is renamed/recreated in OpenField).
# Safeguards: an activity where ANY Catapult call failed is skipped entirely
# (never deleted from, never overwritten) and retried next time; and if a
# cleanup would remove more than half the rows in the window it is NOT done
# and a note is returned instead. All writes happen in one transaction.
KEY_COLUMNS <- c("activity_id", "athlete_id", "start_time", "end_time")

sync_jumps <- function(d, start_date, end_date, cleanup = TRUE) {
  res <- list(upserted = 0, removed_stale = 0, removed_orphan = 0, detail = "",
              failed = length(attr(d, "failed_ids")), skipped_cleanup = FALSE, note = "")
  has_rows <- !is.null(d) && nrow(d) > 0
  complete_ids <- attr(d, "complete_ids")
  all_ids <- attr(d, "all_listed_ids")
  if (!has_rows && is.null(complete_ids) && is.null(all_ids)) return(res)

  if (has_rows) {
    for (col in setdiff(DB_COLUMNS, colnames(d))) d[[col]] <- NA
    d <- d[, DB_COLUMNS, drop = FALSE]
    d$ima_height <- suppressWarnings(as.numeric(d$ima_height))   # all-blank would otherwise be stored as true/false
    # start/end times are stored as whole seconds (bigint), so round them here the
    # same way - otherwise fractional times never match the stored copy and every
    # stored row would look "missing from Catapult".
    d$start_time <- round(as.numeric(d$start_time))
    d$end_time <- round(as.numeric(d$end_time))
    d <- d[!duplicated(d[, KEY_COLUMNS, drop = FALSE]), , drop = FALSE]
  }

  con <- get_db_con()
  on.exit(DBI::dbDisconnect(con))
  qlist <- function(ids) paste(DBI::dbQuoteLiteral(con, as.character(ids)), collapse = ", ")
  num <- function(x) format(x, scientific = FALSE)
  s_epoch <- num(as.numeric(as.POSIXct(format(as.Date(start_date)), tz = LOCAL_TZ)))
  e_epoch <- num(as.numeric(as.POSIXct(format(as.Date(end_date)), tz = LOCAL_TZ)) + 86400)

  DBI::dbExecute(con, "ALTER TABLE jumps ADD COLUMN IF NOT EXISTS ima_height double precision")
  if (has_rows) DBI::dbWriteTable(con, "jumps_staging", d, temporary = TRUE, overwrite = TRUE)

  # Rows inside activities Catapult returned in full, that Catapult no longer has.
  where_stale <- NULL
  if (length(complete_ids) > 0) {
    where_stale <- paste0("activity_id IN (", qlist(complete_ids), ")")
    if (has_rows) {
      where_stale <- paste0(where_stale, " AND NOT EXISTS (SELECT 1 FROM jumps_staging s WHERE ",
        "s.activity_id = jumps.activity_id AND s.athlete_id = jumps.athlete_id AND ",
        "s.start_time = jumps.start_time AND s.end_time = jumps.end_time)")
    }
  }
  # Stored activities in this window that no longer exist in Catapult at all.
  where_orphan <- NULL
  if (length(all_ids) > 0) {
    where_orphan <- paste0(
      "activity_id IN (SELECT activity_id FROM jumps GROUP BY activity_id HAVING min(start_time) >= ",
      s_epoch, " AND min(start_time) < ", e_epoch, ") AND activity_id NOT IN (", qlist(all_ids), ")")
  }

  # cleanup = FALSE (e.g. a single-athlete pull) means add/refresh only - never delete.
  if (!cleanup) { where_stale <- NULL; where_orphan <- NULL }

  # (counts come back from Postgres as 64-bit integers, which break ordinary
  # arithmetic like 0.5 * n - so convert to plain numbers)
  count_where <- function(w) if (is.null(w)) 0 else
    as.numeric(DBI::dbGetQuery(con, paste0("SELECT count(*) AS n FROM jumps WHERE ", w))$n)
  window_rows <- as.numeric(DBI::dbGetQuery(con, paste0(
    "SELECT count(*) AS n FROM jumps WHERE start_time >= ", s_epoch, " AND start_time < ", e_epoch))$n)
  # Which sessions the rows to remove belong to, so the result can say what changed.
  describe_where <- function(w) {
    if (is.null(w)) return(character())
    x <- DBI::dbGetQuery(con, paste0(
      "SELECT activity_name, count(*) AS n FROM jumps WHERE ", w,
      " GROUP BY activity_name ORDER BY count(*) DESC LIMIT 8"))
    if (nrow(x) == 0) return(character())
    paste0(x$activity_name, " (", as.numeric(x$n), ")")
  }
  n_stale <- count_where(where_stale)
  n_orphan <- count_where(where_orphan)
  do_cleanup <- TRUE
  if (window_rows > 200 && (n_stale + n_orphan) > 0.5 * window_rows) {
    do_cleanup <- FALSE
    res$skipped_cleanup <- TRUE
    res$note <- paste0("Cleanup skipped: it would have removed ", n_stale + n_orphan, " of ", window_rows,
                       " stored rows in this window, which looks wrong. Nothing was deleted.")
  }

  if (do_cleanup && (n_stale + n_orphan) > 0) {
    res$detail <- paste(unique(c(describe_where(where_stale), describe_where(where_orphan))), collapse = "; ")
  }

  DBI::dbWithTransaction(con, {
    if (has_rows) {
      update_cols <- setdiff(DB_COLUMNS, KEY_COLUMNS)
      DBI::dbExecute(con, paste0(
        "INSERT INTO jumps (", paste(DB_COLUMNS, collapse = ", "), ") ",
        "SELECT ", paste(DB_COLUMNS, collapse = ", "), " FROM jumps_staging ",
        "ON CONFLICT (", paste(KEY_COLUMNS, collapse = ", "), ") DO UPDATE SET ",
        paste0(update_cols, " = EXCLUDED.", update_cols, collapse = ", ")))
      res$upserted <- nrow(d)
    }
    if (do_cleanup && !is.null(where_stale) && n_stale > 0)
      res$removed_stale <- DBI::dbExecute(con, paste0("DELETE FROM jumps WHERE ", where_stale))
    if (do_cleanup && !is.null(where_orphan) && n_orphan > 0)
      res$removed_orphan <- DBI::dbExecute(con, paste0("DELETE FROM jumps WHERE ", where_orphan))
  })
  res
}

# ---------- Player load (Catapult /stats) ----------
# Player load is a session-level figure (about 250-400 per athlete per session),
# not something stored per jump, so it comes from Catapult's /stats endpoint:
# one row per athlete per activity. It is kept in its own table, activity_load.

catapult_post_json <- function(url, token, body) {
  response <- httr::POST(url,
    httr::add_headers(authorization = paste("Bearer", token)),
    httr::content_type_json(), httr::accept_json(),
    body = jsonlite::toJSON(body, auto_unbox = TRUE), httr::timeout(240))
  if (httr::status_code(response) >= 300) {
    stop(paste0("Request failed (", httr::status_code(response), "): ", url,
                " - ", rawToChar(response$content)))
  }
  jsonlite::fromJSON(rawToChar(response$content))
}

# `act` is a data frame of activities with columns id, name, start_time.
# Returns one row per athlete per activity, with attribute "ok_ids" = the
# activities whose request succeeded (so a failed request never deletes anything).
fetch_activity_loads <- function(token, act, on_progress = function(msg, amount = 0) NULL) {
  empty <- data.frame(activity_id = character(), athlete_id = character(), activity_name = character(),
                      athlete_name = character(), start_time = numeric(), total_player_load = numeric(),
                      total_duration = numeric(), stringsAsFactors = FALSE)
  ids <- as.character(act$id)
  if (length(ids) == 0) { attr(empty, "ok_ids") <- character(); return(empty) }
  chunks <- split(ids, ceiling(seq_along(ids) / 20))
  parts <- list()
  ok_ids <- character()
  first_shape_logged <- FALSE
  for (k in seq_along(chunks)) {
    ch <- chunks[[k]]
    on_progress(paste0("Player load ", k, "/", length(chunks)), k / length(chunks))
    stats_req <- function(params) catapult_post_json(paste0(BASE_URL, "/stats"), token,
        list(filters = list(list(name = "activity_id", comparison = "=", values = as.list(ch))),
             parameters = as.list(params),
             group_by = list("athlete", "activity")))
    # Player load plus duration (seconds). If Catapult rejects the duration
    # parameter, fall back to player load alone so loads are never lost.
    res <- tryCatch(stats_req(c("total_player_load", "total_duration")),
      error = function(e) {
        message("  Load + duration request failed (", conditionMessage(e), "); retrying with player load only")
        tryCatch(stats_req("total_player_load"),
          error = function(e2) { message("  Player load request failed: ", conditionMessage(e2)); NULL })
      })
    if (is.null(res)) next
    if (is.list(res) && !is.data.frame(res) && !is.null(res$data)) res <- res$data
    if (length(res) == 0) { ok_ids <- c(ok_ids, ch); next }
    res <- tryCatch(as.data.frame(res), error = function(e) NULL)
    if (is.null(res) || !all(c("athlete_id", "activity_id", "total_player_load") %in% names(res))) {
      message("  Player load response not in the expected shape. Columns: ",
              paste(names(res), collapse = ", "))
      next
    }
    if (!first_shape_logged) {
      message("  Player load columns: ", paste(names(res), collapse = ", "), " (", nrow(res), " rows in first request)")
      first_shape_logged <- TRUE
    }
    df <- data.frame(
      activity_id = as.character(res$activity_id),
      athlete_id = as.character(res$athlete_id),
      athlete_name = if ("athlete_name" %in% names(res)) as.character(res$athlete_name) else NA_character_,
      total_player_load = suppressWarnings(as.numeric(res$total_player_load)),
      total_duration = if ("total_duration" %in% names(res)) suppressWarnings(as.numeric(res$total_duration)) else NA_real_,
      stringsAsFactors = FALSE)
    df <- df[!is.na(df$athlete_id) & !is.na(df$total_player_load), , drop = FALSE]
    m <- match(df$activity_id, as.character(act$id))
    df$activity_name <- as.character(act$name)[m]
    df$start_time <- round(as.numeric(act$start_time)[m])
    parts[[length(parts) + 1]] <- df
    ok_ids <- c(ok_ids, ch)
  }
  out <- if (length(parts) > 0) do.call(rbind, parts) else empty
  out <- out[, names(empty), drop = FALSE]
  out <- out[!duplicated(out[, c("activity_id", "athlete_id")]), , drop = FALSE]
  attr(out, "ok_ids") <- ok_ids
  out
}

# Stores player load and mirrors Catapult for the window, like sync_jumps does:
# adds/updates rows, and removes rows for athletes taken out of an activity or
# activities that no longer exist. Safeguards: only activities whose request
# succeeded are touched, nothing is deleted if no rows came back at all, and a
# cleanup that would remove over half of the window's rows is skipped.
sync_loads <- function(loads, all_ids, start_date, end_date) {
  res <- list(upserted = 0, removed = 0, note = "")
  ok_ids <- attr(loads, "ok_ids")
  con <- get_db_con()
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, paste0(
    "CREATE TABLE IF NOT EXISTS activity_load (activity_id text NOT NULL, athlete_id text NOT NULL, ",
    "activity_name text, athlete_name text, start_time bigint, total_player_load double precision, ",
    "PRIMARY KEY (activity_id, athlete_id))"))
  DBI::dbExecute(con, "ALTER TABLE activity_load ADD COLUMN IF NOT EXISTS total_duration double precision")
  qlist <- function(ids) paste(DBI::dbQuoteLiteral(con, as.character(ids)), collapse = ", ")
  num <- function(x) format(x, scientific = FALSE)
  s_epoch <- num(as.numeric(as.POSIXct(format(as.Date(start_date)), tz = LOCAL_TZ)))
  e_epoch <- num(as.numeric(as.POSIXct(format(as.Date(end_date)), tz = LOCAL_TZ)) + 86400)
  has_rows <- !is.null(loads) && nrow(loads) > 0
  if (has_rows) DBI::dbWriteTable(con, "loads_staging", as.data.frame(loads), temporary = TRUE, overwrite = TRUE)

  where_stale <- NULL
  if (has_rows && length(ok_ids) > 0) {
    where_stale <- paste0("activity_id IN (", qlist(ok_ids), ") AND NOT EXISTS (SELECT 1 FROM loads_staging s WHERE ",
      "s.activity_id = activity_load.activity_id AND s.athlete_id = activity_load.athlete_id)")
  }
  where_orphan <- NULL
  if (has_rows && length(all_ids) > 0) {
    where_orphan <- paste0("start_time >= ", s_epoch, " AND start_time < ", e_epoch,
                           " AND activity_id NOT IN (", qlist(all_ids), ")")
  }
  count_where <- function(w) if (is.null(w)) 0 else
    as.numeric(DBI::dbGetQuery(con, paste0("SELECT count(*) AS n FROM activity_load WHERE ", w))$n)
  window_rows <- as.numeric(DBI::dbGetQuery(con, paste0(
    "SELECT count(*) AS n FROM activity_load WHERE start_time >= ", s_epoch, " AND start_time < ", e_epoch))$n)
  n_stale <- count_where(where_stale)
  n_orphan <- count_where(where_orphan)
  do_cleanup <- TRUE
  if (window_rows > 50 && (n_stale + n_orphan) > 0.5 * window_rows) {
    do_cleanup <- FALSE
    res$note <- paste0("Player load cleanup skipped: it would have removed ", n_stale + n_orphan, " of ",
                       window_rows, " stored rows in this window, which looks wrong.")
  }
  DBI::dbWithTransaction(con, {
    if (has_rows) {
      DBI::dbExecute(con, paste0(
        "INSERT INTO activity_load (activity_id, athlete_id, activity_name, athlete_name, start_time, total_player_load, total_duration) ",
        "SELECT activity_id, athlete_id, activity_name, athlete_name, start_time, total_player_load, total_duration FROM loads_staging ",
        "ON CONFLICT (activity_id, athlete_id) DO UPDATE SET activity_name = EXCLUDED.activity_name, ",
        "athlete_name = EXCLUDED.athlete_name, start_time = EXCLUDED.start_time, ",
        "total_player_load = EXCLUDED.total_player_load, total_duration = EXCLUDED.total_duration"))
      res$upserted <- nrow(loads)
    }
    if (do_cleanup && !is.null(where_stale) && n_stale > 0)
      res$removed <- res$removed + DBI::dbExecute(con, paste0("DELETE FROM activity_load WHERE ", where_stale))
    if (do_cleanup && !is.null(where_orphan) && n_orphan > 0)
      res$removed <- res$removed + DBI::dbExecute(con, paste0("DELETE FROM activity_load WHERE ", where_orphan))
  })
  res
}

# ---------- Per-session summary (activity_summary) ----------
# One small row per athlete per session: total jumps, high jumps (>= 82, the
# OpenField cut-off, in centiseconds) and the best jump. This is what the
# Longitudinal tab reads, so years of history can be kept without storing every jump.

HIGH_CUT_CS <- 82

summarise_sessions <- function(d, win) {
  empty <- data.frame(activity_id = character(), athlete_id = character(), activity_name = character(),
                      athlete_name = character(), start_time = numeric(), jumps = integer(),
                      high_jumps = integer(), max_cs = numeric(), stringsAsFactors = FALSE)
  if (is.null(d) || nrow(d) == 0 || !"jump_attribute" %in% colnames(d)) return(empty)
  d <- data.frame(activity_id = as.character(d$activity_id), athlete_id = as.character(d$athlete_id),
                  activity_name = as.character(d$activity_name), athlete_name = as.character(d$athlete_name),
                  start_time = round(as.numeric(d$start_time)),
                  end_time = if ("end_time" %in% colnames(d)) round(as.numeric(d$end_time)) else NA_real_,
                  cs = suppressWarnings(as.numeric(d$jump_attribute)), stringsAsFactors = FALSE)
  d <- d[!is.na(d$cs) & d$cs > 0, , drop = FALSE]
  # same de-duplication as the stored jumps, so counts agree with them
  d <- d[!duplicated(d[, c("activity_id", "athlete_id", "start_time", "end_time")]), , drop = FALSE]
  if (nrow(d) == 0) return(empty)
  out <- d %>%
    group_by(activity_id, athlete_id) %>%
    summarise(activity_name = first(activity_name), athlete_name = first(athlete_name),
              ev_start = suppressWarnings(min(start_time, na.rm = TRUE)),
              jumps = n(), high_jumps = sum(cs >= HIGH_CUT_CS), max_cs = max(cs), .groups = "drop")
  m <- match(out$activity_id, as.character(win$id))
  act_start <- if (!is.null(win) && "start_time" %in% colnames(win)) round(as.numeric(win$start_time))[m] else NA_real_
  out$start_time <- ifelse(is.na(act_start), out$ev_start, act_start)
  out <- as.data.frame(out)[, names(empty), drop = FALSE]
  out$jumps <- as.integer(out$jumps); out$high_jumps <- as.integer(out$high_jumps)
  out
}

SUMMARY_TABLE_SQL <- paste0(
  "CREATE TABLE IF NOT EXISTS activity_summary (activity_id text NOT NULL, athlete_id text NOT NULL, ",
  "activity_name text, athlete_name text, start_time bigint, jumps integer, high_jumps integer, ",
  "max_cs double precision, PRIMARY KEY (activity_id, athlete_id))")

# Adds/refreshes summary rows and (unless cleanup = FALSE) mirrors Catapult for the
# window the way sync_jumps does: rows for athletes removed from a session, and for
# sessions that no longer exist, are deleted. Same safeguards: only sessions where
# every Catapult call succeeded are cleaned, and a cleanup that would remove over
# half of the window's rows is skipped.
sync_summary <- function(s, complete_ids, all_ids, start_date, end_date, cleanup = TRUE) {
  res <- list(upserted = 0, removed = 0, note = "")
  con <- get_db_con()
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, SUMMARY_TABLE_SQL)
  qlist <- function(ids) paste(DBI::dbQuoteLiteral(con, as.character(ids)), collapse = ", ")
  num <- function(x) format(x, scientific = FALSE)
  s_epoch <- num(as.numeric(as.POSIXct(format(as.Date(start_date)), tz = LOCAL_TZ)))
  e_epoch <- num(as.numeric(as.POSIXct(format(as.Date(end_date)), tz = LOCAL_TZ)) + 86400)
  has_rows <- !is.null(s) && nrow(s) > 0
  if (has_rows) DBI::dbWriteTable(con, "summary_staging", as.data.frame(s), temporary = TRUE, overwrite = TRUE)

  where_stale <- NULL
  if (cleanup && length(complete_ids) > 0) {
    where_stale <- paste0("activity_id IN (", qlist(complete_ids), ")")
    if (has_rows) {
      where_stale <- paste0(where_stale, " AND NOT EXISTS (SELECT 1 FROM summary_staging s WHERE ",
        "s.activity_id = activity_summary.activity_id AND s.athlete_id = activity_summary.athlete_id)")
    }
  }
  where_orphan <- NULL
  if (cleanup && length(all_ids) > 0) {
    where_orphan <- paste0("start_time >= ", s_epoch, " AND start_time < ", e_epoch,
                           " AND activity_id NOT IN (", qlist(all_ids), ")")
  }
  count_where <- function(w) if (is.null(w)) 0 else
    as.numeric(DBI::dbGetQuery(con, paste0("SELECT count(*) AS n FROM activity_summary WHERE ", w))$n)
  window_rows <- as.numeric(DBI::dbGetQuery(con, paste0(
    "SELECT count(*) AS n FROM activity_summary WHERE start_time >= ", s_epoch, " AND start_time < ", e_epoch))$n)
  n_stale <- count_where(where_stale)
  n_orphan <- count_where(where_orphan)
  do_cleanup <- TRUE
  if (window_rows > 50 && (n_stale + n_orphan) > 0.5 * window_rows) {
    do_cleanup <- FALSE
    res$note <- paste0("Summary cleanup skipped: it would have removed ", n_stale + n_orphan, " of ",
                       window_rows, " stored rows in this window, which looks wrong.")
  }
  DBI::dbWithTransaction(con, {
    if (has_rows) {
      DBI::dbExecute(con, paste0(
        "INSERT INTO activity_summary (activity_id, athlete_id, activity_name, athlete_name, start_time, jumps, high_jumps, max_cs) ",
        "SELECT activity_id, athlete_id, activity_name, athlete_name, start_time, jumps, high_jumps, max_cs FROM summary_staging ",
        "ON CONFLICT (activity_id, athlete_id) DO UPDATE SET activity_name = EXCLUDED.activity_name, ",
        "athlete_name = EXCLUDED.athlete_name, start_time = EXCLUDED.start_time, jumps = EXCLUDED.jumps, ",
        "high_jumps = EXCLUDED.high_jumps, max_cs = EXCLUDED.max_cs"))
      res$upserted <- nrow(s)
    }
    if (do_cleanup && !is.null(where_stale) && n_stale > 0)
      res$removed <- res$removed + DBI::dbExecute(con, paste0("DELETE FROM activity_summary WHERE ", where_stale))
    if (do_cleanup && !is.null(where_orphan) && n_orphan > 0)
      res$removed <- res$removed + DBI::dbExecute(con, paste0("DELETE FROM activity_summary WHERE ", where_orphan))
  })
  res
}

# Catapult doesn't have a dedicated volleyball jump classifier - "basketball" is
# the closest jump-detection model for indoor/court jump sports. Confirm with
# your Catapult rep this is right for your account, or swap in "ima_jump".
JUMP_EVENT_TYPES <- "basketball"
JUMP_TIME_COL <- "jump_attribute"  # raw flight-time field, in centiseconds

# ---------- API helpers ----------

catapult_get <- function(url, token, query = list()) {
  response <- VERB("GET", url, query = query,
                    add_headers("authorization" = paste("Bearer", token)),
                    content_type("application/octet-stream"),
                    accept("application/json"))
  if (httr::status_code(response) >= 300) {
    stop(paste0("Request failed (", httr::status_code(response), "): ", url,
                " - ", rawToChar(response$content)))
  }
  fromJSON(rawToChar(response$content))
}

# nrow() is only well-behaved on a real data.frame - depending on the account,
# Catapult can return a shape jsonlite doesn't auto-simplify into one, and
# nrow() on that can come back NULL/NA instead of a clean 0. This never does.
safe_nrow <- function(x) {
  if (is.null(x)) return(0L)
  if (is.data.frame(x)) return(nrow(x))
  if (is.list(x)) return(length(x))
  length(x)
}

# ---------- IMA jump height ----------
# Catapult's IMA jump events carry a height; the indoor (basketball) events don't. Each indoor
# jump gets the height of the IMA jump whose time window overlaps it - one IMA jump per indoor
# jump, closest first. Indoor jumps with no IMA jump alongside them are left blank.
extract_ima_events <- function(res) {
  if (is.null(res) || is.null(res$data) || length(res$data) == 0) return(NULL)
  x <- tryCatch(as_tibble(res), error = function(e) NULL)
  if (is.null(x)) return(NULL)
  if ("data" %in% colnames(x)) x <- tryCatch(unnest(x, cols = c(`data`)), error = function(e) NULL)
  if (is.null(x)) return(NULL)
  if ("ima_jump" %in% colnames(x)) x <- tryCatch(unnest(x, cols = c(`ima_jump`)), error = function(e) NULL)
  if (is.null(x) || !all(c("start_time", "end_time", "height") %in% colnames(x))) {
    message("  IMA events came back without start_time/end_time/height - heights left blank for this athlete")
    return(NULL)
  }
  x
}

match_ima_height <- function(ev, ima) {
  h <- rep(NA_real_, nrow(ev))
  if (is.null(ima) || nrow(ima) == 0 || nrow(ev) == 0) return(h)
  s <- as.numeric(ev$start_time); e <- as.numeric(ev$end_time)
  is_ <- as.numeric(ima$start_time); ie <- as.numeric(ima$end_time); ih <- suppressWarnings(as.numeric(ima$height))
  cand <- which(outer(s, ie, "<") & outer(e, is_, ">"), arr.ind = TRUE)   # rows = indoor jump, cols = IMA jump
  if (nrow(cand) == 0) return(h)
  dist <- abs((s[cand[, 1]] + e[cand[, 1]]) / 2 - (is_[cand[, 2]] + ie[cand[, 2]]) / 2)
  used_e <- logical(length(s)); used_i <- logical(length(is_))
  for (k in order(dist)) {
    i <- cand[k, 1]; j <- cand[k, 2]
    if (used_e[i] || used_i[j]) next
    h[i] <- ih[j]; used_e[i] <- TRUE; used_i[j] <- TRUE
  }
  h
}

fetch_jump_data <- function(token, start_date, end_date, on_progress = function(msg, amount = 0) NULL,
                            athlete_filter = "", with_ima = TRUE) {
  on_progress("Fetching activity list...", 0.05)
  activities <- catapult_get(paste0(BASE_URL, "/activities"), token)
  if (safe_nrow(activities) == 0) stop("No activities returned - check your token and region.")
  all_listed_ids <- as.character(activities$id)   # every activity Catapult lists, before the date filter

  activities <- activities %>%
    mutate(date = to_local_date(start_time)) %>%
    filter(date >= as.Date(start_date), date <= as.Date(end_date))

  if (safe_nrow(activities) == 0) stop("No activities in that date range.")

  all_data <- tibble()
  n <- nrow(activities)
  complete_ids <- character()   # activities where every Catapult call succeeded
  failed_ids <- character()     # activities where a call failed - left untouched

  for (j in seq_len(n)) {
    activity_id <- activities$id[j]
    activity_name <- activities$name[j]
    on_progress(paste0("Activity ", j, "/", n, ": ", activity_name), 0.05 + 0.9 * (j - 1) / n)
    activity_ok <- TRUE

    athletes <- tryCatch(
      catapult_get(paste0(BASE_URL, "/activities/", activity_id, "/athletes"), token),
      error = function(e) { activity_ok <<- FALSE; NULL }
    )
    if (!is.null(athletes) && !is.data.frame(athletes)) {
      athletes <- tryCatch(as_tibble(athletes), error = function(e) NULL)
    }
    if (safe_nrow(athletes) == 0) {
      if (activity_ok) complete_ids <- c(complete_ids, activity_id) else failed_ids <- c(failed_ids, activity_id)
      next
    }

    athlete_names <- if ("name" %in% colnames(athletes)) {
      as.character(athletes$name)
    } else if (all(c("first_name", "last_name") %in% colnames(athletes))) {
      paste(athletes$first_name, athletes$last_name)
    } else {
      as.character(athletes$id)
    }
    # Single-athlete pull: skip everyone else (and the periods call if they weren't there).
    if (nzchar(athlete_filter)) {
      keep <- tolower(trimws(athlete_names)) == tolower(trimws(athlete_filter))
      athletes <- athletes[keep, , drop = FALSE]
      athlete_names <- athlete_names[keep]
      if (nrow(athletes) == 0) { complete_ids <- c(complete_ids, activity_id); next }
    }

    # Periods (e.g. Set 1/Set 2/Set 3) - fetched once per activity, not per
    # athlete, since they're a property of the activity itself. Each jump
    # event's own start_time is matched against these period time windows
    # further down, rather than needing a separate per-period events call.
    periods <- tryCatch(
      catapult_get(paste0(BASE_URL, "/activities/", activity_id, "/periods"), token),
      error = function(e) { activity_ok <<- FALSE; NULL }
    )
    if (!is.null(periods) && !is.data.frame(periods)) {
      periods <- tryCatch(as_tibble(periods), error = function(e) NULL)
    }
    if (safe_nrow(periods) == 0 || !all(c("name", "start_time", "end_time") %in% colnames(periods))) {
      periods <- NULL
    }

    session_rows <- list()

    for (i in seq_len(nrow(athletes))) {
      athlete_id <- athletes$id[i]
      athlete_name <- athlete_names[i]

      jump_url <- paste0(BASE_URL, "/activities/", activity_id, "/athletes/", athlete_id, "/events")
      player_data <- tryCatch(
        catapult_get(jump_url, token, query = list(event_types = JUMP_EVENT_TYPES)),
        error = function(e) { activity_ok <<- FALSE; NULL }
      )

      if (!is.null(player_data) && !is.null(player_data$data) && length(player_data$data) > 0) {
        player_data <- as_tibble(player_data)
        player_data <- player_data %>% mutate(
          activity_id = activity_id, activity_name = activity_name,
          athlete_id = athlete_id, athlete_name = athlete_name
        )
        player_data <- player_data %>% select(activity_name, activity_id, athlete_name, athlete_id, everything())

        if ("data" %in% colnames(player_data)) player_data <- player_data %>% unnest(cols = c(`data`))
        if ("basketball" %in% colnames(player_data)) player_data <- player_data %>% unnest(cols = c(`basketball`))
        if ("jump_attribute" %in% colnames(player_data)) player_data <- player_data %>% filter(jump_attribute > 0)

        # IMA jump height for each indoor jump (see match_ima_height). A failed IMA request
        # skips the activity, like any other failed call, so it is retried next time.
        if (isTRUE(with_ima)) {
          ima <- tryCatch(
            catapult_get(jump_url, token, query = list(event_types = "ima_jump")),
            error = function(e) { activity_ok <<- FALSE; NULL }
          )
          player_data$ima_height <- match_ima_height(player_data, extract_ima_events(ima))
        }

        player_data$period_name <- if (!is.null(periods) && "start_time" %in% colnames(player_data)) {
          vapply(player_data$start_time, function(t) {
            idx <- which(t >= periods$start_time & t <= periods$end_time)
            if (length(idx) == 0) NA_character_ else periods$name[idx[1]]
          }, character(1))
        } else {
          NA_character_
        }

        session_rows[[length(session_rows) + 1]] <- player_data
      }
    }

    if (activity_ok) {
      complete_ids <- c(complete_ids, activity_id)
      if (length(session_rows) > 0) all_data <- bind_rows(all_data, bind_rows(session_rows))
    } else {
      failed_ids <- c(failed_ids, activity_id)   # don't use partial data from this activity
    }
  }

  on_progress("Done", 1)
  attr(all_data, "all_listed_ids") <- all_listed_ids
  attr(all_data, "complete_ids") <- complete_ids
  attr(all_data, "failed_ids") <- failed_ids
  attr(all_data, "window_activities") <- as.data.frame(activities[, intersect(c("id", "name", "start_time"), colnames(activities)), drop = FALSE])
  all_data
}

# ---------- main ----------

token <- Sys.getenv("CATAPULT_TOKEN")
if (!nzchar(token)) stop("CATAPULT_TOKEN is not set.")
if (!nzchar(Sys.getenv("SUPABASE_HOST"))) stop("SUPABASE_HOST is not set.")

lookback_raw <- suppressWarnings(as.integer(Sys.getenv("LOOKBACK_DAYS", "7")))
if (is.na(lookback_raw)) lookback_raw <- 7L
from_env <- trimws(Sys.getenv("FROM_DATE", ""))
to_env <- trimws(Sys.getenv("TO_DATE", ""))
athlete_filter <- trimws(Sys.getenv("ATHLETE_NAME", ""))
run_mode <- tolower(trimws(Sys.getenv("RUN_MODE", "full")))
if (!run_mode %in% c("full", "summary", "athletes")) stop("RUN_MODE must be 'full', 'summary' or 'athletes', not '", run_mode, "'.")

# Diagnostic: list what Catapult's athlete records contain (does it hold date of
# birth?). Prints field names and how many athletes have each field filled in -
# never names or dates - then stops. Nothing is read from or written to the database.
if (run_mode == "athletes") {
  a <- catapult_get(paste0(BASE_URL, "/athletes"), token)
  if (!is.data.frame(a)) a <- tryCatch(as.data.frame(a), error = function(e) NULL)
  if (is.null(a) || nrow(a) == 0) stop("No athletes returned.")
  message("Athlete records: ", nrow(a), ". Fields available: ", paste(colnames(a), collapse = ", "))
  filled <- vapply(colnames(a), function(cn) {
    x <- a[[cn]]
    if (is.list(x)) sum(lengths(x) > 0) else sum(!is.na(x) & nzchar(as.character(x)))
  }, numeric(1))
  message("Filled in (count of athletes with a value):")
  for (cn in colnames(a)) message("  ", cn, ": ", filled[[cn]], " of ", nrow(a))
  dob_cols <- grep("birth|dob|age", colnames(a), ignore.case = TRUE, value = TRUE)
  if (length(dob_cols) == 0) {
    message("RESULT: no date-of-birth style field in Catapult's athlete records.")
  } else {
    for (cn in dob_cols) {
      v <- as.character(a[[cn]]); v <- v[!is.na(v) & nzchar(v)]
      message("RESULT: field '", cn, "' is filled for ", length(v), " of ", nrow(a), " athletes",
              if (length(v) > 0) paste0(" (example format: ", gsub("[0-9]", "9", v[1]), ")") else "", ".")
    }
  }
  quit(save = "no", status = 0)
}
# Single-athlete pulls only add/refresh - they never delete anything.
cleanup <- !nzchar(athlete_filter)

# A NEGATIVE look-back (e.g. -365) means "player load only": skip the slow jump
# re-pull and just refresh player load for that many days.
loads_only <- lookback_raw < 0 && !nzchar(from_env)
lookback <- abs(lookback_raw)
if (nzchar(from_env)) {
  start_date <- as.Date(from_env)
  if (is.na(start_date)) stop("FROM_DATE must look like 2024-08-01, not '", from_env, "'.")
  end_date <- if (nzchar(to_env)) as.Date(to_env) else today_local() + 1
  if (is.na(end_date)) stop("TO_DATE must look like 2025-07-31, not '", to_env, "'.")
  if (end_date < start_date) stop("TO_DATE is before FROM_DATE.")
} else {
  start_date <- today_local() - lookback
  end_date <- today_local() + 1  # +1 day of slack
}

message("Checking Catapult for activities from ", start_date, " to ", end_date,
        if (loads_only) " (player load only)" else paste0(" (mode: ", run_mode, ")"),
        if (nzchar(athlete_filter)) paste0(" for ", athlete_filter, " only (nothing will be deleted)") else "",
        " ...")

run_loads <- function(win, all_ids) {
  tryCatch({
    if (is.null(win) || nrow(win) == 0) {
      message("No activities in the window for player load.")
    } else {
      message("Fetching player load for ", nrow(win), " activities ...")
      loads <- fetch_activity_loads(token, win, on_progress = function(msg, amount = 0) message("  ", msg))
      message("Player load rows fetched: ", nrow(loads), " (requests ok for ", length(attr(loads, "ok_ids")), " activities)")
      r <- sync_loads(loads, all_ids, start_date, end_date)
      message("Player load stored: ", r$upserted, " rows upserted, ", r$removed, " removed.")
      if (nzchar(r$note)) message(r$note)
    }
  }, error = function(e) message("Player load update failed: ", conditionMessage(e)))
}

if (loads_only) {
  acts <- catapult_get(paste0(BASE_URL, "/activities"), token)
  if (safe_nrow(acts) == 0) stop("No activities returned - check your token and region.")
  win <- acts %>%
    mutate(date = to_local_date(start_time)) %>%
    filter(date >= start_date, date <= end_date)
  run_loads(as.data.frame(win[, c("id", "name", "start_time")]), as.character(acts$id))
} else {
  d <- tryCatch(
    fetch_jump_data(token, start_date, end_date,
                    on_progress = function(msg, amount = 0) message("  ", msg),
                    athlete_filter = athlete_filter,
                    with_ima = (run_mode == "full")),
    error = function(e) {
      if (grepl("No activities in that date range", conditionMessage(e), fixed = TRUE)) {
        message("No activities in that window - nothing to update.")
        return(NULL)
      }
      stop(e)  # any other error should fail the run so it shows up in GitHub
    }
  )

  if (is.null(d)) {
    message("Nothing to update.")
  } else {
    message("Fetched ", nrow(d), " jump events.")

    # 1. Per-session summary (always) - this is what the Longitudinal tab reads.
    s <- summarise_sessions(d, attr(d, "window_activities"))
    sr <- tryCatch(
      sync_summary(s, attr(d, "complete_ids"), attr(d, "all_listed_ids"), start_date, end_date, cleanup),
      error = function(e) { message("Summary update failed: ", conditionMessage(e)); NULL })
    if (!is.null(sr)) {
      message("Session summary stored: ", sr$upserted, " athlete-sessions upserted, ", sr$removed, " removed.")
      if (nzchar(sr$note)) message(sr$note)
    }

    # 2. Every individual jump (full mode only).
    if (run_mode == "full") {
      before <- DBI::dbGetQuery(get_db_con(), "SELECT count(*) AS n FROM jumps")$n
      res <- sync_jumps(d, start_date, end_date, cleanup = cleanup)
      after <- DBI::dbGetQuery(get_db_con(), "SELECT count(*) AS n FROM jumps")$n
      message("Stored jumps: ", before, " -> ", after,
              ". Removed ", res$removed_stale + res$removed_orphan, " rows Catapult no longer has.")
      if (nzchar(res$detail)) message("Removed from: ", res$detail)
      if (res$failed > 0) message(res$failed, " activities were skipped because of Catapult errors; they will be retried next run.")
      if (nzchar(res$note)) message(res$note)
    } else {
      message("Summary mode: individual jumps were NOT stored.")
      nfail <- length(attr(d, "failed_ids"))
      if (nfail > 0) message(nfail, " activities were skipped because of Catapult errors.")
    }

    # 3. Player load for the same activities.
    run_loads(attr(d, "window_activities"), attr(d, "all_listed_ids"))
  }
}
