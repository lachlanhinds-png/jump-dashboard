### Beach Volleyball Jump Time Dashboard ###
### Pulls from Catapult Connect API v6 and shows ONE athlete at a time: their ###
### average and max jump time over time, as a line chart, with a table below. ###
### Jump data is stored permanently in a Supabase (Postgres) database, so     ###
### opening the app shows everything already pulled with NO API call - "Fetch ###
### latest data" only needs clicking when you actually want new data added.   ###
###
### SET UP (one-time):
### 1. install.packages(c("shiny","bslib","plotly","DT","httr","jsonlite","dplyr","tidyr","DBI","RPostgres"))
### 2. Put your Catapult token AND your Supabase DB credentials in .Renviron
###    (never in this file):
###      usethis::edit_r_environ()   # or just open ~/.Renviron in a text editor
###    add these lines (get the Supabase values from Project Settings > Database):
###      CATAPULT_TOKEN=your_token_here
###      SUPABASE_HOST=db.xxxxxxxxxxxx.supabase.co
###      SUPABASE_PORT=5432
###      SUPABASE_DB=postgres
###      SUPABASE_USER=postgres
###      SUPABASE_PASSWORD=your_db_password_here
###    save, then RESTART R (Session > Restart R in RStudio) so it's picked up.
### 3. In Supabase's SQL Editor, run the CREATE TABLE statement once - see the
###    bottom of this comment block, or ask Claude for it again if you lost it.
### 4. Open this file in RStudio and click "Run App".
###
### CREATE TABLE jumps (
###   activity_id text not null,
###   activity_name text,
###   athlete_id text not null,
###   athlete_name text,
###   start_time bigint not null,
###   end_time bigint,
###   jump_attribute double precision,
###   basketball_load double precision,
###   period_name text,
###   fetched_at timestamptz default now(),
###   unique (activity_id, athlete_id, start_time, end_time)
### );

list.of.packages <- c("shiny", "bslib", "plotly", "DT", "httr", "jsonlite", "dplyr", "tidyr", "DBI", "RPostgres")
new.packages <- list.of.packages[!(list.of.packages %in% installed.packages()[, "Package"])]
if (length(new.packages)) install.packages(new.packages)

library(shiny)
library(bslib)
library(plotly)
library(DT)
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

# Catapult occasionally records a session duration of many hours or days (a device
# left recording). Per-athlete session durations over 4 hours are treated as bad
# data and left out of the minutes figures (everything else is unaffected).
MAX_SESSION_SECONDS <- 4 * 3600
clean_duration <- function(x) { x <- as.numeric(x); ifelse(!is.na(x) & x > MAX_SESSION_SECONDS, NA_real_, x) }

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

# Player load per athlete per activity (see sync_loads). NULL if the table
# doesn't exist yet or the database isn't reachable.
load_stored_loads <- function() {
  if (!nzchar(Sys.getenv("SUPABASE_HOST"))) return(NULL)
  con <- tryCatch(get_db_con(), error = function(e) NULL)
  if (is.null(con)) return(NULL)
  on.exit(DBI::dbDisconnect(con))
  d <- tryCatch(DBI::dbGetQuery(con, "SELECT * FROM activity_load"), error = function(e) NULL)
  if (is.null(d) || nrow(d) == 0) return(NULL)
  d$start_time <- as.numeric(d$start_time)
  as_tibble(d)
}

# One small row per athlete per session (jumps, high jumps at the 82 cut-off,
# best jump) - kept for the full history so the Longitudinal tab doesn't need
# every individual jump. NULL if the table doesn't exist yet.
# Dates of birth (athlete_dob table). Used ONLY to work out ages for the Age
# analysis tab - they are never shown, exported or put in a chart or tooltip.
# NULL if the table doesn't exist or the database isn't reachable.
load_stored_dob <- function() {
  if (!nzchar(Sys.getenv("SUPABASE_HOST"))) return(NULL)
  con <- tryCatch(get_db_con(), error = function(e) NULL)
  if (is.null(con)) return(NULL)
  on.exit(DBI::dbDisconnect(con))
  d <- tryCatch(DBI::dbGetQuery(con, "SELECT athlete_name, date_of_birth FROM athlete_dob"), error = function(e) NULL)
  if (is.null(d) || nrow(d) == 0) return(NULL)
  d$date_of_birth <- as.Date(d$date_of_birth)
  as_tibble(d)
}

# Seconds spent at each rolling-1-minute player load rate, per athlete per session
# (activity_intensity, written by the updater). NULL if the table doesn't exist yet.
load_stored_intensity <- function() {
  if (!nzchar(Sys.getenv("SUPABASE_HOST"))) return(NULL)
  con <- tryCatch(get_db_con(), error = function(e) NULL)
  if (is.null(con)) return(NULL)
  on.exit(DBI::dbDisconnect(con))
  d <- tryCatch(DBI::dbGetQuery(con, "SELECT * FROM activity_intensity"), error = function(e) NULL)
  if (is.null(d) || nrow(d) == 0) return(NULL)
  d$start_time <- as.numeric(d$start_time)
  d$secs <- as.numeric(d$secs)
  d$bins <- ifelse(is.na(d$bins), "", d$bins)
  as_tibble(d)
}

# Minutes at or above a PL/min rate for one session's stored bins (0.1 PL/min wide, bin b
# holds rates from b/10 up to but not including (b+1)/10; the last bin is 30 and above).
minutes_above <- function(bins, thr) {
  cnt <- suppressWarnings(as.numeric(strsplit(bins, ",", fixed = TRUE)[[1]]))
  cnt[is.na(cnt)] <- 0
  k <- as.integer(round(thr * 10))
  if (k >= length(cnt)) 0 else sum(cnt[(k + 1):length(cnt)]) / 60
}

load_stored_summary <- function() {
  if (!nzchar(Sys.getenv("SUPABASE_HOST"))) return(NULL)
  con <- tryCatch(get_db_con(), error = function(e) NULL)
  if (is.null(con)) return(NULL)
  on.exit(DBI::dbDisconnect(con))
  d <- tryCatch(DBI::dbGetQuery(con, "SELECT * FROM activity_summary"), error = function(e) NULL)
  if (is.null(d) || nrow(d) == 0) return(NULL)
  d$start_time <- as.numeric(d$start_time)
  d$jumps <- as.numeric(d$jumps)
  d$high_jumps <- as.numeric(d$high_jumps)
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

sync_jumps <- function(d, start_date, end_date) {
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
                      stringsAsFactors = FALSE)
  ids <- as.character(act$id)
  if (length(ids) == 0) { attr(empty, "ok_ids") <- character(); return(empty) }
  chunks <- split(ids, ceiling(seq_along(ids) / 20))
  parts <- list()
  ok_ids <- character()
  first_shape_logged <- FALSE
  for (k in seq_along(chunks)) {
    ch <- chunks[[k]]
    on_progress(paste0("Player load ", k, "/", length(chunks)), k / length(chunks))
    res <- tryCatch(
      catapult_post_json(paste0(BASE_URL, "/stats"), token,
        list(filters = list(list(name = "activity_id", comparison = "=", values = as.list(ch))),
             parameters = list("total_player_load"),
             group_by = list("athlete", "activity"))),
      error = function(e) { message("  Player load request failed: ", conditionMessage(e)); NULL }
    )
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
        "INSERT INTO activity_load (activity_id, athlete_id, activity_name, athlete_name, start_time, total_player_load) ",
        "SELECT activity_id, athlete_id, activity_name, athlete_name, start_time, total_player_load FROM loads_staging ",
        "ON CONFLICT (activity_id, athlete_id) DO UPDATE SET activity_name = EXCLUDED.activity_name, ",
        "athlete_name = EXCLUDED.athlete_name, start_time = EXCLUDED.start_time, ",
        "total_player_load = EXCLUDED.total_player_load"))
      res$upserted <- nrow(loads)
    }
    if (do_cleanup && !is.null(where_stale) && n_stale > 0)
      res$removed <- res$removed + DBI::dbExecute(con, paste0("DELETE FROM activity_load WHERE ", where_stale))
    if (do_cleanup && !is.null(where_orphan) && n_orphan > 0)
      res$removed <- res$removed + DBI::dbExecute(con, paste0("DELETE FROM activity_load WHERE ", where_orphan))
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
                            with_ima = TRUE) {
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
      athlete_name <- if ("name" %in% colnames(athletes)) {
        athletes$name[i]
      } else if (all(c("first_name", "last_name") %in% colnames(athletes))) {
        paste(athletes$first_name[i], athletes$last_name[i])
      } else {
        as.character(athlete_id)
      }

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

# ---------- Jump lab: one activity + one athlete -> one CSV ----------
# Pulls every jump source Catapult will give for ONE athlete in ONE activity -
# indoor (basketball) jumps, IMA jumps (both IMA types, which carry jump height
# where Catapult supplies it) and the 10 Hz sensor stream - and lines them up on
# one clock so they can be checked against video. Nothing here is stored.
LAB_EVENT_CHOICES <- c("Indoor jumps (basketball)" = "basketball",
                       "IMA jumps (ima_jump)" = "ima_jump",
                       "IMA jumps, machine-learning version (ima_jump_ml)" = "ima_jump_ml")

# Turns whatever Catapult returns into one plain data frame: opens the 'data'
# list-column, flattens nested columns, and writes any leftover list-columns as
# text so the result can go straight into a CSV.
lab_tidy <- function(res) {
  tryCatch({
    if (is.null(res) || length(res) == 0) return(NULL)
    x <- if (is.data.frame(res)) res else tryCatch(as_tibble(res), error = function(e) res$data)
    if (is.null(x) || NROW(x) == 0) return(NULL)
    keep_outer <- intersect(c("device_id", "stream_type"), colnames(x))
    if ("data" %in% colnames(x)) {
      inner <- x[["data"]]
      inner <- if (is.data.frame(inner)) inner else dplyr::bind_rows(inner)
      if (nrow(inner) == 0) return(NULL)
      for (k in keep_outer) inner[[k]] <- rep(as.character(x[[k]][1]), nrow(inner))
      x <- inner
    }
    x <- as.data.frame(x, stringsAsFactors = FALSE)
    x <- tryCatch(jsonlite::flatten(x), error = function(e) x)
    # A column that is a list of one-row data frames: spread it into ordinary columns.
    for (nm in colnames(x)) {
      v <- x[[nm]]
      if (is.list(v) && length(v) > 0 && all(vapply(v, is.data.frame, logical(1)))) {
        sub <- dplyr::bind_rows(v)
        if (nrow(sub) == nrow(x)) {
          colnames(sub) <- paste0(nm, ".", colnames(sub))
          x[[nm]] <- NULL
          x <- cbind(x, as.data.frame(sub, stringsAsFactors = FALSE))
        }
      }
    }
    for (nm in colnames(x)) {
      if (is.list(x[[nm]])) {
        x[[nm]] <- vapply(x[[nm]], function(z) {
          if (is.null(z) || length(z) == 0) "" else as.character(jsonlite::toJSON(z, auto_unbox = TRUE))
        }, character(1))
      }
    }
    x
  }, error = function(e) NULL)
}

lab_fetch_events <- function(token, activity_id, athlete_id, type) {
  url <- paste0(BASE_URL, "/activities/", activity_id, "/athletes/", athlete_id, "/events")
  d <- lab_tidy(catapult_get(url, token, query = list(event_types = type)))
  if (is.null(d)) return(NULL)
  colnames(d) <- sub(paste0("^", type, "\\."), "", colnames(d))
  # Catapult returns each athlete's events as one list inside a single row. lab_tidy turns that
  # list into JSON text, so open it back out into one row per event.
  if (type %in% colnames(d) && !("start_time" %in% colnames(d))) {
    keep <- setdiff(colnames(d), type)
    parts <- lapply(seq_len(nrow(d)), function(i) {
      txt <- d[[type]][i]
      if (is.na(txt) || !nzchar(txt)) return(NULL)
      ev <- tryCatch(jsonlite::fromJSON(txt, simplifyDataFrame = TRUE, flatten = TRUE), error = function(e) NULL)
      if (is.null(ev) || !is.data.frame(ev) || nrow(ev) == 0) return(NULL)
      for (k in keep) ev[[k]] <- rep(as.character(d[[k]][i]), nrow(ev))
      ev
    })
    parts <- Filter(Negate(is.null), parts)
    if (length(parts) == 0) return(NULL)
    d <- as.data.frame(dplyr::bind_rows(parts), stringsAsFactors = FALSE)
    for (nm in colnames(d)) if (is.list(d[[nm]])) {
      d[[nm]] <- vapply(d[[nm]], function(z) if (is.null(z) || length(z) == 0) "" else as.character(jsonlite::toJSON(z, auto_unbox = TRUE)), character(1))
    }
  }
  d
}

# The 10 Hz sensor request is the one part whose exact form I couldn't confirm,
# so it tries a few variants and reports what each one did.
lab_fetch_sensor <- function(token, activity_id, athlete_id) {
  base <- paste0(BASE_URL, "/activities/", activity_id, "/athletes/", athlete_id)
  attempts <- list(
    list(path = "/sensor", query = list()),
    list(path = "/sensor", query = list(parameters = "ts,x,y,lat,long,v,a,o,hr,pl,sl,mp,alt,pq,hdop,rv")),
    list(path = "/sensor_data", query = list())
  )
  notes <- character()
  for (a in attempts) {
    label <- paste0(a$path, if (length(a$query) > 0) " (with parameter list)" else "")
    res <- tryCatch(catapult_get(paste0(base, a$path), token, query = a$query),
                    error = function(e) { notes <<- c(notes, paste0(label, " -> ", substr(conditionMessage(e), 1, 300))); NULL })
    if (is.null(res)) next
    d <- lab_tidy(res)
    if (is.null(d)) {
      notes <- c(notes, paste0(label, " -> request worked but returned no rows"))
      return(list(data = NULL, notes = notes))
    }
    notes <- c(notes, paste0(label, " -> OK"))
    return(list(data = d, notes = notes))
  }
  list(data = NULL, notes = notes)
}

# Stacks the event sources and the 10 Hz rows into one table on a shared clock.
# Event columns get an "ev_" prefix and sensor columns a "hz10_" prefix, so a
# 100 Hz export can be added later (e.g. with "hz100_") without clashing.
lab_assemble <- function(act, who, ev_list, sensor) {
  parts <- list()
  for (ty in names(ev_list)) {
    d <- ev_list[[ty]]
    if (is.null(d) || nrow(d) == 0) next
    st <- if ("start_time" %in% colnames(d)) suppressWarnings(as.numeric(d$start_time)) else rep(NA_real_, nrow(d))
    en <- if ("end_time" %in% colnames(d)) suppressWarnings(as.numeric(d$end_time)) else rep(NA_real_, nrow(d))
    rest <- d[, setdiff(colnames(d), c("start_time", "end_time")), drop = FALSE]
    if (ncol(rest) > 0) colnames(rest) <- paste0("ev_", colnames(rest))
    core <- data.frame(source = rep(ty, nrow(d)), time_epoch = st, end_epoch = en, stringsAsFactors = FALSE)
    parts[[length(parts) + 1]] <- if (ncol(rest) > 0) cbind(core, rest) else core
  }
  if (!is.null(sensor) && nrow(sensor) > 0) {
    ts <- if ("ts" %in% colnames(sensor)) suppressWarnings(as.numeric(sensor$ts)) else rep(NA_real_, nrow(sensor))
    rest <- sensor[, setdiff(colnames(sensor), "ts"), drop = FALSE]
    if (ncol(rest) > 0) colnames(rest) <- paste0("hz10_", colnames(rest))
    core <- data.frame(source = rep("sensor_10hz", nrow(sensor)), time_epoch = ts, end_epoch = NA_real_, stringsAsFactors = FALSE)
    parts[[length(parts) + 1]] <- if (ncol(rest) > 0) cbind(core, rest) else core
  }
  if (length(parts) == 0) return(NULL)
  # Same-named columns can differ in type between sources: make those text so they can be stacked.
  all_names <- unique(unlist(lapply(parts, colnames)))
  for (nm in all_names) {
    cls <- unique(unlist(lapply(parts, function(p) if (nm %in% colnames(p)) class(p[[nm]])[1])))
    cls <- ifelse(cls %in% c("integer", "numeric"), "numeric", cls)
    if (length(unique(cls)) > 1) {
      parts <- lapply(parts, function(p) { if (nm %in% colnames(p)) p[[nm]] <- as.character(p[[nm]]); p })
    }
  }
  out <- as.data.frame(dplyr::bind_rows(parts), stringsAsFactors = FALSE)
  t0 <- suppressWarnings(as.numeric(act$start_time[1]))
  out$activity <- act$name[1]
  out$athlete <- who
  out$time_local <- format(as.POSIXct(out$time_epoch, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%d %H:%M:%OS2", tz = LOCAL_TZ)
  out$t_session_s <- round(out$time_epoch - t0, 2)
  out$duration_s <- round(out$end_epoch - out$time_epoch, 3)
  # Blank columns to fill in from the video (on the jump rows).
  out$video_is_jump <- ""
  out$video_jump_type <- ""
  out$video_notes <- ""
  out <- out[order(out$time_epoch), , drop = FALSE]
  first <- c("activity", "athlete", "source", "time_local", "time_epoch", "t_session_s", "end_epoch", "duration_s",
             "video_is_jump", "video_jump_type", "video_notes")
  out[, c(first, setdiff(colnames(out), first)), drop = FALSE]
}

# ---------- UI ----------

theme <- bs_theme(
  version = 5, bootswatch = "darkly",
  bg = "#0E1A22", fg = "#EDE3CE",
  primary = "#E3B23C", success = "#4FB3A9",
  base_font = font_google("Inter"),
  heading_font = font_google("Barlow Condensed")
)

# Monday of the week a date falls in (Mon-Sun weeks, locale independent).
week_start <- function(x) x - (as.integer(format(x, "%u")) - 1L)

# Max / top-N average that ignore blanks (a jump with no value, e.g. a high jump with no
# IMA height), and give blank - not an error - when nothing is left.
safe_max <- function(x) { x <- x[!is.na(x)]; if (length(x) == 0) NA_real_ else max(x) }
top_mean <- function(x, n) { x <- sort(x[!is.na(x)], decreasing = TRUE); if (length(x) == 0) NA_real_ else mean(utils::head(x, n)) }
top_count <- function(x, n) min(sum(!is.na(x)), n)

# Outlier jumps: for each athlete, the cut-off is their median high jump plus k times the MAD
# (median absolute deviation, scaled like a standard deviation - the "modified z-score" rule),
# worked out over their last 12 months of high jumps (the 365 days ending at their newest high
# jump) so a peaking block is judged against the whole year, not against itself. Only the upper
# tail is flagged. An athlete with under 30 high jumps in that window (or no spread) gets no
# cut-off, so nothing is removed. Returns the flag per jump and each athlete's cut-off.
flag_outliers <- function(metric, athlete, date, jump_cs, cut, k, days = 365, min_n = 30) {
  ath <- as.character(athlete)
  dnum <- as.numeric(date)
  ok <- !is.na(metric) & !is.na(jump_cs) & jump_cs >= cut & !is.na(ath) & !is.na(dnum)
  if (!any(ok)) return(list(flag = rep(FALSE, length(metric)), thr = numeric()))
  newest <- tapply(dnum[ok], ath[ok], max)
  newest_row <- as.vector(newest)[match(ath, names(newest))]   # each row's athlete's newest high-jump day
  base <- ok & dnum >= newest_row - (days - 1)
  base[is.na(base)] <- FALSE
  idx <- split(which(base), ath[base])
  thr <- vapply(idx, function(i) {
    x <- metric[i]
    if (length(x) < min_n) return(Inf)
    s <- stats::mad(x)
    if (!is.finite(s) || s <= 0) return(Inf)
    stats::median(x) + k * s
  }, numeric(1))
  lim <- unname(thr[ath])
  list(flag = ok & !is.na(lim) & metric > lim, thr = thr)
}

# Match / event sessions (shaded on the Overview graph): the session name contains one of
# Qual, Pool, Rnd, Quarter, Semi, Bronze or Gold at the start of a word, any capitalisation
# ("Qual 1", "Pool A", "Rnd 2", "Quarter Final", "Semi Final", "Bronze Medal", "Gold Medal").
# "Gold Coast" is not counted - that is a place, not a gold-medal match.
is_event_name <- function(x) {
  x <- as.character(x)
  !is.na(x) & grepl("\\b(qual|pool|rnd|quarter|semi|bronze|gold(?!\\s*coast))", x, ignore.case = TRUE, perl = TRUE)
}

# One row per session: jump counts, max, and the average of the top-N jumps. Counts use every
# jump; max and the average use .metric (indoor air time, or IMA height for high jumps).
session_stats <- function(d, topn, cut) {
  d %>%
    group_by(activity_id, activity_name) %>%
    summarise(date = min(.date, na.rm = TRUE), jumps = n(),
              high_jumps = sum(.jump_cs >= cut, na.rm = TRUE),
              max_time_s = round(safe_max(.metric), 2),
              avg_time_s = round(top_mean(.metric, topn), 2),
              n_used = top_count(.metric, topn),
              n_outliers = sum(.outlier, na.rm = TRUE), .groups = "drop") %>%
    arrange(date, activity_name) %>%
    mutate(session_label = paste0(activity_name, " (", format(date, "%b %d"), ")"))
}

# Exponentially weighted moving average that respects the time between points.
# x = values (NA = nothing recorded: the line simply carries forward), t = when
# each value happened (days, or weeks), already in order. Each new value gets
# weight a = 1 - 0.5^(gap / half_life): a longer gap since the last point means
# the new value counts for more, so a break doesn't stall the line. Starts at the
# first real value. Two points on the same day count as half a day apart.
ewma_time <- function(x, t, half_life, min_gap = 0.5) {
  out <- rep(NA_real_, length(x)); cur <- NA_real_; cur_t <- NA_real_
  for (i in seq_along(x)) {
    if (!is.na(x[i])) {
      if (is.na(cur)) {
        cur <- x[i]
      } else {
        a <- 1 - 0.5^(max(t[i] - cur_t, min_gap) / half_life)
        cur <- a * x[i] + (1 - a) * cur
      }
      cur_t <- t[i]
    }
    out[i] <- cur
  }
  out
}

# Age in whole years on a given date (birthday to birthday).
age_on_date <- function(b, d) as.integer(format(d, "%Y")) - as.integer(format(b, "%Y")) -
  as.integer(format(d, "%m%d") < format(b, "%m%d"))

ui <- page_sidebar(
  title = "Jump Time Dashboard",
  theme = theme,
  fillable = FALSE,   # let the whole page scroll instead of squeezing every card into one screen
  tags$head(tags$style(".view-mode .form-group, .view-mode .shiny-input-container { margin-bottom: 0; }")),
  sidebar = sidebar(
    width = 300,
    dateRangeInput("dates", "Show dates", start = today_local() - 27, end = today_local()),
    layout_columns(
      col_widths = c(6, 6, 12),
      actionButton("preset_28", "Last 28 days", class = "btn-sm btn-outline-secondary w-100"),
      actionButton("preset_90", "Last 3 months", class = "btn-sm btn-outline-secondary w-100"),
      actionButton("preset_365", "Last 12 months", class = "btn-sm btn-outline-secondary w-100")
    ),
    uiOutput("athlete_ui"),
    hr(),
    tags$strong("Refresh from Catapult"),
    dateRangeInput("sync_dates", NULL, start = today_local() - 6, end = today_local()),
    actionButton("fetch", "Refresh these dates", class = "btn-primary w-100"),
    tags$small("Re-pulls every session in these dates and updates the saved copy, so sessions you've renamed or coded since they uploaded are corrected. The last 7 days are also refreshed automatically every 12 hours. For a long range (more than a few weeks) use the GitHub 'Run workflow' button instead."),
    tags$div(style = "margin-top:10px;"),
    textOutput("status"),
    hr(),
    downloadButton("download_csv", "Export athlete's data (CSV)", class = "w-100"),
    hr(),
    tags$strong("Average = top N jumps (per session, or per week in week view)"),
    numericInput("top_n", NULL, value = 10, min = 1, max = 50),
    hr(),
    checkboxInput("use_height", "Show IMA jump height instead of indoor air time", value = TRUE),
    tags$small("Off: Max and Average (top N) use the indoor air time. On: they use the IMA jump height, counting only jumps the indoor method calls high (at or above the cut-off below). Jump counts and chronic high jumps are the same either way. Heights are filled in when a session is refreshed from Catapult."),
    hr(),
    checkboxInput("excl_outliers", "Exclude outlier jumps", value = TRUE),
    conditionalPanel("input.excl_outliers",
      numericInput("outlier_k", "Outlier sensitivity (MADs above the athlete's median; lower = stricter)", value = 2.5, min = 1, max = 10, step = 0.5),
      tags$small(textOutput("outlier_note"))),
    tags$small("Drops implausibly high jumps (a sensor glitch, say) before Max and Average (top N) are worked out, so both, and their smoothed trends, are cleaner. A jump is an outlier when it is more than this many MADs (a robust version of a standard deviation) above the athlete's median high jump over their last 12 months. Jump counts are not changed. Works for indoor air time and IMA height."),
    hr(),
    conditionalPanel("!input.use_height",
      tags$strong("Jump time axis range (seconds)"),
      layout_columns(
        col_widths = c(6, 6),
        numericInput("y_min", "Min", value = NA, step = 0.1),
        numericInput("y_max", "Max", value = NA, step = 0.1)
      )),
    conditionalPanel("input.use_height",
      tags$strong("Jump height axis range (metres)"),
      layout_columns(
        col_widths = c(6, 6),
        numericInput("yh_min", "Min", value = NA, step = 0.05),
        numericInput("yh_max", "Max", value = NA, step = 0.05)
      ),
      tags$small("Leave blank for automatic: the data's range plus 0.05 m above and below. Type e.g. 0.3 and 0.7 to fix the axis.")),
    conditionalPanel("!input.use_height",
      tags$small("Leave blank for automatic: the data's range plus 0.25 s above and below, so the lines sit flatter. Type e.g. 0.9 and 1.5 to fix the axis.")),
    hr(),
    tags$strong("High jump cut-off (centiseconds)"),
    numericInput("high_cut", NULL, value = 82, min = 1, max = 300),
    tags$small("A jump counts as high at or above this. OpenField lists the High band as 80, but 82 reproduces its session counts exactly (checked on two sessions), so 82 is the default.")
  ),
  navset_tab(
    id = "main_tab",
    nav_panel(
      "Overview",
    card(
      card_header("Overview"),
      textOutput("overview_jumps"),
      textOutput("overview_avg"),
      textOutput("overview_max")
    ),
    card(
      card_header(
        div(class = "d-flex justify-content-between align-items-start gap-3",
            div(style = "flex:1;", textOutput("trend_header")),
            div(class = "view-mode", style = "width:210px; flex:none;",
                selectInput("view_mode", NULL, width = "100%",
                            choices = c("Rolling day by day" = "day", "Week view (Mon\u2013Sun)" = "week"),
                            selected = "day")))
      ),
      div(class = "d-flex flex-wrap align-items-end gap-4 px-3 pt-2",
          checkboxInput("ewma_show", "Show smoothed trend lines", value = TRUE),
          conditionalPanel("input.view_mode != 'week'",
            numericInput("ewma_half_day", "Smoothing half-life (days)", value = 7, min = 1, max = 90, step = 1, width = "190px")),
          conditionalPanel("input.view_mode == 'week'",
            numericInput("ewma_half_week", "Smoothing half-life (weeks)", value = 2, min = 0.5, max = 26, step = 0.5, width = "190px")),
          tags$small(style = "flex:1; min-width:260px; padding-bottom:12px;",
            "Thick lines are an exponentially weighted moving average of Max and Average (top N): a session or week from one half-life ago counts half as much as the latest. Longer half-life = smoother but slower to react. Days or weeks with no jumps are skipped, not counted as zero. The raw values stay as the faded lines. Purple shading marks match / event sessions (names containing Qual, Pool, Rnd, Quarter, Semi, Bronze or Gold), from the top of the Max smoothed trend down to the axis. The white line is the acute:chronic ratio of high jumps, on its own axis at the far right: in the day view it is the average per day over the last 7 days divided by the average per day over the 28 days before those; in the week view it is this week's high jumps divided by the average of the 4 full weeks before it (so the current week reads low until it is complete). It is blank until enough history exists.")),
      plotlyOutput("trend_plot", height = 680)
    ),
    card(
      card_header(textOutput("pl_header")),
      div(class = "d-flex flex-wrap align-items-end gap-4 px-3 pt-2",
          textInput("pl_thresholds", "Player load rate thresholds (PL/min)", value = "6, 7", width = "230px"),
          selectInput("pl_view", "Group by", width = "170px",
                      choices = c("Week (Mon\u2013Sun)" = "week", "Session" = "session"), selected = "week"),
          tags$small(style = "flex:1; min-width:260px; padding-bottom:12px;",
            "Minutes each week (or session) the athlete spent at or above each rate, for the athlete and dates chosen on the left. The rate is the player load in the rolling minute up to each second, worked out from the 10 Hz data - so it shows how long was spent working hard, not just the session average OpenField gives. Type one or more thresholds separated by commas (up to 5). Only sessions whose 10 Hz data has been processed are counted; the note below says from when.")),
      textOutput("pl_note"),
      plotlyOutput("pl_plot", height = 420)
    ),
    card(
      card_header(textOutput("table_header")),
      DTOutput("daily_table")
    )
    ),
    nav_panel(
      "Longitudinal analysis",
      card(
        card_header(textOutput("long_title")),
        uiOutput("long_athlete_ui"),
        tags$small("Work per calendar year for the chosen athlete, using the full stored history (the date window and Top N settings don't apply here). Use the toggle on the chart to switch between year totals and the weekly average. By default the axes start above zero so year-on-year changes are easier to see (the floor is set from the lowest full year); tick 'Start axes at zero' for columns that are proportional to their values. Total jumps, high jumps and duration (minutes) share the left axis - their numbers are of a similar size - and player load uses the right axis, so the two scales can be compared. Duration is each athlete's recorded time in the session, summed from Catapult; any single session recording over 4 hours is treated as a device left on and left out of the minutes. Past full years are divided by 52 for the weekly average, the current year by the weeks elapsed so far. Player load is the sum of the athlete's per-session player load from Catapult."),
        textOutput("long_note")
      ),
      card(
        card_header(
          div(class = "d-flex justify-content-between align-items-start gap-3",
              div(style = "flex:1;", textOutput("long_high_header")),
              div(style = "flex:none;",
                  radioButtons("long_view", NULL, inline = TRUE,
                               choices = c("Year totals" = "total", "Weekly average" = "week"),
                               selected = "total"),
                  checkboxInput("long_zero", "Start axes at zero", value = FALSE)))
        ),
        plotlyOutput("long_plot", height = 560)
      ),
      card(
        card_header("Year by year"),
        DTOutput("long_table")
      ),
      card(
        card_header("Average work per week at each age"),
        tags$small("Shows the average weekly work (total jumps, high jumps, duration in minutes and player load) done at each age, across every athlete with a stored date of birth. Total jumps, high jumps and minutes use the left axis, player load the right axis. Ages run birthday to birthday. Each athlete's weeks are only those we hold data for (from their first to their last stored session, rest weeks included), so a part-year counts for what it covers. An athlete's age only goes into the average once it has at least the minimum weeks below, and the average is weighted by weeks. Pick an athlete to compare against the average: their columns are striped, and are faded where they have only part of that age."),
        layout_columns(
          col_widths = c(4, 4, 4),
          uiOutput("age_compare_ui"),
          numericInput("age_min_weeks", "Minimum weeks of data for an age to count", value = 13, min = 1, max = 52, step = 1),
          checkboxInput("age_show_avg", "Show the average", value = TRUE)
        ),
        conditionalPanel("input.age_compare && input.age_compare.length > 0",
          layout_columns(
            col_widths = c(4, 4, 4),
            numericInput("age_prev", "Earlier ages to show (blank = every age they have data for)", value = NA, min = 0, max = 20, step = 1),
            numericInput("age_ahead", "Ages ahead to show from the average (+1, +2 ...)", value = 1, min = 0, max = 5, step = 1),
            tags$small(style = "padding-top:28px;", "With an athlete picked, the chart covers their ages up to today's age, plus the ages ahead you choose. Ages ahead show only the average, i.e. the workload typically done at that age.")
          )
        ),
        textOutput("age_note")
      ),
      card(
        card_header(textOutput("age_header")),
        plotlyOutput("age_plot", height = 600)
      ),
      card(
        card_header("Age by age"),
        DTOutput("age_table")
      )
    ),
    nav_panel(
      "Jump lab",
      card(
        card_header("Jump lab - one session, one athlete, one CSV"),
        tags$small("For checking jump detection against video. Pick a session and an athlete, tick what to pull, then click Pull data. You get the indoor (basketball) jumps, both IMA jump types (with jump height where Catapult supplies it) and the 10 Hz sensor data on one clock (Adelaide time plus epoch seconds), with blank columns to fill in from the video. Nothing is saved to the database. The 100 Hz export from the OpenField Console isn't available through the API - export it for the same athlete and session and keep it alongside this CSV; the two line up on the epoch time."),
        div(class = "d-flex flex-wrap align-items-end gap-3 pt-2",
            dateRangeInput("lab_dates", "Find sessions between", start = today_local() - 14, end = today_local(), width = "300px"),
            div(class = "mb-3", actionButton("lab_find", "List sessions", class = "btn-secondary"))),
        div(class = "d-flex flex-wrap gap-3",
            selectInput("lab_activity", "Session", choices = c("Click 'List sessions' first" = ""), width = "460px"),
            selectInput("lab_athlete", "Athlete", choices = c("Choose a session first" = ""), width = "300px")),
        checkboxGroupInput("lab_events", "Jump events to pull", choices = LAB_EVENT_CHOICES, selected = unname(LAB_EVENT_CHOICES)),
        checkboxInput("lab_sensor", "10 Hz sensor data (can be large for a long session)", value = TRUE),
        actionButton("lab_pull", "Pull data", class = "btn-primary")
      ),
      card(
        card_header("What Catapult returned"),
        verbatimTextOutput("lab_summary"),
        div(class = "d-flex flex-wrap gap-2 pt-2",
            downloadButton("lab_download", "Download CSV (everything)"),
            downloadButton("lab_download_events", "Download jump events only"))
      ),
      card(
        card_header("Jump events (first 200 rows)"),
        DTOutput("lab_preview")
      )
    )
  )
)

# ---------- server ----------

server <- function(input, output, session) {
  token <- Sys.getenv("CATAPULT_TOKEN")
  raw_data <- reactiveVal(NULL)
  loads_data <- reactiveVal(tryCatch(load_stored_loads(), error = function(e) NULL))
  summary_data <- reactiveVal(tryCatch(load_stored_summary(), error = function(e) NULL))
  intensity_data <- reactiveVal(tryCatch(load_stored_intensity(), error = function(e) NULL))
  dob_data <- reactiveVal(tryCatch(load_stored_dob(), error = function(e) NULL))
  status_msg <- reactiveVal("Loading stored data...")

  # Load whatever's already in Supabase the moment the app opens - no API
  # call needed just to see existing data.
  stored_on_start <- tryCatch(load_stored_data(), error = function(e) NULL)
  if (!is.null(stored_on_start)) {
    raw_data(stored_on_start)
    status_msg(paste0("Loaded ", nrow(stored_on_start), " stored jump events."))
  } else if (!nzchar(Sys.getenv("SUPABASE_HOST"))) {
    status_msg("Database not configured (see setup notes at the top of this file) - Fetch will pull from Catapult but won't be saved.")
  } else {
    status_msg("No stored data yet. Set the refresh dates and click Refresh these dates.")
  }

  do_fetch <- function() {
    if (!nzchar(token)) {
      status_msg("No token found. Add CATAPULT_TOKEN to your .Renviron and restart R.")
      return(invisible())
    }
    withProgress(message = "Pulling from Catapult...", value = 0, {
      last_amount <- 0
      d <- tryCatch(
        fetch_jump_data(
          token, input$sync_dates[1], input$sync_dates[2] + 1,  # +1 so sessions starting late on the last day (UTC) are included
          on_progress = function(msg, amount) {
            incProgress(amount - last_amount, detail = msg)
            last_amount <<- amount
          }
        ),
        error = function(e) {
          status_msg(paste("Fetch failed:", conditionMessage(e)))
          NULL
        }
      )
      if (!is.null(d)) {
        sync_info <- NULL
        save_result <- tryCatch({
          sync_info <- sync_jumps(d, input$sync_dates[1], input$sync_dates[2] + 1)
          "ok"
        }, error = function(e) paste("save failed:", conditionMessage(e)))
        clean_txt <- ""
        if (!is.null(sync_info)) {
          removed <- sync_info$removed_stale + sync_info$removed_orphan
          if (removed > 0) clean_txt <- paste0(clean_txt, "Removed ", removed, " rows Catapult no longer has (", sync_info$detail, "). ")
          if (sync_info$failed > 0) clean_txt <- paste0(clean_txt, sync_info$failed, " activities were skipped (Catapult errors) - refresh again. ")
          if (nzchar(sync_info$note)) clean_txt <- paste0(clean_txt, sync_info$note, " ")
        }
        # Player load for the same activities (kept in its own table).
        win <- attr(d, "window_activities")
        if (!is.null(win) && nrow(win) > 0) {
          loads <- tryCatch(fetch_activity_loads(token, win), error = function(e) NULL)
          if (!is.null(loads)) {
            li <- tryCatch(sync_loads(loads, attr(d, "all_listed_ids"), input$sync_dates[1], input$sync_dates[2] + 1),
                           error = function(e) NULL)
            if (!is.null(li) && nzchar(li$note)) clean_txt <- paste0(clean_txt, li$note, " ")
            loads_data(tryCatch(load_stored_loads(), error = function(e) loads_data()))
          }
        }
        merged <- tryCatch(load_stored_data(), error = function(e) NULL)
        if (!is.null(merged)) {
          raw_data(merged)
          status_msg(paste0("Refreshed ", nrow(d), " events from Catapult. ", clean_txt, "Now showing ", nrow(merged), " total stored events."))
        } else {
          raw_data(d)
          note <- if (identical(save_result, "ok")) "but couldn't read the database back" else save_result
          status_msg(paste0("Fetched ", nrow(d), " events from Catapult (", note, ") - showing this session's data only."))
        }
      }
    })
  }

  # The UI is built once when the app starts, so set the rolling 28-day
  # window fresh for every visitor (otherwise it goes stale on a long-running app).
  session$onFlushed(function() {
    updateDateRangeInput(session, "dates", start = today_local() - 27, end = today_local())
    updateDateRangeInput(session, "sync_dates", start = today_local() - 6, end = today_local())
  }, once = TRUE)

  observeEvent(input$fetch, { do_fetch() })
  observeEvent(input$preset_28, {
    updateDateRangeInput(session, "dates", start = today_local() - 27, end = today_local())
  })
  observeEvent(input$preset_90, {
    updateDateRangeInput(session, "dates", start = today_local() - 90, end = today_local())
  })
  observeEvent(input$preset_365, {
    updateDateRangeInput(session, "dates", start = today_local() - 364, end = today_local())
  })
  output$status <- renderText(status_msg())

  # Shaped data: one row per jump, with date and jump time (seconds) attached.
  shaped <- reactive({
    req(raw_data())
    d <- raw_data()
    d$.date <- to_local_date(d$start_time)
    d$.jump_cs <- if (JUMP_TIME_COL %in% colnames(d)) {
      suppressWarnings(as.numeric(d[[JUMP_TIME_COL]]))   # raw centiseconds, used for the high-jump cut-off
    } else {
      NA_real_
    }
    d$.jump_time_s <- d$.jump_cs * 0.01
    # What Max and Average (top N) are worked out from: indoor air time, or - when the tick box
    # is on - the IMA height of jumps the indoor method counts as high (blank if there is none).
    d$.height <- if ("ima_height" %in% colnames(d)) suppressWarnings(as.numeric(d$ima_height)) else rep(NA_real_, nrow(d))
    d$.metric <- if (isTRUE(input$use_height)) {
      ifelse(!is.na(d$.jump_cs) & d$.jump_cs >= high_cut_val() & !is.na(d$.height), d$.height, NA_real_)
    } else {
      d$.jump_time_s
    }
    # Outlier exclusion: flagged jumps are blanked in .metric, so Max, Average (top N) and the
    # smoothed trends skip them. Counts use .jump_cs and are not affected.
    d$.outlier <- rep(FALSE, nrow(d))
    if (isTRUE(input$excl_outliers)) {
      k <- if (is.null(input$outlier_k) || is.na(input$outlier_k) || input$outlier_k <= 0) 2.5 else input$outlier_k
      fo <- flag_outliers(d$.metric, d$athlete_name, d$.date, d$.jump_cs, high_cut_val(), k)
      d$.outlier <- fo$flag
      d$.metric[fo$flag] <- NA_real_
      attr(d, "outlier_thr") <- fo$thr
    }
    d
  })

  # How many jumps were excluded in the chosen window, and the athlete's cut-off.
  output$outlier_note <- renderText({
    req(isTRUE(input$excl_outliers), input$athlete)
    d <- athlete_data()
    n <- sum(d$.outlier, na.rm = TRUE)
    thr <- attr(shaped(), "outlier_thr")
    th <- if (!is.null(thr) && input$athlete %in% names(thr)) thr[[input$athlete]] else NA_real_
    u <- metric_info()$unit
    msg <- if (is.finite(th)) paste0("Cut-off for this athlete: ", format(round(th, 2), nsmall = 2), " ", u, ".") else "Not enough high jumps in the last 12 months to set a cut-off, so none are excluded."
    paste0(n, " outlier jump", if (n == 1) "" else "s", " excluded in this date range. ", msg)
  })

  # High-jump cut-off in centiseconds (default 82, which reproduces OpenField's High counts).
  high_cut_val <- reactive({
    if (is.null(input$high_cut) || is.na(input$high_cut)) 82 else input$high_cut
  })

  # Labels and units for whichever measure is showing.
  metric_info <- reactive({
    if (isTRUE(input$use_height)) {
      list(avg = "Avg Height, Top N (m)", max = "Max Height (m)", unit = "m", axis = "IMA Jump Height (m)", height = TRUE)
    } else {
      list(avg = "Avg Time, Top N (s)", max = "Max Time (s)", unit = "s", axis = "Jump Time (s)", height = FALSE)
    }
  })

  output$athlete_ui <- renderUI({
    req(shaped())
    athletes <- sort(unique(shaped()$athlete_name))
    req(length(athletes) > 0)
    selectInput("athlete", "Athlete", choices = athletes, selected = athletes[1])
  })

  # All of this athlete's stored jumps (full history). The chronic line is
  # worked out from this, so it is correct even at the start of the window.
  athlete_all <- reactive({
    req(shaped(), input$athlete)
    shaped() %>% filter(athlete_name == input$athlete, !is.na(.jump_time_s))
  })

  # Just this athlete's jumps inside the chosen date window (default: last 28 days).
  athlete_data <- reactive({
    d <- athlete_all()
    req(input$dates)
    d %>% filter(.date >= input$dates[1], .date <= input$dates[2])
  })

  # Chronic high-jump load: for every calendar day, the average number of
  # high jumps per day over the 28 days BEFORE it (the day itself is excluded).
  # Rest days count as zero. Needs 28 days of history, so the first 28 days
  # after an athlete's first stored session are left blank rather than shown low.
  chronic_daily <- reactive({
    d <- athlete_all()
    req(nrow(d) > 0)
    cut <- high_cut_val()
    daily <- d %>%
      group_by(.date) %>%
      summarise(high = sum(.jump_cs >= cut, na.rm = TRUE), .groups = "drop")
    days <- seq(min(daily$.date), max(today_local(), max(daily$.date)), by = "day")
    full <- data.frame(date = days) %>%
      left_join(daily, by = c("date" = ".date")) %>%
      mutate(high = ifelse(is.na(high), 0, high))
    # For each day: the 28 days BEFORE it (today is excluded, it hasn't finished).
    csum <- cumsum(full$high)
    pad <- c(rep(0, 29), csum)
    full$chronic <- (pad[seq_along(csum) + 28] - pad[seq_along(csum)]) / 28
    full$chronic[seq_len(min(28, nrow(full)))] <- NA_real_
    # Acute:chronic ratio: high jumps per day over the last 7 days (the day included) divided by
    # high jumps per day over the 28 days before those 7. Blank until 35 days of history exist.
    sh <- function(x, k) c(rep(0, k), x)[seq_along(x)]
    acute <- csum - sh(csum, 7)
    chron28 <- sh(csum, 7) - sh(csum, 35)
    full$acwr <- ifelse(chron28 > 0, (acute / 7) / (chron28 / 28), NA_real_)
    full$acwr[seq_len(min(35, nrow(full)))] <- NA_real_
    full
  })

  top_n_val <- reactive({
    if (is.null(input$top_n) || is.na(input$top_n)) 10 else input$top_n
  })
  is_week <- reactive(identical(input$view_mode, "week"))

  session_summary <- reactive({
    d <- athlete_data()
    req(nrow(d) > 0)
    session_stats(d, top_n_val(), high_cut_val())
  })

  # ---- Week view (Mon-Sun) ----
  # Whole weeks that overlap the chosen date window, so a week is never shown
  # half-counted just because the window starts mid-week. (The current week is
  # naturally "to date".)
  week_data <- reactive({
    d <- athlete_all()
    req(input$dates)
    d$.week <- week_start(d$.date)
    d %>% filter(.week >= week_start(input$dates[1]), .week <= week_start(input$dates[2]))
  })

  # One row per week: jumps and high jumps summed over the week's days, max of
  # the week, and the average of the top-N jumps across the whole week.
  week_summary <- reactive({
    d <- week_data()
    req(nrow(d) > 0)
    topn <- top_n_val()
    cut <- high_cut_val()
    d %>%
      group_by(.week) %>%
      summarise(sessions = n_distinct(activity_id), jumps = n(),
                high_jumps = sum(.jump_cs >= cut, na.rm = TRUE),
                max_time_s = round(safe_max(.metric), 2),
                avg_time_s = round(top_mean(.metric, topn), 2),
                n_used = top_count(.metric, topn),
                n_outliers = sum(.outlier, na.rm = TRUE), .groups = "drop") %>%
      rename(week = .week) %>%
      arrange(week) %>%
      mutate(week_label = paste0("Wk ", format(week, "%b %d")),
             week_range = paste0(format(week, "%d %b"), " – ", format(week + 6, "%d %b")))
  })

  # Chronic high-jump load, week version: for every Mon-Sun week, the average
  # number of high jumps per week over the 4 full weeks before it.
  # Weeks with no sessions count as zero. Blank until 4 weeks of history exist.
  chronic_weekly <- reactive({
    d <- athlete_all()
    req(nrow(d) > 0)
    cut <- high_cut_val()
    d$.week <- week_start(d$.date)
    wk <- d %>%
      group_by(.week) %>%
      summarise(high = sum(.jump_cs >= cut, na.rm = TRUE), .groups = "drop")
    weeks <- seq(min(wk$.week), max(week_start(today_local()), max(wk$.week)), by = "week")
    full <- data.frame(week = weeks) %>%
      left_join(wk, by = c("week" = ".week")) %>%
      mutate(high = ifelse(is.na(high), 0, high))
    # For each week: the 4 full weeks BEFORE it (the current week is excluded, it hasn't finished).
    csum <- cumsum(full$high)
    pad <- c(rep(0, 5), csum)
    full$chronic <- (pad[seq_along(csum) + 4] - pad[seq_along(csum)]) / 4
    full$chronic[seq_len(min(4, nrow(full)))] <- NA_real_
    # Acute:chronic ratio: this week's high jumps divided by the average of the 4 full weeks before it.
    full$acwr <- ifelse(!is.na(full$chronic) & full$chronic > 0, full$high / full$chronic, NA_real_)
    full
  })

  # Smoothed (EWMA) Max and Average-of-top-N. Worked out over the athlete's whole
  # stored history so the line is already "warmed up" at the start of the window.
  ewma_half <- reactive({
    v <- if (is_week()) input$ewma_half_week else input$ewma_half_day
    if (is.null(v) || is.na(v) || v <= 0) { if (is_week()) 2 else 7 } else v
  })

  ewma_daily <- reactive({
    d <- athlete_all()
    req(nrow(d) > 0)
    s <- session_stats(d, top_n_val(), high_cut_val())
    t <- as.numeric(s$date)
    s$ew_max <- ewma_time(s$max_time_s, t, ewma_half())
    s$ew_avg <- ewma_time(s$avg_time_s, t, ewma_half())
    s %>% group_by(date) %>%
      summarise(ew_max = last(ew_max), ew_avg = last(ew_avg), .groups = "drop")
  })

  ewma_weekly <- reactive({
    d <- athlete_all()
    req(nrow(d) > 0)
    topn <- top_n_val()
    d$.week <- week_start(d$.date)
    w <- d %>% group_by(.week) %>%
      summarise(max_time_s = safe_max(.metric), avg_time_s = top_mean(.metric, topn), .groups = "drop") %>%
      arrange(.week)
    t <- as.numeric(w$.week) / 7
    data.frame(week = w$.week,
               ew_max = ewma_time(w$max_time_s, t, ewma_half()),
               ew_avg = ewma_time(w$avg_time_s, t, ewma_half()))
  })

  # What the graph plots, in either view.
  plot_data <- reactive({
    if (is_week()) {
      # A week counts as a match week when any of its sessions is a match / event.
      ev_w <- week_data() %>% group_by(.week) %>%
        summarise(event = any(is_event_name(activity_name)), .groups = "drop") %>%
        rename(week = .week)
      w <- week_summary() %>%
        left_join(chronic_weekly() %>% select(week, chronic, acwr), by = "week") %>%
        left_join(ewma_weekly(), by = "week") %>%
        left_join(ev_w, by = "week")
      data.frame(label = w$week_label, hover = paste0("Week ", w$week_range, " (", w$sessions, " sessions)"),
                 event = !is.na(w$event) & w$event,
                 jumps = w$jumps, high_jumps = w$high_jumps,
                 max_time_s = w$max_time_s, avg_time_s = w$avg_time_s,
                 chronic = as.numeric(w$chronic), acwr = as.numeric(w$acwr),
                 ew_max = as.numeric(w$ew_max), ew_avg = as.numeric(w$ew_avg), stringsAsFactors = FALSE)
    } else {
      s <- session_summary() %>%
        left_join(chronic_daily() %>% select(date, chronic, acwr), by = "date") %>%
        left_join(ewma_daily(), by = "date")
      # Short x labels ("Tue 13 Oct") keep the chart tall; the full session name
      # is in the hover. Two sessions on one day get (1), (2).
      lab <- format(s$date, "%a %d %b")
      idx <- ave(seq_along(lab), lab, FUN = seq_along)
      cnt <- ave(seq_along(lab), lab, FUN = length)
      lab <- ifelse(cnt > 1, paste0(lab, " (", idx, ")"), lab)
      data.frame(label = lab, hover = paste0(s$activity_name, " - ", format(s$date, "%a %d %b")),
                 event = is_event_name(s$activity_name),
                 jumps = s$jumps, high_jumps = s$high_jumps,
                 max_time_s = s$max_time_s, avg_time_s = s$avg_time_s,
                 chronic = as.numeric(s$chronic), acwr = as.numeric(s$acwr),
                 ew_max = as.numeric(s$ew_max), ew_avg = as.numeric(s$ew_avg), stringsAsFactors = FALSE)
    }
  })

  output$trend_header <- renderText({
    n <- top_n_val()
    if (isTRUE(input$use_height)) {
      return(if (is_week()) {
        paste0("Weekly IMA Jump Height Trend (Mon–Sun): max and average of the top ", n, " IMA heights among the week's high indoor jumps (>= ",
               high_cut_val(), "), with total and high jump counts per week, and chronic high jumps (average per week over the previous 4 full weeks, shaded)")
      } else {
        paste0("IMA Jump Height Trend (max, average of top ", n, " IMA heights among high indoor jumps >= ", high_cut_val(),
               ") with total and high jump counts per session, and chronic high jumps (average per day over the previous 28 days, shaded)")
      })
    }
    if (is_week()) {
      paste0("Weekly Jump Time Trend (Mon–Sun): max and average of the top ", n, " jumps in the week, with total and high (>= ",
             high_cut_val(), ") jump counts per week, and chronic high jumps (average per week over the previous 4 full weeks, shaded)")
    } else {
      paste0("Jump Time Trend (max, average of top ", n, " jumps) with total and high (>= ", high_cut_val(),
             ") jump counts per session, and chronic high jumps (average per day over the previous 28 days, shaded)")
    }
  })

  # ---------- Player load intensity: minutes above a PL/min threshold ----------
  pl_thr <- reactive({
    txt <- if (is.null(input$pl_thresholds)) "" else input$pl_thresholds
    v <- suppressWarnings(as.numeric(strsplit(trimws(txt), "[,; ]+")[[1]]))
    v <- v[is.finite(v) & v > 0 & v <= 30]
    head(unique(round(v, 1)), 5)
  })

  # This athlete's processed sessions (every date we hold), with local date and week.
  pl_all <- reactive({
    d <- intensity_data()
    req(input$athlete)
    if (is.null(d)) return(NULL)
    d <- d[d$athlete_name == input$athlete & d$secs > 0 & nzchar(d$bins), , drop = FALSE]
    if (nrow(d) == 0) return(NULL)
    d$.date <- to_local_date(d$start_time)
    d$.week <- week_start(d$.date)
    d[order(d$start_time), , drop = FALSE]
  })

  output$pl_header <- renderText({
    paste0("Worse Case Scenario - Match (3 minutes)", if (!is.null(input$athlete)) paste0(" \u2013 ", input$athlete) else "")
  })

  output$pl_note <- renderText({
    d <- pl_all()
    if (is.null(d)) return("No player load intensity data stored for this athlete yet.")
    paste0("Processed sessions for this athlete: ", nrow(d), ", from ", format(min(d$.date), "%d %b %Y"),
           " to ", format(max(d$.date), "%d %b %Y"), ". Minutes are at or above the rate, using the rolling 1-minute player load.")
  })

  output$pl_plot <- renderPlotly({
    d <- pl_all()
    thr <- pl_thr()
    req(input$dates)
    shiny::validate(
      shiny::need(!is.null(d), "No player load intensity data stored for this athlete yet."),
      shiny::need(length(thr) > 0, "Type at least one threshold between 0.1 and 30 PL/min, e.g. 6, 8."))
    by_week <- !identical(input$pl_view, "session")
    if (by_week) {
      d <- d[d$.week >= week_start(input$dates[1]) & d$.week <= week_start(input$dates[2]), , drop = FALSE]
    } else {
      d <- d[d$.date >= input$dates[1] & d$.date <= input$dates[2], , drop = FALSE]
    }
    shiny::validate(shiny::need(nrow(d) > 0, "No processed sessions for this athlete in the chosen dates."))
    mins <- sapply(thr, function(t) vapply(d$bins, minutes_above, numeric(1), thr = t, USE.NAMES = FALSE))
    if (is.null(dim(mins))) mins <- matrix(mins, ncol = length(thr))
    if (by_week) {
      wk <- seq(min(d$.week), max(d$.week), by = "week")
      agg <- lapply(seq_along(thr), function(j) tapply(mins[, j], d$.week, sum)[as.character(wk)])
      m <- sapply(agg, function(a) ifelse(is.na(a), 0, a))
      if (is.null(dim(m))) m <- matrix(m, ncol = length(thr))
      sess <- as.numeric(table(factor(as.character(d$.week), levels = as.character(wk))))
      wk_end <- wk + 6
      same_month <- format(wk, "%m") == format(wk_end, "%m")
      lab <- paste0("Week ", as.integer(format(wk, "%V")), " (", format(wk, "%b"), " ", as.integer(format(wk, "%d")), "-",
                    ifelse(same_month, "", paste0(format(wk_end, "%b"), " ")), as.integer(format(wk_end, "%d")), ")")
      tip <- paste0(format(wk, "%d %b"), " \u2013 ", format(wk + 6, "%d %b"), " (", sess, " session", ifelse(sess == 1, "", "s"), ")")
    } else {
      m <- mins
      nm <- ifelse(nchar(d$activity_name) > 28, paste0(substr(d$activity_name, 1, 27), "\u2026"), d$activity_name)
      lab <- paste0(format(d$.date, "%a %d %b"), " \u2013 ", nm)
      tip <- paste0(format(d$.date, "%a %d %b %Y"), "<br>", d$activity_name, "<br>Total player load ", round(d$total_pl),
                    " (", round(d$secs / 60), " min)")
    }
    lab <- make.unique(lab, sep = " ")
    cols <- c("209,96,77", "226,177,60", "79,179,169", "111,140,163", "176,156,255")
    p <- plot_ly()
    for (j in seq_along(thr)) {
      p <- p %>% add_trace(x = lab, y = round(m[, j], 1), type = "bar", name = paste0("\u2265 ", thr[j], " PL/min",
                                         if (isTRUE(all.equal(thr[j], 6))) " (Defender)" else if (isTRUE(all.equal(thr[j], 7))) " (Blocker)" else ""),
                           marker = list(color = paste0("rgb(", cols[j], ")")),
                           text = ifelse(m[, j] > 0, round(m[, j], 1), ""), textposition = "outside",
                           textfont = list(size = 9), cliponaxis = FALSE,
                           customdata = tip,
                           hovertemplate = paste0("%{customdata}<br>Minutes \u2265 ", thr[j], " PL/min: %{y}<extra></extra>"))
    }
    p %>% layout(
      barmode = "group", bargap = 0.3,
      paper_bgcolor = "transparent", plot_bgcolor = "transparent",
      font = list(color = "#EDE3CE", size = 10),
      xaxis = list(title = "", showgrid = FALSE, automargin = TRUE, tickangle = -45, tickfont = list(size = 10),
                   categoryorder = "array", categoryarray = lab),
      yaxis = list(title = "Minutes at or above the rate", showgrid = FALSE, zeroline = FALSE, automargin = TRUE,
                   rangemode = "tozero", titlefont = list(size = 11), tickfont = list(size = 9)),
      legend = list(orientation = "h", x = 0, y = 1.12, font = list(size = 11)),
      margin = list(t = 50))
  })

  output$table_header <- renderText({
    if (is_week()) "Weekly Breakdown (Mon–Sun)" else "Daily Breakdown"
  })

  output$trend_plot <- renderPlotly({
    agg <- plot_data()
    req(nrow(agg) > 0)
    chronic_name <- if (is_week()) "Chronic high jumps (previous 4 weeks, avg/week)" else "Chronic high jumps (previous 28 days, avg/day)"
    # Left (jump time) axis: wider than the data so the lines look steadier.
    tv <- c(agg$max_time_s, agg$avg_time_s)
    tv <- tv[is.finite(tv)]
    mi <- metric_info()
    u <- mi$unit
    shiny::validate(shiny::need(length(tv) > 0, if (mi$height) "No IMA heights stored for this athlete and date range yet. Heights are filled in when a session is refreshed from Catapult (Refresh these dates, or the GitHub 'Run workflow' button in full mode for older sessions)." else "No jumps in this range."))
    pad <- if (mi$height) 0.05 else 0.25
    y_lo <- floor((min(tv) - pad) * 20) / 20
    y_hi <- ceiling((max(tv) + pad) * 20) / 20
    lo_in <- if (mi$height) input$yh_min else input$y_min
    hi_in <- if (mi$height) input$yh_max else input$y_max
    if (!is.null(lo_in) && !is.na(lo_in)) y_lo <- lo_in
    if (!is.null(hi_in) && !is.na(hi_in)) y_hi <- hi_in
    if (y_hi <= y_lo) {   # nonsense typed in - fall back to automatic
      y_lo <- floor((min(tv) - pad) * 20) / 20
      y_hi <- ceiling((max(tv) + pad) * 20) / 20
    }
    p <- plot_ly(agg, x = ~label)
    # Chronic: rolling average of high jumps (rest days/weeks = 0), drawn first
    # so it sits behind everything as a light shaded area. Skipped when there
    # isn't enough history yet (all values blank).
    if (any(!is.na(agg$chronic))) {
      p <- p %>% add_trace(y = ~chronic, name = chronic_name, type = "scatter", mode = "lines",
                yaxis = "y2", fill = "tozeroy", connectgaps = FALSE,
                text = ~hover, hovertemplate = "<b>%{text}</b><br>Chronic high jumps: %{y:.1f}<extra></extra>",
                line = list(color = "rgb(232,110,90)", width = 3.5, shape = "spline"),
                fillcolor = "rgba(232,110,90,0.42)")
    }
    show_ew <- isTRUE(input$ewma_show) && any(!is.na(agg$ew_max) | !is.na(agg$ew_avg))
    # Raw lines fade back when the smoothed trend is on, so the trend stands out.
    max_col <- if (show_ew) "rgba(227,178,60,0.4)" else "#E3B23C"
    avg_col <- if (show_ew) "rgba(79,179,169,0.4)" else "#4FB3A9"
    p <- p %>%
      # Columns: total and high jump counts, on their own (right-hand) axis
      # since counts and seconds are on different scales. Semi-transparent so
      # the time lines stay readable through them.
      add_trace(y = ~jumps, name = "Total jumps", type = "bar", yaxis = "y2",
                text = ~hover, textposition = "none", hovertemplate = "<b>%{text}</b><br>Total jumps: %{y}<extra></extra>",
                marker = list(color = "rgba(111,140,163,0.45)")) %>%
      add_trace(y = ~high_jumps, name = "High jumps", type = "bar", yaxis = "y2",
                text = ~hover, textposition = "none", hovertemplate = "<b>%{text}</b><br>High jumps: %{y}<extra></extra>",
                marker = list(color = "rgba(209,96,77,0.55)")) %>%
      # Lines: jump time (left axis).
      add_trace(y = ~max_time_s, name = "Max", type = "scatter", mode = "lines+markers",
                text = ~hover, hovertemplate = paste0("<b>%{text}</b><br>Max: %{y:.2f} ", u, "<extra></extra>"),
                line = list(color = max_col), marker = list(color = max_col)) %>%
      add_trace(y = ~avg_time_s, name = "Average (top N)", type = "scatter", mode = "lines+markers",
                text = ~hover, hovertemplate = paste0("<b>%{text}</b><br>Average (top N): %{y:.2f} ", u, "<extra></extra>"),
                line = list(color = avg_col), marker = list(color = avg_col))
    if (show_ew) {
      p <- p %>%
        add_trace(y = ~ew_max, name = "Max - smoothed trend", type = "scatter", mode = "lines", connectgaps = TRUE,
                  text = ~hover, hovertemplate = paste0("<b>%{text}</b><br>Max trend: %{y:.2f} ", u, "<extra></extra>"),
                  line = list(color = "#E3B23C", width = 4.5, shape = "spline", smoothing = 0.6)) %>%
        add_trace(y = ~ew_avg, name = "Average - smoothed trend", type = "scatter", mode = "lines", connectgaps = TRUE,
                  text = ~hover, hovertemplate = paste0("<b>%{text}</b><br>Average trend: %{y:.2f} ", u, "<extra></extra>"),
                  line = list(color = "#4FB3A9", width = 4.5, shape = "spline", smoothing = 0.6))
    }
    # Acute:chronic ratio of high jumps, on its own right-hand axis (y3). Weekly: this week over the
    # 4 weeks before. Daily: the last 7 days over the 28 days before those.
    show_acwr <- any(is.finite(agg$acwr))
    acwr_hi <- 2.2
    if (show_acwr) {
      acwr_hi <- max(2.2, ceiling(max(agg$acwr, na.rm = TRUE) * 10) / 10 + 0.1)
      acwr_name <- if (is_week()) "Acute:chronic (this week / previous 4 weeks)" else "Acute:chronic (last 7 days / 28 days before)"
      p <- p %>% add_trace(y = ~acwr, name = acwr_name, type = "scatter", mode = "lines+markers", yaxis = "y3",
                connectgaps = FALSE, text = ~hover,
                hovertemplate = "<b>%{text}</b><br>Acute:chronic: %{y:.2f}<extra></extra>",
                line = list(color = "#F2F2F2", width = 2.5, shape = "spline", smoothing = 0.4),
                marker = list(color = "#F2F2F2", size = 5))
    }
    # Shaded blocks behind match / event sessions (names with Qual, Pool, Rnd, Quarter, Semi,
    # Bronze, Gold): each runs from the top of the Max smoothed trend (the raw Max when the
    # trend is off or blank there) down to the bottom of the axis, so where the aim was to
    # peak stands out. Neighbouring sessions join up into one band. x positions on a category
    # axis are 0, 1, 2 ... so row i sits at i - 1.
    top_y <- if (show_ew) ifelse(is.na(agg$ew_max), agg$max_time_s, agg$ew_max) else agg$max_time_s
    ev_idx <- which(agg$event & is.finite(top_y) & top_y > y_lo)
    ev_fill <- "rgba(176,156,255,0.32)"
    ev_shapes <- lapply(ev_idx, function(i) {
      list(type = "rect", xref = "x", yref = "y", x0 = i - 1.5, x1 = i - 0.5, y0 = y_lo, y1 = top_y[i],
           fillcolor = ev_fill, line = list(width = 0), layer = "below")
    })
    if (length(ev_idx) > 0) {
      # Legend key for the shading (a trace with no points, just for its legend entry).
      # The point sits just below the axis range, so it is never drawn but the legend key is.
      p <- p %>% add_trace(x = agg$label[1], y = y_lo - 1, type = "scatter", mode = "markers",
                           name = "Match / event session", hoverinfo = "skip", showlegend = TRUE,
                           marker = list(symbol = "square", size = 12, color = "rgba(176,156,255,0.6)"))
    }
    p %>%
      layout(
        shapes = ev_shapes,
        barmode = "group", bargap = 0.35,
        paper_bgcolor = "transparent", plot_bgcolor = "transparent",
        font = list(color = "#EDE3CE", size = 10),
        xaxis = list(title = "", showgrid = FALSE, automargin = TRUE, tickangle = -45, tickfont = list(size = 10),
                     categoryorder = "array", categoryarray = agg$label,
                     domain = if (show_acwr) c(0, 0.92) else c(0, 1)),
        yaxis = list(title = mi$axis, showgrid = FALSE, zeroline = FALSE, automargin = TRUE, dtick = if (mi$height) 0.05 else 0.1,
                     range = c(y_lo, y_hi),
                     titlefont = list(size = 11), tickfont = list(size = 9)),
        yaxis2 = list(title = "# Jumps", overlaying = "y", side = "right", showgrid = FALSE, zeroline = FALSE,
                      automargin = TRUE, rangemode = "tozero", tickformat = "d",
                      titlefont = list(size = 11, color = "#8FA9BD"), tickfont = list(size = 9, color = "#8FA9BD")),
        yaxis3 = if (show_acwr) list(title = "Acute:chronic ratio", overlaying = "y", side = "right", anchor = "free", position = 1,
                      showgrid = FALSE, zeroline = FALSE, range = c(0, acwr_hi), dtick = 0.5, tickformat = ".1f",
                      titlefont = list(size = 11, color = "#F2F2F2"), tickfont = list(size = 9, color = "#F2F2F2")) else NULL,
        # Legend along the top (not down the right-hand side) so the plot gets the full width.
        legend = list(orientation = "h", x = 0, y = 1.1, font = list(size = 11)),
        margin = list(t = 50, r = if (show_acwr) 60 else 10)
      )
  })

  # Same metric (max, and average of top N), computed one level finer - per
  # period within a session - so a session's breakdown can sit under it.
  period_summary <- reactive({
    d <- athlete_data()
    req(nrow(d) > 0)
    n <- top_n_val()
    cut <- high_cut_val()
    d %>%
      filter(!is.na(period_name)) %>%
      group_by(activity_id, activity_name, period_name) %>%
      summarise(
        date = min(.date, na.rm = TRUE),
        jumps = n(),
        high_jumps = sum(.jump_cs >= cut, na.rm = TRUE),
        max_time_s = round(safe_max(.metric), 2),
        avg_time_s = round(top_mean(.metric, n), 2),
        n_used = top_count(.metric, n),
        .groups = "drop"
      )
  })

  output$daily_table <- renderDT({
    mi <- metric_info()
    avg_nm <- mi$avg; max_nm <- mi$max
    cell <- "padding:4px 10px;"
    child_table <- function(first_header, body_rows) {
      paste0(
        "<table style='width:100%;border-collapse:collapse;'>",
        "<tr style='color:#7C93A2;font-size:11px;'>",
        "<td style='", cell, "'>", first_header, "</td>",
        "<td style='", cell, "'>Jumps</td><td style='", cell, "'>High Jumps</td>",
        "<td style='", cell, "'>", mi$avg, "</td><td style='", cell, "'>N Used</td>",
        "<td style='", cell, "'>", mi$max, "</td></tr>",
        body_rows, "</table>"
      )
    }
    child_rows <- function(label, p) {
      paste0(
        "<tr><td style='", cell, "color:#B7ADA0;'>", label, "</td>",
        "<td style='", cell, "'>", p$jumps, "</td>",
        "<td style='", cell, "'>", p$high_jumps, "</td>",
        "<td style='", cell, "'>", p$avg_time_s, "</td>",
        "<td style='", cell, "'>", p$n_used, "</td>",
        "<td style='", cell, "'>", p$max_time_s, "</td></tr>",
        collapse = ""
      )
    }

    if (is_week()) {
      # One row per Mon-Sun week (jumps summed, top-N average over the whole
      # week); click the arrow to see that week's sessions.
      wk <- week_summary() %>% arrange(desc(week))
      main_display <- wk %>%
        transmute(
          ` ` = ifelse(sessions > 0, "▶", ""),
          Week = week_range,
          Sessions = sessions,
          Jumps = jumps,
          `High Jumps` = high_jumps,
          !!avg_nm := avg_time_s,
          `N Used` = n_used,
          !!max_nm := max_time_s,
          key = as.character(week)
        )
      topn <- top_n_val()
      cut <- high_cut_val()
      wd <- week_data()
      by_week <- split(wd, as.character(wd$.week))
      child_html <- lapply(by_week, function(dw) {
        ss <- session_stats(dw, topn, cut) %>% arrange(date, activity_name)
        child_table("Session", child_rows(paste0(ss$activity_name, " (", format(ss$date, "%a %d %b"), ")"), ss))
      })
    } else {
      sess <- session_summary()
      per <- period_summary()
      n_periods_by_activity <- per %>% count(activity_id, name = "n_periods")

      main <- sess %>%
        left_join(n_periods_by_activity, by = "activity_id") %>%
        mutate(n_periods = ifelse(is.na(n_periods), 0, n_periods)) %>%
        arrange(desc(date), activity_name)

      main_display <- main %>%
        transmute(
          ` ` = ifelse(n_periods > 1, "▶", ""),
          Session = activity_name,
          Date = date,
          Jumps = jumps,
          `High Jumps` = high_jumps,
          !!avg_nm := avg_time_s,
          `N Used` = n_used,
          !!max_nm := max_time_s,
          key = as.character(activity_id)
        )

      # Warm Up first, then Set 1/2/3... by number, anything unrecognised last.
      period_rank <- function(names_vec) {
        vapply(names_vec, function(nm) {
          nm_l <- tolower(nm)
          if (grepl("warm", nm_l)) return(0)
          m <- regmatches(nm_l, regexpr("[0-9]+", nm_l))
          if (length(m) == 1 && nzchar(m)) return(as.numeric(m))
          99
        }, numeric(1))
      }

      by_activity <- split(per, per$activity_id)
      child_html <- lapply(by_activity, function(p) {
        p <- p[order(period_rank(p$period_name)), , drop = FALSE]
        child_table("Period", child_rows(p$period_name, p))
      })
    }

    key_col <- which(colnames(main_display) == "key") - 1  # 0-indexed for JS

    datatable(
      main_display,
      escape = FALSE,
      rownames = FALSE,
      fillContainer = FALSE,
      options = list(
        paging = FALSE,            # one long list that scrolls inside its own box...
        scrollY = "520px",         # ...while the whole page also scrolls
        scrollCollapse = TRUE,
        dom = "fti",
        columnDefs = list(
          list(targets = key_col, visible = FALSE),
          list(targets = 0, orderable = FALSE, className = "details-control", width = "18px")
        )
      ),
      callback = JS(sprintf("
        var childData = %s;
        table.on('click', 'td.details-control', function() {
          var td = $(this);
          var tr = td.closest('tr');
          var row = table.row(tr);
          var data = row.data();
          var actId = data[%d];
          if (!childData.hasOwnProperty(actId)) { return; }
          if (row.child.isShown()) {
            row.child.hide();
            td.html('&#9654;');
          } else {
            row.child(childData[actId]).show();
            td.html('&#9660;');
          }
        });
      ", jsonlite::toJSON(child_html, auto_unbox = TRUE), key_col))
    ) %>%
      formatStyle(columns = setdiff(colnames(main_display), "key"),
                  color = "#EDE3CE", backgroundColor = "#122029")
  }, server = FALSE)

  # ---------- Longitudinal analysis: total work per calendar year ----------
  # One row per year for the selected athlete: total jumps, high jumps and
  # player load (the stored per-jump load values, summed), plus the weekly
  # average. Past full years are divided by 52; the current year by the weeks
  # elapsed so far. If the stored data starts part-way through a year, that
  # year is divided by the weeks the data actually covers (flagged on screen).
  # Athletes available on the Longitudinal tab: everyone with a stored session
  # summary (full history) plus everyone with individual jumps stored.
  long_athletes <- reactive({
    sm <- summary_data()
    nm <- character()
    if (!is.null(sm)) nm <- c(nm, sm$athlete_name)
    if (!is.null(raw_data())) nm <- c(nm, raw_data()$athlete_name)
    sort(unique(nm[!is.na(nm)]))
  })

  output$long_athlete_ui <- renderUI({
    ch <- long_athletes()
    req(length(ch) > 0)
    keep <- isolate(input$long_athlete)
    sel <- if (!is.null(keep) && keep %in% ch) keep else if (!is.null(input$athlete) && input$athlete %in% ch) input$athlete else ch[1]
    selectInput("long_athlete", "Athlete", choices = ch, selected = sel)
  })

  yearly_summary <- reactive({
    who <- req(input$long_athlete)
    today <- today_local()
    sm <- summary_data()
    use_summary <- !is.null(sm) && any(sm$athlete_name == who, na.rm = TRUE)
    if (use_summary) {
      # Stored per-session summaries: the full history, high jumps at the fixed 82 cut-off.
      cut <- 82
      s <- sm[!is.na(sm$athlete_name) & sm$athlete_name == who & !is.na(sm$start_time), , drop = FALSE]
      s$.year <- as.integer(format(to_local_date(s$start_time), "%Y"))
      yearly <- s %>% group_by(year = .year) %>%
        summarise(jumps = sum(jumps), high_jumps = sum(high_jumps), .groups = "drop")
      ids <- unique(s$athlete_id)
      data_start <- min(to_local_date(sm$start_time), na.rm = TRUE)   # earliest stored session, any athlete
    } else {
      # No summaries yet: fall back to the individual jumps stored for this athlete.
      d <- shaped() %>% filter(athlete_name == who, !is.na(.jump_time_s))
      req(nrow(d) > 0)
      cut <- high_cut_val()
      d$.year <- as.integer(format(d$.date, "%Y"))
      yearly <- d %>%
        group_by(year = .year) %>%
        summarise(jumps = n(), high_jumps = sum(.jump_cs >= cut, na.rm = TRUE), .groups = "drop")
      ids <- unique(d$athlete_id)
      data_start <- min(shaped()$.date, na.rm = TRUE)
    }
    # Player load: the sum of this athlete's per-session player load (activity_load table).
    ld <- loads_data()
    if (!is.null(ld) && nrow(ld) > 0) {
      ld <- ld[ld$athlete_id %in% ids & !is.na(ld$start_time), , drop = FALSE]
      if (nrow(ld) > 0) {
        ld$.year <- as.integer(format(to_local_date(ld$start_time), "%Y"))
        ld$.dur <- if ("total_duration" %in% names(ld)) clean_duration(ld$total_duration) else NA_real_
        yearly_load <- ld %>% group_by(year = .year) %>%
          summarise(load = sum(total_player_load, na.rm = TRUE),
                    minutes = sum(.dur, na.rm = TRUE) / 60,   # Catapult duration is in seconds
                    sessions_with_load = n(), .groups = "drop")
        yearly <- full_join(yearly, yearly_load, by = "year")
      }
    }
    if (!"load" %in% colnames(yearly)) { yearly$load <- 0; yearly$minutes <- 0; yearly$sessions_with_load <- 0 }
    this_year <- as.integer(format(today, "%Y"))
    full <- data.frame(year = seq(min(yearly$year), max(this_year, max(yearly$year)))) %>%
      left_join(yearly, by = "year") %>%
      mutate(across(c(jumps, high_jumps, load, minutes, sessions_with_load), ~ ifelse(is.na(.x), 0, .x)))
    jan1 <- as.Date(paste0(full$year, "-01-01"))
    dec31 <- as.Date(paste0(full$year, "-12-31"))
    cov_start <- pmax(jan1, data_start)
    cov_end <- pmin(dec31, today)
    full$is_current <- full$year == this_year
    full$partial_start <- cov_start > jan1
    full$weeks <- ifelse(full$is_current | full$partial_start,
                         as.numeric(cov_end - cov_start + 1) / 7, 52)
    full$label <- ifelse(full$is_current, paste0(full$year, " (to date)"),
                  ifelse(full$partial_start, paste0(full$year, " (from ", format(cov_start, "%d %b"), ")"),
                         as.character(full$year)))
    full$jumps_wk <- full$jumps / full$weeks
    full$high_wk <- full$high_jumps / full$weeks
    full$load_wk <- full$load / full$weeks
    full$minutes_wk <- full$minutes / full$weeks
    attr(full, "cut") <- cut
    attr(full, "source") <- if (use_summary) "summary" else "jumps"
    full
  })

  output$long_title <- renderText({
    req(input$long_athlete)
    paste0("Work per year - ", input$long_athlete)
  })
  output$long_high_header <- renderText({
    cut <- attr(yearly_summary(), "cut")
    what <- if (identical(input$long_view, "week")) "Weekly average" else "Year totals"
    paste0(what, ": total jumps, high jumps (>= ", cut, ") and duration in minutes on the left axis, player load on the right axis")
  })
  output$long_note <- renderText({
    y <- yearly_summary()
    notes <- character()
    if (identical(attr(y, "source"), "summary")) {
      notes <- c(notes, "Built from the stored session summaries (high jumps use the fixed 82 cut-off).")
    } else {
      notes <- c(notes, "No session summaries stored yet, so this is built from the stored individual jumps.")
    }
    cur <- y[y$is_current, ]
    if (nrow(cur) == 1) notes <- c(notes, paste0(cur$year, " is divided by ", round(cur$weeks, 1), " weeks so far."))
    part <- y[y$partial_start & !y$is_current, ]
    if (nrow(part) > 0) notes <- c(notes, paste0(
      paste(part$year, collapse = ", "), " only has stored data from part-way through the year, so it is divided by ",
      paste(round(part$weeks, 1), collapse = ", "), " weeks (the weeks covered), not 52."))
    if (sum(y$load) == 0) notes <- c(notes, "No player load stored for this athlete yet (it is added by the next update).")
    paste(notes, collapse = " ")
  })

  # Columns only, one group per year. Total jumps and high jumps share the left
  # axis; player load has its own right axis so the two scales can be compared.
  long_chart <- function(df, jumps, high, load, minutes, sfx, left_title, right_title, zero = FALSE) {
    # Axis range: from zero, or from a floor set at 60% of the lowest full year
    # (years that start part-way through are ignored when setting the floor;
    # their columns are simply cut off if they fall below it).
    nice_floor <- function(x) { if (!is.finite(x) || x <= 0) return(0); k <- 10^(floor(log10(x)) - 1); floor(x / k) * k }
    axis_range <- function(a, b = NULL) {
      v_all <- c(a, b); v_all <- v_all[is.finite(v_all)]
      ok <- !df$partial_start | df$is_current
      v_full <- c(a[ok], b[ok]); v_full <- v_full[is.finite(v_full) & v_full > 0]
      if (length(v_all) == 0) return(NULL)
      top <- max(v_all) * 1.05
      lo <- if (zero || length(v_full) == 0) 0 else nice_floor(min(v_full) * 0.6)
      c(lo, top)
    }
    rng_left <- axis_range(c(jumps, high), minutes); rng_right <- axis_range(load)
    col_jumps <- "111,140,163"; col_high <- "209,96,77"; col_load <- "79,179,169"; col_min <- "226,177,60"
    solid <- function(rgb) list(color = paste0("rgba(", rgb, ",0.9)"))
    bar <- function(p, y, name, marker, group, axis, tmpl) {
      add_trace(p, y = y, type = "bar", name = name, marker = marker, yaxis = axis,
                offsetgroup = group, alignmentgroup = "years",
                hovertemplate = paste0("<b>%{x}</b><br>", tmpl, "<extra></extra>"))
    }
    fmt <- if (sfx == "") "%{y:,.0f}" else "%{y:,.1f}"
    plot_ly(df, x = ~label) %>%
      bar(jumps, paste0("Total jumps", sfx), solid(col_jumps), "tj", "y", paste0("Total jumps", sfx, ": ", fmt)) %>%
      bar(high, paste0("High jumps", sfx), solid(col_high), "hj", "y", paste0("High jumps", sfx, ": ", fmt)) %>%
      bar(minutes, paste0("Duration (min)", sfx), solid(col_min), "mn", "y", paste0("Duration (min)", sfx, ": ", fmt)) %>%
      bar(load, paste0("Player load", sfx), solid(col_load), "pl", "y2", paste0("Player load", sfx, ": ", fmt)) %>%
      layout(
        paper_bgcolor = "transparent", plot_bgcolor = "transparent",
        font = list(color = "#EDE3CE", size = 11),
        barmode = "group", bargap = 0.25,
        xaxis = list(title = "", showgrid = FALSE, categoryorder = "array", categoryarray = df$label),
        yaxis = list(title = left_title, showgrid = FALSE, zeroline = FALSE, range = rng_left,
                     tickformat = ",d", automargin = TRUE),
        yaxis2 = list(title = right_title, overlaying = "y", side = "right", showgrid = FALSE,
                      zeroline = FALSE, range = rng_right, tickformat = ",d", automargin = TRUE,
                      titlefont = list(color = paste0("rgb(", col_load, ")")),
                      tickfont = list(color = paste0("rgb(", col_load, ")"))),
        legend = list(orientation = "h", x = 0, y = 1.12),
        margin = list(t = 50, r = 80)
      )
  }

  output$long_plot <- renderPlotly({
    df <- yearly_summary()
    req(nrow(df) > 0)
    if (identical(input$long_view, "week")) {
      long_chart(df, df$jumps_wk, df$high_wk, df$load_wk, df$minutes_wk, " (per week)", "Jumps / high jumps / minutes per week", "Player load per week", isTRUE(input$long_zero))
    } else {
      long_chart(df, df$jumps, df$high_jumps, df$load, df$minutes, "", "Jumps / high jumps / minutes (year total)", "Player load (year total)", isTRUE(input$long_zero))
    }
  })

  output$long_table <- renderDT({
    y <- yearly_summary() %>% arrange(desc(year))
    tab <- y %>%
      transmute(
        Year = label,
        `Weeks counted` = round(weeks, 1),
        Jumps = jumps,
        `Jumps / week` = round(jumps_wk, 1),
        `High jumps` = high_jumps,
        `High / week` = round(high_wk, 1),
        `Minutes` = round(minutes),
        `Minutes / week` = round(minutes_wk, 1),
        `Player load` = round(load, 1),
        `Load / week` = round(load_wk, 1)
      )
    datatable(tab, rownames = FALSE, options = list(dom = "t", paging = FALSE, ordering = FALSE)) %>%
      formatStyle(columns = colnames(tab), color = "#EDE3CE", backgroundColor = "#122029")
  }, server = FALSE)

  # ---------- Age analysis: average work per week at each age ----------
  # For every athlete with a stored date of birth, their work is split into
  # "age years" (birthday to birthday). For each age we know the total jumps,
  # high jumps and player load, and the number of weeks we actually hold data
  # for (their first to last stored session, clipped to that age year).
  # Per-week rates = total / weeks. The average for an age is the total over
  # all qualifying athletes divided by their total weeks, i.e. weighted by weeks.
  age_blocks <- reactive({
    sm <- summary_data(); ld <- loads_data(); dob <- dob_data()
    req(!is.null(dob), nrow(dob) > 0, !is.null(sm) || !is.null(ld))
    ev <- bind_rows(
      if (!is.null(sm)) data.frame(athlete_name = sm$athlete_name, start_time = sm$start_time,
                                   jumps = sm$jumps, high = sm$high_jumps, load = 0, minutes = 0, stringsAsFactors = FALSE),
      if (!is.null(ld)) data.frame(athlete_name = ld$athlete_name, start_time = ld$start_time,
                                   jumps = 0, high = 0, load = ld$total_player_load,
                                   minutes = if ("total_duration" %in% names(ld)) clean_duration(ld$total_duration) / 60 else NA_real_,
                                   stringsAsFactors = FALSE)
    )
    ev <- ev[!is.na(ev$athlete_name) & ev$athlete_name %in% dob$athlete_name & !is.na(ev$start_time), , drop = FALSE]
    req(nrow(ev) > 0)
    ev$date <- to_local_date(ev$start_time)
    ev$load[is.na(ev$load)] <- 0
    ev$minutes[is.na(ev$minutes)] <- 0

    bd <- setNames(as.Date(dob$date_of_birth), dob$athlete_name)
    age_at <- function(b, d) as.integer(format(d, "%Y")) - as.integer(format(b, "%Y")) -
      as.integer(format(d, "%m%d") < format(b, "%m%d"))
    bday <- function(b, a) {   # the birthday that starts age `a` (29 Feb falls back to 1 Mar)
      y <- as.integer(format(b, "%Y")) + a
      r <- as.Date(sprintf("%04d-%s", y, format(b, "%m-%d")), format = "%Y-%m-%d")
      bad <- is.na(r)
      if (any(bad)) r[bad] <- as.Date(sprintf("%04d-03-01", y[bad]), format = "%Y-%m-%d")
      r
    }
    ev$age <- age_at(unname(bd[ev$athlete_name]), ev$date)

    tot <- ev %>% group_by(athlete_name, age) %>%
      summarise(jumps = sum(jumps), high = sum(high), load = sum(load), minutes = sum(minutes), .groups = "drop")
    win <- ev %>% group_by(athlete_name) %>%
      summarise(w_start = min(date), w_end = max(date), .groups = "drop")

    cand <- do.call(rbind, lapply(seq_len(nrow(win)), function(i) {
      b <- unname(bd[win$athlete_name[i]])
      ages <- age_at(b, win$w_start[i]):age_at(b, win$w_end[i])
      s <- bday(rep(b, length(ages)), ages)
      e <- bday(rep(b, length(ages)), ages + 1) - 1
      data.frame(athlete_name = win$athlete_name[i], age = ages,
                 span_days = as.numeric(e - s) + 1,
                 days = as.numeric(pmin(e, win$w_end[i]) - pmax(s, win$w_start[i])) + 1,
                 stringsAsFactors = FALSE)
    }))
    cand %>%
      left_join(tot, by = c("athlete_name", "age")) %>%
      mutate(across(c(jumps, high, load, minutes), ~ ifelse(is.na(.x), 0, .x)),
             weeks = days / 7,
             partial = days < span_days - 7)
  })

  age_min_weeks_val <- reactive({
    v <- input$age_min_weeks
    if (is.null(v) || is.na(v) || v < 1) 13 else v
  })

  age_avg <- reactive({
    b <- age_blocks()
    b <- b[b$weeks >= age_min_weeks_val(), , drop = FALSE]
    if (nrow(b) == 0) return(data.frame(age = integer(), n = integer(), weeks = numeric(),
                                        jumps_wk = numeric(), high_wk = numeric(), load_wk = numeric(), minutes_wk = numeric()))
    b %>% group_by(age) %>%
      summarise(n = n(), weeks = sum(weeks),
                jumps_wk = sum(jumps) / sum(weeks), high_wk = sum(high) / sum(weeks),
                load_wk = sum(load) / sum(weeks), minutes_wk = sum(minutes) / sum(weeks), .groups = "drop") %>%
      arrange(age)
  })

  output$age_compare_ui <- renderUI({
    b <- age_blocks()
    keep <- isolate(input$age_compare)
    ch <- c("None (average only)" = "", sort(unique(b$athlete_name)))
    selectInput("age_compare", "Compare with", choices = ch,
                selected = if (!is.null(keep) && keep %in% ch) keep else "")
  })

  output$age_header <- renderText({
    who <- input$age_compare
    if (!is.null(who) && nzchar(who)) paste0("Average work per week by age, compared with ", who)
    else "Average work per week by age (all athletes with a date of birth)"
  })

  output$age_note <- renderText({
    b <- age_blocks()
    dob <- dob_data()
    sm <- summary_data(); ld <- loads_data()
    all_names <- unique(c(if (!is.null(sm)) sm$athlete_name, if (!is.null(ld)) ld$athlete_name))
    n_all <- length(all_names[!is.na(all_names)])
    n_dob <- length(unique(b$athlete_name))
    a <- age_avg()
    paste0(n_dob, " of ", n_all, " athletes have a date of birth stored; the others are left out. ",
           if (nrow(a) > 0) paste0("Ages shown: ", min(a$age), " to ", max(a$age),
                                   ". Ages built from fewer than 3 athletes are faded - treat them with caution.") else
             "No age has enough data for the average yet - try lowering the minimum weeks.")
  })

  age_plot_data <- reactive({
    avg <- age_avg(); b <- age_blocks()
    who <- input$age_compare
    show_avg <- isTRUE(input$age_show_avg)
    ind <- if (!is.null(who) && nzchar(who)) b[b$athlete_name == who, , drop = FALSE] else b[0, , drop = FALSE]
    if (nrow(ind) > 0) {
      ind <- ind %>% mutate(jumps_wk = jumps / weeks, high_wk = high / weeks, load_wk = load / weeks, minutes_wk = minutes / weeks)
    }
    ages <- sort(unique(c(if (show_avg) avg$age, ind$age)))
    cur_age <- NA_integer_
    if (!is.null(who) && nzchar(who) && nrow(ind) > 0) {
      # Athlete picked: only their own ages (up to today's age) plus the chosen
      # number of ages ahead, which can only show the average (the norm).
      dob <- dob_data()
      b0 <- dob$date_of_birth[match(who, dob$athlete_name)]
      if (!is.na(b0)) {
        cur_age <- age_on_date(b0, today_local())
        prev <- input$age_prev
        ahead <- input$age_ahead
        prev <- if (is.null(prev) || is.na(prev) || prev < 0) Inf else floor(prev)
        ahead <- if (is.null(ahead) || is.na(ahead)) 1 else min(max(floor(ahead), 0), 5)
        lo <- max(min(ind$age), cur_age - prev)
        hi <- cur_age + ahead
        ages <- ages[ages >= lo & ages <= hi]
      }
    }
    list(avg = avg, ind = ind, who = who, show_avg = show_avg, ages = ages, cur_age = cur_age)
  })

  output$age_plot <- renderPlotly({
    d <- age_plot_data()
    req(length(d$ages) > 0)
    ages <- d$ages
    n_by_age <- d$avg$n[match(ages, d$avg$age)]
    labels <- if (d$show_avg) ifelse(is.na(n_by_age), as.character(ages), paste0(ages, "  (n=", n_by_age, ")")) else as.character(ages)
    if (!is.na(d$cur_age)) {
      labels <- ifelse(ages == d$cur_age, paste0(labels, "<br>current age"),
                ifelse(ages > d$cur_age, paste0(labels, "<br>ahead (average)"), labels))
    }
    mets <- list(
      list(k = "jumps", nm = "Total jumps / week", col = "111,140,163"),
      list(k = "high", nm = "High jumps / week", col = "209,96,77"),
      list(k = "minutes", nm = "Duration (min) / week", col = "226,177,60"),
      list(k = "load", nm = "Player load / week", col = "79,179,169"))
    rgba <- function(rgb, a) paste0("rgba(", rgb, ",", a, ")")
    p <- plot_ly()
    for (m in mets) {
      wk <- paste0(m$k, "_wk")
      ax <- if (m$k == "load") "y2" else "y"
      if (d$show_avg && nrow(d$avg) > 0) {
        y <- d$avg[[wk]][match(ages, d$avg$age)]
        low <- !is.na(n_by_age) & n_by_age < 3
        hov <- paste0("<b>Average, age ", ages, "</b><br>", m$nm, ": ", ifelse(is.na(y), "-", formatC(y, format = "f", digits = 1, big.mark = ",")),
                      "<br>", n_by_age, " athletes, ", round(d$avg$weeks[match(ages, d$avg$age)]), " athlete-weeks")
        p <- add_trace(p, x = labels, y = y, type = "bar", name = paste0("Average - ", m$nm), yaxis = ax,
                       marker = list(color = ifelse(low, rgba(m$col, 0.4), rgba(m$col, 0.9))),
                       offsetgroup = paste0("avg_", m$k), alignmentgroup = "ages",
                       text = hov, textposition = "none", hovertemplate = "%{text}<extra></extra>")
      }
      if (nrow(d$ind) > 0) {
        i <- match(ages, d$ind$age)
        y <- d$ind[[wk]][i]
        part <- !is.na(i) & (d$ind$partial[i] | d$ind$weeks[i] < age_min_weeks_val())
        hov <- paste0("<b>", d$who, ", age ", ages, "</b><br>", m$nm, ": ", ifelse(is.na(y), "-", formatC(y, format = "f", digits = 1, big.mark = ",")),
                      "<br>", ifelse(is.na(i), "", paste0(round(d$ind$weeks[i], 1), " weeks of data", ifelse(part, " (part of the year)", ""))))
        p <- add_trace(p, x = labels, y = y, type = "bar", name = paste0(d$who, " - ", m$nm), yaxis = ax,
                       marker = list(color = ifelse(part, rgba(m$col, 0.45), rgba(m$col, 0.8)),
                                     pattern = list(shape = "/", size = 7, solidity = 0.55, fgcolor = rgba(m$col, 1)),
                                     line = list(color = rgba(m$col, 1), width = 1.8)),
                       offsetgroup = paste0("ind_", m$k), alignmentgroup = "ages",
                       text = hov, textposition = "none", hovertemplate = "%{text}<extra></extra>")
      }
    }
    p %>% layout(
      paper_bgcolor = "transparent", plot_bgcolor = "transparent",
      font = list(color = "#EDE3CE", size = 11),
      barmode = "group", bargap = 0.2,
      xaxis = list(title = "Age (n = athletes in the average)", showgrid = FALSE, categoryorder = "array", categoryarray = labels),
      yaxis = list(title = "Jumps / high jumps / minutes per week", showgrid = FALSE, zeroline = FALSE, rangemode = "tozero",
                   tickformat = ",d", automargin = TRUE),
      yaxis2 = list(title = "Player load per week", overlaying = "y", side = "right", showgrid = FALSE,
                    zeroline = FALSE, rangemode = "tozero", tickformat = ",d", automargin = TRUE,
                    titlefont = list(color = "rgb(79,179,169)"), tickfont = list(color = "rgb(79,179,169)")),
      legend = list(orientation = "h", x = 0, y = 1.15),
      margin = list(t = 60, r = 80)
    )
  })

  output$age_table <- renderDT({
    d <- age_plot_data()
    req(length(d$ages) > 0)
    tab <- data.frame(Age = d$ages, stringsAsFactors = FALSE)
    if (d$show_avg && nrow(d$avg) > 0) {
      m <- match(d$ages, d$avg$age)
      tab$`Athletes (n)` <- d$avg$n[m]
      tab$`Athlete-weeks` <- round(d$avg$weeks[m])
      tab$`Avg jumps / wk` <- round(d$avg$jumps_wk[m], 1)
      tab$`Avg high / wk` <- round(d$avg$high_wk[m], 1)
      tab$`Avg minutes / wk` <- round(d$avg$minutes_wk[m], 1)
      tab$`Avg load / wk` <- round(d$avg$load_wk[m], 1)
    }
    if (nrow(d$ind) > 0) {
      i <- match(d$ages, d$ind$age)
      nm <- d$who
      tab[[paste0(nm, ": weeks")]] <- round(d$ind$weeks[i], 1)
      tab[[paste0(nm, ": jumps / wk")]] <- round(d$ind$jumps_wk[i], 1)
      tab[[paste0(nm, ": high / wk")]] <- round(d$ind$high_wk[i], 1)
      tab[[paste0(nm, ": minutes / wk")]] <- round(d$ind$minutes_wk[i], 1)
      tab[[paste0(nm, ": load / wk")]] <- round(d$ind$load_wk[i], 1)
      tab[[paste0(nm, ": part of year?")]] <- ifelse(is.na(i), "", ifelse(d$ind$partial[i], "yes", "no"))
    }
    datatable(tab, rownames = FALSE, options = list(dom = "t", paging = FALSE, ordering = FALSE)) %>%
      formatStyle(columns = colnames(tab), color = "#EDE3CE", backgroundColor = "#122029")
  }, server = FALSE)

  # The export is the same table you see on the front page: one row per session
  # (day view) or one row per Mon-Sun week (week view), for the chosen athlete
  # and date window, newest first.
  output$download_csv <- downloadHandler(
    filename = function() {
      paste0(gsub(" ", "_", req(input$athlete)), "_jump_", if (is_week()) "weekly" else "daily", "_", today_local(), ".csv")
    },
    content = function(file) {
      who <- req(input$athlete)
      mi <- metric_info()
      avg_nm <- mi$avg; max_nm <- mi$max
      if (is_week()) {
        out <- week_summary() %>% arrange(desc(week)) %>%
          transmute(
            Athlete = who,
            `Week start (Mon)` = format(week, "%Y-%m-%d"),
            `Week end (Sun)` = format(week + 6, "%Y-%m-%d"),
            Sessions = sessions,
            Jumps = jumps,
            `High Jumps` = high_jumps,
            !!avg_nm := avg_time_s,
            `N Used` = n_used,
            !!max_nm := max_time_s,
            `Outliers Excluded` = n_outliers
          )
      } else {
        out <- session_summary() %>% arrange(desc(date), activity_name) %>%
          transmute(
            Athlete = who,
            Session = activity_name,
            Date = format(date, "%Y-%m-%d"),
            Jumps = jumps,
            `High Jumps` = high_jumps,
            !!avg_nm := avg_time_s,
            `N Used` = n_used,
            !!max_nm := max_time_s,
            `Outliers Excluded` = n_outliers
          )
      }
      write.csv(out, file, row.names = FALSE, na = "")
    }
  )

  # ---------- Jump lab ----------
  lab_acts <- reactiveVal(NULL)
  lab_athlete_names <- reactiveVal(character())
  lab_result <- reactiveVal(NULL)

  observeEvent(input$lab_find, {
    if (!nzchar(token)) { showNotification("No Catapult token found.", type = "error"); return() }
    a <- NULL
    withProgress(message = "Listing sessions...", value = 0.3, {
      a <- tryCatch(catapult_get(paste0(BASE_URL, "/activities"), token),
                    error = function(e) { showNotification(paste("Could not list sessions:", substr(conditionMessage(e), 1, 200)), type = "error", duration = 10); NULL })
    })
    if (is.null(a) || safe_nrow(a) == 0 || !is.data.frame(a)) return()
    a$date <- to_local_date(a$start_time)
    a <- a[a$date >= input$lab_dates[1] & a$date <= input$lab_dates[2], , drop = FALSE]
    if (nrow(a) == 0) {
      showNotification("No sessions in that date range.", type = "warning")
      updateSelectInput(session, "lab_activity", choices = c("No sessions in that range" = ""))
      return()
    }
    a <- a[order(a$start_time, decreasing = TRUE), , drop = FALSE]
    lab_acts(a[, c("id", "name", "start_time", "date")])
    updateSelectInput(session, "lab_activity",
                      choices = c("Choose a session" = "", setNames(as.character(a$id), paste0(format(a$date, "%a %d %b %Y"), " - ", a$name))))
  })

  observeEvent(input$lab_activity, {
    req(nzchar(input$lab_activity))
    at <- tryCatch(catapult_get(paste0(BASE_URL, "/activities/", input$lab_activity, "/athletes"), token),
                   error = function(e) { showNotification(paste("Could not list athletes:", substr(conditionMessage(e), 1, 200)), type = "error", duration = 10); NULL })
    if (!is.null(at) && !is.data.frame(at)) at <- tryCatch(as_tibble(at), error = function(e) NULL)
    if (safe_nrow(at) == 0) {
      updateSelectInput(session, "lab_athlete", choices = c("No athletes in this session" = ""))
      return()
    }
    nm <- if ("name" %in% colnames(at)) as.character(at$name)
          else if (all(c("first_name", "last_name") %in% colnames(at))) paste(at$first_name, at$last_name)
          else as.character(at$id)
    ch <- setNames(as.character(at$id), nm)
    ch <- ch[order(names(ch))]
    lab_athlete_names(ch)
    updateSelectInput(session, "lab_athlete", choices = c("Choose an athlete" = "", ch))
  }, ignoreInit = TRUE)

  observeEvent(input$lab_pull, {
    if (!nzchar(token)) { showNotification("No Catapult token found.", type = "error"); return() }
    if (is.null(input$lab_activity) || !nzchar(input$lab_activity) || is.null(input$lab_athlete) || !nzchar(input$lab_athlete)) {
      showNotification("Choose a session and an athlete first.", type = "warning")
      return()
    }
    types <- input$lab_events
    want_sensor <- isTRUE(input$lab_sensor)
    if (length(types) == 0 && !want_sensor) {
      showNotification("Tick at least one thing to pull.", type = "warning")
      return()
    }
    acts <- lab_acts()
    act <- acts[acts$id == input$lab_activity, , drop = FALSE]
    nms <- lab_athlete_names()
    who <- if (input$lab_athlete %in% nms) names(nms)[match(input$lab_athlete, nms)] else input$lab_athlete
    ev <- list()
    sensor <- NULL
    notes <- character()
    withProgress(message = "Pulling from Catapult...", value = 0, {
      n_steps <- length(types) + as.integer(want_sensor)
      step <- 0
      for (ty in types) {
        step <- step + 1
        setProgress(step / (n_steps + 1), detail = ty)
        r <- tryCatch(list(ok = TRUE, d = lab_fetch_events(token, input$lab_activity, input$lab_athlete, ty)),
                      error = function(e) list(ok = FALSE, msg = substr(conditionMessage(e), 1, 300)))
        if (!r$ok) {
          notes <- c(notes, paste0(ty, ": request failed - ", r$msg))
        } else if (is.null(r$d)) {
          notes <- c(notes, paste0(ty, ": no events returned"))
        } else {
          ev[[ty]] <- r$d
          notes <- c(notes, paste0(ty, ": ", nrow(r$d), " events. Columns: ", paste(colnames(r$d), collapse = ", ")))
        }
      }
      if (want_sensor) {
        setProgress(n_steps / (n_steps + 1), detail = "10 Hz sensor data")
        s <- lab_fetch_sensor(token, input$lab_activity, input$lab_athlete)
        sensor <- s$data
        notes <- c(notes, "10 Hz sensor data:", paste0("  ", s$notes))
        if (!is.null(sensor)) notes <- c(notes, paste0("  ", nrow(sensor), " rows. Columns: ", paste(colnames(sensor), collapse = ", ")))
      }
    })
    out <- lab_assemble(act, who, ev, sensor)
    lab_result(list(all = out, notes = notes, who = who, act = act))
  })

  output$lab_summary <- renderText({
    r <- lab_result()
    if (is.null(r)) return("Nothing pulled yet. Choose a session and an athlete, then click Pull data.")
    n_ev <- if (is.null(r$all)) 0 else sum(r$all$source != "sensor_10hz")
    paste(c(paste0("Session: ", r$act$name[1], "   Athlete: ", r$who), r$notes,
            if (is.null(r$all)) "Nothing came back, so there is no CSV to download."
            else paste0("CSV: ", nrow(r$all), " rows, ", n_ev, " of them jump events.")), collapse = "\n")
  })

  output$lab_preview <- renderDT({
    r <- lab_result()
    req(!is.null(r), !is.null(r$all))
    d <- r$all[r$all$source != "sensor_10hz", , drop = FALSE]
    req(nrow(d) > 0)
    d <- d[, !vapply(d, function(x) all(is.na(x) | x %in% ""), logical(1)), drop = FALSE]
    d <- d[, setdiff(colnames(d), c("activity", "athlete", "time_epoch", "end_epoch", "video_is_jump", "video_jump_type", "video_notes")), drop = FALSE]
    datatable(utils::head(d, 200), rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE, dom = "tp"))
  })

  lab_filename <- function(suffix) {
    r <- lab_result()
    clean <- function(x) gsub("^_|_$", "", gsub("[^A-Za-z0-9]+", "_", x))
    paste0(if (is.null(r)) "jump_lab" else paste0(clean(r$who), "_", clean(r$act$name[1])), "_", suffix, "_", format(today_local(), "%Y%m%d"), ".csv")
  }
  output$lab_download <- downloadHandler(
    filename = function() lab_filename("all"),
    content = function(file) {
      r <- lab_result()
      if (is.null(r) || is.null(r$all)) writeLines("Pull data first", file)
      else write.csv(r$all, file, row.names = FALSE, na = "")
    }
  )
  output$lab_download_events <- downloadHandler(
    filename = function() lab_filename("events"),
    content = function(file) {
      r <- lab_result()
      if (is.null(r) || is.null(r$all)) writeLines("Pull data first", file)
      else write.csv(r$all[r$all$source != "sensor_10hz", , drop = FALSE], file, row.names = FALSE, na = "")
    }
  )
}

shinyApp(ui, server)
