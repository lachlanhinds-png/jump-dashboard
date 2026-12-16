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
            "Thick lines are an exponentially weighted moving average of Max and Average (top N): a session or week from one half-life ago counts half as much as the latest. Longer half-life = smoother but slower to react. Days or weeks with no jumps are skipped, not counted as zero. The raw values stay as the faded lines. Purple shading marks match / event sessions (names containing Qual, Pool, Rnd, Quarter, Semi, Bronze or Gold), from the top of the Max smoothed trend down to the axis. The flag over each purple block is the country of that event, taken from the place name in the session name (the text after the dash); a faint line runs from the flag down to the shading, and flags of events that sit close together are stacked on different rows.")),
      plotlyOutput("trend_plot", height = 680),
      tags$small(style = "padding: 0 14px 10px;", textOutput("flag_note"))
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

# City or area -> country code, for the flags above event blocks. The place name is read from the
# session name (the text after the dash, without a bracket such as (AVC) or a #2). To add a place,
# add it here in lower case. Suma is the AVC Suma Open in Japan.
LOC_COUNTRY <- c(
  "cobram" = "AU", "coolangatta" = "AU", "gold coast" = "AU", "brisbane" = "AU", "perth" = "AU", "adelaide" = "AU",
  "sydney" = "AU", "melbourne" = "AU", "mooloolaba" = "AU", "manly" = "AU", "glenelg" = "AU", "darwin" = "AU",
  "cairns" = "AU", "canberra" = "AU", "newcastle" = "AU", "wollongong" = "AU", "hobart" = "AU", "sunshine coast" = "AU",
  "bondi" = "AU", "scarborough" = "AU", "noosa" = "AU", "burleigh heads" = "AU", "townsville" = "AU", "auckland" = "NZ",
  "wellington" = "NZ", "christchurch" = "NZ", "tauranga" = "NZ", "mount maunganui" = "NZ", "queenstown" = "NZ", "doha" = "QA",
  "hiratsuka" = "JP", "suma" = "JP", "kobe" = "JP", "osaka" = "JP", "tokyo" = "JP", "shiga" = "JP",
  "yokohama" = "JP", "fukuoka" = "JP", "nagoya" = "JP", "miyazaki" = "JP", "chiba" = "JP", "bangkok" = "TH",
  "phuket" = "TH", "pattaya" = "TH", "hua hin" = "TH", "nakhon si thammarat" = "TH", "chiang mai" = "TH", "krabi" = "TH",
  "songkhla" = "TH", "pingtan" = "CN", "qidong" = "CN", "haikou" = "CN", "shanghai" = "CN", "beijing" = "CN",
  "chengdu" = "CN", "xiamen" = "CN", "shenzhen" = "CN", "guangzhou" = "CN", "sanya" = "CN", "yantai" = "CN",
  "qingdao" = "CN", "nanjing" = "CN", "hangzhou" = "CN", "tianjin" = "CN", "wuhan" = "CN", "dalian" = "CN",
  "bali" = "ID", "jakarta" = "ID", "kuta" = "ID", "surabaya" = "ID", "bandung" = "ID", "semarang" = "ID",
  "kuala lumpur" = "MY", "penang" = "MY", "kuantan" = "MY", "langkawi" = "MY", "johor bahru" = "MY", "singapore" = "SG",
  "manila" = "PH", "cebu" = "PH", "boracay" = "PH", "subic" = "PH", "hanoi" = "VN", "da nang" = "VN",
  "ho chi minh city" = "VN", "nha trang" = "VN", "hai phong" = "VN", "taipei" = "TW", "kaohsiung" = "TW", "taichung" = "TW",
  "seoul" = "KR", "busan" = "KR", "jeju" = "KR", "incheon" = "KR", "hong kong" = "HK", "mumbai" = "IN",
  "delhi" = "IN", "new delhi" = "IN", "chennai" = "IN", "bengaluru" = "IN", "pune" = "IN", "almaty" = "KZ",
  "astana" = "KZ", "nur-sultan" = "KZ", "dubai" = "AE", "abu dhabi" = "AE", "sharjah" = "AE", "muscat" = "OM",
  "riyadh" = "SA", "jeddah" = "SA", "tehran" = "IR", "kish" = "IR", "tel aviv" = "IL", "jerusalem" = "IL",
  "kadikoy" = "TR", "bartin" = "TR", "kusadasi" = "TR", "cesme" = "TR", "mersin" = "TR", "antalya" = "TR",
  "izmir" = "TR", "istanbul" = "TR", "ankara" = "TR", "alanya" = "TR", "gstaad" = "CH", "bern" = "CH",
  "zurich" = "CH", "geneva" = "CH", "lausanne" = "CH", "basel" = "CH", "ostrava" = "CZ", "prague" = "CZ",
  "brno" = "CZ", "dortmund" = "DE", "hamburg" = "DE", "dusseldorf" = "DE", "berlin" = "DE", "munich" = "DE",
  "stuttgart" = "DE", "cologne" = "DE", "frankfurt" = "DE", "kitzbuhel" = "AT", "schladming" = "AT", "vienna" = "AT",
  "klagenfurt" = "AT", "baden" = "AT", "graz" = "AT", "innsbruck" = "AT", "torun" = "PL", "rzeszow" = "PL",
  "warsaw" = "PL", "gdynia" = "PL", "gdansk" = "PL", "krakow" = "PL", "sopot" = "PL", "wroclaw" = "PL",
  "vasto" = "IT", "modena" = "IT", "caorle" = "IT", "corigliano rossano" = "IT", "rome" = "IT", "cagliari" = "IT",
  "jesolo" = "IT", "milan" = "IT", "lignano" = "IT", "sorrento" = "IT", "turin" = "IT", "naples" = "IT",
  "riccione" = "IT", "rimini" = "IT", "bari" = "IT", "paris" = "FR", "nice" = "FR", "marseille" = "FR",
  "lyon" = "FR", "montpellier" = "FR", "la baule" = "FR", "le touquet" = "FR", "lelystad" = "NL", "utrecht" = "NL",
  "amsterdam" = "NL", "the hague" = "NL", "den haag" = "NL", "scheveningen" = "NL", "rotterdam" = "NL", "brussels" = "BE",
  "antwerp" = "BE", "ostend" = "BE", "knokke" = "BE", "espinho" = "PT", "vila real" = "PT", "lisbon" = "PT",
  "porto" = "PT", "vilamoura" = "PT", "faro" = "PT", "cascais" = "PT", "viana do castelo" = "PT", "albufeira" = "PT",
  "fuengirola" = "ES", "madrid" = "ES", "valencia" = "ES", "alicante" = "ES", "barcelona" = "ES", "malaga" = "ES",
  "seville" = "ES", "mallorca" = "ES", "tenerife" = "ES", "tarragona" = "ES", "vigo" = "ES", "stockholm" = "SE",
  "gothenburg" = "SE", "malmo" = "SE", "oslo" = "NO", "bergen" = "NO", "stavanger" = "NO", "kristiansand" = "NO",
  "copenhagen" = "DK", "aarhus" = "DK", "helsinki" = "FI", "tampere" = "FI", "turku" = "FI", "tallinn" = "EE",
  "parnu" = "EE", "riga" = "LV", "jurmala" = "LV", "vilnius" = "LT", "kaunas" = "LT", "klaipeda" = "LT",
  "budapest" = "HU", "siofok" = "HU", "bucharest" = "RO", "constanta" = "RO", "mamaia" = "RO", "plovdiv" = "BG",
  "sofia" = "BG", "varna" = "BG", "burgas" = "BG", "sunny beach" = "BG", "belgrade" = "RS", "novi sad" = "RS",
  "zagreb" = "HR", "split" = "HR", "zadar" = "HR", "rijeka" = "HR", "dubrovnik" = "HR", "ljubljana" = "SI",
  "bled" = "SI", "maribor" = "SI", "zilina" = "SK", "bratislava" = "SK", "kosice" = "SK", "athens" = "GR",
  "thessaloniki" = "GR", "patras" = "GR", "limassol" = "CY", "nicosia" = "CY", "larnaca" = "CY", "paphos" = "CY",
  "valletta" = "MT", "malta" = "MT", "london" = "GB", "manchester" = "GB", "birmingham" = "GB", "glasgow" = "GB",
  "edinburgh" = "GB", "brighton" = "GB", "bournemouth" = "GB", "dublin" = "IE", "cork" = "IE", "obninsk" = "RU",
  "anapa" = "RU", "moscow" = "RU", "saint petersburg" = "RU", "st petersburg" = "RU", "sochi" = "RU", "kropyvnytskyi" = "UA",
  "kyiv" = "UA", "kiev" = "UA", "odesa" = "UA", "odessa" = "UA", "tbilisi" = "GE", "batumi" = "GE",
  "tlaxcala" = "MX", "cancun" = "MX", "mexico city" = "MX", "playa del carmen" = "MX", "puerto vallarta" = "MX", "mazatlan" = "MX",
  "guadalajara" = "MX", "monterrey" = "MX", "veracruz" = "MX", "edmonton" = "CA", "montreal" = "CA", "toronto" = "CA",
  "vancouver" = "CA", "calgary" = "CA", "ottawa" = "CA", "quebec" = "CA", "los angeles" = "US", "huntington beach" = "US",
  "long beach" = "US", "hermosa beach" = "US", "chicago" = "US", "miami" = "US", "san diego" = "US", "manhattan beach" = "US",
  "new york" = "US", "austin" = "US", "fort lauderdale" = "US", "santa monica" = "US", "seaside" = "US", "atlanta" = "US",
  "las vegas" = "US", "rio de janeiro" = "BR", "rio" = "BR", "itapema" = "BR", "brasilia" = "BR", "recife" = "BR",
  "sao paulo" = "BR", "fortaleza" = "BR", "salvador" = "BR", "florianopolis" = "BR", "balneario camboriu" = "BR", "joao pessoa" = "BR",
  "belo horizonte" = "BR", "curitiba" = "BR", "santiago" = "CL", "vina del mar" = "CL", "iquique" = "CL", "la serena" = "CL",
  "buenos aires" = "AR", "mar del plata" = "AR", "cordoba" = "AR", "punta del este" = "UY", "montevideo" = "UY", "lima" = "PE",
  "bogota" = "CO", "cartagena" = "CO", "medellin" = "CO", "cali" = "CO", "asuncion" = "PY", "caracas" = "VE",
  "cape town" = "ZA", "johannesburg" = "ZA", "durban" = "ZA", "pretoria" = "ZA", "cairo" = "EG", "hurghada" = "EG",
  "alexandria" = "EG", "sharm el sheikh" = "EG", "rabat" = "MA", "casablanca" = "MA", "agadir" = "MA", "marrakech" = "MA",
  "tunis" = "TN", "hammamet" = "TN", "sousse" = "TN", "diani" = "KE", "nairobi" = "KE", "mombasa" = "KE",
  "lagos" = "NG", "abuja" = "NG", "nadi" = "FJ", "suva" = "FJ", "denarau" = "FJ", "apia" = "WS",
  "port moresby" = "PG", "thimphu" = "BT", "rarotonga" = "CK", "cook islands" = "CK", "maputo" = "MZ", "kigali" = "RW",
  "entebbe" = "UG", "kampala" = "UG", "bujumbura" = "BI", "juan dolio" = "DO", "punta cana" = "DO",
  "samila" = "TH", "raja ampat" = "ID", "nuvali" = "PH", "pingtung" = "TW", "shangluo" = "CN", "nayarit" = "MX",
  "joao pessoa" = "BR", "jo\u00e3o pessoa" = "BR", "saquarema" = "BR",
  "jo\u00e3o pesso" = "BR", "joao pesso" = "BR", "yunyang" = "CN",
  "bhubeneswar" = "IN", "bhubaneswar" = "IN", "bhubaneshwar" = "IN", "bhubenswar" = "IN", "bhubneswar" = "IN", "bhubenaswar" = "IN"
)
# Country code for place names. Exact match first; then a place followed by extra words ("Wuhan JW"
# -> Wuhan); then a small spelling slip in a longer name ("Bhubenaswar" -> Bhubaneswar).
loc_code <- function(x) {
  x <- tolower(trimws(as.character(x)))
  out <- unname(LOC_COUNTRY[x])
  keys <- names(LOC_COUNTRY)
  for (i in which(is.na(out) & !is.na(x) & nzchar(x))) {
    hit <- keys[startsWith(x[i], paste0(keys, " "))]
    if (length(hit) > 0) { out[i] <- unname(LOC_COUNTRY[hit[which.max(nchar(hit))]]); next }
    if (nchar(x[i]) >= 7) {
      d <- drop(utils::adist(x[i], keys))
      ok <- which(d <= 2 & nchar(keys) >= 7)
      if (length(ok) > 0) out[i] <- unname(LOC_COUNTRY[keys[ok[which.min(d[ok])]]])
    }
  }
  out
}

COUNTRY_NAME <- c(AU = "Australia", NZ = "New Zealand", QA = "Qatar", JP = "Japan", TH = "Thailand", CN = "China", ID = "Indonesia", MY = "Malaysia", SG = "Singapore", PH = "Philippines", VN = "Vietnam", TW = "Chinese Taipei", KR = "South Korea", HK = "Hong Kong", IN = "India", KZ = "Kazakhstan", AE = "United Arab Emirates", OM = "Oman", SA = "Saudi Arabia", IR = "Iran", IL = "Israel", TR = "Turkey", CH = "Switzerland", CZ = "Czech Republic", DE = "Germany", AT = "Austria", PL = "Poland", IT = "Italy", FR = "France", NL = "Netherlands", BE = "Belgium", PT = "Portugal", ES = "Spain", SE = "Sweden", NO = "Norway", DK = "Denmark", FI = "Finland", EE = "Estonia", LV = "Latvia", LT = "Lithuania", HU = "Hungary", RO = "Romania", BG = "Bulgaria", RS = "Serbia", HR = "Croatia", SI = "Slovenia", SK = "Slovakia", GR = "Greece", CY = "Cyprus", MT = "Malta", GB = "United Kingdom", IE = "Ireland", RU = "Russia", UA = "Ukraine", GE = "Georgia", MX = "Mexico", CA = "Canada", US = "United States", BR = "Brazil", CL = "Chile", AR = "Argentina", UY = "Uruguay", PE = "Peru", CO = "Colombia", PY = "Paraguay", VE = "Venezuela", ZA = "South Africa", EG = "Egypt", MA = "Morocco", TN = "Tunisia", KE = "Kenya", NG = "Nigeria", FJ = "Fiji", WS = "Samoa", PG = "Papua New Guinea", BT = "Bhutan", CK = "Cook Islands", MZ = "Mozambique", RW = "Rwanda", UG = "Uganda", BI = "Burundi", DO = "Dominican Republic")
# Flags as small inline SVG pictures (so they show on every computer, unlike flag emoji).
FLAG_SVG <- c(
  AU = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%2300008b%22%20d=%22M0%200h513v342H0z%22/%3E%3Cg%20fill=%22%23FFF%22%3E%3Cpath%20d=%22m188%20212.6%2011%2022.9%2024.7-5.7-11%2022.8%2019.9%2015.8-24.8%205.6.1%2025.4-19.9-15.9-19.8%2015.9.1-25.4-24.8-5.6%2019.9-15.8-11.1-22.8%2024.8%205.7zM385.9%20241.1l5.2%2010.9%2011.8-2.7-5.3%2010.9%209.5%207.5-11.8%202.6v12.2l-9.4-7.6-9.5%207.6.1-12.2-11.8-2.6%209.5-7.5-5.3-10.9%2011.8%202.7zM337.3%20125.1l5.2%2010.9%2011.8-2.7-5.3%2010.9%209.5%207.5-11.8%202.7v12.1l-9.4-7.6-9.5%207.6.1-12.1-11.9-2.7%209.5-7.5-5.3-10.9L332%20136zM385.9%2058.9l5.2%2010.9%2011.8-2.7-5.3%2010.9%209.5%207.5-11.8%202.7v12.1l-9.4-7.6-9.5%207.6.1-12.1-11.8-2.7%209.5-7.5-5.3-10.9%2011.8%202.7zM428.4%20108.6l5.2%2010.9%2011.8-2.7-5.3%2010.9%209.5%207.5-11.8%202.6V150l-9.4-7.6-9.5%207.6v-12.2l-11.8-2.6%209.5-7.5-5.3-10.9%2011.8%202.7zM398%20166.5l4.1%2012.7h13.3l-10.8%207.8%204.2%2012.7-10.8-7.9-10.8%207.9%204.1-12.7-10.7-7.8h13.3z%22/%3E%3C/g%3E%3Cpath%20fill=%22%2300008b%22%20d=%22M0%200h256.5v171H0z%22/%3E%3Cg%20fill=%22%23FFF%22%3E%3Cpath%20d=%22M256.5%200v30.6l-45.3%2025.2h45.3v59.4h-59.2l59.2%2032.9V171h-26.7l-73.7-40.9V171h-55.7v-48.7L12.8%20171H0v-30.6l45.3-25.2H0V55.8h59.2L0%2022.9V0h26.7l73.7%2040.9V0h55.7v48.7L243.7%200z%22/%3E%3Cpath%20d=%22M156.1%20115.2%20256.5%20171v-15.8l-72-40zM100.4%2055.8%200%200v15.8l72%2040z%22/%3E%3C/g%3E%3Cg%20fill=%22red%22%3E%3Cpath%20d=%22M144.3%200h-32.1v69.5H0v32h112.2V171h32.1v-69.5h112.2v-32H144.3z%22/%3E%3Cpath%20d=%22M156.1%20115.2%20256.5%20171v-15.8l-72-40zM72%20115.2l-72%2040V171l100.4-55.8zM100.4%2055.8%200%200v15.8l72%2040zM184.5%2055.8l72-40V0L156.1%2055.8z%22/%3E%3C/g%3E%3C/svg%3E",
  NZ = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23012169%22%20d=%22M0%200h513v342H0z%22/%3E%3Cg%20fill=%22%23D80027%22%20stroke=%22%23FFF%22%20stroke-width=%222%22%20stroke-miterlimit=%2210%22%3E%3Cpath%20d=%22m448.9%20107.7%204.2%2013.1h13.8l-11.1%208.1L460%20142l-11.1-8.1-11.1%208.1%204.2-13.1-11.1-8.1h13.7zM384.7%20253.6l5.1%2015.6h16.4l-13.2%209.7%205%2015.6-13.3-9.7-13.2%209.7%205-15.6-13.3-9.7h16.5zM384.8%2043.4l4.7%2014.6h15.3l-12.4%208.9%204.7%2014.6-12.3-9-12.4%209%204.7-14.6-12.3-8.9H380zM320.6%20129.4l4.7%2014.5h15.3l-12.3%209%204.7%2014.5-12.4-8.9-12.3%208.9%204.7-14.5-12.4-9h15.3z%22/%3E%3C/g%3E%3Cpath%20fill=%22%23012169%22%20d=%22M0%200h256.5v171H0z%22/%3E%3Cg%20fill=%22%23FFF%22%3E%3Cpath%20d=%22M256.5%200v30.6l-45.3%2025.2h45.3v59.4h-59.2l59.2%2032.9V171h-26.7l-73.7-40.9V171h-55.7v-48.7L12.8%20171H0v-30.6l45.3-25.2H0V55.8h59.2L0%2022.9V0h26.7l73.7%2040.9V0h55.7v48.7L243.7%200z%22/%3E%3Cpath%20d=%22M156.1%20115.2%20256.5%20171v-15.8l-72-40zM100.4%2055.8%200%200v15.8l72%2040z%22/%3E%3C/g%3E%3Cg%20fill=%22%23D80027%22%3E%3Cpath%20d=%22M144.3%200h-32.1v69.5H0v32h112.2V171h32.1v-69.5h112.2v-32H144.3z%22/%3E%3Cpath%20d=%22M156.1%20115.2%20256.5%20171v-15.8l-72-40zM72%20115.2l-72%2040V171l100.4-55.8zM100.4%2055.8%200%200v15.8l72%2040zM184.5%2055.8l72-40V0L156.1%2055.8z%22/%3E%3C/g%3E%3C/svg%3E",
  QA = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%238a1538%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200v342h150.3l37.7-19.6-37.7-18.9%2037.7-19-37.7-18.9%2037.7-19-37.7-19%2037.7-18.9-37.7-19%2037.7-19-37.7-18.9%2037.7-19-37.7-18.9%2037.7-19-37.7-19L188%2057l-37.7-19L188%2019.1%20150.3%200z%22/%3E%3C/svg%3E",
  JP = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h512v342H0z%22/%3E%3Ccircle%20fill=%22%23D80027%22%20cx=%22256.5%22%20cy=%22171%22%20r=%2296%22/%3E%3C/svg%3E",
  TH = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%2085.333%20512%20341.333%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%2085.334h512V426.66H0z%22/%3E%3Cpath%20fill=%22%230052B4%22%20d=%22M0%20194.056h512v123.882H0z%22/%3E%3Cg%20fill=%22%23D80027%22%3E%3Cpath%20d=%22M0%2085.334h512v54.522H0zM0%20372.143h512v54.522H0z%22/%3E%3C/g%3E%3C/svg%3E",
  CN = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M0%200h513v342H0z%22/%3E%3Cg%20fill=%22%23FFDA44%22%3E%3Cpath%20d=%22m226.8%20239.2-9.7-15.6-17.9%204.4%2011.9-14.1-9.7-15.6%2017.1%206.9%2011.8-14.1-1.3%2018.4%2017.1%206.9-17.9%204.4zM290.6%2082l-10.1%2015.4%2011.6%2014.3-17.7-4.8-10.1%2015.5-1-18.4-17.7-4.8%2017.2-6.6-1-18.4%2011.6%2014.3zM236.2%2025.4l-2%2018.3%2016.8%207.6-18%203.8-2%2018.3-9.2-16-17.9%203.8%2012.3-13.7-9.2-15.9%2016.8%207.5zM292.8%20161.8l-14.9%2010.9%205.8%2017.5-14.9-10.8-14.9%2011%205.6-17.6-14.9-10.7%2018.4-.1%205.6-17.6%205.8%2017.5zM115%2046.3l17.3%2053.5h56.2l-45.4%2032.9%2017.3%2053.5-45.4-33-45.5%2033%2017.4-53.5-45.5-32.9h56.3z%22/%3E%3C/g%3E%3C/svg%3E",
  ID = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23E00%22%20d=%22M0%200h513v171H0z%22/%3E%3C/svg%3E",
  MY = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cg%20fill=%22%23c00%22%3E%3Cpath%20d=%22M0%200h513v24.4H0zM0%2048.9h513v24.4H0zM0%2097.7h513v24.4H0zM0%20146.6h513V171H0zM0%20195.4h513v24.4H0zM0%20244.3h513v24.4H0zM0%20293.1h513v24.4H0z%22/%3E%3C/g%3E%3Cpath%20fill=%22%23006%22%20d=%22M0%200h256.5v195.4H0z%22/%3E%3Cpath%20d=%22M153.3%2042.1C122.6%2030.7%2088.5%2046.3%2077.1%2077s4.2%2064.8%2034.9%2076.2c13.3%205%2028%205%2041.4%200-30.7%2024.5-75.4%2019.6-100-11.1s-19.6-75.4%2011.1-100c26-20.7%2062.9-20.7%2088.8%200zm26.7%2075-20.6%2023.3%205.4-30.6-31-1.6%2027.3-14.9L143%2068l28.6%2012%208.4-29.9%208.4%2029.9L217%2068l-18%2025.4%2027.3%2014.9-31%201.6%205.4%2030.6-20.7-23.4z%22%20fill=%22%23fc0%22/%3E%3C/svg%3E",
  SG = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20900%20600%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h900v600H0V0z%22/%3E%3Cpath%20fill=%22%23ED2939%22%20d=%22M0%200h900v300H0V0z%22/%3E%3Cg%20fill=%22%23FFF%22%3E%3Cpath%20d=%22M129.7%20150c0-48.8%2029-90.9%2070.6-109.9-3.4-.3-6.8-.5-10.2-.5-61%200-110.4%2049.4-110.4%20110.4s49.4%20110.4%20110.4%20110.4c3.4%200%206.9-.2%2010.2-.5-41.7-19-70.6-61.1-70.6-109.9zM260.9%2090.1l16.9-12.3H257l-6.5-19.9-6.5%2019.9h-20.8l16.9%2012.3-6.5%2019.8%2016.9-12.3%2016.9%2012.3zM298.2%20204.6l16.9-12.2h-20.9l-6.5-19.9-6.4%2019.9h-20.9l16.9%2012.2-6.5%2019.9%2016.9-12.3%2016.9%2012.3z%22/%3E%3Cpath%20d=%22m200.7%20133.8%2016.9-12.3h-20.9l-6.4-19.8-6.5%2019.8h-20.9l16.9%2012.3-6.4%2019.9%2016.9-12.3%2016.9%2012.3zM338.1%20121.5h-20.9l-6.5-19.8-6.4%2019.8h-20.9l16.9%2012.3-6.5%2019.9%2016.9-12.3%2016.9%2012.3-6.4-19.9zM223.7%20204.6l16.9-12.2h-20.9l-6.4-19.9-6.5%2019.9h-20.9l16.9%2012.2-6.4%2019.9%2016.9-12.3%2016.9%2012.3z%22/%3E%3C/g%3E%3C/svg%3E",
  PH = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%230038A8%22%20d=%22M513%200v171H256.5L0%200z%22/%3E%3Cpath%20fill=%22%23CE1126%22%20d=%22M513%20171v171H0l256.5-171z%22/%3E%3Cg%20fill=%22%23FCD116%22%3E%3Cpath%20d=%22m22.1%2033.8%208.5%2011.9%2013.8-4.5-8.6%2011.7%208.5%2011.8-13.8-4.6-8.6%2011.7V57.2L8.2%2052.7%2022%2048.4zM22.1%20270.2l8.5%2011.8%2013.8-4.4-8.6%2011.7%208.5%2011.8-13.8-4.6-8.6%2011.7v-14.6l-13.7-4.5%2013.8-4.3zM210.5%20152l-8.5%2011.8-13.8-4.4%208.6%2011.7-8.4%2011.8%2013.7-4.6%208.6%2011.7v-14.6l13.7-4.5-13.8-4.3z%22/%3E%3Ccircle%20cx=%2295%22%20cy=%22171%22%20r=%2232%22/%3E%3Cpath%20d=%22m95%20171%2011.2%2056.5-3.4%203.4-3.7%203.5-4.2%204.2-4.2-4.2-3.7-3.5-3.4-3.4L95%20171zM95%20171l-11.2-56.5%203.4-3.4%203.7-3.5%204.2-4.2%204.2%204.2%203.7%203.5%203.4%203.4L95%20171zM95%20171l56.5-11.2%203.4%203.4%203.5%203.7%204.2%204.2-4.2%204.2-3.5%203.7-3.4%203.4L95%20171zM95%20171l-56.5%2011.2-3.4-3.4-3.5-3.7-4.2-4.2%204.2-4.2%203.5-3.7%203.4-3.4L95%20171zM95%20171l32-47.9h4.8l5.1.2h5.9v5.9l.2%205.1v4.8L95%20171zM95%20171l-32%2047.9h-4.8l-5.1-.2h-5.9v-5.9l-.2-5.1v-4.8L95%20171zM95%20171l47.9%2032v4.8l-.2%205.1v5.9h-5.9l-5.1.2h-4.8L95%20171zM95%20171l-47.9-32v-4.8l.2-5.1v-5.9h5.9l5.1-.2h4.8L95%20171z%22/%3E%3C/g%3E%3C/svg%3E",
  VN = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%2085.333%20512%20341.333%22%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M196.641%2085.337H0v341.326h512V85.337z%22/%3E%3Cpath%20fill=%22%23FFDA44%22%20d=%22m256%20157.279%2022.663%2069.747H352l-59.332%2043.106%2022.664%2069.749L256%20296.774l-59.332%2043.107%2022.664-69.749L160%20227.026h73.337z%22/%3E%3C/svg%3E",
  TW = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%2085.333%20512%20341.333%22%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M0%2085.337h512v341.326H0z%22/%3E%3Cpath%20fill=%22%230052B4%22%20d=%22M0%2085.337h256V256H0z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M186.435%20170.669%20162.558%20181.9l12.714%2023.125-25.927-4.961-3.286%2026.192L128%20206.993l-18.06%2019.263-3.285-26.192-25.927%204.96%2012.714-23.125-23.877-11.23%2023.877-11.231-12.714-23.125%2025.927%204.96%203.286-26.192L128%20134.344l18.06-19.263%203.285%2026.192%2025.928-4.96-12.715%2023.125z%22/%3E%3Ccircle%20fill=%22%230052B4%22%20cx=%22128%22%20cy=%22170.674%22%20r=%2229.006%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M128%20190.06c-10.692%200-19.391-8.7-19.391-19.391%200-10.692%208.7-19.391%2019.391-19.391%2010.692%200%2019.391%208.7%2019.391%2019.391%200%2010.691-8.699%2019.391-19.391%2019.391z%22/%3E%3C/svg%3E",
  KR = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cg%20stroke=%22%23000%22%20stroke-width=%2214.25%22%3E%3Cpath%20d=%22M84.6%20107.8%20132%2036.6m-29.7%2083%2047.4-71.1m-29.6%2083%2047.4-71.1M345.4%20281.7l47.4-71.1m-29.6%2082.9%2047.4-71.1m-29.6%2083%2047.4-71.1M132%20305.4l-47.4-71.1m65.2%2059.2-47.4-71.1m65.2%2059.3-47.4-71.1M392.8%20131.5l-47.4-71.1m65.2%2059.2-47.4-71.1m65.2%2059.3L381%2036.6%22/%3E%3C/g%3E%3Cg%20stroke=%22%23FFF%22%20stroke-width=%2212.5%22%3E%3Cpath%20d=%22m357.3%20238.2%2059.3%2039.5M117.2%20263.9%20135%20252m222.3-148.2L378%2090m17.8-11.9%2017.8-11.9%22/%3E%3C/g%3E%3Ccircle%20fill=%22%23CA163A%22%20cx=%22256.5%22%20cy=%22171%22%20r=%2285.5%22/%3E%3Cpath%20fill=%22%230E4896%22%20d=%22M185.3%20123.6c-13.1%2019.6-7.8%2046.2%2011.9%2059.3s46.2%207.8%2059.3-11.9%2039.6-24.9%2059.3-11.9c19.6%2013.1%2024.9%2039.6%2011.9%2059.3-26.2%2039.3-79.3%2049.9-118.6%2023.7s-49.9-79.3-23.8-118.5z%22/%3E%3C/svg%3E",
  HK = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%2021%2014%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h21v14H0V0z%22/%3E%3Cpath%20fill=%22%23EE1C25%22%20d=%22M0%200h21v14H0V0z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M12%206.7c-.8-.5-1%20.4-1%200%200-.8.9-1.5%202-1.5s2%20.7%202%201.5c-.9%200-1%20.5-1.5.5-.6%200-.7%200-1.5-.5zm1.2-.2c.1%200%20.2-.1.2-.2s0-.3-.2-.3-.2.1-.2.2.1.3.2.3zm-1.8%202c.2-.9-.7-.8-.3-.9.8-.3%201.7.4%202%201.4.3%201.1%200%202.1-.8%202.4-.3-.9-.8-.8-.9-1.3-.1-.6-.2-.7%200-1.6zm.6%201.1c0%20.1.2.2.3.2.1%200%20.2-.2.2-.3s-.2-.2-.3-.2c-.2%200-.2.2-.2.3zM9.6%208.5c.9-.1.6-.9.8-.6.5.7.2%201.7-.7%202.4-.9.6-2%20.6-2.5%200%20.8-.6.6-1%20.9-1.3.4-.4.5-.5%201.5-.5zm-.9.9c-.1%200-.2.2-.1.3s.3.2.4.1.1-.3%200-.4-.2-.1-.3%200zM9%206.7c.3.9%201%20.3.8.6-.5.7-1.6.7-2.5%200-.9-.6-1.2-1.7-.7-2.4.8.6%201.1.2%201.5.5.4.4.5.4.9%201.3zm-1.1-.6c-.1-.1-.3%200-.4.1s-.1.3%200%20.4c.1.1.3%200%20.3-.1.2-.1.2-.3.1-.4zm2.6-.5c-.7.6.1%201.1-.3%201-.8-.3-1.2-1.4-.8-2.4.3-1%201.3-1.7%202-1.4-.3.9.2%201.1%200%201.6-.1.5-.2.6-.9%201.2zm.2-1.2c0-.1%200-.3-.1-.3s-.3%200-.3.1%200%20.3.2.3c0%20.1.1%200%20.2-.1z%22/%3E%3C/svg%3E",
  IN = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23ff6820%22%20d=%22M0%200h513v114H0V0z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%20114h513v114H0V114z%22/%3E%3Cpath%20fill=%22%23046a38%22%20d=%22M0%20228h513v114H0V228z%22/%3E%3Cpath%20fill=%22none%22%20stroke=%22%2307038d%22%20stroke-width=%224%22%20d=%22M256.5%20136.8c18.9%200%2034.2%2015.3%2034.2%2034.2s-15.3%2034.2-34.2%2034.2-34.2-15.3-34.2-34.2%2015.3-34.2%2034.2-34.2z%22/%3E%3Cg%20stroke=%22%2307038d%22%20stroke-width=%222%22%3E%3Cpath%20d=%22m265.3%20138.2-17.6%2065.7m17.6-65.7-17.6%2065.7M273.5%20141.6l-34%2058.9M280.5%20147l-48%2048M285.9%20154%20227%20188M289.3%20162.2l-65.7%2017.6M290.5%20171h-68M289.3%20179.8l-65.7-17.6M285.9%20188%20227%20154M280.5%20195l-48-48M273.5%20200.4l-34-58.9M265.3%20203.8l-17.6-65.7M256.5%20205v-68M247.7%20203.8l17.6-65.7M239.5%20200.4l34-58.9M232.5%20195l48.1-48.1M227.1%20188l58.9-34M223.7%20179.8l65.7-17.6M222.5%20171h68M223.7%20162.2l65.7%2017.6M227.1%20154l58.9%2034M232.5%20147l48.1%2048.1M239.5%20141.6l34%2058.9M247.7%20138.2l17.6%2065.7%22/%3E%3C/g%3E%3C/svg%3E",
  KZ = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%2336B6CC%22%20d=%22M0%200h513v342H0V0z%22/%3E%3Ccircle%20fill=%22%23FFD400%22%20cx=%22256.5%22%20cy=%22170.9%22%20r=%2268.4%22/%3E%3Cpath%20fill=%22%23FFD400%22%20d=%22m256.5%20251.5-27.9%2041.7-7.1-49.7-43.2%2025.5%2015.2-47.8-50%204.2%2034.4-36.5-46.9-18%2046.8-18-34.4-36.5%2050%204.2-15.2-47.8%2043.2%2025.4%207.1-49.7%2027.9%2041.7%2027.9-41.7%207.1%2049.7%2043.2-25.4-15.2%2047.8%2050-4.2-34.3%2036.6%2046.8%2017.9-46.8%2018%2034.4%2036.5-50-4.2%2015.2%2047.8-43.2-25.4-7.1%2049.7c0-.1-27.9-41.8-27.9-41.8zm0-.8c44.1%200%2079.9-35.8%2079.9-79.9S300.6%2091%20256.5%2091s-79.9%2035.8-79.9%2079.9%2035.8%2079.8%2079.9%2079.8zM22.8%2028.3c0-3.2%202.4-5.7%205.7-5.7h11.3c3.2%200%205.7%202.4%205.7%205.7v11.3c.1%203.1-2.4%205.7-5.6%205.7H28.5c-3.1%200-5.7-2.5-5.7-5.6V28.3zm0%2045.7c0-3.2%202.4-5.7%205.7-5.7h11.3c3.2%200%205.7%202.4%205.7%205.7v11.3c.1%203.1-2.4%205.7-5.6%205.7H28.5c-3.1%200-5.7-2.5-5.7-5.6V74zm0%2045.6c0-3.2%202.4-5.7%205.7-5.7h11.3c3.2%200%205.7%202.4%205.7%205.7v11.3c.1%203.1-2.4%205.7-5.6%205.7H28.5c-3.1%200-5.7-2.5-5.7-5.6v-11.4zm0%2045.6c0-3.2%202.4-5.7%205.7-5.7h11.3c3.2%200%205.7%202.4%205.7%205.7v11.3c.1%203.1-2.4%205.7-5.6%205.7H28.5c-3.1%200-5.7-2.5-5.7-5.6v-11.4zm0%2045.7c0-3.2%202.4-5.7%205.7-5.7h11.3c3.2%200%205.7%202.4%205.7%205.7v11.3c.1%203.1-2.4%205.7-5.6%205.7H28.5c-3.1%200-5.7-2.5-5.7-5.6v-11.4zm0%2045.6c0-3.2%202.4-5.7%205.7-5.7h11.3c3.2%200%205.7%202.4%205.7%205.7v11.3c.1%203.1-2.4%205.7-5.6%205.7H28.5c-3.1%200-5.7-2.5-5.7-5.6v-11.4zm0%2045.6c0-3.2%202.4-5.7%205.7-5.7h11.3c3.2%200%205.7%202.4%205.7%205.7v11.3c.1%203.1-2.4%205.7-5.6%205.7H28.5c-3.1%200-5.7-2.5-5.7-5.6v-11.4zm22.8-22.8c0-3.2%202.4-5.7%205.7-5.7h11.3c3.2%200%205.7%202.4%205.7%205.7v11.3c.1%203.1-2.4%205.7-5.6%205.7H51.3c-3.1%200-5.7-2.5-5.7-5.6v-11.4zm0-45.6c0-3.2%202.4-5.7%205.7-5.7h11.3c3.2%200%205.7%202.4%205.7%205.7V245c.1%203.1-2.4%205.7-5.6%205.7H51.3c-3.1%200-5.7-2.5-5.7-5.6v-11.4zm0-45.7c0-3.2%202.4-5.7%205.7-5.7h11.3c3.2%200%205.7%202.4%205.7%205.7v11.3c.1%203.1-2.4%205.7-5.6%205.7H51.3c-3.1%200-5.7-2.5-5.7-5.6V188zm0-45.6c0-3.2%202.4-5.7%205.7-5.7h11.3c3.2%200%205.7%202.4%205.7%205.7v11.3c.1%203.1-2.4%205.7-5.6%205.7H51.3c-3.1%200-5.7-2.5-5.7-5.6v-11.4zm0-45.6c0-3.2%202.4-5.7%205.7-5.7h11.3c3.2%200%205.7%202.4%205.7%205.7v11.3c.1%203.1-2.4%205.7-5.6%205.7H51.3c-3.1%200-5.7-2.5-5.7-5.6V96.8zm0-45.6c0-3.2%202.4-5.7%205.7-5.7h11.3c3.2%200%205.7%202.4%205.7%205.7v11.3c.1%203.1-2.4%205.7-5.6%205.7H51.3c-3.1%200-5.7-2.5-5.7-5.6V51.2z%22/%3E%3C/svg%3E",
  AE = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%2300843d%22%20d=%22M0%200h513v114H0z%22/%3E%3Cpath%20d=%22M0%20228h513v114H0z%22/%3E%3Cpath%20fill=%22%23c8102e%22%20d=%22M0%200h171v342H0z%22/%3E%3C/svg%3E",
  OM = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M138%200h377v114H138z%22/%3E%3Cpath%20fill=%22%234A7C3A%22%20d=%22M138%20230h377v114H138z%22/%3E%3Cg%20fill=%22none%22%20stroke=%22%23FFF%22%20stroke-width=%2210%22%20stroke-miterlimit=%222%22%3E%3Cpath%20d=%22M40.3%2035.2s37.1%2048%2050.8%2054.5c13.7%206.5%2017.1%205.7%2017.1%205.7%22/%3E%3Cpath%20d=%22M100%2035.2S62.9%2080.6%2053.3%2087.6c-9.6%207-18.7%207.8-18.7%207.8M51.7%2065.3h37.9M70.7%2035.2v30.1%22/%3E%3C/g%3E%3C/svg%3E",
  SA = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20d=%22M0%200h513v342H0z%22%20fill=%22%23fff%22/%3E%3Cg%20fill=%22%2300512e%22%3E%3Cpath%20d=%22M0%200v342h513V0zm218%2076q1%202-2%205-3%202-1%204%203%204%200%206-2%201-5-1-6-6%200-14%206-4%208%200m-102%202%201%206q0%204-2%204-5%201-5-6l2-4zm39%201%201%202q-1%204-5%204-5%200-6-4c0-4%207-6%2010-2m47%202q3%204%202%209c-1%202-22%2019-24%2019q-3%200-4-4l6-6%206-5v-3c-5-10%207-18%2014-10m35-3q3%201%200%207-2%208-6%206c-3-1-3%2014%200%2019q2%204%207-1c2-3%202-5%202-15%200-12%200-13%202-13q5-2%205%2013%201%2011%203%2013%203%206%206%203%203-2-1-12-3-12%201-16h9q2-2%209%201l6%202%201-2q4-4%206-1l3%2017c3%2016%203%2016%207%2024l15%2030q1%206-4%205l-8-14-6-12%201%2020c1%2021%201%2023-4%2023q-4%202-4-15l-1-27-1-16-9-13c-8-12-8-13-11-13q-6-1-2%206l2%207q0%204%203%202%206-2%206%203-1%204-8%205l-5%202-5%202q-6%200-10-3-2-3-5%201-5%205-12%202-5-1-7-10l-1-3-1%203q-3%207-9%208-7%200-9-11-3-10%202-10%204-1%205%207l2%206q1%200%204-7%206-17%2013-12h1c-1-1%202-10%204-11zm-97%2010%202%2016%201%209h4q5%202%206-1c2-1%202-2-1-11l-3-12%203-1%2011%205V82q4-2%206%201l3%2023%201%2020h2q5%200%205%205%201%206%203%200%203-9%208-2%201%203%202%200%203-7%204-6c5%200%206%207%201%2013q-3%203-7%203l-6%201q-5%204-10%200l-2-2v5c0%2021-16%2042-33%2042q-21-1-23-21%200-5%202-6%204-1%206%206%201%2012%2012%2013%2014%202%2024-15%206-11%201-5-12%2018-28%2011-7-5-9-17-2-6%201-7%205-3%206%206%201%2012%2010%2012%207%200%2013-8%205-8-1-7-11-1-8-12%208-11%2017-5l3%202-1-12-4-22q-3%201%200%207c2%206%202%206%200%2010l-5%205q-3%203-7%201h-5l-1%2016c-1%2019-1%2020-4%2021-4%201-4-2-4-19l1-15-3%201q-3%201-6-2c-2-2-2-2-3-14l-1-12q-2-1-2%2010l-1%2013q-3%206-8%204c-3-2-4-4-7-15q-4-15%202-14%204-1%205%208l1%205%201-6q0-13%209-12l6%202c2%203%202%204%202%2014l1%2011%202-1%201-8-2-16q-3-12%202-11%203-1%205%207m163-3q4%2010%201%2013-4%203-7-7-3-11%202-10zm12-3%203%207q2%206%201%208v16l2%2027c2%2022%202%2021%206%2021h3l-1-5-2-23-3-33c-2-16-1-19%203-19%203%200%208%2014%206%2016v24c5%2047%205%2048%200%2047q-3-2-1%204l2%206q2%201%205-9%207-18%2010-16%203%200%207%205%204%207%207%207%204-1%201-33l-1-21-10-12-9-15q0-5%208-1%205%202%206%206l2%206q3%204%201-4%200-10%203-10c4%200%209%2010%207%2013l-1%208q1%208%204%2012l3%203-2-15c-2-16-2-19%201-20q3%200%205%204l4%205h2q6-4%208%209%200%208-4%208-3%200-4-6%201-8-3-5c-1%202-1%203%201%2019l2%2017%205%207c6%2010%2012%2021%2011%2022q-2%203-5%202l-5-8-5-8%201%208c0%2011%200%2011-3%2011q-5%203-5-7l-1-16c0-8-1-10-4-15l-4-5v19c1%2021%200%2025-5%2028q-6%205-13-3l-4-5-4%209q-6%2014-11%2015-9-1-11-16-1-8-5-1c-3%205-12%2013-19%2017q-8%204-8-2-1-2%206-6c9-5%2017-14%2017-18l-5-78q2-4%205-1m89%205%204%206q1%201-2%203l-2%202%204%2024q4%2025%204%2035c0%2010%200%2011-3%2017q-7%2013-19%2014-8%200-7-2-2-4%207-6%2015-2%2014-23a708%20708%200%200%200-8-75c3-2%203-1%208%205m-211%2019%201%204q0%203%202%202%205%200%205%204c0%204-9%206-13%202-4-5%200-17%205-12m108%201h2l4-1q4%202%200%207-7%206-11-1v-5q3-2%205%200m55%202q3%204-1%206-2%200-1%205t-1%206q-1%202-10-6-8-7-6-9%203-4%207%200l2%202%202-3q5-3%208-1m-131%2013c3%202%206%2014%206%2017q-1%206%206%201l10-4q5-1%207-4%204-9%2010-12%2010%200%2011%209%200%207-16%2013l-2%201%2013%201c16%200%2016%200%2013%209q-2%207-4%207l-10%202q-19%203-17%209%201%202%204%203%206%203%203%207l-7%201q-13-2-21-10l-3-3-2%203q-7%2010-19%2013-10%202-15-10l-5%202q-18%2010-19%208l-2-3c0-2%201-2%2015-11l9-6q1-3%205-4c3%201%2010-5%2012-9q3-6-1-15l-2-8q1-5%206-6c3%200%208%205%208%207q-1%204-4%203v1l1%2010c1%209-1%2013-10%2021l-7%206%202%203q5%209%2015-2%2010-8%2010-23%200-10-6-24v-4q3-4%206%201m17%202q2%203%204%200%2011-3%205%205c-4%205-12%205-15-1v-4zm118%205%201%202q1%202-7%208c-8%206-9%207-11%205q-5-4%206-10c8-6%208-6%2011-5m-229%203q3%202-10%2010-12%208-13%203-5-3%209-10%2013-8%2014-3m229%2010c3%202%204%209%203%2011q-3%203-6%201c-2-2-3-11-1-13q1-2%204%201m-172%207q3%203%202%207%201%205-3%205-3%201-3-3l-2-4q-3-3-1-6%204-2%207%201m-79%209%201%208q0%209%203%206%204-1%204%203-1%207-7%207-7-1-7-14-1-9%202-10zm168%2012q0%204%203%202t4%203q-2%206-8%208l-4-2q-3-3-4-2-4%200-5-4l5-6q7-6%207-4%203%201%202%205m102%203q4%204%201%209-7%207-7-4t6-5m-42%2073c0%202%201%202%2012%202q24-1%2022%2011%200%207-6%2010c-4%201-31%202-34%200q-2-1-2-6v-4h-82l-74-1c-16%200-28-10-28-10h92c91%200%2092-1%2092-2q-1-3%204-5c5-2%204%204%204%205%22/%3E%3Cpath%20d=%22m195%2086%201%201%201-1-1-1q-2%200-1%201m84%205q-2%202%201%205l3%203-1-4-1-5zm-125%2045q-3%203-1%204%205-1%206-4zm110-7q-4%205%200%203%206-4%202-4zm-31%2030q0%206%204%208l5%204q3%202%202-3%200-3%204-7%204-3%202-4l-13-3h-5zm104%20101q-1%203%2013%202c11%200%2013%200%2014-2l-13-1z%22/%3E%3C/g%3E%3C/svg%3E",
  IR = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h512v342H0z%22/%3E%3Cpath%20fill=%22%236DA544%22%20d=%22M0%200h513v114H0z%22/%3E%3Cg%20fill=%22%23D80027%22%3E%3Cpath%20d=%22M0%20227.9h513v114H0zM278.8%20134.8c.1%202%208.7%2026.2%204.4%2039.4-6.6%2020.3-15.8%2021.8-19.8%2024.5V134l-6.9-4.2-6.9%204.2v64.7c-4-2.7-12.4-2.4-19.8-24.5-4.3-12.7%205.7-37.3%205.8-39.2%200%200-9.5%208.1-15.8%2024-5.9%2014.8%201.9%2049.6%2029.5%2054.8%202.3.4%204.7%205.6%207.2%205.6%202.1%200%204.1-5.2%206-5.5%2028.4-4.6%2035-41.7%2029.9-55.6-5.4-14.6-13.6-23.5-13.6-23.5z%22/%3E%3C/g%3E%3Cg%20fill=%22%23FFF%22%20opacity=%22.5%22%3E%3Cpath%20d=%22M44.6%2098.9h22.3v24.4H44.6zM0%2098.9h22.3v24.4H0zM89.2%2098.9h22.3v24.4H89.2zM133.8%2098.9h22.3v24.4h-22.3zM178.4%2098.9h22.3v24.4h-22.3zM223%2098.9h22.3v24.4H223zM267.7%2098.9H290v24.4h-22.3zM312.3%2098.9h22.3v24.4h-22.3zM356.9%2098.9h22.3v24.4h-22.3zM401.5%2098.9h22.3v24.4h-22.3zM446.1%2098.9h22.3v24.4h-22.3zM490.7%2098.9H513v24.4h-22.3zM44.6%20216.9h22.3v25.5H44.6zM0%20216.9h22.3v25.5H0zM89.2%20216.9h22.3v25.5H89.2zM133.8%20216.9h22.3v25.5h-22.3zM178.4%20216.9h22.3v25.5h-22.3zM223%20216.9h22.3v25.5H223zM267.7%20216.9H290v25.5h-22.3zM312.3%20216.9h22.3v25.5h-22.3zM356.9%20216.9h22.3v25.5h-22.3zM401.5%20216.9h22.3v25.5h-22.3zM446.1%20216.9h22.3v25.5h-22.3zM490.7%20216.9H513v25.5h-22.3z%22/%3E%3C/g%3E%3C/svg%3E",
  IL = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cg%20fill=%22%232E52B2%22%3E%3Cpath%20d=%22M340.6%20122.4h-56.1l-28-48.6-28%2048.6h-56.1l28%2048.6-28%2048.6h56.1l28%2048.6%2028-48.6h56.1l-28-48.6%2028-48.6zM293.2%20171%20276%20204.2h-38.9L219.8%20171l17.2-33.2h38.9l17.3%2033.2zm-36.7-71.8%2011.9%2023.3h-23.9l12-23.3zm-58.3%2038.6h23.9l-10.8%2021-13.1-21zm0%2066.4%2013-22.1%2011.9%2022.1h-24.9zm58.3%2037.5-11.9-22.1h23.9l-12%2022.1zm59.4-37.5h-25l11.9-22.1%2013.1%2022.1zm-26.1-66.4h26.1l-13%2022.1-13.1-22.1zM0%2021.3h512V64H0zM0%20277.3h512V320H0z%22/%3E%3C/g%3E%3C/svg%3E",
  TR = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23E30A17%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M259.7%20118.6c-13.1-9.5-29-14.6-45.3-14.5-40.8%200-73.8%2030.8-73.8%2068.9s33.1%2068.9%2073.8%2068.9c17.1%200%2032.9-5.4%2045.3-14.5-30%2038.6-85.7%2045.6-124.3%2015.5s-45.6-85.7-15.5-124.3%2085.7-45.6%20124.3-15.5c5.8%204.5%2011%209.8%2015.5%2015.5zm39.9%2065.8-18.1%2021.9%201.2-28.4-26.4-10.4%2027.3-7.6%201.8-28.3%2015.6%2023.7%2027.5-7.1-17.5%2022%2015.3%2023.9-26.7-9.7z%22/%3E%3C/svg%3E",
  CH = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20768%20512%22%3E%3Cpath%20fill=%22red%22%20d=%22M0%200h768v512H0V0z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M336%2096h96v112h112v96H432v112h-96V304H224v-96h112V96z%22/%3E%3C/svg%3E",
  CZ = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%2311457e%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23d7141a%22%20d=%22M513%20171v171H0l256.5-171z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M513%200v171H256.5L0%200z%22/%3E%3C/svg%3E",
  DE = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20d=%22M0%200h513v114H0z%22/%3E%3Cpath%20fill=%22%23FFDA44%22%20d=%22M0%20228h513v114H0z%22/%3E%3C/svg%3E",
  AT = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%20114h513v114H0z%22/%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M0%200h513v114H0zM0%20228h513v114H0z%22/%3E%3C/svg%3E",
  PL = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23dc143c%22%20d=%22M0%20171h513v171H0z%22/%3E%3C/svg%3E",
  IT = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23F4F5F0%22%20d=%22M342%200H0v341.3h512V0z%22/%3E%3Cpath%20fill=%22%23008C45%22%20d=%22M0%200h171v342H0z%22/%3E%3Cpath%20fill=%22%23CD212A%22%20d=%22M342%200h171v342H342z%22/%3E%3C/svg%3E",
  FR = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%2300318A%22%20d=%22M0%200h171v342H0z%22/%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M342%200h171v342H342z%22/%3E%3C/svg%3E",
  NL = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%20114h513v114H0z%22/%3E%3Cpath%20fill=%22%23cd1f2a%22%20d=%22M0%200h513v114H0z%22/%3E%3Cpath%20fill=%22%231d4185%22%20d=%22M0%20228h513v114H0z%22/%3E%3C/svg%3E",
  BE = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23fdda25%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20d=%22M0%200h171v342H0z%22/%3E%3Cpath%20fill=%22%23ef3340%22%20d=%22M342%200h171v342H342z%22/%3E%3C/svg%3E",
  PT = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22red%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23060%22%20d=%22M197%200v342H0V0z%22/%3E%3Ccircle%20fill=%22%23FF0%22%20cx=%22197.1%22%20cy=%22171%22%20r=%2264%22/%3E%3Cpath%20fill=%22red%22%20d=%22M161.1%20139v40c0%2019.9%2016.1%2036%2036%2036s36-16.1%2036-36v-40h-72z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M197.1%20191c-6.6%200-12-5.4-12-12v-16h24v16c0%206.6-5.3%2012-12%2012z%22/%3E%3C/svg%3E",
  ES = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%2022.5%2015%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h22.5v15H0V0z%22/%3E%3Cpath%20fill=%22%23D03433%22%20d=%22M0%200h22.5v4H0V0zm0%2011h22.5v4H0v-4z%22/%3E%3Cpath%20fill=%22%23FBCA46%22%20d=%22M0%204h22.5v7H0V4z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M7.8%207h1v.5h-1V7z%22/%3E%3Cpath%20fill=%22%23A41517%22%20d=%22M7.2%208.5c0%20.3.3.5.6.5s.6-.2.6-.5L8.5%207H7.1l.1%201.5zM6.6%207c0-.3.2-.5.4-.5h1.5c.3%200%20.5.2.5.4V7l-.1%201.5c-.1.6-.5%201-1.1%201-.6%200-1-.4-1.1-1L6.6%207z%22/%3E%3Cpath%20fill=%22%23A41517%22%20d=%22M6.8%207.5h2V8h-.5l-.5%201-.5-1h-.5v-.5zM5.3%206h1v3.5h-1V6zm4%200h1v3.5h-1V6zm-2.5-.5c0-.3.2-.5.5-.5h1c.3%200%20.5.2.5.5v.2c0%20.2-.1.3-.3.3H7c-.1%200-.2-.1-.2-.2v-.3z%22/%3E%3C/svg%3E",
  SE = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23004F8E%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23F6C500%22%20d=%22M192.4.3h-64.2v138.8H0v64.1h128.2V342h64.2V203.2H513v-64.1H192.4z%22/%3E%3C/svg%3E",
  NO = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23ba0c2f%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M513%20211H202.6v131h-79.9V211H0v-80h122.7V0h79.9v131H513v61.4z%22/%3E%3Cpath%20fill=%22%2300205b%22%20d=%22M513%20149.6v42.8H184V342h-42.7V192.4H0v-42.8h141.3V0H184v149.6z%22/%3E%3C/svg%3E",
  DK = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23c60c30%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M190%200h-60v140H0v60h130v142h60V200h323v-60H190z%22/%3E%3C/svg%3E",
  FI = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%232E52B2%22%20d=%22M513%20129.3V212H203.7v130H121V212H0v-82.7h121V0h82.7v129.3z%22/%3E%3C/svg%3E",
  EE = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23111%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23368FD8%22%20d=%22M0%200h513v114H0z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%20228h513v114H0z%22/%3E%3C/svg%3E",
  LV = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cg%20fill=%22%23A2001D%22%3E%3Cpath%20class=%22st1%22%20d=%22M0%200h513v127.6H0zM0%20214.4h513V342H0z%22/%3E%3C/g%3E%3C/svg%3E",
  LT = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%236DA544%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23FFDA44%22%20d=%22M0%200h513v114H0z%22/%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M0%20228h513v114H0z%22/%3E%3C/svg%3E",
  HU = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M0%200h513v114H0z%22/%3E%3Cpath%20fill=%22%236DA544%22%20d=%22M0%20228h513v114H0z%22/%3E%3C/svg%3E",
  RO = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23002b7f%22%20d=%22M0%200h171v342H0z%22/%3E%3Cpath%20fill=%22%23fcd116%22%20d=%22M171%200h171v342H171z%22/%3E%3Cpath%20fill=%22%23ce1126%22%20d=%22M342%200h171v342H342z%22/%3E%3C/svg%3E",
  BG = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%2300966e%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v114H0z%22/%3E%3Cpath%20fill=%22%23d62612%22%20d=%22M0%20228h513v114H0z%22/%3E%3C/svg%3E",
  RS = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23c6363c%22%20d=%22M0%200h513v114H0z%22/%3E%3Cpath%20fill=%22%230c4076%22%20d=%22M0%20114h513v114H0z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%20228h513v114H0z%22/%3E%3Cpath%20fill=%22%23c6363c%22%20d=%22M120%2096.8v85.1c0%2048.4%2063.3%2063.3%2063.3%2063.3s63.3-14.8%2063.3-63.3V96.8H120z%22/%3E%3Cg%20fill=%22%23edb92e%22%3E%3Cpath%20d=%22M146.1%20111.6h74.2V82l-14.8%207.4-22.3-22.3L161%2089.4%20146.1%2082zM231.7%20193.8l-48.3-48.2-48.2%2048.2%2015.7%2015.7%2032.5-32.5%2032.5%2032.5z%22/%3E%3C/g%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M231.7%20148.7h-22.5c1.3-2.2%202-4.7%202-7.4%200-8.2-6.6-14.8-14.8-14.8-5.7%200-10.6%203.2-13.1%207.8-2.5-4.7-7.4-7.8-13.1-7.8-8.2%200-14.8%206.6-14.8%2014.8%200%202.7.7%205.2%202%207.4h-22.1c0%208.2%207.1%2014.8%2015.3%2014.8h-.6c0%208.2%206.6%2014.8%2014.8%2014.8%200%207.3%205.2%2013.3%2012.1%2014.6l-11.7%2026.4c5.6%202.3%2011.7%203.5%2018.1%203.5s12.5-1.3%2018.1-3.5L189.9%20193c6.9-1.3%2012.1-7.3%2012.1-14.6%208.2%200%2014.8-6.6%2014.8-14.8h-.5c8.2%200%2015.4-6.7%2015.4-14.9z%22/%3E%3C/svg%3E",
  HR = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M0%200h513v114H0z%22/%3E%3Cpath%20fill=%22%230052B4%22%20d=%22M0%20228h513v114H0z%22/%3E%3Cg%20fill=%22%23338AF3%22%3E%3Cpath%20d=%22M309.3%20113.2v-44l17.5-14.4%2017.7%2014.4v44zM203.7%20113.2v-44l-17.3-14.4-17.9%2014.4v44zM238.9%20113.2v-44l17.6-14.4%2017.6%2014.4v44z%22/%3E%3C/g%3E%3Cg%20fill=%22%230052B4%22%3E%3Cpath%20d=%22M309.3%20113.2h-35.2v-44l17.5-14.4%2017.7%2014.4zM238.9%20113.2h-35.2v-44l17.5-14.4%2017.7%2014.4z%22/%3E%3C/g%3E%3Cpath%20stroke=%22%23D80027%22%20fill=%22%23FFF%22%20d=%22M168.5%20113.2v101.9c0%2024.3%2014.4%2046.2%2035.4%2059.4%2021.3%2013.4%2042.1%2014.7%2052.6%2014.7s31.4-1.7%2052.6-14.8c21-13%2035.4-35.1%2035.4-59.3V113.2h-176z%22/%3E%3Cg%20fill=%22%23D80027%22%3E%3Cpath%20d=%22M168.5%20113.2h35.2v35.2h-35.2zM238.9%20113.2h35.2v35.2h-35.2zM309.3%20113.2h35.2v35.2h-35.2zM203.7%20148.4h35.2v35.2h-35.2zM274.1%20148.4h35.2v35.2h-35.2zM168.5%20183.6h35.2v35.2h-35.2zM203.7%20218.8h35.2V254h-35.2zM238.9%20183.6h35.2v35.2h-35.2zM309.3%20183.6h35.2v35.2h-35.2zM274.1%20218.8h35.2V254h-35.2zM309.3%20274.3c8.6-5.4%2016.2-12.3%2022-20.3h-22v20.3zM181.7%20254c5.8%208%2013.3%2014.9%2022%2020.4V254h-22zM238.9%20254v33.7c7.2%201.2%2013.3%201.5%2017.6%201.5%204.3%200%2010.4-.3%2017.6-1.6V254h-35.2z%22/%3E%3C/g%3E%3C/svg%3E",
  SI = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20240%20160%22%3E%3Cpath%20fill=%22%23FF0D0B%22%20d=%22M0%200h240v160H0V0z%22/%3E%3Cpath%20fill=%22%230E55BD%22%20d=%22M0%200h240v106.7H0V0z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h240v53.3H0V0z%22/%3E%3Cpath%20fill=%22%230E55BD%22%20d=%22M99.5%2030.8c-12.4-5.5-26.4-5.5-38.8%200-2.2%2028.7%204.4%2044.8%2019.3%2048.7%2014.9-3.9%2021.5-20%2019.5-48.7z%22/%3E%3Cg%20fill=%22%23FF0%22%3E%3Cpath%20d=%22m82%2037.1-1.5.1-.5-1.3-.5%201.3-1.5-.1.8%201.2-.8%201.2%201.5-.2.5%201.2.5-1.2%201.5.2-.8-1.2zM76.5%2029.7l-1.4.2-.6-1.4-.6%201.4-1.4-.2.8%201.2-.8%201.2%201.4-.1.6%201.3.6-1.3%201.4.1-.8-1.2zM87.5%2029.7l-1.4.2-.6-1.4-.6%201.4-1.4-.2.8%201.2-.8%201.2%201.4-.1.6%201.3.6-1.3%201.4.1-.8-1.2z%22/%3E%3C/g%3E%3Cpath%20fill=%22%23FFF%22%20d=%22m87.9%2048.7-3.1%204.1-4.7-9.3-4.7%209.3-3.1-4.1-7.9%2010.4c0%20.5.1.9.3%201.5%202.1%207.6%208%2013.7%2015.5%2016.3%207.5-2.5%2013.3-8.7%2015.5-16.3.1-.4.3-.9.3-1.5l-8.1-10.4z%22/%3E%3Cpath%20fill=%22%230E55BD%22%20d=%22M64.5%2060.5c.8%202.8%203.7%204.4%206.4%203.6.4-.1.8-.3%201.2-.5%201.6-.9%203.6-.9%205.2%200s3.6.9%205.2%200%203.6-.9%205.2%200c2.5%201.5%205.7.5%207.1-1.9.3-.4.4-.8.5-1.2l.3.1v3.9c-.9%200-1.9.3-2.7.7-1.6.9-3.6.9-5.2%200s-3.6-.9-5.2%200-3.6.9-5.2%200-3.6-.9-5.2%200-3.6.9-5.2%200c-.8-.4-1.7-.7-2.7-.7v-3.9%22/%3E%3Cpath%20fill=%22%230E55BD%22%20d=%22M64.5%2063.6c.8%202.8%203.7%204.4%206.4%203.6.4-.1.8-.3%201.2-.5%201.6-.9%203.6-.9%205.2%200s3.6.9%205.2%200%203.6-.9%205.2%200c2.5%201.5%205.7.5%207.1-1.9.3-.4.4-.8.5-1.2l.3.1v3.9c-.9%200-1.9.3-2.7.7-1.6.9-3.6.9-5.2%200s-3.6-.9-5.2%200-3.6.9-5.2%200-3.6-.9-5.2%200-3.6.9-5.2%200c-.8-.4-1.7-.7-2.7-.7v-3.9%22/%3E%3Cpath%20fill=%22%23FF0D0B%22%20d=%22m99.5%2030.8-1.6%2024.8c-.7%2010.5-7.8%2019.7-17.9%2022.9-10.1-3.2-17.2-12.3-17.9-22.9l-1.6-24.8c-.5.3-.9.4-1.5.7l1.5%2024.1C61.3%2066.9%2069.1%2076.7%2080%2080c10.9-3.3%2018.7-13.1%2019.3-24.4l1.5-24.1c-.4-.3-.9-.6-1.3-.7z%22/%3E%3C/svg%3E",
  SK = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%2085.333%20512%20341.333%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%2085.337h512v341.326H0z%22/%3E%3Cpath%20fill=%22%230052B4%22%20d=%22M0%20196.641h512v118.717H0z%22/%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M0%20315.359h512v111.304H0z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M129.468%20181.799v85.136c0%2048.429%2063.267%2063.267%2063.267%2063.267S256%20315.362%20256%20266.935v-85.136H129.468z%22/%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M146.126%20184.294v81.941c0%205.472%201.215%2010.64%203.623%2015.485h85.97c2.408-4.844%203.623-10.012%203.623-15.485v-81.941h-93.216z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M221.301%20241.427h-21.425v-14.283h14.284v-14.283h-14.284v-14.284h-14.283v14.284h-14.282v14.283h14.282v14.283h-21.426v14.284h21.426v14.283h14.283v-14.283h21.425z%22/%3E%3Cpath%20fill=%22%230052B4%22%20d=%22M169.232%20301.658c9.204%205.783%2018.66%209.143%2023.502%2010.636%204.842-1.494%2014.298-4.852%2023.502-10.636%209.282-5.833%2015.79-12.506%2019.484-19.939a24.878%2024.878%200%200%200-14.418-4.583c-1.956%200-3.856.232-5.682.657-3.871-8.796-12.658-14.94-22.884-14.94-10.227%200-19.013%206.144-22.884%2014.94a25.048%2025.048%200%200%200-5.682-.657%2024.88%2024.88%200%200%200-14.418%204.583c3.691%207.433%2010.198%2014.106%2019.48%2019.939z%22/%3E%3C/svg%3E",
  GR = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cg%20fill=%22%230d5eaf%22%3E%3Cpath%20d=%22M0%200h513v38H0zM0%2076h513v38H0zM0%20152h513v38H0zM0%20228h513v38H0zM0%20304h513v38H0z%22/%3E%3Cpath%20d=%22M0%200h190v190H0z%22/%3E%3C/g%3E%3Cg%20fill=%22%23FFF%22%3E%3Cpath%20d=%22M0%2076h190v38H0z%22/%3E%3Cpath%20d=%22M76%200h38v190H76z%22/%3E%3C/g%3E%3C/svg%3E",
  CY = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23DB7D00%22%20d=%22M141.7%20154.7s.2%2067.1%2074.7%2065.3l4.5%2013.9h8.9s-7.4-41.1%2060.1-41.5c0%200%200-27.6%2027.6-27.6H359s-66-51.8%2058.9-118l1.8-13.1s-129.9%2071-198.9%2057.2c0%200%2010.7%2042.5-10.8%2042.5-10.8%200-9.7-8.1-32.3-8.1-18.7%200-17.3%2019.7-26.3%2019.5-8.9-.2-18.8-12.3-19.6-10.2-.7%202.1%209.9%2020.1%209.9%2020.1z%22/%3E%3Cg%20fill=%22%23006651%22%3E%3Cpath%20d=%22M237.2%20308.1c6.9-5%2013-6.6%2022.4-8.3s19.4-4.4%2024.6-5.8-17.7%206.6-23.5%208.3c-5.8%201.6-23.5%205.8-23.5%205.8zM275.1%20293.4c-1.9-11.9%202.8-24.3%2013.5-29.3%202.5%208.6-5.2%2023.2-13.5%2029.3zM293.3%20287.2c-5.8-9.8%204-22.6%2011.1-28.8%203.3%206-2.5%2023.7-11.1%2028.8zM310.2%20279.6c-6.2-8.4%201.1-23.2%208.8-29%203.1%208.2.1%2023.2-8.8%2029zM327.1%20269c-5.6-8-1.7-20.4%206.3-28.4%205.8%206.6.9%2021-6.3%2028.4zM340.6%20258.3c-4.7-7.5%201.1-25.4%208.6-30.4%203.3%206.6.8%2025.4-8.6%2030.4zM351.4%20255.5c-1.4-10.8%2017.4-22.7%2025.2-22.4-.9%208.9-8.9%2018.6-25.2%2022.4zM340.9%20267.7c8.8-9.1%2026-9.1%2032.1-7.2-1.7%205.3-21.9%2016.9-32.1%207.2z%22/%3E%3Cpath%20d=%22M328.7%20276.8c12.4-3.3%2020.5-6.1%2027.9%201.7-5.2%206.6-25.4%204.7-27.9-1.7zM311%20284.8c11.9-6.4%2026.3%203%2028.5%208.6-13.3%205.5-28.7-7.2-28.5-8.6zM294.7%20294c10.8-4.1%2023.2%201.4%2028.2%207.5-5.8%202.7-21%205.7-28.2-7.5zM279.8%20298.7c12.4-1.4%2024.4%208%2027%2013.4-15.9%201.5-22-3.2-27-13.4zM275.8%20308.1c-6.9-5-13-6.6-22.4-8.3-9.4-1.7-19.4-4.4-24.6-5.8-5.3-1.4%2017.7%206.6%2023.5%208.3%205.8%201.6%2023.5%205.8%2023.5%205.8zM237.9%20293.4c1.9-11.9-2.8-24.3-13.5-29.3-2.5%208.6%205.2%2023.2%2013.5%2029.3zM219.7%20287.2c5.8-9.8-4-22.6-11.1-28.8-3.3%206%202.5%2023.7%2011.1%2028.8zM202.8%20279.6c6.2-8.4-1.1-23.2-8.8-29-3.1%208.2-.1%2023.2%208.8%2029zM185.9%20269c5.6-8%201.7-20.4-6.3-28.4-5.8%206.6-.9%2021%206.3%2028.4zM172.4%20258.3c4.7-7.5-1.1-25.4-8.6-30.4-3.3%206.6-.8%2025.4%208.6%2030.4zM161.6%20255.5c1.4-10.8-17.4-22.7-25.2-22.4.9%208.9%208.9%2018.6%2025.2%2022.4zM172.1%20267.7c-8.8-9.1-26-9.1-32.1-7.2%201.7%205.3%2021.9%2016.9%2032.1%207.2z%22/%3E%3Cpath%20d=%22M184.3%20276.8c-12.4-3.3-20.5-6.1-27.9%201.7%205.2%206.6%2025.4%204.7%2027.9-1.7zM202%20284.8c-11.9-6.4-26.3%203-28.5%208.6%2013.3%205.5%2028.7-7.2%2028.5-8.6zM218.3%20294c-10.8-4.1-23.2%201.4-28.2%207.5%205.8%202.7%2021%205.7%2028.2-7.5zM233.2%20298.7c-12.4-1.4-24.4%208-27%2013.4%2015.9%201.5%2022-3.2%2027-13.4z%22/%3E%3C/g%3E%3C/svg%3E",
  MT = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23cf142b%22%20d=%22M256%200h256.5v342H256z%22/%3E%3Cpath%20stroke=%22%23cf142b%22%20stroke-width=%2210%22%20d=%22M101.2%2068.2V33H66v35.2H30.8v35.2H66v35.2h35.2v-35.2h35.2V68.2z%22/%3E%3Cpath%20fill=%22%23fff%22%20stroke=%22%23acacac%22%20stroke-width=%225%22%20d=%22M101.2%2068.2V33H66v35.2H30.8v35.2H66v35.2h35.2v-35.2h35.2V68.2z%22/%3E%3Ccircle%20cx=%2285%22%20cy=%2285%22%20r=%2226%22%20fill=%22none%22%20stroke=%22%23acacac%22%20stroke-width=%225%22/%3E%3Ccircle%20cx=%2285%22%20cy=%2285%22%20r=%2218%22%20fill=%22%23dedede%22%20stroke=%22%23acacac%22%20stroke-width=%225%22/%3E%3C/svg%3E",
  GB = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cg%20fill=%22%23FFF%22%3E%3Cpath%20d=%22M0%200h513v341.3H0V0z%22/%3E%3Cpath%20d=%22M311.7%20230%20513%20341.3v-31.5L369.3%20230h-57.6zM200.3%20111.3%200%200v31.5l143.7%2079.8h56.6z%22/%3E%3C/g%3E%3Cg%20fill=%22%23012169%22%3E%3Cpath%20d=%22M393.8%20230%20513%20295.7V230H393.8zm-82.1%200L513%20341.3v-31.5L369.3%20230h-57.6zm146.9%20111.3-147-81.7v81.7h147zM90.3%20230%200%20280.2V230h90.3zm110%2014.2v97.2H25.5l174.8-97.2zM118.2%20111.3%200%2045.6v65.7h118.2zm82.1%200L0%200v31.5l143.7%2079.8h56.6zM53.4%200l147%2081.7V0h-147zM421.7%20111.3%20513%2061.1v50.2h-91.3zm-110-14.2V0h174.9L311.7%2097.1z%22/%3E%3C/g%3E%3Cg%20fill=%22%23c8102e%22%3E%3Cpath%20d=%22M288%200h-64v138.7H0v64h224v138.7h64V202.7h224v-64H288V0z%22/%3E%3Cpath%20d=%22M311.7%20230%20513%20341.3v-31.5L369.3%20230h-57.6zM143.7%20230%200%20309.9v31.5L200.3%20230h-56.6zM200.3%20111.3%200%200v31.5l143.7%2079.8h56.6zM368.3%20111.3%20513%2031.5V0L311.7%20111.3h56.6z%22/%3E%3C/g%3E%3C/svg%3E",
  IE = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%236DA544%22%20d=%22M0%200h171v342H0z%22/%3E%3Cpath%20fill=%22%23FF9811%22%20d=%22M342%200h171v342H342z%22/%3E%3C/svg%3E",
  RU = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v114H0z%22/%3E%3Cpath%20fill=%22%230039a6%22%20d=%22M0%20114h513v114H0z%22/%3E%3Cpath%20fill=%22%23d52b1e%22%20d=%22M0%20228h513v114H0z%22/%3E%3C/svg%3E",
  UA = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%2085.333%20512%20341.333%22%3E%3Cpath%20fill=%22%23FFDA44%22%20d=%22M0%2085.337h512v341.326H0z%22/%3E%3Cpath%20fill=%22%23338AF3%22%20d=%22M0%2085.337h512V256H0z%22/%3E%3C/svg%3E",
  GE = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%2022.5%2015%22%3E%3Cpath%20fill=%22%23fff%22%20d=%22M0%200h22.5v15H0z%22/%3E%3Cpath%20fill=%22%23eb000e%22%20d=%22M9.8%206H0v3h9.8v6h3V9h9.8V6h-9.8V0h-3v6z%22/%3E%3Cpath%20fill=%22%23eb000e%22%20d=%22m17.3%202.7-.2-1.2h1l-.2%201.2%201.2-.2v1l-1.2-.2.2%201.2h-1l.2-1.2-1.2.2v-1l1.2.2zm-12.7%200-.2-1.2h1l-.2%201.2%201.2-.2v1l-1.2-.2.2%201.2h-1l.2-1.2-1.2.2v-1l1.2.2zm0%209-.2-1.2h1l-.2%201.2%201.2-.2v1l-1.2-.2.2%201.2h-1l.2-1.2-1.2.2v-1l1.2.2zm12.7%200-.2-1.2h1l-.2%201.2%201.2-.2v1l-1.2-.2.2%201.2h-1l.2-1.2-1.2.2v-1l1.2.2z%22/%3E%3C/svg%3E",
  MX = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23dc2339%22%20d=%22M342%200H0v341.3h513V0z%22/%3E%3Cpath%20fill=%22%2311865d%22%20d=%22M0%200h171v342H0z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M171%200h171v342H171z%22/%3E%3Cpath%20fill=%22%238C9157%22%20d=%22M195.8%20171.2c0%2021.6%2011.5%2041.7%2030.3%2052.5%205.8%203.4%2013.2%201.4%2016.6-4.4%203.4-5.8%201.4-13.2-4.4-16.6-11.3-6.5-18.2-18.5-18.2-31.5%200-6.7-5.4-12.1-12.1-12.1-6.7%200-12.2%205.4-12.2%2012.1zm93.4%2051.1c17.5-11.1%2028-30.4%2028-51.1%200-6.7-5.4-12.1-12.1-12.1s-12.1%205.4-12.1%2012.1c0%2012.4-6.3%2024-16.8%2030.7-5.7%203.5-7.5%2010.9-4.1%2016.7s10.9%207.5%2016.7%204.1c0-.2.2-.3.4-.4z%22/%3E%3Cellipse%20fill=%22%23C59262%22%20cx=%22256.5%22%20cy=%22159.1%22%20rx=%2224.3%22%20ry=%2236.4%22/%3E%3C/svg%3E",
  CA = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cg%20fill=%22red%22%3E%3Cpath%20d=%22M0%200h142v342H0zM371%200h142v342H371zM306.5%20206l50.4-25.2-25.2-12.6V143l-50.4%2025.2%2025.2-50.4h-25.2L256.1%2080l-25.2%2037.8h-25.2l25.2%2050.4-50.4-25.2v25.2l-25.2%2012.6%2050.4%2025.2-12.6%2025.2h50.4V269h25.2v-37.8h50.4z%22/%3E%3C/g%3E%3C/svg%3E",
  US = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cg%20fill=%22%23D80027%22%3E%3Cpath%20d=%22M0%200h513v26.3H0zM0%2052.6h513v26.3H0zM0%20105.2h513v26.3H0zM0%20157.8h513v26.3H0zM0%20210.5h513v26.3H0zM0%20263.1h513v26.3H0zM0%20315.7h513V342H0z%22/%3E%3C/g%3E%3Cpath%20fill=%22%232E52B2%22%20d=%22M0%200h256.5v184.1H0z%22/%3E%3Cg%20fill=%22%23FFF%22%3E%3Cpath%20d=%22m47.8%20138.9-4-12.8-4.4%2012.8H26.2l10.7%207.7-4%2012.8%2010.9-7.9%2010.6%207.9-4.1-12.8%2010.9-7.7zM104.1%20138.9l-4.1-12.8-4.2%2012.8H82.6l10.7%207.7-4%2012.8%2010.7-7.9%2010.8%207.9-4-12.8%2010.7-7.7zM160.6%20138.9l-4.3-12.8-4%2012.8h-13.5l11%207.7-4.2%2012.8%2010.7-7.9%2011%207.9-4.2-12.8%2010.7-7.7zM216.8%20138.9l-4-12.8-4.2%2012.8h-13.3l10.8%207.7-4%2012.8%2010.7-7.9%2010.8%207.9-4.3-12.8%2011-7.7zM100%2075.3l-4.2%2012.8H82.6L93.3%2096l-4%2012.6%2010.7-7.8%2010.8%207.8-4-12.6%2010.7-7.9h-13.4zM43.8%2075.3l-4.4%2012.8H26.2L36.9%2096l-4%2012.6%2010.9-7.8%2010.6%207.8L50.3%2096l10.9-7.9H47.8zM156.3%2075.3l-4%2012.8h-13.5l11%207.9-4.2%2012.6%2010.7-7.8%2011%207.8-4.2-12.6%2010.7-7.9h-13.2zM212.8%2075.3l-4.2%2012.8h-13.3l10.8%207.9-4%2012.6%2010.7-7.8%2010.8%207.8-4.3-12.6%2011-7.9h-13.5zM43.8%2024.7l-4.4%2012.6H26.2l10.7%207.9-4%2012.7L43.8%2050l10.6%207.9-4.1-12.7%2010.9-7.9H47.8zM100%2024.7l-4.2%2012.6H82.6l10.7%207.9-4%2012.7L100%2050l10.8%207.9-4-12.7%2010.7-7.9h-13.4zM156.3%2024.7l-4%2012.6h-13.5l11%207.9-4.2%2012.7%2010.7-7.9%2011%207.9-4.2-12.7%2010.7-7.9h-13.2zM212.8%2024.7l-4.2%2012.6h-13.3l10.8%207.9-4%2012.7%2010.7-7.9%2010.8%207.9-4.3-12.7%2011-7.9h-13.5z%22/%3E%3C/g%3E%3C/svg%3E",
  BR = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23009b3a%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23fedf00%22%20d=%22m256.5%2019.3%20204.9%20151.4L256.5%20322%2050.6%20170.7z%22/%3E%3Ccircle%20fill=%22%23FFF%22%20cx=%22256.5%22%20cy=%22171%22%20r=%2280.4%22/%3E%3Cpath%20fill=%22%23002776%22%20d=%22M215.9%20165.7c-13.9%200-27.4%202.1-40.1%206%20.6%2043.9%2036.3%2079.3%2080.3%2079.3%2027.2%200%2051.3-13.6%2065.8-34.3-24.9-31-63.2-51-106-51zM334.9%20186c.9-5%201.5-10.1%201.5-15.4%200-44.4-36-80.4-80.4-80.4-33.1%200-61.5%2020.1-73.9%2048.6%2010.9-2.2%2022.1-3.4%2033.6-3.4%2046.8.1%2089%2019.5%20119.2%2050.6z%22/%3E%3C/svg%3E",
  CL = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M196%200h317v171H196z%22/%3E%3Cpath%20fill=%22%230037A1%22%20d=%22M0%200h196v171H0z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M98%2024.5%20113.1%2071H162l-39.6%2028.7%2015.2%2046.5L98%20117.5l-39.6%2028.7%2015.2-46.5L34%2071h48.9z%22/%3E%3C/svg%3E",
  AR = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h512v342H0z%22/%3E%3Cpath%20fill=%22%23338AF3%22%20d=%22M0%200h512v114H0zM0%20228h512v114H0z%22/%3E%3Ccircle%20fill=%22%23FFDA44%22%20stroke=%22%23d6ab00%22%20stroke-width=%225%22%20cx=%22256.5%22%20cy=%22171%22%20r=%2240%22/%3E%3C/svg%3E",
  UY = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cg%20fill=%22%230038a8%22%3E%3Cpath%20d=%22M0%2038h513v38H0zM0%20114h513v38H0zM0%20190h513v38H0zM0%20266h513v38H0z%22/%3E%3C/g%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h256.5v190H0z%22/%3E%3Cpath%20fill=%22%23FED443%22%20d=%22m128.3%20138.7-15.1%2022.6-3.8-26.9L86%20148.2l8.2-25.9-27.2%202.2%2018.6-19.8L60.3%2095l25.4-9.7L67%2065.5l27.1%202.3-8.2-25.9%2023.4%2013.8%203.9-26.9%2015.1%2022.6%2015.1-22.6%203.8%2026.9%2023.4-13.8-8.2%2025.9%2027.1-2.2-18.6%2019.8%2025.4%209.7-25.4%209.7%2018.6%2019.8-27.1-2.2%208.2%2025.9-23.4-13.8-3.9%2026.9-15-22.7zm0-.5c23.9.9%2044-17.6%2044.9-41.5.9-23.9-17.6-44-41.5-44.9h-3.4c-23.9.8-42.6%2020.8-41.8%2044.6.6%2022.8%2019%2041.1%2041.8%2041.8zm0-10.6c-18.8%200-34-15.2-34-34s15.2-34%2034-34%2034%2015.2%2034%2034-15.3%2034-34%2034z%22/%3E%3C/svg%3E",
  PE = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cg%20fill=%22%23D80027%22%3E%3Cpath%20d=%22M0%200h171v342H0zM342%200h171v342H342z%22/%3E%3C/g%3E%3Cpath%20fill=%22%2300A854%22%20d=%22M224.3%20119c4.3%207.6-17.1%2071.9-6.5%2087.8s21.9%2022.4%2038.2%2022.4c16.3%200%2030.7-6.8%2039.6-24.7s-14.2-76.3-6.8-85.4c7.4-9.1%2029.3%208.5%2035.5%2035.2%206.2%2026.7-8.4%2060.2-20.7%2070-12.3%209.7-20.3%209.7-47.6%209.7s-32.4-1.4-45-10.7c-12.5-9.4-28.9-35.8-22.7-67.3%206.2-31.7%2031.7-44.6%2036-37z%22/%3E%3Cpath%20fill=%22%23D91023%22%20stroke=%22%23E7CA00%22%20stroke-width=%222%22%20d=%22M272.6%20218.9H240c-7.5%200-13.6-6.1-13.6-13.6v-45c0-7.5%206.1-13.6%2013.6-13.6h32.6c7.5%200%2013.6%206.1%2013.6%2013.6v45c.1%207.5-6%2013.6-13.6%2013.6z%22/%3E%3Cellipse%20fill=%22%23E7CA00%22%20cx=%22256.4%22%20cy=%22200.9%22%20rx=%2225%22%20ry=%2213.2%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M256.4%20147.6v35.1h28.9c0-38.3%203.9-35.1-28.9-35.1z%22/%3E%3Cpath%20fill=%22%23007EA8%22%20d=%22M256.4%20147.6v35.1h-28.9c0-37.9-3.7-35.1%2028.9-35.1z%22/%3E%3Cpath%20fill=%22%23947245%22%20d=%22M270.1%20158.1h1.6v21.5h-1.6z%22/%3E%3Ccircle%20fill=%22%23D18219%22%20stroke=%22%23FFF%22%20cx=%22241.8%22%20cy=%22165.2%22%20r=%228.1%22/%3E%3Cellipse%20fill=%22none%22%20stroke=%22%2300A854%22%20stroke-width=%226%22%20cx=%22256.4%22%20cy=%22122.2%22%20rx=%2220.5%22%20ry=%2216.5%22/%3E%3Cellipse%20fill=%22none%22%20stroke=%22%23E7CA00%22%20stroke-width=%223%22%20cx=%22256.4%22%20cy=%22122.2%22%20rx=%2220.5%22%20ry=%2216.5%22/%3E%3Ccircle%20fill=%22%23E7CA00%22%20cx=%22270.9%22%20cy=%22163.1%22%20r=%228.9%22/%3E%3C/svg%3E",
  CO = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFDA44%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M0%20256.5h513V342H0z%22/%3E%3Cpath%20fill=%22%230052B4%22%20d=%22M0%20171h513v85.5H0z%22/%3E%3C/svg%3E",
  PY = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23D52B1E%22%20d=%22M0%200h513v114H0z%22/%3E%3Cpath%20fill=%22%230038A8%22%20d=%22M0%20228h513v114H0z%22/%3E%3Cpath%20fill=%22%23009B3A%22%20d=%22m279.7%20148-8.7%208.7c3.7%203.7%206%208.8%206%2014.5%200%2011.3-9.2%2020.5-20.5%2020.5s-20.5-9.2-20.5-20.5c0-5.7%202.3-10.8%206-14.5l-8.7-8.7c-5.9%205.9-9.6%2014.1-9.6%2023.2%200%2018.1%2014.7%2032.8%2032.8%2032.8s32.8-14.7%2032.8-32.8c0-9.1-3.7-17.3-9.6-23.2z%22/%3E%3Cpath%20fill=%22%23FEDF00%22%20stroke=%22%23000%22%20d=%22m256.5%20157.2%203.2%209.9h10.5l-8.5%206.2%203.2%209.9-8.4-6.2-8.4%206.2%203.2-9.9-8.5-6.2h10.5z%22/%3E%3Ccircle%20fill=%22none%22%20stroke=%22%23000%22%20stroke-width=%222%22%20cx=%22256.5%22%20cy=%22171%22%20r=%2245%22/%3E%3C/svg%3E",
  VE = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%2022.5%2015%22%3E%3Cpath%20fill=%22%23FFCE00%22%20d=%22M0%200h22.5v5H0z%22/%3E%3Cpath%20fill=%22%23203899%22%20d=%22M0%205h22.5v5H0z%22/%3E%3Cpath%20fill=%22%23D82B2B%22%20d=%22M0%2010h22.5v5H0z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22m12.13%205.38.14.46.45.14-.39.27.01.48-.38-.29-.45.15.15-.44-.28-.38h.47zM10.36%205.38l.27.39h.47l-.28.38.15.45-.45-.16-.38.28.01-.47-.39-.28.45-.13zM13.8%205.94l-.01.48.39.27-.46.14-.14.45-.27-.38h-.48l.29-.38-.15-.45.45.16zM8.69%205.96l.4.27.44-.18-.13.46.3.36-.47.02-.26.4-.16-.44-.46-.12.37-.3zM15.24%207.13l-.2.44.25.4-.47-.05-.31.36-.1-.46-.43-.18.41-.24.03-.47.35.31zM15.43%208.25l.21.43.47.07-.34.33.08.46-.42-.22-.42.22.08-.46-.34-.33.47-.07zM7%208.2l.21.43.47.06-.34.33.08.47L7%209.27l-.42.22.08-.47-.34-.33.47-.06zM7.31%207.05l.45.14.38-.29v.48l.39.26-.45.15-.13.46-.28-.38-.47.01.27-.38z%22/%3E%3C/svg%3E",
  ZA = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%2085.333%20512%20341.333%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%2085.337h512v341.326H0z%22/%3E%3Cpath%20d=%22M114.024%20256.001%200%20141.926v228.17z%22/%3E%3Cpath%20fill=%22%23ffb915%22%20d=%22M161.192%20256%200%2094.7v47.226l114.024%20114.075L0%20370.096v47.138z%22/%3E%3Cpath%20fill=%22%23007847%22%20d=%22M509.833%20289.391c.058-.44.804-.878%202.167-1.318v-65.464H222.602L85.33%2085.337H0V94.7L161.192%20256%200%20417.234v9.429h85.33l137.272-137.272h287.231z%22/%3E%3Cpath%20fill=%22%23000c8a%22%20d=%22M503.181%20322.783H236.433l-103.881%20103.88H512v-103.88z%22/%3E%3Cpath%20fill=%22%23e1392d%22%20d=%22M503.181%20189.217H512V85.337H132.552l103.881%20103.88z%22/%3E%3C/svg%3E",
  EG = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M0%200h513v114H0z%22/%3E%3Cpath%20d=%22M0%20228h513v114H0z%22/%3E%3Cpath%20fill=%22%23C09300%22%20d=%22M220.3%20204.4s0-58.4%204.5-64.7c3.1-4.3%2016.8%205.2%2022.7%204.5%200%200%204.2-7.5%204.5-12%20.3-4.6-1.1-7.6-4.9-6.2%200%200-1.2-2.1.5-3.3%201.6-1.2%205.6.1%205.6.1s-.5-1%201.6-.9c2.9.2%207.2%201.4%207.4%205.6.2%203.1.3%207.7.4%208.7.7%206.8%202.7%208.7%202.7%208.7s18.4-9.2%2022-5.2c3.3%203.8%204.5%2064.7%204.5%2064.7l-18.1-16.8%2012.1%2029.5s-14.4%202.4-28.9%202.4c-14.5%200-31.1-4.2-31.1-4.2l13.8-28.2-19.3%2017.3z%22/%3E%3C/svg%3E",
  MA = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23d12a46%22%20d=%22M0%20.3V342h513V.3z%22/%3E%3Cpath%20fill=%22%23316525%22%20d=%22M359.8%20148.9h-73.3l-22.7-69.7-22.7%2069.7h-73.3l59.3%2043.1-22.7%2069.7%2059.3-43.1%2059.3%2043.1-22.5-69.7%2059.3-43.1zm-116.1%2037.7%207.7-23.6h24.8l7.7%2023.6-20.1%2014.6-20.1-14.6zm27.9-37.7H256l7.8-24%207.8%2024zm24.3%2029-4.8-14.9h25.3l-20.5%2014.9zM236.6%20163l-4.8%2014.9-20.5-14.9h25.3zm-5.3%2061.8%207.8-24%2012.6%209.2-20.4%2014.8zm44.5-14.9%2012.6-9.2%207.8%2024-20.4-14.8z%22/%3E%3C/svg%3E",
  TN = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%2085.333%20512%20341.333%22%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M0%2085.331h512v341.337H0z%22/%3E%3Ccircle%20fill=%22%23FFF%22%20cx=%22256%22%20cy=%22255.994%22%20r=%2296%22/%3E%3Cg%20fill=%22%23D80027%22%3E%3Cpath%20d=%22m267.826%20219.291%2016.47%2022.695%2026.673-8.649-16.496%2022.676%2016.468%2022.695-26.664-8.681-16.495%2022.676.017-28.04-26.664-8.682%2026.674-8.648z%22/%3E%3Cpath%20d=%22M277.818%20312.724c-31.33%200-56.727-25.397-56.727-56.727s25.397-56.727%2056.727-56.727c9.769%200%2018.96%202.47%2026.985%206.819-12.589-12.31-29.804-19.909-48.803-19.909-38.558%200-69.818%2031.259-69.818%2069.818s31.26%2069.818%2069.818%2069.818c18.999%200%2036.215-7.599%2048.803-19.909-8.026%204.347-17.216%206.817-26.985%206.817z%22/%3E%3C/g%3E%3C/svg%3E",
  KE = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20d=%22M0%200h512v90.579H0z%22/%3E%3Cpath%20fill=%22%23496E2D%22%20d=%22M0%20251h513v91H0z%22/%3E%3Cpath%20fill=%22%23A2001D%22%20d=%22M0%20114h513v114H0z%22/%3E%3Cg%20fill=%22%23FFF%22%3E%3Cpath%20d=%22m323.3%2054.5-25.6-11.8L256%20137l-41.7-94.3-25.6%2011.8%2051.8%20116.2-51.8%20116.2%2025.6%2011.8%2041.7-94.4%2041.7%2094.4%2025.6-11.8-51.8-116.2z%22/%3E%3Cpath%20d=%22M273.4%2065.6c-9.9-10.8-17.4-17-17.4-17s-7.5%206.2-17.4%2017v210.1c9.9%2010.8%2017.4%2017%2017.4%2017s7.5-6.2%2017.4-17V65.6z%22/%3E%3C/g%3E%3Cg%20fill=%22%23A2001D%22%3E%3Cpath%20d=%22M209%20105.9v129.5c10.5%2018.5%2023.3%2033.7%2032.9%2043.8V62.1c-9.6%2010.1-22.4%2025.3-32.9%2043.8zM303%20105.9c-10.5-18.5-23.3-33.7-32.9-43.8v217.2c9.6-10.1%2022.4-25.3%2032.9-43.8V105.9z%22/%3E%3C/g%3E%3Cpath%20d=%22M303%20105.9v129.5c10.6-18.8%2018.8-41%2018.8-64.8s-8.2-45.9-18.8-64.7zM209%20105.9v129.5c-10.6-18.8-18.8-41-18.8-64.8s8.2-45.9%2018.8-64.7z%22/%3E%3C/svg%3E",
  NG = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cg%20fill=%22%23008751%22%3E%3Cpath%20d=%22M0%200h171v342H0zM342%200h171v342H342z%22/%3E%3C/g%3E%3C/svg%3E",
  FJ = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%2362B5E5%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23F3F3F3%22%20d=%22M307.1%20127.1v92c0%2061.6%2080.5%2080.5%2080.5%2080.5s80.4-19%2080.4-80.6v-92l-80.5-23-80.4%2023.1z%22/%3E%3Cpath%20fill=%22%23c8102e%22%20d=%22M468%20132.8V98.3H307.1v34.5h69v69h-69v23h69V296c6.9%202.5%2011.5%203.5%2011.5%203.5s4.6-1.1%2011.5-3.5v-71.2h69v-23h-69v-69H468z%22/%3E%3Cpath%20fill=%22%23012169%22%20d=%22M0%200h256.5v171H0z%22/%3E%3Cg%20fill=%22%23FFF%22%3E%3Cpath%20d=%22M256.5%200v30.6l-45.3%2025.2h45.3v59.4h-59.2l59.2%2032.9V171h-26.7l-73.7-40.9V171h-55.7v-48.7L12.8%20171H0v-30.6l45.3-25.2H0V55.8h59.2L0%2022.9V0h26.7l73.7%2040.9V0h55.7v48.7L243.7%200z%22/%3E%3Cpath%20d=%22M156.1%20115.2%20256.5%20171v-15.8l-72-40zM100.4%2055.8%200%200v15.8l72%2040z%22/%3E%3C/g%3E%3Cg%20fill=%22%23D80027%22%3E%3Cpath%20d=%22M144.3%200h-32.1v69.5H0v32h112.2V171h32.1v-69.5h112.2v-32H144.3z%22/%3E%3Cpath%20d=%22M156.1%20115.2%20256.5%20171v-15.8l-72-40zM72%20115.2l-72%2040V171l100.4-55.8zM100.4%2055.8%200%200v15.8l72%2040zM184.5%2055.8l72-40V0L156.1%2055.8z%22/%3E%3C/g%3E%3C/svg%3E",
  WS = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%2085.333%20512%20341.333%22%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M0%2085.331h512v341.337H0z%22/%3E%3Cpath%20fill=%22%230052B4%22%20d=%22M0%2085.331h256v170.663H0z%22/%3E%3Cg%20fill=%22%23FFF%22%3E%3Cpath%20d=%22m165.483%20181.79%202.764%208.504h8.939l-7.232%205.254%202.763%208.503-7.234-5.255-7.233%205.255%202.763-8.503-7.233-5.254h8.94zM120.579%20115.007l4.606%2014.173h14.9l-12.055%208.757%204.605%2014.171-12.056-8.758-12.054%208.758%204.605-14.171-12.056-8.757h14.901zM165.101%20129.848l4.606%2014.172h14.9l-12.055%208.757%204.604%2014.173-12.055-8.76-12.054%208.76%204.604-14.173-12.055-8.757h14.9zM129.909%20189.211l4.606%2014.172h14.9l-12.055%208.758%204.604%2014.171-12.055-8.759-12.054%208.759%204.604-14.171-12.055-8.758h14.9zM90.899%20152.108l4.605%2014.173h14.9l-12.055%208.757%204.604%2014.173-12.054-8.76-12.055%208.76%204.604-14.173-12.055-8.757h14.9z%22/%3E%3C/g%3E%3C/svg%3E",
  PG = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23C8102E%22%20d=%22M0%200h513v342%22/%3E%3Cg%20fill=%22%23FFF%22%3E%3Cpath%20d=%22m153.7%20225%202.7%208.5h9l-7.2%205.2%202.7%208.6-7.2-5.3-7.3%205.3%202.8-8.6-7.3-5.2h9zM128.4%20105l5.2%2016h16.8l-13.6%209.9%205.2%2016-13.6-9.9-13.6%209.9%205.2-16-13.6-9.9h16.8zM128.4%20265.3l5.2%2016h16.8l-13.6%209.9%205.2%2016-13.6-9.9-13.6%209.9%205.2-16-13.6-9.9h16.8zM179.1%20169.2l5.2%2016h16.8l-13.6%209.9%205.2%2016-13.6-9.9-13.6%209.9%205.2-16-13.6-9.9h16.8zM71.8%20173.3l5.2%2016h16.8l-13.6%209.9%205.2%2015.9-13.6-9.8-13.6%209.8%205.2-15.9-13.6-9.9h16.8z%22/%3E%3C/g%3E%3Cg%20fill=%22%23FFCD00%22%3E%3Cpath%20d=%22M288%2079.9s33%2013.8%2030%2019.7c-2.9%205.9-17.4-7.1-30-3.5-12.7%203.5-28.6%2032.4-28.6%2032.4s18.6%202.7%2034.2%201.5c15.6-1.2%2019.7-7.4%2019.7-7.4s.7%2015.3%2012.7%2024.3c18.2%2013.6%2056.2%2022.3%2056.2%2022.3s.6-6.5-2.7-20.7-8-21.4-8-21.4%2055.7%2038.3%2051.2%2059.3-30.1%2019.6-30.1%2019.6%2028.4%2012.5%2037.4-13.5c12.4-35.6-42.4-65.2-42.4-65.2s6.5%203.1%2017.1%204.6%2020.3-.3%2020.3-.3-13.8-43.6-29.2-52.1c-15.3-8.5-37.1-.9-37.1-.9s9.1-5.9%2010-15.9c.9-10-3.5-24.1-3.5-24.1-50.1%2021.2-21.2%2041.2-33%2049.2-2%201.4-9.5-9.9-18.8-8.2-11.5%201.8-25.4.3-25.4.3z%22/%3E%3Cpath%20d=%22M404.7%20131.8s15.3%2017.7%208.2%2035.9c-7.1%2018.3-37.7%2013.5-37.7%2013.5s24.7%2013.9%2040.6-5.3-2.4-43.6-2.4-43.6l-8.7-.5z%22/%3E%3C/g%3E%3C/svg%3E",
  BT = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FF7415%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23FFDA44%22%20d=%22M513%200H0v342%22/%3E%3Cpath%20fill=%22none%22%20stroke=%22%23FFF%22%20stroke-width=%2242%22%20stroke-miterlimit=%2210%22%20d=%22M128.7%20255.5s35%2054%2067.3%2032.4c56.9-37.9-68.9-108.6-2.9-152.6%2058.3-38.8%2076.6%20103.5%20137.6%2062.8%2059-39.3-64.7-111.4-9.2-148.4%2033.4-22.2%2067.1%2032.6%2067.1%2032.6%22/%3E%3C/svg%3E",
  CK = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23012169%22%20d=%22M0%200h513v342H0z%22/%3E%3Cg%20fill=%22%23FFF%22%3E%3Cpath%20d=%22m384%2071.4%205.3%2016.2h17.1l-13.9%2010.1%205.3%2016.2-13.8-10-13.8%2010%205.3-16.2-13.9-10.1h17.1zM313.8%20100.5l15.2%207.7%2012.1-12.1-2.7%2016.9%2015.3%207.8-16.9%202.6-2.7%2016.9-7.8-15.2-16.8%202.7%2012.1-12.1zM284.7%20170.7l16.3-5.3v-17.1l10%2013.8%2016.3-5.3-10.1%2013.9%2010.1%2013.8-16.3-5.3-10%2013.8v-17.1zM313.8%20240.9l7.7-15.3-12-12%2016.8%202.6%207.8-15.2%202.7%2016.9%2016.9%202.7-15.3%207.7%202.7%2016.9-12.1-12.1zM384%20270l-5.3-16.3h-17.1l13.9-10-5.3-16.3%2013.8%2010%2013.8-10-5.3%2016.3%2013.9%2010h-17.1zM454.2%20240.9l-15.2-7.8-12.1%2012.1%202.7-16.9-15.3-7.7%2016.9-2.7%202.7-16.9%207.8%2015.2%2016.8-2.6-12.1%2012zM483.3%20170.7l-16.3%205.2V193l-10-13.8-16.3%205.3%2010.1-13.8-10.1-13.9%2016.3%205.3%2010-13.8v17.1zM454.2%20100.5l-7.7%2015.2%2012%2012.1-16.8-2.7-7.8%2015.2-2.7-16.9-16.9-2.6%2015.3-7.8-2.7-16.9%2012.1%2012.1z%22/%3E%3C/g%3E%3Cpath%20fill=%22%23012169%22%20d=%22M0%200h256.5v171H0z%22/%3E%3Cg%20fill=%22%23FFF%22%3E%3Cpath%20d=%22M256.5%200v30.6l-45.3%2025.2h45.3v59.4h-59.2l59.2%2032.9V171h-26.7l-73.7-40.9V171h-55.7v-48.7L12.8%20171H0v-30.6l45.3-25.2H0V55.8h59.2L0%2022.9V0h26.7l73.7%2040.9V0h55.7v48.7L243.7%200z%22/%3E%3Cpath%20d=%22M156.1%20115.2%20256.5%20171v-15.8l-72-40zM100.4%2055.8%200%200v15.8l72%2040z%22/%3E%3C/g%3E%3Cg%20fill=%22%23D80027%22%3E%3Cpath%20d=%22M144.3%200h-32.1v69.5H0v32h112.2V171h32.1v-69.5h112.2v-32H144.3z%22/%3E%3Cpath%20d=%22M156.1%20115.2%20256.5%20171v-15.8l-72-40zM72%20115.2l-72%2040V171l100.4-55.8zM100.4%2055.8%200%200v15.8l72%2040zM184.5%2055.8l72-40V0L156.1%2055.8z%22/%3E%3C/g%3E%3C/svg%3E",
  MZ = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23006d66%22%20d=%22M0%200h513v104H0z%22/%3E%3Cpath%20d=%22M0%20119h513v104H0z%22/%3E%3Cpath%20fill=%22%23f4d900%22%20d=%22M0%20238h513v104H0z%22/%3E%3Cpath%20fill=%22%23cb0f31%22%20d=%22M256%20171%200%20342V0z%22/%3E%3Cpath%20fill=%22%23f4d900%22%20d=%22m83.5%20109.8%2015.1%2046.5h48.9L107.9%20185l15.1%2046.5-39.5-28.7-39.6%2028.7L59%20185l-39.5-28.7h48.9z%22/%3E%3C/svg%3E",
  RW = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%2300A5E0%22%20d=%22M0%200h513v171H0z%22/%3E%3Cpath%20fill=%22%23F9D202%22%20d=%22M0%20171h513v85.5H0z%22/%3E%3Cpath%20fill=%22%231E5F3D%22%20d=%22M0%20256.5h513V342H0z%22/%3E%3Cpath%20fill=%22%23F9D202%22%20d=%22m420.6%2036.1%202.3%2035.9%2011.6-34.1-7%2035.3%2019.9-29.9-15.8%2032.2%2027-23.7-23.7%2027L467.1%2063l-29.9%2019.9%2035.3-7-34.1%2011.6%2035.9%202.3-35.9%202.3%2034.1%2011.6-35.3-7%2029.9%2019.9-32.2-15.8%2023.7%2027-27-23.7%2015.8%2032.2-19.9-29.9%207%2035.3-11.6-34.1-2.3%2035.9-2.3-35.9-11.6%2034.1%207-35.3-19.9%2029.9%2015.8-32.2-27%2023.7%2023.7-27-32.2%2015.8L404%2096.7l-35.3%207%2034.1-11.6-35.9-2.3%2035.9-2.3-34.1-11.6%2035.3%207L374.1%2063l32.2%2015.8-23.7-27%2027%2023.7-15.8-32.2%2019.9%2029.9-7-35.3L418.3%2072z%22/%3E%3Ccircle%20fill=%22%23F9D202%22%20stroke=%22%2300A5E0%22%20stroke-width=%222%22%20cx=%22420.6%22%20cy=%2289.8%22%20r=%2215.9%22/%3E%3C/svg%3E",
  UG = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20512%20341.3%22%3E%3Cpath%20fill=%22%23232323%22%20d=%22M0%200h512v341.3H0z%22/%3E%3Cpath%20fill=%22%23FFDA44%22%20d=%22M0%2056.9h512v56.9H0z%22/%3E%3Cpath%20fill=%22%23D32300%22%20d=%22M0%20113.8h512v56.9H0z%22/%3E%3Cpath%20fill=%22%23FFDA44%22%20d=%22M0%20227.6h512v56.9H0z%22/%3E%3Cpath%20fill=%22%23D32300%22%20d=%22M0%20284.4h512v56.9H0z%22/%3E%3Ccircle%20fill=%22%23FFF%22%20cx=%22256%22%20cy=%22170.7%22%20r=%2280.7%22/%3E%3Cpath%20d=%22M234.5%20127.5c.9-1.4-19.6-2-19.6-2%201.7-2.5%2018.4-10.5%2018.4-10.5s-.9-6%202.7-9.8l-4.5-9.8s7-3.4%2018.4-3.4%2019.9%207%2021%2013.1l-6.4%203.4c-.1%204.7%201.7%2011.6-4.3%2017.3-5.9%205.7-8.3%206.9-8.5%2018.8%200%203.9%202.3%208.2%208.8%2011.7%2017.4%209.3%2038.6%2028.2%2044.6%2033.9%206.1%205.7%205.1%2019.2%202.6%2025.2s-12.1%2014.3-14.3%2013.6c-2.2-.6%201.2-9.2-3.5-11.6%200%200-8.9-7.6-16.8.6s-.2%2025.2%203.9%2028c4.1%202.8%201.7%205-1.9%205H247c-3.8%200-5.4-2.3-1.9-5%207.6-3.8%2012.4-15.3%207.4-20.3-4.9-4.9-18.3%201.5-21.5%206.3-2.8%202.8-8.8%203.6-12.9-1.4s-4.1-10.4-1.1-12.5c7-4.8%200%200%20.1-.1%200%200%2011.9-8.6%2029.9-9%203.9%200%204.8-2.2%202.2-4.8%200%200-30.9-27.4-28.1-44.2%203-18.3%2020-26.3%2013.4-32.5-1.3-1.8%200%200%200%200z%22/%3E%3C/svg%3E",
  BI = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M0%200h513v342H0z%22/%3E%3Cg%20fill=%22%2347a644%22%3E%3Cpath%20d=%22M215.9%20170.7%200%20314.6V26.8zM513%2026.8v287.8L297.1%20170.7z%22/%3E%3C/g%3E%3Cpath%20fill=%22%230052B4%22%20d=%22M513%2026.8%20296.1%20170.7%20513%20314.6V342h-41.1L256%20197.4%2040.1%20342H0v-27.4l215.9-143.9L0%2026.8V0h40.1L256%20143.9%20471.9%200H513z%22/%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M513%2026.8%20297.1%20170.7%20513%20314.6V342h-40L256%20197.4%2039%20342H0v-27.4l215.9-143.9L0%2026.8V0h40.1L256%20143.9%20471.9%200H513z%22/%3E%3Ccircle%20fill=%22%23FFF%22%20cx=%22251.6%22%20cy=%22170.7%22%20r=%22100.2%22/%3E%3Cg%20fill=%22%23D80027%22%20stroke=%22%2347a644%22%20stroke-width=%223%22%3E%3Cpath%20d=%22m251.4%20103.6%207.4%2012.9h14.8l-7.4%2012.8%207.4%2012.8h-14.8l-7.4%2012.9-7.4-12.9h-14.8l7.4-12.8-7.4-12.8H244zM290.2%20170.3l7.4%2012.9h14.8L305%20196l7.4%2012.8h-14.8l-7.4%2012.9-7.4-12.9h-14.9l7.4-12.8-7.4-12.8h14.9zM213%20170.3l7.4%2012.9h14.9l-7.4%2012.8%207.4%2012.8h-14.9l-7.4%2012.9-7.4-12.9h-14.8l7.4-12.8-7.4-12.8h14.8z%22/%3E%3C/g%3E%3C/svg%3E",
  DO = "data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20viewBox=%220%200%20513%20342%22%3E%3Cpath%20fill=%22%23FFF%22%20d=%22M0%200h513v342H0z%22/%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M0%20216h211v126H0z%22/%3E%3Cpath%20fill=%22%230052B4%22%20d=%22M0%200h211v126H0z%22/%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M302%200h211v126H302z%22/%3E%3Cpath%20fill=%22%230052B4%22%20d=%22M302%20216h211v126H302z%22/%3E%3Cg%20stroke=%22%23FFF%22%20stroke-width=%225%22%20stroke-miterlimit=%2210%22%3E%3Cpath%20fill=%22%230052B4%22%20d=%22M256%20130h-49.9v49.4s19.5%206%2049.9%206V130z%22/%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M206.1%20179.4v6c0%2027.5%2022.3%2049.9%2049.9%2049.9v-49.9c-30.4%200-49.9-6-49.9-6z%22/%3E%3Cpath%20fill=%22%230052B4%22%20d=%22M256%20235.3c27.5%200%2049.9-22.3%2049.9-49.9v-6s-19.5%206-49.9%206v49.9z%22/%3E%3Cpath%20fill=%22%23D80027%22%20d=%22M256%20130v55.4c30.4%200%2049.9-6%2049.9-6V130H256z%22/%3E%3C/g%3E%3C/svg%3E"
)

# Place name in a session name: the text after the dash, without a bracket such as (AVC) or a "#2".
# "Pool 2 OM JW - Suma (AVC)" -> "Suma". NA when the name has no dash.
extract_location <- function(name) {
  x <- as.character(name)
  has <- grepl("\\s(-|\u2013|\u2014)\\s", x)
  loc <- ifelse(has, sub("^.*\\s(-|\u2013|\u2014)\\s+", "", x), NA_character_)
  loc <- sub("\\s*\\(.*$", "", loc)
  loc <- sub("\\s*#[0-9]+\\s*$", "", loc)
  loc <- trimws(loc)
  loc[!nzchar(loc)] <- NA_character_
  loc
}

# The commonest non-blank place in a set of names.
mode_chr <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) NA_character_ else names(sort(table(x), decreasing = TRUE))[1]
}

# One block per event. An event starts at a match / event row (Qual, Pool ...) and keeps going, in the
# same place, until its last match / event row (Rnd, Quarter, Semi, Bronze, Gold). A short training
# session in between that has no Qual / Pool in its name (and no different place) stays inside the
# same block, so it is one event with one flag, not two. At most max_between such rows (and, when
# dates are known, at most max_days between match rows) can be bridged. Returns loc, first, last
# (row numbers in plotted order; every row from first to last belongs to the event).
event_flag_blocks <- function(loc, event, date = NULL, max_between = 3, max_days = 10) {
  n <- length(loc)
  ev <- which(event & !is.na(loc))
  if (length(ev) == 0) return(NULL)
  has_date <- !is.null(date) && length(date) == n && all(is.finite(date))
  out <- list()
  cur_first <- ev[1]; cur_last <- ev[1]; cur_loc <- loc[ev[1]]
  close_block <- function() {
    out[[length(out) + 1]] <<- data.frame(loc = cur_loc, first = cur_first, last = cur_last, stringsAsFactors = FALSE)
  }
  for (e in ev[-1]) {
    between <- if (e - cur_last > 1) (cur_last + 1):(e - 1) else integer(0)
    same_place <- tolower(loc[e]) == tolower(cur_loc)
    clean_gap <- all(is.na(loc[between]) | tolower(loc[between]) == tolower(cur_loc))
    short_gap <- length(between) <= max_between && (!has_date || (date[e] - date[cur_last]) <= max_days)
    if (same_place && clean_gap && short_gap) {
      cur_last <- e
    } else {
      close_block()
      cur_first <- e; cur_last <- e; cur_loc <- loc[e]
    }
  }
  close_block()
  do.call(rbind, out)
}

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
        summarise(event = any(is_event_name(activity_name)),
                  loc = {
                    ev <- is_event_name(activity_name)
                    l <- extract_location(activity_name)
                    mode_chr(if (any(ev)) l[ev] else l)
                  }, .groups = "drop") %>%
        rename(week = .week)
      w <- week_summary() %>%
        left_join(chronic_weekly() %>% select(week, chronic, acwr), by = "week") %>%
        left_join(ewma_weekly(), by = "week") %>%
        left_join(ev_w, by = "week")
      data.frame(label = w$week_label, hover = paste0("Week ", w$week_range, " (", w$sessions, " sessions)"),
                 event = !is.na(w$event) & w$event, loc = w$loc, date = NA_real_,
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
                 event = is_event_name(s$activity_name), loc = extract_location(s$activity_name),
                 date = as.numeric(s$date),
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

  # Event places the flag list doesn't know yet (so they get no flag).
  output$flag_note <- renderText({
    agg <- tryCatch(plot_data(), error = function(e) NULL)
    if (is.null(agg)) return("")
    fl <- event_flag_blocks(agg$loc, agg$event, agg$date, if (is_week()) 1 else 3, 10)
    if (is.null(fl)) return("")
    unk <- unique(fl$loc[is.na(loc_code(fl$loc))])
    if (length(unk) == 0) "" else paste0("No flag shown for: ", paste(unk, collapse = ", "), " (place not in the flag list yet).")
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
    # Shaded blocks behind match / event sessions (names with Qual, Pool, Rnd, Quarter, Semi,
    # Bronze, Gold): each runs from the top of the Max smoothed trend (the raw Max when the
    # trend is off or blank there) down to the bottom of the axis, so where the aim was to
    # peak stands out. Neighbouring sessions join up into one band. x positions on a category
    # axis are 0, 1, 2 ... so row i sits at i - 1.
    top_y <- if (show_ew) ifelse(is.na(agg$ew_max), agg$max_time_s, agg$ew_max) else agg$max_time_s
    # One flag block per event; every row inside a block is shaded, so a short training session
    # during an event joins the two shaded parts into one.
    fl_all <- event_flag_blocks(agg$loc, agg$event, agg$date, if (is_week()) 1 else 3, 10)
    shade_rows <- which(agg$event)
    if (!is.null(fl_all)) shade_rows <- union(shade_rows, unlist(lapply(seq_len(nrow(fl_all)), function(b) fl_all$first[b]:fl_all$last[b])))
    ev_idx <- sort(shade_rows[is.finite(top_y[shade_rows]) & top_y[shade_rows] > y_lo])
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
    # One flag per event block (a run of match / event sessions in one place), drawn as a picture so it
    # shows on any computer, over the middle of the event, with a faint line down to the shading. The
    # place comes from the session name (see extract_location). Flags that would overlap sideways are
    # put on different rows, one above the other.
    flag_imgs <- list()
    flag_lines <- list()
    fl <- fl_all
    if (!is.null(fl)) {
      code <- loc_code(fl$loc)
      keep <- !is.na(code) & code %in% names(FLAG_SVG)
      fl <- fl[keep, , drop = FALSE]; code <- code[keep]
    }
    if (!is.null(fl) && nrow(fl) > 0) {
      centre <- (fl$first + fl$last) / 2
      px <- (centre - 0.5) / nrow(agg)   # category i sits at (i - 0.5) / n of the plot width
      # Row for each flag: the highest row where the last flag on that row is far enough away sideways.
      flag_w <- 0.03; row_step <- 0.065
      row_last <- numeric(0)
      row_of <- integer(nrow(fl))
      for (i in order(px)) {
        r <- 1
        while (r <= length(row_last) && px[i] - row_last[r] < flag_w * 1.15) r <- r + 1
        row_last[r] <- px[i]
        row_of[i] <- r
      }
      n_rows <- max(row_of)
      flag_top <- 1 - (row_of - 1) * row_step     # paper y of each flag's top edge
      # Room above the data for the flags (unless the axis was typed in).
      if (is.null(hi_in) || is.na(hi_in)) y_hi <- y_hi + (0.12 + 0.08 * (n_rows - 1)) * (y_hi - y_lo)
      to_data <- function(pp) y_lo + pp * (y_hi - y_lo)
      flag_imgs <- lapply(seq_len(nrow(fl)), function(i)
        list(source = unname(FLAG_SVG[code[i]]), xref = "x", yref = "paper", x = centre[i] - 1, y = flag_top[i],
             sizex = flag_w * nrow(agg), sizey = 0.045, xanchor = "center", yanchor = "top", layer = "above", sizing = "contain"))
      # Faint line from under each flag down to the top of the shaded block nearest its middle.
      flag_lines <- lapply(seq_len(nrow(fl)), function(i) {
        rows_in <- intersect(ev_idx, fl$first[i]:fl$last[i])
        y_end <- y_lo
        if (length(rows_in) > 0) {
          nearest <- rows_in[which.min(abs(rows_in - centre[i]))]
          y_end <- top_y[nearest]
        }
        list(type = "line", xref = "x", yref = "y", x0 = centre[i] - 1, x1 = centre[i] - 1,
             y0 = to_data(flag_top[i] - 0.047), y1 = y_end,
             line = list(color = "rgba(237,227,206,0.45)", width = 1, dash = "dot"), layer = "above")
      })
      # A hover with the place name over each flag.
      p <- p %>% add_trace(x = agg$label[pmax(1, pmin(nrow(agg), round(centre)))],
                           y = to_data(flag_top - 0.0225), type = "scatter", mode = "markers",
                           marker = list(size = 24, opacity = 0), showlegend = FALSE,
                           text = paste0(fl$loc, ", ", COUNTRY_NAME[code]),
                           hovertemplate = "%{text}<extra></extra>")
    }
    p %>%
      layout(
        shapes = c(ev_shapes, flag_lines),
        images = flag_imgs,
        barmode = "group", bargap = 0.35,
        paper_bgcolor = "transparent", plot_bgcolor = "transparent",
        font = list(color = "#EDE3CE", size = 10),
        xaxis = list(title = "", showgrid = FALSE, automargin = TRUE, tickangle = -45, tickfont = list(size = 10),
                     categoryorder = "array", categoryarray = agg$label,
                     range = c(-0.5, nrow(agg) - 0.5)),   # fixed, so flags and dotted lines sit exactly over their events
        yaxis = list(title = mi$axis, showgrid = FALSE, zeroline = FALSE, automargin = TRUE, dtick = if (mi$height) 0.05 else 0.1,
                     range = c(y_lo, y_hi),
                     titlefont = list(size = 11), tickfont = list(size = 9)),
        yaxis2 = list(title = "# Jumps", overlaying = "y", side = "right", showgrid = FALSE, zeroline = FALSE,
                      automargin = TRUE, rangemode = "tozero", tickformat = "d",
                      titlefont = list(size = 11, color = "#8FA9BD"), tickfont = list(size = 9, color = "#8FA9BD")),
        # Legend along the top (not down the right-hand side) so the plot gets the full width.
        legend = list(orientation = "h", x = 0, y = 1.02, yanchor = "bottom", font = list(size = 11)),
        margin = list(t = 90, r = 10)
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
