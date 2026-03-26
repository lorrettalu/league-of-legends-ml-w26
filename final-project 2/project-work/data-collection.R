# Final Project Week 3
# API Setup and Data Collected Properly
# LLM CITATION: CHATGPT and CLAUDE was used for this entire script.

library(httr)
library(jsonlite)
library(dplyr)
library(tibble)
library(purrr)

API_KEY <- "RGAPI-50c2f68d-a0a2-4bde-a167-35080223f037"
REGION <- "na1"
ROUTING_REGION <- "americas"

# request helper
riot_get_json <- function(url, ..., max_tries = 5) {
  for (i in seq_len(max_tries)) {
    resp <- GET(url, add_headers(`X-Riot-Token` = API_KEY), ...)
    sc <- status_code(resp)
    
    if (sc == 200) {
      txt <- content(resp, "text", encoding = "UTF-8")
      return(fromJSON(txt, simplifyVector = TRUE))
    }
    
    # Handle rate limit
    if (sc == 429) {
      ra <- headers(resp)[["retry-after"]]
      wait <- if (!is.null(ra)) as.numeric(ra) else 2
      Sys.sleep(wait + 0.25)
      next
    }
    
    # Transient server issues
    if (sc %in% c(500, 502, 503, 504)) {
      Sys.sleep(1.5 * i)
      next
    }
    
    # Other errors: stop with info
    stop(paste("Request failed:", sc, content(resp, "text", encoding = "UTF-8")))
  }
  
  stop("Max retries exceeded for: ", url)
}

# timeline fetch for match data
get_match_data <- function(match_id, routing = "americas") {
  url <- paste0("https://", routing, ".api.riotgames.com/lol/match/v5/matches/", match_id)
  riot_get_json(url)
}

# timeline fetch for timeline data
get_timeline_data <- function(match_id, routing = "americas") {
  url <- paste0("https://", routing, ".api.riotgames.com/lol/match/v5/matches/", match_id, "/timeline")
  riot_get_json(url)
}

# extract true 10-minute features
extract_10min_features <- function(match, timeline) {
  participants <- match$info$participants
  
  frames <- timeline$info$frames
  ts <- map_dbl(frames$timestamp, ~ .x, .default = NA_real_)
  idx <- which.min(abs(ts - 600000))
  frame <- frames[idx, ]
  
  frame_stats <- map_dfr(1:10, function(pid) {
    p <- frame$participantFrames[[as.character(pid)]]
    tibble(
      participantId = as.integer(pid),
      goldAt10 = p$totalGold,
      csAt10 = p$minionsKilled + p$jungleMinionsKilled,
      xpAt10 = p$xp,
      levelAt10 = p$level
    )
  })
  
  tibble(
    match_id = match$metadata$matchId,
    participantId = as.integer(participants$participantId),
    summonerName = participants$summonerName,
    championName = participants$championName,
    role = participants$teamPosition,
    teamId = participants$teamId,
    win = as.integer(participants$win),
    firstBlood = as.integer(participants$firstBloodKill),
    visionScore = participants$visionScore,
    killsAt10 = NA_integer_,
    deathsAt10 = NA_integer_,
    assistsAt10 = NA_integer_
  ) %>%
    left_join(frame_stats, by = "participantId")
}

# collecting big data set locally
# build big unique match ID list
get_challenger_players <- function(queue = "RANKED_SOLO_5x5", region = "na1") {
  url <- paste0("https://", region, ".api.riotgames.com/lol/league/v4/challengerleagues/by-queue/", queue)
  riot_get_json(url)$entries
}

get_match_ids <- function(puuid, count = 20, routing = "americas") {
  url <- paste0("https://", routing, ".api.riotgames.com/lol/match/v5/matches/by-puuid/",
                puuid, "/ids?start=0&count=", count)
  riot_get_json(url)
}

build_match_id_pool <- function(num_players = 50, matches_per_player = 10) {
  players <- get_challenger_players()
  puuids <- head(players$puuid, num_players)
  
  all_ids <- map(puuids, ~ get_match_ids(.x, count = matches_per_player)) %>%
    unlist(use.names = FALSE) %>%
    unique()
  
  all_ids
}

match_ids <- build_match_id_pool(num_players = 80, matches_per_player = 10)
saveRDS(match_ids, "match_ids.rds")
length(match_ids)

# turn match ID into local data set
collect_dataset <- function(match_ids,
                            out_csv = "lol_10min_dataset.csv",
                            save_every = 10) {
  # load existing if present
  if (file.exists(out_csv)) {
    existing <- readr::read_csv(out_csv, show_col_types = FALSE)
    done <- unique(existing$match_id)
  } else {
    existing <- tibble()
    done <- character()
  }
  
  new_ids <- setdiff(match_ids, done)
  cat("Already have:", length(done), "matches\n")
  cat("Need to fetch:", length(new_ids), "matches\n")
  
  buffer <- list()
  k <- 0
  
  for (mid in new_ids) {
    match <- tryCatch(get_match_data(mid), error = function(e) NULL)
    if (is.null(match)) next
    
    timeline <- tryCatch(get_timeline_data(mid), error = function(e) NULL)
    if (is.null(timeline)) next
    
    df <- tryCatch(
      extract_10min_features(match, timeline),
      error = function(e) {
        cat("Skipping match", mid, "- error:", conditionMessage(e), "\n")
        NULL
      }
    )
    if (is.null(df)) next
    buffer[[length(buffer) + 1]] <- df
    k <- k + 1
    
    if (k %% save_every == 0) {
      chunk <- bind_rows(buffer)
      if (!file.exists(out_csv)) {
        readr::write_csv(chunk, out_csv)
      } else {
        readr::write_csv(chunk, out_csv, append = TRUE)
      }
      buffer <- list()
      cat("Saved", k, "new matches...\n")
    }
  }
  
  # flush remaining
  if (length(buffer) > 0) {
    chunk <- bind_rows(buffer)
    if (!file.exists(out_csv)) {
      readr::write_csv(chunk, out_csv)
    } else {
      readr::write_csv(chunk, out_csv, append = TRUE)
    }
  }
  
  invisible(TRUE)
}

match_ids <- readRDS("match_ids.rds")
# commented to run script easily
# collect_dataset(match_ids, out_csv = "final-project/data/lol_10min_dataset.csv",
#                 save_every = 10)
