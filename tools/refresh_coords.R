# 장소·출발지·축제의 좌표를 카카오 검색 값으로 바꾸기 ------------------------------
# 처음 들어 있는 좌표는 '대략값'이에요. GPS 도장(반경 150m)을 제대로 쓰려면 한 번 실행해 주세요.
# 실행 (프로젝트 폴더에서, kakao.env에 KAKAO_REST_KEY 필요):  source("tools/refresh_coords.R")
# 이미 바로잡은 행(coord_source가 '대략'이 아닌 행)은 건너뛰니 여러 번 실행해도 괜찮아요.
# 검색 결과가 기존 좌표에서 3km 넘게 떨어져 있으면 엉뚱한 곳일 수 있어서 바꾸지 않고 알려 줍니다.

if (file.exists("kakao.env")) readRenviron("kakao.env")
suppressMessages({library(shiny)})
source("R/geo.R", encoding = "UTF-8")
source("R/kakao.R", encoding = "UTF-8")

refresh_coords <- function(df, query_col = "name", prefix = "속초 ", search = kakao_search, max_move_km = 3, pause = 0.2) {
  if (!"coord_source" %in% names(df)) df$coord_source <- ""
  log <- list()
  for (i in seq_len(nrow(df))) {
    q <- df[[query_col]][i]
    if (is.na(q) || !nzchar(q)) next
    if (!is.na(df$coord_source[i]) && !grepl("^대략|^$", df$coord_source[i])) next   # 이미 바로잡은 행은 건너뜀
    if (!grepl("속초|양양|고성|김천|강릉", q)) q <- paste0(prefix, q)
    r <- search(q, size = 3)
    Sys.sleep(pause)
    if (!isTRUE(r$ok) || nrow(r$places) == 0) { log[[length(log) + 1]] <- data.frame(name = df$name[i], result = "검색 결과 없음", move_m = NA); next }
    hit <- r$places[1, ]
    if (is.na(df$lat[i]) || is.na(df$lon[i])) {
      df$lat[i] <- round(hit$lat, 6); df$lon[i] <- round(hit$lon, 6); df$coord_source[i] <- "카카오 검색"
      log[[length(log) + 1]] <- data.frame(name = df$name[i], result = paste0("새로 채움: ", hit$name), move_m = NA); next
    }
    move <- haversine_m(df$lat[i], df$lon[i], hit$lat, hit$lon)
    if (move > max_move_km * 1000) {
      log[[length(log) + 1]] <- data.frame(name = df$name[i], result = paste0("너무 멀어서 그대로 둠: ", hit$name), move_m = round(move)); next
    }
    df$lat[i] <- round(hit$lat, 6); df$lon[i] <- round(hit$lon, 6); df$coord_source[i] <- "카카오 검색"
    log[[length(log) + 1]] <- data.frame(name = df$name[i], result = paste0("바꿈: ", hit$name), move_m = round(move))
  }
  list(data = df, log = if (length(log)) do.call(rbind, log) else NULL)
}

if (sys.nframe() == 0 || interactive()) {
  stopifnot("kakao.env에 KAKAO_REST_KEY가 필요해요" = kakao_search_on())
  for (job in list(list(f = "data/places.csv", q = "name"), list(f = "data/starts.csv", q = "name"),
                   list(f = "data/festivals.csv", q = "query"), list(f = "data/stays.csv", q = "name"))) {
    if (!file.exists(job$f)) next
    d <- read.csv(job$f, stringsAsFactors = FALSE, encoding = "UTF-8")
    r <- refresh_coords(d, job$q)
    file.copy(job$f, sub("\\.csv$", "_backup.csv", job$f), overwrite = TRUE)
    write_csv_bom(r$data, job$f)
    cat("\n==", job$f, "\n")
    if (is.null(r$log)) cat("새로 바꿀 행이 없어요 (이미 바로잡았어요).\n") else print(r$log, row.names = FALSE)
  }
  cat("\n끝! '바꿈'의 장소 이름이 맞는지 한 번 훑어보세요. 이상하면 *_backup.csv로 되돌릴 수 있어요.\n")
}
