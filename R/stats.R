# 관광 통계(익명 집계) 함수 -------------------------------------------------
# 로그 1행 = 도장 1개: trip_id(익명), stop_order, trip_stops, place_id, hour, from_alt
#  - stop_order : 계획 코스의 몇 번째 장소인지
#  - trip_stops : 그 여행의 계획 장소 수
#  - from_alt   : 1이면 대안 카드로 바꿔서 간 곳(즉흥 선택)

# 샘플 로그에 이번 세션의 내 도장 기록을 (선택적으로) 합침
prep_logs <- function(logs, stamps = NULL, course = NULL) {
  base <- logs[, c("trip_id", "stop_order", "trip_stops", "place_id", "hour", "from_alt")]
  if (!is.null(stamps) && nrow(stamps) > 0 && !is.null(course)) {
    mine <- data.frame(
      trip_id    = "ME",
      stop_order = stamps$order,
      trip_stops = nrow(course),
      place_id   = stamps$place_id,
      hour       = as.integer(format(stamps$time, "%H", tz = "Asia/Seoul")),
      from_alt   = as.integer(stamps$changed),
      stringsAsFactors = FALSE
    )
    base <- rbind(base, mine)
  }
  base
}

# 장소별 도장 수 (원래 계획 / 대안으로 선택 구분)
visit_counts <- function(logs, places, top = 12) {
  tot <- aggregate(trip_id ~ place_id + from_alt, data = logs, FUN = length)
  names(tot)[3] <- "n"
  tot$type <- ifelse(tot$from_alt == 1, "대안으로 선택", "원래 계획")
  total_by_place <- tapply(tot$n, tot$place_id, sum)
  keep <- head(names(sort(total_by_place, decreasing = TRUE)), top)
  tot <- tot[tot$place_id %in% keep, ]
  tot$name <- places$name[match(tot$place_id, places$id)]
  tot$name <- factor(tot$name, levels = rev(places$name[match(keep, places$id)]))
  tot
}

# 시간대별 도장 수
hour_counts <- function(logs) {
  h <- as.data.frame(table(hour = logs$hour), stringsAsFactors = FALSE)
  h$hour <- as.integer(h$hour)
  names(h)[2] <- "n"
  h
}

# 코스 N번째 장소까지 도장이 이어진 비율 (중도 포기 구간 찾기)
completion_by_stop <- function(logs, min_eligible = 10) {
  trips <- unique(logs[, c("trip_id", "trip_stops")])
  res <- lapply(seq_len(max(trips$trip_stops)), function(k) {
    eligible <- trips$trip_id[trips$trip_stops >= k]
    done <- unique(logs$trip_id[logs$stop_order == k])
    data.frame(stop_order = k, eligible = length(eligible),
               done = length(intersect(eligible, done)))
  })
  out <- do.call(rbind, res)
  out <- out[out$eligible >= min_eligible, ]   # 표본이 너무 적은 뒤쪽 구간은 제외
  out$rate <- 100 * out$done / out$eligible
  out
}

# 즉흥(대안 선택) 비율이 높은 장소 표
alt_rate <- function(logs, places, min_n = 8, top = 8) {
  n <- tapply(logs$from_alt, logs$place_id, length)
  a <- tapply(logs$from_alt, logs$place_id, sum)
  out <- data.frame(place_id = names(n), visits = as.integer(n), alt = as.integer(a),
                    stringsAsFactors = FALSE)
  out$rate <- round(100 * out$alt / out$visits, 1)
  out$place <- places$name[match(out$place_id, places$id)]
  out <- out[out$visits >= min_n, ]
  out <- out[order(-out$rate, -out$visits), c("place", "visits", "alt", "rate")]
  out <- head(out, top)
  names(out) <- c("장소", "도장 수", "대안 선택", "대안 선택 비율(%)")
  out
}

theme_trip <- function() {
  theme_minimal(base_size = 13, base_family = FONT) +
    theme(plot.title = element_text(face = "bold"),
          panel.grid.minor = element_blank(),
          legend.position = "bottom")
}
