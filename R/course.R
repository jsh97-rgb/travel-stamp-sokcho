# 코스 생성 로직 ------------------------------------------------------------
# 모든 가정값은 CFG 한 곳에서 관리합니다. (발표 때 "가정값"으로 그대로 설명 가능)

CFG <- list(
  speed_kmh      = 20,    # 시내버스가 달리는 평균 속도 (정류장 대기는 따로)
  bus_wait_min   = 6,     # 버스를 기다리는 시간 가정(분)
  detour         = 1.3,   # 직선거리 -> 실제 이동거리 보정 계수
  buffer_h       = 0.5,   # 장소 사이 여유 시간 (P형을 위한 버퍼)
  transit_fee    = 1530,  # 시내버스 1회 요금(원). 속초 카드 요금 (2023년 기준, 바뀌었을 수 있음)
  walk_kmh       = 4.5,   # 걷는 속도
  walk_max_km    = 1.0,   # 이동거리(직선×detour)가 이 안이면 어느 방식이든 걸어가는 것으로 봄
  save_walk_km   = 2.0,   # '최대한 아끼기'에서는 이 안이면 걸어감
  taxi_base      = 4600,  # 속초 택시 기본요금(원, 2km까지) — 2024년 8월 인상 기준, 이후 바뀌었을 수 있음
  taxi_base_km   = 2,
  taxi_unit_m    = 131,   # 기본거리 뒤로 131m마다
  taxi_unit_won  = 100,   # 100원씩 (시간요금·할증은 뺌)
  taxi_kmh       = 25,    # 시내 택시 평균 속도 가정
  taxi_wait_min  = 3,     # 택시 잡는 시간 가정(분)
  start_clock    = 10,    # 하루 시작 시각 (10시)
  stamp_radius_m = 150    # 이 거리 안에 들어오면 도장 발급
)

# 출발지 목록 (data/starts.csv). 좌표는 tools/refresh_coords.R 로 카카오 값으로 바꿀 수 있어요.
load_starts <- function(path = "data/starts.csv") {
  df <- read.csv(path, stringsAsFactors = FALSE, encoding = "UTF-8")
  df[, c("name", "lat", "lon")]
}
START_POINTS <- load_starts()

load_places <- function(path = "data/places.csv") {
  # fileEncoding 대신 encoding을 써야 로케일(Windows/Docker 등)과 무관하게 한글이 안전함
  df <- read.csv(path, stringsAsFactors = FALSE, encoding = "UTF-8")
  df$rain_ok <- as.logical(df$rain_ok)
  for (col in c("tags", "note")) {
    if (!col %in% names(df)) df[[col]] <- ""
    df[[col]][is.na(df[[col]])] <- ""
  }
  df[, c("id", "name", "category", "lat", "lon", "cost", "hours", "rain_ok", "tags", "note")]   # 메모용 열(출처 등)은 앱에서 쓰지 않음
}

# 하루치 코스: 가성비 점수가 높은 곳을 하나씩 이어 붙이는 탐욕(greedy) 방식
# 점수 = (원하는 정도)^2 / (비용 + 교통비 + 이동거리 패널티)
build_day <- function(pool, start, budget_left, max_hours,
                      must_ids = character(), cfg = CFG, jitter = 0, move = "mix") {
  chosen <- pool[0, ]
  remaining <- pool
  pos <- start
  spent <- 0
  used <- 0
  n_att <- 0      # 고른 관광지 수
  n_near <- 0     # 근처 맛집·카페 수 (관광지 수보다 많아지지 않게)
  repeat {
    if (nrow(remaining) == 0) break
    d_km <- haversine_m(pos[1], pos[2], remaining$lat, remaining$lon) / 1000 * cfg$detour
    travel_h <- leg_min_vec(d_km, leg_mode_vec(d_km, move, cfg), cfg) / 60      # 스케줄 계산과 같은 방식
    want <- ifelse(remaining$id %in% must_ids, 5, 3)
    value <- want^2 / ((remaining$cost + cfg$transit_fee + 3000) * (1 + d_km)^1.5)   # 가까운 곳을 우선
    near <- grepl("근처", remaining$tags, fixed = TRUE)     # 근처 맛집·카페 (tags에 '근처')
    value <- value * ifelse(near, 0.7, 1)                   # 관광지보다 조금 낮게
    fr <- grepl("프랜차이즈", remaining$tags, fixed = TRUE)  # 프랜차이즈는 거의 안 고르게
    value <- value * ifelse(fr, 0.2, 1)
    if (jitter > 0) value <- value * runif(length(value), 1 - jitter, 1 + jitter)   # 다시 뽑으면 달라지게
    ok <- (spent + remaining$cost + cfg$transit_fee <= budget_left) &
      (used + travel_h + remaining$hours <= max_hours) &
      (!near | n_near < n_att)                              # 관광지 다음에, 관광지 수만큼만
    if (!any(ok)) break
    i <- which(ok)[which.max(value[ok])]
    if (near[i]) n_near <- n_near + 1 else n_att <- n_att + 1
    chosen <- rbind(chosen, remaining[i, ])
    spent <- spent + remaining$cost[i] + cfg$transit_fee
    used <- used + travel_h[i] + remaining$hours[i] + cfg$buffer_h
    pos <- c(remaining$lat[i], remaining$lon[i])
    remaining <- remaining[-i, , drop = FALSE]
  }
  chosen
}

# 택시 요금 어림 (거리요금만, 시간요금·심야할증 제외)
taxi_fare <- function(km, cfg = CFG) {
  extra <- pmax(0, km * 1000 - cfg$taxi_base_km * 1000)
  ceiling((cfg$taxi_base + floor(extra / cfg$taxi_unit_m) * cfg$taxi_unit_won) / 100) * 100
}

# 한 구간(도로거리 km)을 걷기/버스/택시로 갔을 때의 시간(분)·요금, 그리고 고른 방식
#   move: "mix"(걷기·버스, 기본) / "taxi"(멀면 택시) / "save"(2km까지 걷기, 그 뒤는 버스)
leg_mode_vec <- function(km, move = "mix", cfg = CFG) {
  alt <- if (identical(move, "taxi")) "taxi" else "bus"
  ifelse(km <= cfg$walk_max_km, "walk",
         if (identical(move, "save")) ifelse(km <= cfg$save_walk_km, "walk", "bus") else alt)
}
# 방식별 걸리는 시간(분)
leg_min_vec <- function(km, mode, cfg = CFG) {
  ifelse(mode == "walk", km / cfg$walk_kmh * 60,
         ifelse(mode == "taxi", km / cfg$taxi_kmh * 60 + cfg$taxi_wait_min,
                km / cfg$speed_kmh * 60 + cfg$bus_wait_min))
}
leg_plan <- function(km, move = "mix", cfg = CFG) {
  opts <- list(
    walk = list(min = leg_min_vec(km, "walk", cfg), fare = 0),
    bus  = list(min = leg_min_vec(km, "bus", cfg),  fare = cfg$transit_fee),
    taxi = list(min = leg_min_vec(km, "taxi", cfg), fare = taxi_fare(km, cfg)))
  list(mode = leg_mode_vec(km, move, cfg), opts = opts)
}

# '다른 방법이라면' 한 줄 (걷는 구간은 없음)
leg_alt_text <- function(mode, opts) {
  if (mode == "bus")  sprintf("택시라면 %s · %s", fmt_min(opts$taxi$min), fmt_about(opts$taxi$fare))
  else if (mode == "taxi") sprintf("버스라면 %s · %s", fmt_min(opts$bus$min), fmt_won(opts$bus$fare))
  else ""
}

# 순서가 정해진 코스에 이동시간·도착시각을 계산해서 붙임
schedule_course <- function(course, start, cfg = CFG) {
  n <- nrow(course)
  course$order <- seq_len(n)
  course$travel_km <- NA_real_
  course$travel_h <- NA_real_
  course$arrive <- NA_real_
  course$leave <- NA_real_
  course$fare <- 0
  course$leg_mode <- "walk"
  course$leg_alt <- ""
  move <- if (!is.null(course$move) && !is.na(course$move[1])) course$move[1] else "mix"
  has_real <- !is.null(course$real_min)
  first_day <- min(course$day)
  for (d in unique(course$day)) {
    idx <- which(course$day == d)
    if (d == first_day) {
      pos <- start
    } else {
      prev <- max(which(course$day < d))
      pos <- c(course$lat[prev], course$lon[prev])
    }
    clock <- cfg$start_clock
    for (i in idx) {
      km <- haversine_m(pos[1], pos[2], course$lat[i], course$lon[i]) / 1000 * cfg$detour
      lp <- leg_plan(km, move, cfg)
      o <- lp$opts[[lp$mode]]
      th <- o$min / 60
      course$fare[i] <- o$fare
      course$leg_mode[i] <- lp$mode
      course$leg_alt[i] <- leg_alt_text(lp$mode, lp$opts)
      if (lp$mode == "bus" && has_real && !is.na(course$real_min[i])) {   # 버스 조회 결과가 있으면 그 값을 씀
        th <- course$real_min[i] / 60
        if (!is.na(course$real_fare[i])) course$fare[i] <- course$real_fare[i]
      }
      clock <- clock + th
      course$travel_km[i] <- km
      course$travel_h[i] <- th
      course$arrive[i] <- clock
      clock <- clock + course$hours[i]
      course$leave[i] <- clock
      clock <- clock + cfg$buffer_h
      pos <- c(course$lat[i], course$lon[i])
    }
  }
  course
}

# 하루 안에서 이동 거리가 가장 짧은 방문 순서로 바꿈 (7곳 이하는 모든 순서를 비교)
all_perms <- function(v) {
  if (length(v) <= 1) return(list(v))
  out <- list()
  for (i in seq_along(v)) for (p in all_perms(v[-i])) out[[length(out) + 1]] <- c(v[i], p)
  out
}
path_len <- function(day, ord, pos, end = NULL) {
  lat <- c(pos[1], day$lat[ord], end[1]); lon <- c(pos[2], day$lon[ord], end[2])   # end = 그날 돌아갈 숙소
  sum(haversine_m(lat[-length(lat)], lon[-length(lon)], lat[-1], lon[-1]))
}
order_day <- function(day, pos, end = NULL) {
  k <- nrow(day)
  if (k <= 1 || (k <= 2 && is.null(end))) return(day)
  if (k <= 7) {
    best <- NULL; best_len <- Inf
    for (p in all_perms(seq_len(k))) { l <- path_len(day, p, pos, end); if (l < best_len - 1e-9) { best <- p; best_len <- l } }
    return(day[best, , drop = FALSE])
  }
  # 8곳 이상: 가까운 곳부터 잇고(탐욕) 2-opt로 다듬기
  ord <- integer(0); left <- seq_len(k); cur <- pos
  while (length(left) > 0) {
    d <- haversine_m(cur[1], cur[2], day$lat[left], day$lon[left]); j <- left[which.min(d)]
    ord <- c(ord, j); left <- setdiff(left, j); cur <- c(day$lat[j], day$lon[j])
  }
  improved <- TRUE
  while (improved && k >= 2) {
    improved <- FALSE
    for (a in 1:(k - 1)) for (b in (a + 1):k) {
      cand <- c(ord[seq_len(a - 1)], rev(ord[a:b]), if (b < k) ord[(b + 1):k])
      if (path_len(day, cand, pos, end) < path_len(day, ord, pos, end) - 1e-9) { ord <- cand; improved <- TRUE }
    }
  }
  day[ord, , drop = FALSE]
}

# 전체 여행 코스 (일 수 제한 없음, 예산은 Inf면 제한 없음)
build_trip <- function(places, selected_ids, must_ids, start, budget,
                       n_days = 1, max_hours = 8, lodging = 0,
                       rain = FALSE, cfg = CFG, jitter = 0, stay = NULL, move = "mix") {
  # stay: 숙소 1행(id, name, type, lat, lon, price, note). 주면 마지막 날을 뺀 매일 끝에 숙소가 들어가고
  #       다음 날은 숙소에서 출발합니다. 숙박비는 숙소 가격을 씁니다(lodging 값은 무시).
  has_stay <- !is.null(stay) && nrow(stay) == 1
  if (has_stay) lodging <- stay$price + cfg$transit_fee        # 숙소까지 가는 교통비도 미리 떼어 둠
  stay_pos <- if (has_stay) c(stay$lat, stay$lon) else NULL
  pool <- places[places$id %in% selected_ids, , drop = FALSE]
  if (rain) pool <- pool[pool$rain_ok, , drop = FALSE]
  if (nrow(pool) == 0) return(NULL)

  plan_days <- function(nd) {
    budget_left <- budget - lodging * max(0, nd - 1)
    rows <- list()
    pos <- start
    for (d in seq_len(nd)) {
      share <- if (d < nd) budget_left / (nd - d + 1) else budget_left
      used_ids <- unlist(lapply(rows, function(r) r$id))
      day_pool <- pool[!pool$id %in% used_ids, , drop = FALSE]
      if (nrow(day_pool) == 0) break
      day <- build_day(day_pool, pos, share, max_hours, must_ids, cfg, jitter, move)
      if (nrow(day) == 0) break
      day <- order_day(day, pos, if (d < nd) stay_pos)   # 이동이 짧은 순서로 (숙소로 돌아가는 길 포함)
      day$kind <- "place"
      day$day <- length(rows) + 1L
      rows[[length(rows) + 1]] <- day
      budget_left <- budget_left - (sum(day$cost) + cfg$transit_fee * nrow(day))
      pos <- if (has_stay) stay_pos else c(day$lat[nrow(day)], day$lon[nrow(day)])
    }
    rows
  }
  rows <- plan_days(n_days)
  # 장소가 모자라 일 수가 줄었다면, 줄어든 일 수 기준으로 숙박비를 다시 계산해서 한 번 더 계획
  if (length(rows) > 0 && length(rows) < n_days) rows <- plan_days(length(rows))
  if (length(rows) == 0) return(NULL)
  if (has_stay && length(rows) > 1) {                  # 마지막 날을 뺀 매일 끝에 숙소 넣기
    for (d in seq_len(length(rows) - 1)) {
      s <- stay_row(stay, d); s$kind <- "stay"; s$day <- d
      rows[[d]] <- rbind(rows[[d]], s[, names(rows[[d]]), drop = FALSE])
    }
  }
  course <- do.call(rbind, rows)
  rownames(course) <- NULL
  course$changed <- FALSE
  course$move <- move             # 이동 방식 선호 (mix / taxi / save)
  course$orig_id <- course$id
  course$orig_name <- course$name
  course$real_min <- NA_real_      # 대중교통 조회 결과(분·원·경로 설명). 조회 전에는 추정값을 씀
  course$real_fare <- NA_real_
  course$transit_text <- ""
  course$swap_note <- ""           # 바꾼 이유 메모 (화면 표시용)
  schedule_course(course, start, cfg)
}

# 요약 수치 (비용은 모두 원 단위)
#   extra: 가는 길 왕복 교통비처럼 코스 밖에서 드는 돈
course_summary <- function(course, budget, lodging = 0, n_days = 1, cfg = CFG, extra = 0) {
  fare <- if (!is.null(course$fare)) sum(course$fare) else cfg$transit_fee * nrow(course)
  stay <- lodging * max(0, n_days - 1)
  spent <- sum(course$cost) + fare + stay + extra
  list(
    spent    = spent,
    remain   = budget - spent,
    fare     = fare,
    stay     = stay,
    extra    = extra,
    active_h = sum(course$travel_h + course$hours),
    n        = if (is.null(course$kind)) nrow(course) else sum(course$kind != "stay")
  )
}

# i번째 장소의 대안 후보: 가까운 곳 우선, 같은 카테고리면 2km 보너스
alternatives_for <- function(course, i, places, rain = FALSE, n = 2) {
  cand <- places[!places$id %in% course$id, , drop = FALSE]
  if (rain) cand <- cand[cand$rain_ok, , drop = FALSE]
  if (nrow(cand) == 0) return(cand)
  cand$dist_km <- haversine_m(course$lat[i], course$lon[i], cand$lat, cand$lon) / 1000
  cand$cost_diff <- cand$cost - course$cost[i]
  bonus <- ifelse(cand$category == course$category[i], 2, 0)
  cand <- cand[order(cand$dist_km - bonus), , drop = FALSE]
  head(cand, n)
}

# i번째 장소를 다른 장소로 교체 (원래 계획 장소는 orig_* 컬럼에 남김)
swap_stop <- function(course, i, new_row, start, cfg = CFG) {
  cols <- intersect(c("id", "name", "category", "lat", "lon", "cost", "hours", "rain_ok", "tags", "note"), names(new_row))
  course[i, cols] <- new_row[1, cols]
  course$changed[i] <- TRUE
  if (!is.null(course$real_min)) {                      # 바뀐 장소로 오가는 두 구간은 다시 조회해야 함
    course$real_min[i] <- NA; course$real_fare[i] <- NA; course$transit_text[i] <- ""
    if (i < nrow(course)) { course$real_min[i + 1] <- NA; course$real_fare[i + 1] <- NA; course$transit_text[i + 1] <- "" }
  }
  schedule_course(course, start, cfg)
}

# i번째 장소를 코스에서 빼기 (건너뛰기). 뒤 구간은 다시 계산
# 장소가 하나도 안 남은 날은 그날(과 그날 밤 숙소)도 같이 빠지고, 맨 끝에 남은 숙소도 뺍니다.
drop_stop <- function(course, i, start, cfg = CFG) {
  n <- nrow(course)
  kind <- if (is.null(course$kind)) rep("place", n) else course$kind
  if (kind[i] != "place" || sum(kind == "place") <= 1) return(NULL)
  rm <- seq_len(n) == i
  left <- tapply(kind == "place" & !rm, course$day, any)
  rm <- rm | course$day %in% as.integer(names(left)[!left])
  while (any(!rm) && kind[max(which(!rm))] == "stay") rm[max(which(!rm))] <- TRUE
  if (!is.null(course$real_min)) {                      # 빠진 곳 바로 다음 구간은 다시 조회해야 함
    nxt <- which(c(FALSE, rm[-n]) & !rm)
    course$real_min[nxt] <- NA; course$real_fare[nxt] <- NA; course$transit_text[nxt] <- ""
  }
  course <- course[!rm, , drop = FALSE]
  rownames(course) <- NULL
  course$day <- match(course$day, unique(course$day))
  schedule_course(course, start, cfg)
}
