# 숙소 ------------------------------------------------------------------------
# 여러 날 여행이면 숙소 한 곳을 정해서, 마지막 날을 뺀 매일 저녁에 일정으로 넣습니다.
# 다음 날은 숙소에서 출발해요. (여행 내내 같은 숙소 한 곳을 쓰는 방식)
# 숙소 행은 코스 표에 kind = "stay" 로 들어가고, id는 "<숙소id>-n<몇째 밤>" 이에요.

load_stays <- function(path = "data/stays.csv") {
  if (!file.exists(path)) {
    return(data.frame(id = character(), name = character(), type = character(), lat = numeric(),
                      lon = numeric(), price = numeric(), note = character(), stringsAsFactors = FALSE))
  }
  df <- read.csv(path, stringsAsFactors = FALSE, encoding = "UTF-8")
  names(df)[1] <- sub("^.*id$", "id", names(df)[1])          # 파일 앞 BOM이 붙어 있어도 안전하게
  if (!"note" %in% names(df)) df$note <- ""
  df$note[is.na(df$note)] <- ""
  df <- df[!is.na(df$lat) & !is.na(df$lon), , drop = FALSE]
  df[, c("id", "name", "type", "lat", "lon", "price", "note")]
}

is_stay_id <- function(id) grepl("-n[0-9]+$", id)
stay_base_id <- function(id) sub("-n[0-9]+$", "", id)
is_stay <- function(course) if (is.null(course$kind)) rep(FALSE, nrow(course)) else course$kind == "stay"

# 숙소 1행 -> 코스에 넣을 1행 (places.csv와 같은 열)
stay_row <- function(stay, night) {
  data.frame(id = sprintf("%s-n%d", stay$id[1], as.integer(night)), name = stay$name[1], category = "숙소",
             lat = stay$lat[1], lon = stay$lon[1], cost = stay$price[1], hours = 0, rain_ok = TRUE,
             tags = "쉼", note = paste(c(stay$type[1], if (nzchar(stay$note[1])) stay$note[1]), collapse = " · "),
             stringsAsFactors = FALSE)
}

# "알아서 골라 줘": 갈 곳들의 가운데에서 가깝고 부담이 적은 숙소
#   점수 = 가운데까지 거리(km) + 1박 가격(10만원당 1km로 침). 예산이 있으면 숙박비는 예산의 절반까지만.
pick_stay <- function(stays, pool, must_ids = character(0), budget = Inf, nights = 1, jitter = 0) {
  if (is.null(stays) || nrow(stays) == 0 || nrow(pool) == 0) return(NULL)
  must <- pool[pool$id %in% must_ids, , drop = FALSE]
  base <- if (nrow(must) > 0) must else pool
  c_lat <- stats::median(base$lat); c_lon <- stats::median(base$lon)   # 먼 곳 하나에 끌려가지 않게 중앙값
  ok <- stays$price * nights <= budget * 0.5
  if (!any(ok)) ok <- stays$price == min(stays$price)
  s <- stays[ok, , drop = FALSE]
  d_km <- haversine_m(c_lat, c_lon, s$lat, s$lon) / 1000
  score <- d_km + s$price / 100000
  if (jitter > 0) score <- score * runif(length(score), 1 - jitter, 1 + jitter)
  s[which.min(score), , drop = FALSE]
}

# 숙소를 바꿀 때 보여 줄 다른 숙소 (그날 마지막으로 들른 곳에서 가까운 순)
stay_alternatives <- function(course, i, stays, n = 4) {
  cur <- stay_base_id(course$id[i])
  cand <- stays[stays$id != cur, , drop = FALSE]
  if (nrow(cand) == 0) return(cbind(cand, dist_km = numeric(0)))
  ref <- if (i > 1 && course$day[i - 1] == course$day[i]) i - 1 else i
  cand$dist_km <- haversine_m(course$lat[ref], course$lon[ref], cand$lat, cand$lon) / 1000
  head(cand[order(cand$dist_km), , drop = FALSE], n)
}

# 코스의 숙소를 전부 다른 숙소로 바꿈 (매일 밤 같은 숙소)
set_stay <- function(course, stay, start, cfg = CFG) {
  idx <- which(is_stay(course))
  if (length(idx) == 0) return(course)
  for (k in seq_along(idx)) {
    i <- idx[k]
    new <- stay_row(stay, k)
    course[i, names(new)] <- new[1, ]
    for (j in c(i, if (i < nrow(course)) i + 1)) {            # 숙소로 가는 길, 숙소에서 나오는 길은 다시 조회
      course$real_min[j] <- NA; course$real_fare[j] <- NA; course$transit_text[j] <- ""
    }
  }
  schedule_course(course, start, cfg)
}

# 화면·지도에 쓸 번호: 장소는 1, 2, 3 ... 숙소는 "숙"
stop_labels <- function(course) {
  st <- is_stay(course)
  lab <- character(nrow(course))
  lab[!st] <- as.character(seq_len(sum(!st)))
  lab[st] <- "숙"
  lab
}

# 통계용: 숙소 도장은 빼고, 순서는 장소끼리만 다시 매김
places_only <- function(stamps, course) {
  if (is.null(course)) return(list(stamps = stamps, course = course))
  co <- course[!is_stay(course), , drop = FALSE]
  st <- stamps[!is_stay_id(stamps$place_id), , drop = FALSE]
  if (nrow(st) > 0) st$order <- match(st$place_id, co$id)
  list(stamps = st[!is.na(st$order), , drop = FALSE], course = co)
}
