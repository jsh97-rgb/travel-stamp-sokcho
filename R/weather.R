# 기상청 단기예보 -> 오늘 비 올 가능성 판단 ----------------------------------------
# 키: 공공데이터포털 '기상청_단기예보 조회서비스' 활용 신청 후 KMA_KEY (없으면 TOURAPI_KEY를 대신 시도)
# 속초 시내 한 지점의 예보 격자로 단순화했어요. (설악산 쪽은 날씨가 다를 수 있어요)

KMA_URL <- "https://apis.data.go.kr/1360000/VilageFcstInfoService_2.0/getVilageFcst"
# 위경도 -> 기상청 예보 격자(nx, ny). 기상청이 공개한 Lambert 정각원추도법 변환식
kma_grid <- function(lat, lon) {
  RE <- 6371.00877; GRID <- 5.0; SLAT1 <- 30; SLAT2 <- 60; OLON <- 126; OLAT <- 38; XO <- 43; YO <- 136
  d <- pi / 180
  re <- RE / GRID; s1 <- SLAT1 * d; s2 <- SLAT2 * d; olon <- OLON * d; olat <- OLAT * d
  sn <- log(cos(s1) / cos(s2)) / log(tan(pi * 0.25 + s2 * 0.5) / tan(pi * 0.25 + s1 * 0.5))
  sf <- tan(pi * 0.25 + s1 * 0.5)^sn * cos(s1) / sn
  ro <- re * sf / tan(pi * 0.25 + olat * 0.5)^sn
  ra <- re * sf / tan(pi * 0.25 + lat * d * 0.5)^sn
  th <- lon * d - olon
  if (th > pi) th <- th - 2 * pi
  if (th < -pi) th <- th + 2 * pi
  th <- th * sn
  c(nx = floor(ra * sin(th) + XO + 0.5), ny = floor(ro - ra * cos(th) + YO + 0.5))
}
KMA_GRID <- kma_grid(38.2070, 128.5918)   # 속초 시내 기준
kma_key <- function() {
  k <- trimws(Sys.getenv("KMA_KEY", ""))
  if (!nzchar(k)) k <- trimws(Sys.getenv("TOURAPI_KEY", ""))
  if (grepl("%", k, fixed = TRUE)) k <- utils::URLdecode(k)
  k
}
weather_on <- function() nzchar(kma_key())

# 단기예보 발표 시각: 02,05,08,11,14,17,20,23시 (발표 약 10분 뒤부터 조회 가능)
kma_base <- function(now = Sys.time()) {
  now <- as.POSIXct(now, tz = "Asia/Seoul")
  for (back in 0:1) {
    day <- as.Date(format(now, "%Y-%m-%d", tz = "Asia/Seoul")) - back
    for (h in rev(c(2, 5, 8, 11, 14, 17, 20, 23))) {
      avail <- as.POSIXct(sprintf("%s %02d:10:00", format(day), h), tz = "Asia/Seoul")
      if (avail <= now) return(list(date = format(day, "%Y%m%d"), time = sprintf("%02d00", h)))
    }
  }
}

# 응답 -> 표(date, time, cat, value). 실패하면 ok=FALSE와 메시지
parse_kma <- function(parsed) {
  hdr <- parsed$response$header
  code <- if (is.null(hdr$resultCode)) "" else as.character(hdr$resultCode)
  if (!code %in% c("00", "0")) {
    return(list(ok = FALSE, code = code, message = sprintf("기상청 API 오류: %s (%s)", .s(hdr$resultMsg), code)))
  }
  it <- parsed$response$body$items$item
  if (is.null(it)) return(list(ok = TRUE, code = code, data = data.frame()))
  if (!is.null(names(it))) it <- list(it)
  d <- data.frame(date = vapply(it, function(x) .s(x$fcstDate), ""), time = vapply(it, function(x) .s(x$fcstTime), ""),
                  cat = vapply(it, function(x) .s(x$category), ""), value = vapply(it, function(x) .s(x$fcstValue), ""),
                  stringsAsFactors = FALSE)
  list(ok = TRUE, code = code, data = d)
}

# 활동 시간대(기본 9~21시) 예보로 비/눈 여부 판단: 강수형태(PTY)가 0이 아니거나 강수확률(POP)이 60% 이상이면 '비 예상'
rain_summary <- function(d, date, hours = 9:21, pop_cut = 60) {
  hh <- as.integer(substr(d$time, 1, 2))
  w <- d[d$date == date & hh %in% hours, , drop = FALSE]
  if (nrow(w) == 0) return(list(known = FALSE, rain = FALSE, msg = "오늘 활동 시간대 예보를 찾지 못했어요."))
  pty <- suppressWarnings(as.numeric(w$value[w$cat == "PTY"]))
  pop <- suppressWarnings(as.numeric(w$value[w$cat == "POP"]))
  tmp <- suppressWarnings(as.numeric(w$value[w$cat == "TMP"]))
  pop_max <- if (length(pop[!is.na(pop)])) max(pop, na.rm = TRUE) else NA
  has_pty <- any(pty > 0, na.rm = TRUE)
  rain <- has_pty || (!is.na(pop_max) && pop_max >= pop_cut)
  msg <- sprintf("오늘 낮 예보: 강수확률 최대 %s%%, 기온 %s~%s°C. %s",
                 ifelse(is.na(pop_max), "?", pop_max),
                 ifelse(length(tmp[!is.na(tmp)]), min(tmp, na.rm = TRUE), "?"),
                 ifelse(length(tmp[!is.na(tmp)]), max(tmp, na.rm = TRUE), "?"),
                 if (rain) "☔ 비(또는 눈) 가능성이 높아서 실내 위주 코스를 추천해요." else "맑거나 강수 가능성이 낮아요.")
  list(known = TRUE, rain = rain, pop_max = pop_max, msg = msg)
}

kma_fetch <- function(now = Sys.time(), key = kma_key(), url = getOption("travelstamp.kma_url", KMA_URL)) {
  if (!nzchar(key)) return(list(ok = FALSE, message = "KMA_KEY(공공데이터포털 인증키)가 필요해요."))
  base <- kma_base(now)
  all <- list()
  for (pg in 1:3) {
    resp <- tryCatch(
      httr::GET(url, query = list(serviceKey = key, pageNo = pg, numOfRows = 1000, dataType = "JSON",
                                  base_date = base$date, base_time = base$time,
                                  nx = KMA_GRID[["nx"]], ny = KMA_GRID[["ny"]]), httr::timeout(15)),
      error = function(e) NULL)
    if (is.null(resp)) return(list(ok = FALSE, message = "기상청 서버에 연결하지 못했어요."))
    if (httr::status_code(resp) >= 400) return(list(ok = FALSE, message = sprintf("기상청 API 오류 (HTTP %d)", httr::status_code(resp))))
    parsed <- tryCatch(jsonlite::fromJSON(httr::content(resp, as = "text", encoding = "UTF-8"), simplifyVector = FALSE),
                       error = function(e) NULL)
    if (is.null(parsed)) return(list(ok = FALSE, message = "기상청 응답을 읽지 못했어요. (키 오류면 JSON이 아닌 문서가 올 수 있어요)"))
    r <- parse_kma(parsed)
    if (!r$ok) return(list(ok = FALSE, message = r$message))
    if (nrow(r$data) == 0) break
    all[[pg]] <- r$data
    if (nrow(r$data) < 1000) break
  }
  if (length(all) == 0) return(list(ok = FALSE, message = "예보 데이터가 비어 있어요."))
  list(ok = TRUE, data = do.call(rbind, all), base = base)
}

weather_today <- function(now = Sys.time(), ...) {
  r <- kma_fetch(now, ...)
  if (!isTRUE(r$ok)) return(r)
  today <- format(as.POSIXct(now, tz = "Asia/Seoul"), "%Y%m%d", tz = "Asia/Seoul")
  c(list(ok = TRUE), rain_summary(r$data, today))
}
