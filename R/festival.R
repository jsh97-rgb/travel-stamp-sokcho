# 지역 축제 -------------------------------------------------------------------------
# TOURAPI_KEY가 있으면 한국관광공사 행사정보(searchFestival2)에서 오늘 이후 축제를 가져오고,
# 없거나 실패하면 data/festivals.csv(뉴스 기사로 확인해 둔 목록, 출처 표기)를 보여 줍니다.

NEAR_AREAS <- c("고성", "양양", "강릉", "인제")     # 속초에서 가까운 시·군

load_festivals <- function(path = "data/festivals.csv") {
  f <- read.csv(path, stringsAsFactors = FALSE, encoding = "UTF-8")
  f$start <- as.Date(f$start); f$end <- as.Date(f$end)
  f$lat <- suppressWarnings(as.numeric(f$lat)); f$lon <- suppressWarnings(as.numeric(f$lon))
  f$live <- FALSE                                   # 미리 넣어 둔 목록
  f[, c("name", "area", "start", "end", "place", "lat", "lon", "query", "note", "source", "live")]
}

# 주소에서 시·군 이름 뽑기 ("강원특별자치도 속초시 ..." -> "속초")
area_of <- function(addr) {
  for (tok in strsplit(trimws(addr), "\\s+")[[1]]) {
    if (grepl("(광역시|특별시|특별자치시)$", tok)) return(sub("(광역시|특별시|특별자치시)$", "", tok))   # 부산, 서울, 세종
    if (grepl("도$", tok)) next                                                                   # 강원특별자치도 등은 건너뜀
    if (grepl("(시|군)$", tok)) return(sub("(시|군)$", "", tok))
  }
  ""
}

parse_tour_festivals <- function(parsed) {
  hdr <- parsed$response$header
  code <- if (is.null(hdr$resultCode)) "" else as.character(hdr$resultCode)
  if (!identical(code, "0000")) return(list(ok = FALSE, message = sprintf("TourAPI 오류: %s (%s)", .s(hdr$resultMsg), code)))
  items <- parsed$response$body$items
  if (is.null(items) || identical(items, "") || is.null(items$item)) return(list(ok = TRUE, festivals = NULL))
  it <- items$item
  if (!is.null(names(it))) it <- list(it)
  to_date <- function(x) suppressWarnings(as.Date(.s(x), format = "%Y%m%d"))
  rows <- lapply(it, function(d) {
    s <- to_date(d$eventstartdate); e <- to_date(d$eventenddate)
    if (is.na(s) || !nzchar(.s(d$title))) return(NULL)
    if (is.na(e)) e <- s
    addr <- .s(d$addr1)
    data.frame(name = trimws(.s(d$title)), area = area_of(addr), start = s, end = e, place = addr,
               lat = suppressWarnings(as.numeric(.s(d$mapy))), lon = suppressWarnings(as.numeric(.s(d$mapx))),
               query = trimws(.s(d$title)), note = "", source = "한국관광공사 TourAPI", live = TRUE,
               stringsAsFactors = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  list(ok = TRUE, festivals = if (length(rows)) do.call(rbind, rows) else NULL)
}

# 오늘 이후(진행 중 포함) 축제. area_code: 32 = 강원, NULL = 전국
tour_festivals <- function(area_code = 32, today = Sys.Date(), rows = 100, key = tourapi_key(),
                           base = getOption("travelstamp.tourapi_base", TOURAPI_BASE)) {
  if (!nzchar(key)) return(list(ok = FALSE, message = "TOURAPI_KEY가 없어요."))
  q <- list(serviceKey = key, MobileOS = "ETC", MobileApp = "TravelStamp", `_type` = "json",
            numOfRows = rows, pageNo = 1, arrange = "A", eventStartDate = format(today, "%Y%m%d"))
  if (!is.null(area_code)) q$areaCode <- area_code
  resp <- tryCatch(httr::GET(paste0(base, "/searchFestival2"), query = q, httr::timeout(15)), error = function(e) NULL)
  if (is.null(resp)) return(list(ok = FALSE, message = "TourAPI 서버에 연결하지 못했어요."))
  if (httr::status_code(resp) >= 400) return(list(ok = FALSE, message = sprintf("TourAPI 오류 (HTTP %d)", httr::status_code(resp))))
  parsed <- tryCatch(jsonlite::fromJSON(httr::content(resp, as = "text", encoding = "UTF-8"), simplifyVector = FALSE),
                     error = function(e) NULL)
  if (is.null(parsed)) return(list(ok = FALSE, message = "TourAPI 응답을 읽지 못했어요."))
  parse_tour_festivals(parsed)
}

# 상태(진행 중 / 곧 / 지난 축제)를 붙이고, 범위(scope)로 거른 뒤 보기 좋은 순서로 정렬
#  scope: "here" = 속초, "near" = 속초 + 인근, "all" = 전체
festival_view <- function(f, scope = "here", today = Sys.Date(), region = REGION) {
  if (is.null(f) || nrow(f) == 0) return(f)
  keep <- switch(scope, here = f$area == region, near = f$area %in% c(region, NEAR_AREAS), rep(TRUE, nrow(f)))
  f <- f[keep, , drop = FALSE]
  if (nrow(f) == 0) return(f)
  f$status <- ifelse(today >= f$start & today <= f$end, "now", ifelse(today < f$start, "soon", "past"))
  f$dday <- as.integer(f$start - today)
  f$when <- ifelse(f$start == f$end, format(f$start, "%m.%d"),
                   paste0(format(f$start, "%m.%d"), " ~ ", format(f$end, "%m.%d")))
  f$when <- paste0(format(f$start, "%Y."), f$when)
  ord <- order(match(f$status, c("now", "soon", "past")),
               ifelse(f$status == "past", -as.numeric(f$end), as.numeric(f$start)))
  f[ord, , drop = FALSE]
}

festival_badge <- function(status, dday) {
  if (status == "now") "지금 열려요" else if (status == "soon") sprintf("D-%d", dday) else "지난 축제"
}

# 축제 -> 코스에 넣을 장소 1행 (좌표가 있을 때만)
festival_place <- function(frow) {
  data.frame(id = paste0("f", substr(gsub("[^0-9a-z]", "", tolower(digest_name(frow$name))), 1, 10)),
             name = frow$name, category = "축제", lat = frow$lat, lon = frow$lon, cost = 0, hours = 1.5,
             rain_ok = FALSE, tags = "구경|먹거리|축제", note = frow$note, stringsAsFactors = FALSE)
}
# 이름으로 만든 짧은 고정 ID (패키지 없이): 글자 코드 합을 이용
digest_name <- function(x) {
  v <- utf8ToInt(x)
  sprintf("%x%x", sum(v * seq_along(v)) %% 16777213, length(v))
}
