# 한국관광공사 TourAPI (국문 관광정보 서비스 KorService2) -------------------------
# 키: 공공데이터포털에서 발급한 일반 인증키 -> kakao.env 의 TOURAPI_KEY 에 넣습니다.
# 이 파일은 장소 '후보'를 가져오는 용도예요. (tools/fetch_tourapi.R 에서 사용)

TOURAPI_BASE <- "https://apis.data.go.kr/B551011/KorService2"
tourapi_key <- function() {
  k <- trimws(Sys.getenv("TOURAPI_KEY", ""))
  if (grepl("%", k, fixed = TRUE)) k <- utils::URLdecode(k)   # 인코딩된 키를 넣어도 한 번만 인코딩되게
  k
}

# 응답(JSON 리스트)에서 장소 목록을 꺼내 표로 만듦. mapx = 경도, mapy = 위도
parse_tour_items <- function(parsed) {
  hdr <- parsed$response$header
  code <- if (is.null(hdr$resultCode)) "" else as.character(hdr$resultCode)
  if (!identical(code, "0000")) {
    return(list(ok = FALSE, message = sprintf("TourAPI 오류: %s (%s)", .s(hdr$resultMsg), code), items = NULL))
  }
  items <- parsed$response$body$items
  if (is.null(items) || identical(items, "") || is.null(items$item)) {
    return(list(ok = TRUE, message = NULL, items = empty_tour()))
  }
  it <- items$item
  if (!is.null(names(it))) it <- list(it)          # 1건이면 리스트가 아니라 객체로 옴
  rows <- lapply(it, function(d) {
    lat <- suppressWarnings(as.numeric(.s(d$mapy))); lon <- suppressWarnings(as.numeric(.s(d$mapx)))
    if (is.na(lat) || is.na(lon) || !nzchar(.s(d$title))) return(NULL)
    data.frame(id = paste0("t", .s(d$contentid)), name = trimws(.s(d$title)), type = .s(d$contenttypeid),
               address = .s(d$addr1), lat = lat, lon = lon, stringsAsFactors = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  list(ok = TRUE, message = NULL, items = if (length(rows)) do.call(rbind, rows) else empty_tour())
}

empty_tour <- function() data.frame(id = character(), name = character(), type = character(),
                                    address = character(), lat = numeric(), lon = numeric(),
                                    stringsAsFactors = FALSE)

# 지역 기반 장소 목록 (area_code 32 = 강원. 속초만 고르는 건 주소로 거릅니다). 실패해도 앱/스크립트가 멈추지 않게 메시지로 돌려줌
tourapi_list <- function(content_type = 12, area_code = 32, page = 1, rows = 100,
                         key = tourapi_key(), base = getOption("travelstamp.tourapi_base", TOURAPI_BASE)) {
  if (!nzchar(key)) return(list(ok = FALSE, message = "kakao.env에 TOURAPI_KEY가 필요해요.", items = NULL))
  resp <- tryCatch(
    httr::GET(paste0(base, "/areaBasedList2"),
              query = list(serviceKey = key, MobileOS = "ETC", MobileApp = "TravelStamp", `_type` = "json",
                           numOfRows = rows, pageNo = page, areaCode = area_code,
                           contentTypeId = content_type, arrange = "O"),
              httr::timeout(15)),
    error = function(e) NULL)
  if (is.null(resp)) return(list(ok = FALSE, message = "TourAPI 서버에 연결하지 못했어요.", items = NULL))
  code <- httr::status_code(resp)
  if (code %in% c(401, 403)) return(list(ok = FALSE, message = "TourAPI 키를 확인해 주세요. (활용 신청 승인 후 반영까지 시간이 걸릴 수 있어요)", items = NULL))
  if (code >= 400) return(list(ok = FALSE, message = sprintf("TourAPI 오류 (HTTP %d)", code), items = NULL))
  parsed <- tryCatch(jsonlite::fromJSON(httr::content(resp, as = "text", encoding = "UTF-8"),
                                        simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(parsed)) return(list(ok = FALSE, message = "TourAPI 응답을 읽지 못했어요. (키가 틀리면 JSON이 아닌 오류 문서가 올 수 있어요)", items = NULL))
  parse_tour_items(parsed)
}
