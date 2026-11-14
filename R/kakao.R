# 카카오 / 구글 지도 연동 ----------------------------------------------------
# 키가 없으면 모두 꺼지고, 앱은 기본 지도(leaflet)로 그대로 동작합니다.
#   KAKAO_JS_KEY   : 지도 화면용 (JavaScript 키, 등록한 웹 도메인에서만 동작)
#   KAKAO_REST_KEY : 장소 검색용 (REST API 키, 서버에서만 사용 - 화면에 노출하지 않음)
# 키는 코드에 쓰지 않고 kakao.env 파일(내 컴퓨터) 또는 환경 변수(Render)로 넣습니다.

kakao_js_key   <- function() trimws(Sys.getenv("KAKAO_JS_KEY", ""))
kakao_rest_key <- function() trimws(Sys.getenv("KAKAO_REST_KEY", ""))
kakao_map_on    <- function() nzchar(kakao_js_key())
kakao_search_on <- function() nzchar(kakao_rest_key())

KAKAO_LOCAL_URL <- "https://dapi.kakao.com/v2/local/search/keyword.json"

# 카카오 카테고리 그룹 중 실내로 보는 곳 (비 오는 날 모드용 추정값)
INDOOR_GROUPS <- c("음식점", "카페", "문화시설", "숙박", "대형마트", "병원")

.s <- function(x) if (is.null(x) || length(x) == 0 || is.na(x[1])) "" else as.character(x[1])

empty_found <- function() {
  data.frame(id = character(), name = character(), category = character(), address = character(),
             lat = numeric(), lon = numeric(), rain_ok = logical(), stringsAsFactors = FALSE)
}

# 카카오 응답(documents 목록)을 표로 바꿈. x = 경도, y = 위도
parse_kakao_places <- function(docs) {
  rows <- lapply(docs, function(d) {
    lat <- suppressWarnings(as.numeric(.s(d$y)))
    lon <- suppressWarnings(as.numeric(.s(d$x)))
    if (is.na(lat) || is.na(lon) || !nzchar(.s(d$id)) || !nzchar(.s(d$place_name))) return(NULL)
    grp <- .s(d$category_group_name)
    cat_name <- .s(d$category_name)
    category <- if (nzchar(grp)) grp
                else if (nzchar(cat_name)) trimws(tail(strsplit(cat_name, ">", fixed = TRUE)[[1]], 1))
                else "기타"
    addr <- if (nzchar(.s(d$road_address_name))) .s(d$road_address_name) else .s(d$address_name)
    data.frame(id = paste0("k", .s(d$id)), name = .s(d$place_name), category = category,
               address = addr, lat = lat, lon = lon, rain_ok = grp %in% INDOOR_GROUPS,
               stringsAsFactors = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0) return(empty_found())
  do.call(rbind, rows)
}

# 키워드로 장소 검색 (서버에서 호출). 실패해도 앱이 멈추지 않도록 메시지만 돌려줌
# group = "AD5" 를 주면 숙박 업소만 찾습니다 (카카오 카테고리 그룹 코드)
kakao_search <- function(query, key = kakao_rest_key(), size = 8, page = 1,
                         url = getOption("travelstamp.kakao_local_url", KAKAO_LOCAL_URL), group = NULL) {
  query <- trimws(query)
  if (!nzchar(key)) return(list(ok = FALSE, message = "카카오 REST 키가 설정되지 않았어요."))
  if (!nzchar(query)) return(list(ok = FALSE, message = "검색어를 입력해 주세요."))
  resp <- tryCatch(
    httr::GET(url, query = c(list(query = query, size = size, page = page),
                             if (!is.null(group)) list(category_group_code = group)),
              httr::add_headers(Authorization = paste("KakaoAK", key)), httr::timeout(8)),
    error = function(e) NULL)
  if (is.null(resp)) return(list(ok = FALSE, message = "카카오 서버에 연결하지 못했어요. 잠시 후 다시 시도해 주세요."))
  code <- httr::status_code(resp)
  if (code %in% c(401, 403)) return(list(ok = FALSE, message = "카카오 REST 키를 확인해 주세요. (키가 틀렸거나 카카오맵 사용 설정이 꺼져 있을 수 있어요)"))
  if (code == 429) return(list(ok = FALSE, message = "카카오 무료 호출 한도를 넘었어요. 내일 다시 시도해 주세요."))
  if (code >= 400) return(list(ok = FALSE, message = sprintf("카카오 검색 오류가 났어요. (코드 %d)", code)))
  parsed <- tryCatch(jsonlite::fromJSON(httr::content(resp, as = "text", encoding = "UTF-8"),
                                        simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(parsed)) return(list(ok = FALSE, message = "검색 결과를 읽지 못했어요."))
  list(ok = TRUE, places = parse_kakao_places(parsed$documents), message = NULL)
}

# 검색 결과 1행 -> 코스에 넣을 장소 1행 (places.csv와 같은 열)
as_course_place <- function(found_row, cost = 10000, hours = 1) {
  cost <- suppressWarnings(as.numeric(cost)); if (is.na(cost) || cost < 0) cost <- 0
  hours <- suppressWarnings(as.numeric(hours)); if (is.na(hours)) hours <- 1
  hours <- min(6, max(0.5, hours))
  data.frame(id = found_row$id, name = found_row$name, category = found_row$category,
             lat = found_row$lat, lon = found_row$lon, cost = cost, hours = hours,
             rain_ok = found_row$rain_ok, tags = "", note = "", stringsAsFactors = FALSE)
}

# 카카오맵 / 구글맵 앱·웹으로 여는 링크 (API 키 필요 없음)
map_link_urls <- function(name, lat, lon) {
  nm <- utils::URLencode(gsub("[,/]", " ", name), reserved = TRUE)
  list(
    kakao  = sprintf("https://map.kakao.com/link/map/%s,%.6f,%.6f", nm, lat, lon),
    google = sprintf("https://www.google.com/maps/dir/?api=1&destination=%.6f%%2C%.6f", lat, lon)
  )
}

map_link_tags <- function(name, lat, lon) {
  u <- map_link_urls(name, lat, lon)
  tagList(
    tags$a(href = u$kakao, target = "_blank", rel = "noopener", class = "btn btn-outline-secondary btn-sm", "카카오맵"),
    tags$a(href = u$google, target = "_blank", rel = "noopener", class = "btn btn-outline-secondary btn-sm", "구글맵 길찾기")
  )
}

# 카카오맵 JavaScript(www/kakao_map.js)로 보내는 지도 데이터
kakao_payload <- function(df, popup = NULL, start = NULL, skipped = NULL) {
  if (nrow(df) > 0 && is.null(df$col)) df$col <- DAY_COL[(df$day - 1) %% length(DAY_COL) + 1]
  if (is.null(popup)) popup <- sprintf("<b>%s. %s</b>", df$label, htmltools::htmlEscape(df$name))
  pts <- lapply(seq_len(nrow(df)), function(i) {
    list(label = as.character(df$label[i]), name = df$name[i], lat = df$lat[i], lon = df$lon[i],
         col = df$col[i], popup = popup[i])
  })
  out <- list(points = pts)
  if (!is.null(start)) out$start <- list(lat = start[1], lon = start[2])
  if (!is.null(skipped) && nrow(skipped) > 0) {
    out$skipped <- lapply(seq_len(nrow(skipped)), function(i) {
      list(name = skipped$name[i], lat = skipped$lat[i], lon = skipped$lon[i])
    })
  }
  out
}
