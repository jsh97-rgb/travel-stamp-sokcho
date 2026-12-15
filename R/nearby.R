# 카카오 검색으로 장소 좌표 보정 + 근처 맛집·카페 추가 --------------------------
# REST 키(KAKAO_REST_KEY)가 없으면 아무것도 하지 않고 원래 값을 씁니다.

GEO_CACHE <- "data/places_geo.csv"          # 보정한 좌표를 저장 (다시 검색하지 않으려고)
# 프랜차이즈 (근처 추천에서는 거의 안 고르게: 태그 '프랜차이즈'가 붙으면 점수를 크게 낮춰요)
FRANCHISE_RE <- paste(c("스타벅스", "이디야", "메가커피", "메가MGC", "메가엠지씨", "빽다방", "컴포즈",
                        "투썸", "할리스", "파리바게뜨", "뚜레쥬르", "맥도날드", "버거킹", "롯데리아",
                        "KFC", "맘스터치", "노랑통닭", "교촌", "BBQ", "bhc", "굽네", "서브웨이", "던킨",
                        "공차", "파파존스", "도미노피자", "피자헛", "본죽", "김밥천국", "이삭토스트",
                        "설빙", "배스킨라빈스", "쉐이크쉑", "빕스", "아웃백", "VIPS", "신전떡볶이",
                        "엽기떡볶이", "놀부", "계절밥상"), collapse = "|")
NEARBY <- new.env(parent = emptyenv())      # 근처 맛집·카페 결과 (앱을 켜 두는 동안 기억)

in_sokcho <- function(lat, lon) lat >= 38.0 & lat <= 38.45 & lon >= 128.3 & lon <= 128.8
squash <- function(x) gsub("[[:space:]]", "", x)

# 장소 이름을 '속초 + 이름'으로 검색해서, 이름이 맞고 속초 안에 있는 결과의 좌표로 바꿈
geo_refine <- function(places) {
  if (!kakao_search_on()) return(places)
  cache <- if (file.exists(GEO_CACHE)) {
    read.csv(GEO_CACHE, stringsAsFactors = FALSE, encoding = "UTF-8")
  } else data.frame(id = character(), lat = numeric(), lon = numeric(), stringsAsFactors = FALSE)
  for (i in seq_len(nrow(places))) {
    id <- places$id[i]
    hit <- cache[cache$id == id, , drop = FALSE]
    if (nrow(hit) == 1) {
      places$lat[i] <- hit$lat; places$lon[i] <- hit$lon
      next
    }
    res <- kakao_search(paste("속초", places$name[i]), size = 5)
    if (!isTRUE(res$ok) || is.null(res$places) || nrow(res$places) == 0) next
    p <- res$places
    ok <- in_sokcho(p$lat, p$lon) & grepl(squash(places$name[i]), squash(p$name), fixed = TRUE)
    if (!any(ok)) next
    j <- which(ok)[1]
    places$lat[i] <- p$lat[j]; places$lon[i] <- p$lon[j]
    cache <- rbind(cache, data.frame(id = id, lat = p$lat[j], lon = p$lon[j], stringsAsFactors = FALSE))
  }
  tryCatch(write.csv(cache, GEO_CACHE, row.names = FALSE, fileEncoding = "UTF-8"), error = function(e) NULL)
  places
}

# 숙소도 같은 방식으로 좌표 보정 (이름 검색 결과를 쓰고, 캐시는 "stay-" 접두사로 따로 저장)
refine_stays <- function(stays) {
  if (is.null(stays) || nrow(stays) == 0) return(stays)
  tmp <- data.frame(id = paste0("stay-", stays$id), name = stays$name,
                    lat = stays$lat, lon = stays$lon, stringsAsFactors = FALSE)
  tmp <- tryCatch(geo_refine(tmp), error = function(e) tmp)
  stays$lat <- tmp$lat
  stays$lon <- tmp$lon
  stays
}

# 카카오 카테고리 검색 (FD6 음식점, CE7 카페) - 한 지점 둘레 radius(m) 안, 가까운 순
kakao_category <- function(lat, lon, group, radius = 500, size = 2) {
  key <- kakao_rest_key()
  if (!nzchar(key)) return(NULL)
  resp <- tryCatch(
    httr::GET("https://dapi.kakao.com/v2/local/search/category.json",
              query = list(category_group_code = group, x = lon, y = lat,
                           radius = radius, sort = "distance", size = size),
              httr::add_headers(Authorization = paste("KakaoAK", key)), httr::timeout(8)),
    error = function(e) NULL)
  if (is.null(resp) || httr::status_code(resp) >= 400) return(NULL)
  parsed <- tryCatch(jsonlite::fromJSON(httr::content(resp, as = "text", encoding = "UTF-8"),
                                        simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(parsed)) return(NULL)
  parse_kakao_places(parsed$documents)
}

# 한 장소 근처의 맛집·카페 (같은 지점은 한 번만 검색)
nearby_eats <- function(lat, lon) {
  key <- sprintf("%.4f_%.4f", lat, lon)
  if (exists(key, envir = NEARBY, inherits = FALSE)) return(get(key, envir = NEARBY, inherits = FALSE))
  out <- list()
  for (g in c("FD6", "CE7")) {
    p <- kakao_category(lat, lon, g)
    if (is.null(p) || nrow(p) == 0) next
    cafe <- g == "CE7"
    out[[length(out) + 1]] <- data.frame(
      id = paste0("n", p$id), name = p$name, category = if (cafe) "카페" else "먹거리",
      lat = p$lat, lon = p$lon, cost = if (cafe) 8000 else 12000, hours = if (cafe) 0.7 else 1,
      rain_ok = TRUE,
      tags = ifelse(grepl(FRANCHISE_RE, p$name, ignore.case = TRUE), "근처|프랜차이즈", "근처"),
      note = "근처 추천 (카카오 검색)", stringsAsFactors = FALSE)
  }
  res <- if (length(out)) do.call(rbind, out) else NULL
  assign(key, res, envir = NEARBY)
  res
}

# 고른 장소들 근처의 맛집·카페를 한 번에 모음 (places와 같은 열)
nearby_pool <- function(ids, places) {
  if (!kakao_search_on()) return(NULL)
  rows <- places[places$id %in% ids, , drop = FALSE]
  got <- lapply(seq_len(nrow(rows)), function(i) nearby_eats(rows$lat[i], rows$lon[i]))
  got <- got[!vapply(got, is.null, logical(1))]
  if (length(got) == 0) return(NULL)
  out <- do.call(rbind, got)
  out <- out[!duplicated(out$id), , drop = FALSE]
  out <- out[!out$id %in% places$id, , drop = FALSE]
  if (nrow(out) == 0) return(NULL)
  out[, c("id", "name", "category", "lat", "lon", "cost", "hours", "rain_ok", "tags", "note"), drop = FALSE]
}
