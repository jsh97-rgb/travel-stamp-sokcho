# 시군구 경계(2026-10-01 기준) · 좌표가 어느 시군구인지 찾기 -----------------------
# 경계 파일: www/sigungu.geojson (tools/build_sigungu.py 로 만듦)
# 패키지 없이 읽도록 jsonlite와 기본 R만 씁니다.

REGION_FILE <- "www/sigungu.geojson"

SIDO_SHORT <- c(
  "서울특별시" = "서울", "부산광역시" = "부산", "대구광역시" = "대구", "인천광역시" = "인천",
  "광주광역시" = "광주", "대전광역시" = "대전", "울산광역시" = "울산", "세종특별자치시" = "세종",
  "경기도" = "경기", "강원특별자치도" = "강원", "충청북도" = "충북", "충청남도" = "충남",
  "전북특별자치도" = "전북", "전라남도" = "전남", "경상북도" = "경북", "경상남도" = "경남",
  "제주특별자치도" = "제주", "전남광주통합특별시" = "전남광주")

load_regions <- function(path = REGION_FILE) {
  if (!file.exists(path)) {
    return(list(meta = data.frame(code = character(), name = character(), sido = character(),
                                  full = character(), stringsAsFactors = FALSE), polys = list()))
  }
  g <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  feats <- g$features
  meta <- data.frame(
    code = vapply(feats, function(f) f$properties$code, ""),
    name = vapply(feats, function(f) f$properties$name, ""),
    sido = vapply(feats, function(f) f$properties$sido, ""),
    full = vapply(feats, function(f) f$properties$full, ""),
    stringsAsFactors = FALSE)
  polys <- lapply(feats, function(f) {
    parts <- if (f$geometry$type == "Polygon") list(f$geometry$coordinates) else f$geometry$coordinates
    lapply(parts, function(p) {                       # p[[1]] = 바깥 고리(구멍은 무시)
      ring <- do.call(rbind, lapply(p[[1]], function(xy) c(xy[[1]], xy[[2]])))
      list(x = ring[, 1], y = ring[, 2],
           bbox = c(min(ring[, 1]), max(ring[, 1]), min(ring[, 2]), max(ring[, 2])))
    })
  })
  list(meta = meta, polys = polys)
}

# 점이 다각형 안에 있는지 (레이캐스팅)
point_in_ring <- function(px, py, x, y) {
  n <- length(x); j <- n; inside <- FALSE
  for (i in seq_len(n)) {
    if ((y[i] > py) != (y[j] > py) &&
        px < (x[j] - x[i]) * (py - y[i]) / (y[j] - y[i]) + x[i]) inside <- !inside
    j <- i
  }
  inside
}

# 위도·경도 -> 시군구 코드 (없으면 NA)
region_at <- function(lat, lon, R = NULL) {
  if (is.null(R)) R <- get0("REGIONS", ifnotfound = load_regions())
  if (length(lat) != 1 || length(lon) != 1 || is.na(lat) || is.na(lon)) return(NA_character_)
  for (i in seq_along(R$polys)) {
    for (p in R$polys[[i]]) {
      b <- p$bbox
      if (lon < b[1] || lon > b[2] || lat < b[3] || lat > b[4]) next
      if (point_in_ring(lon, lat, p$x, p$y)) return(R$meta$code[i])
    }
  }
  NA_character_
}

# 시도별로 묶은 선택 목록 (selectInput의 그룹)
region_choices <- function(R) {
  m <- R$meta
  sidos <- unique(m$sido)
  stats::setNames(lapply(sidos, function(s) {
    d <- m[m$sido == s, , drop = FALSE]
    stats::setNames(d$code, d$name)
  }), sidos)
}

region_name <- function(code, R) {
  i <- match(code, R$meta$code)
  if (is.na(i)) "" else R$meta$full[i]
}

sido_short <- function(s) ifelse(s %in% names(SIDO_SHORT), SIDO_SHORT[s], s)
