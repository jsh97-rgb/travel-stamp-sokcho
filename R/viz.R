# 지도·그래프 보조 함수 ------------------------------------------------------

DAY_COL <- c("#e8590c", "#1c7ed6", "#2f9e44")  # 1일차, 2일차, 3일차 색

# 한글이 깨지지 않는 글꼴 고르기 (Docker: NanumGothic / Windows: Malgun Gothic / Mac: Apple SD Gothic Neo)
pick_font <- function() {
  want <- c("NanumGothic", "Nanum Gothic", "Malgun Gothic", "Apple SD Gothic Neo",
            "AppleGothic", "Noto Sans CJK KR", "Noto Sans KR")
  have <- tryCatch(unique(systemfonts::system_fonts()$family), error = function(e) character())
  hit <- want[want %in% have]
  if (length(hit)) hit[1] else "sans"
}
FONT <- pick_font()

empty_stamps <- function() {
  data.frame(
    order = integer(), place_id = character(), name = character(), day = integer(),
    time = as.POSIXct(character(), tz = "Asia/Seoul"),
    method = character(), changed = logical(),
    stringsAsFactors = FALSE
  )
}

# 경로 지도
#  df     : label(번호), name, lat, lon, day  (선택: col = 마커 색)
#  popup  : df 행마다 HTML 문자열 (없으면 번호+이름)
#  start  : c(lat, lon) 출발지 (선택)
#  skipped: 못 간 곳 data.frame(name, lat, lon) (선택, 회색 점으로 표시)
route_map <- function(df, popup = NULL, start = NULL, skipped = NULL) {
  m <- leaflet() |> addProviderTiles(providers$CartoDB.Positron)
  if (nrow(df) == 0) return(setView(m, 128.5918, 38.2070, zoom = 12))   # 속초

  if (is.null(df$col)) df$col <- DAY_COL[(df$day - 1) %% length(DAY_COL) + 1]
  if (is.null(popup)) popup <- sprintf("<b>%s. %s</b>", df$label, htmltools::htmlEscape(df$name))

  has_start <- !is.null(start)
  plat <- c(if (has_start) start[1], df$lat)
  plon <- c(if (has_start) start[2], df$lon)
  pcol <- c(if (has_start) df$col[1], df$col)

  # 구간별로 색을 칠한 선 (도착지의 일차 색)
  for (k in seq_len(length(plat) - 1) + 1) {
    m <- addPolylines(m, lng = plon[(k - 1):k], lat = plat[(k - 1):k],
                      color = pcol[k], weight = 5, opacity = 0.75)
  }
  if (has_start) {
    m <- addCircleMarkers(m, lng = start[2], lat = start[1], radius = 7, weight = 2,
                          color = "#495057", fillOpacity = 0.9, label = "출발")
  }
  if (!is.null(skipped) && nrow(skipped) > 0) {
    m <- addCircleMarkers(m, data = skipped, lng = ~lon, lat = ~lat, radius = 6, weight = 1,
                          color = "#adb5bd", fillOpacity = 0.9,
                          label = ~paste0(name, " (못 간 곳)"))
  }
  m <- m |>
    addCircleMarkers(data = df, lng = ~lon, lat = ~lat, radius = 13, color = "white",
                     weight = 2, fillColor = ~col, fillOpacity = 1,
                     popup = popup, label = ~name) |>
    addLabelOnlyMarkers(data = df, lng = ~lon, lat = ~lat, label = ~as.character(label),
                        labelOptions = labelOptions(
                          noHide = TRUE, direction = "center", textOnly = TRUE,
                          style = list(color = "white", "font-weight" = "bold", "font-size" = "13px")))

  lats <- c(plat, if (!is.null(skipped)) skipped$lat)
  lons <- c(plon, if (!is.null(skipped)) skipped$lon)
  if (diff(range(lats)) < 1e-6 && diff(range(lons)) < 1e-6) {
    setView(m, lons[1], lats[1], zoom = 15)
  } else {
    fitBounds(m, min(lons), min(lats), max(lons), max(lats), options = list(padding = c(30, 30)))
  }
}
