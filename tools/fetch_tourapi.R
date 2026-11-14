# TourAPI(한국관광공사)로 속초 관광지·문화시설 후보 만들기 ----------------------
# 실행 (프로젝트 폴더에서):  source("tools/fetch_tourapi.R")
# 결과: data/places_candidates.csv 에 추가 (카카오 후보와 같은 형식). 이후 흐름은 같아요:
#       use 열에 O 표시 -> source("tools/merge_places.R")
# 주의: TourAPI는 요금/입장료를 숫자로 주지 않아요. 비용은 '추정' 기본값이니 꼭 확인해서 고치세요.

if (file.exists("kakao.env")) readRenviron("kakao.env")
suppressMessages({library(shiny)})
source("R/kakao.R", encoding = "UTF-8")
source("R/tourapi.R", encoding = "UTF-8")
source("R/geo.R", encoding = "UTF-8")

# contentTypeId -> 앱 분류 / 기본 비용 / 시간 / 실내여부
TOUR_SPECS <- data.frame(
  type = c(12, 14), category = c("관광", "문화"), cost = c(5000, 5000),
  hours = c(1.5, 1.5), rain_ok = c(FALSE, TRUE), stringsAsFactors = FALSE)
TOUR_PAGES <- 1:8     # 강원 전체를 100개씩 넘겨 보며 속초 주소만 고름
TOUR_CITY <- "속초"

collect_tour <- function(specs = TOUR_SPECS, pages = TOUR_PAGES, lister = tourapi_list, pause = 0.3) {
  out <- list()
  for (i in seq_len(nrow(specs))) {
    for (pg in pages) {
      r <- lister(content_type = specs$type[i], page = pg)
      if (!isTRUE(r$ok)) { message(r$message); break }
      if (nrow(r$items) == 0) break
      d <- r$items
      d <- d[grepl(TOUR_CITY, d$address, fixed = TRUE), , drop = FALSE]   # 강원 전체에서 속초만
      if (nrow(d) == 0) next
      out[[length(out) + 1]] <- data.frame(
        use = "", name = d$name, category = specs$category[i], lat = round(d$lat, 6), lon = round(d$lon, 6),
        cost = specs$cost[i], hours = specs$hours[i], rain_ok = specs$rain_ok[i],
        cost_source = "추정(TourAPI는 요금 미제공)", address = d$address, kakao_id = d$id,
        stringsAsFactors = FALSE)
      Sys.sleep(pause)
    }
  }
  if (length(out) == 0) return(NULL)
  all <- do.call(rbind, out)
  all[!duplicated(all$name), , drop = FALSE]
}

if (sys.nframe() == 0 || identical(Sys.getenv("FETCH_PLACES_RUN"), "1") || interactive()) {
  stopifnot("kakao.env에 TOURAPI_KEY가 필요해요" = nzchar(tourapi_key()))
  existing <- read.csv("data/places.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
  new <- collect_tour()
  if (is.null(new)) stop("가져온 장소가 없어요. 위에 출력된 메시지를 확인해 주세요.")
  # 이미 있는 장소(이름 같음) 제외
  new <- new[!new$name %in% existing$name, , drop = FALSE]
  path <- "data/places_candidates.csv"
  if (file.exists(path)) {
    old <- read.csv(path, stringsAsFactors = FALSE, encoding = "UTF-8")
    new <- new[!new$name %in% old$name, , drop = FALSE]
    new <- rbind(old[, names(new)], new)
  }
  write_csv_bom(new, path)
  cat(sprintf("후보가 모두 %d곳이 됐어요 (data/places_candidates.csv).\n", nrow(new)))
}
