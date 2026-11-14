# 카카오 장소 검색으로 "후보 장소" 목록 만들기 --------------------------------
# 실행 (프로젝트 폴더에서):  source("tools/fetch_places.R")
# 결과: data/places_candidates.csv  (좌표는 카카오 값, 비용/시간은 분류별 '추정' 기본값)
# 이 파일을 엑셀로 열어 확인·수정한 뒤 source("tools/merge_places.R") 로 places.csv에 합칩니다.

if (file.exists("kakao.env")) readRenviron("kakao.env")
suppressMessages({library(shiny)})            # kakao.R이 tagList 등을 쓰므로 필요
source("R/kakao.R", encoding = "UTF-8")
source("R/geo.R", encoding = "UTF-8")
stopifnot("kakao.env에 KAKAO_REST_KEY가 필요해요" = kakao_search_on())

# 무엇을 찾을지: 검색어 / 앱 분류 / 기본 비용(원) / 머무는 시간(h) / 실내 여부
# 비용·시간은 '추정 기본값'이에요. 후보 CSV에서 장소별로 꼭 확인해서 고쳐 주세요.
SPECS <- data.frame(
  query    = c("속초 해변", "속초 항구", "속초 맛집", "속초 닭강정", "속초 오션뷰 카페",
               "속초 카페", "속초 박물관", "속초 전망대", "속초 산책로", "속초 공원",
               "속초 온천", "속초 서점", "속초 체험", "설악산 명소"),
  category = c("바다", "먹거리", "먹거리", "먹거리", "카페",
               "카페", "박물관", "전망", "산책", "공원",
               "온천", "서점", "체험", "산"),
  cost     = c(0, 25000, 15000, 20000, 7000,
               7000, 2000, 0, 0, 0,
               10000, 0, 10000, 0),
  hours    = c(1.0, 1.2, 1.0, 0.5, 1.0,
               1.0, 1.2, 0.7, 1.0, 1.0,
               1.5, 0.7, 1.0, 2.0),
  rain_ok  = c(FALSE, TRUE, TRUE, TRUE, TRUE,
               TRUE, TRUE, FALSE, FALSE, FALSE,
               TRUE, TRUE, FALSE, FALSE),
  tags     = c("바다|산책|사진", "먹거리|바다|시장", "먹거리", "먹거리|시장", "카페|바다|쉼|실내",
               "카페|쉼|실내", "실내|구경|전시", "전망|바다", "산책|조용", "산책|조용",
               "쉼|온천|실내", "실내|조용|구경", "구경|사진", "자연|전망"),
  stringsAsFactors = FALSE
)
PAGES <- 1:2          # 검색어마다 15개 x 2페이지까지
PER_PAGE <- 15

collect_candidates <- function(specs = SPECS, pages = PAGES, search = kakao_search, pause = 0.3) {
  out <- list()
  for (i in seq_len(nrow(specs))) {
    for (pg in pages) {
      r <- search(specs$query[i], size = PER_PAGE, page = pg)
      if (!isTRUE(r$ok)) { message("검색 실패(", specs$query[i], "): ", r$message); break }
      if (nrow(r$places) == 0) break
      d <- r$places
      d$app_category <- specs$category[i]; d$cost <- specs$cost[i]
      d$hours <- specs$hours[i]; d$rain_ok <- specs$rain_ok[i]; d$query <- specs$query[i]
      d$tags <- if (is.null(specs$tags)) "" else specs$tags[i]
      out[[length(out) + 1]] <- d
      Sys.sleep(pause)
    }
  }
  if (length(out) == 0) return(NULL)
  all <- do.call(rbind, out)
  all[!duplicated(all$id), , drop = FALSE]
}

# 이미 있는 장소(places.csv)와 이름이 같거나 150m 안에서 이름이 겹치면 제외
drop_existing <- function(cand, existing) {
  keep <- vapply(seq_len(nrow(cand)), function(i) {
    d <- haversine_m(cand$lat[i], cand$lon[i], existing$lat, existing$lon)
    !any(existing$name == cand$name[i] | (d < 150 & (grepl(cand$name[i], existing$name, fixed = TRUE) |
                                                       mapply(grepl, existing$name, cand$name[i], MoreArgs = list(fixed = TRUE)))))
  }, logical(1))
  cand[keep, , drop = FALSE]
}

format_candidates <- function(cand) {
  data.frame(
    use = "", name = cand$name, category = cand$app_category,
    lat = round(cand$lat, 6), lon = round(cand$lon, 6),
    cost = cand$cost, hours = cand$hours, rain_ok = cand$rain_ok,
    cost_source = "추정(분류 기본값)", tags = if (is.null(cand$tags)) "" else cand$tags, note = "",
    coord_source = "카카오 검색", address = cand$address, kakao_id = cand$id,
    stringsAsFactors = FALSE)
}

if (sys.nframe() == 0 || identical(Sys.getenv("FETCH_PLACES_RUN"), "1") || interactive()) {
  existing <- read.csv("data/places.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
  cand <- collect_candidates()
  if (is.null(cand)) stop("검색 결과가 없어요. 키와 카카오맵 사용 설정을 확인해 주세요.")
  cand <- drop_existing(cand, existing)
  res <- format_candidates(cand)
  write_csv_bom(res, "data/places_candidates.csv")
  cat(sprintf("후보 %d곳을 data/places_candidates.csv에 저장했어요.\n", nrow(res)))
  print(table(res$category))
  cat("\n다음 순서: 파일을 열어 쓸 곳은 use 열에 O 를 적고, 비용·시간을 확인한 뒤\n  source(\"tools/merge_places.R\")\n")
}
