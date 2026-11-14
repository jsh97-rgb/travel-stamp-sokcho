# places.csv 점검: 비용 출처, 이상한 값, 중복 -----------------------------------
# 실행 (프로젝트 폴더에서):  source("tools/check_places.R")
# 비용을 확인했으면 cost_source 열에 출처를 적으세요. 예) "속초시립박물관 공식 홈페이지 2026.11 확인"
# 출처 칸이 '샘플값' 또는 '추정'으로 시작하면 아직 확인 안 된 값으로 셉니다.
source("R/geo.R", encoding = "UTF-8")

check_places <- function(p) {
  unchecked <- grepl("^(샘플|추정)", p$cost_source) | is.na(p$cost_source) | !nzchar(p$cost_source)
  issues <- list(
    "좌표가 한국 범위 밖"   = p$name[is.na(p$lat) | is.na(p$lon) | p$lat < 33 | p$lat > 39 | p$lon < 124 | p$lon > 132],
    "비용이 음수/빈 값"     = p$name[is.na(p$cost) | p$cost < 0],
    "머무는 시간이 0 이하/6시간 초과" = p$name[is.na(p$hours) | p$hours <= 0 | p$hours > 6],
    "이름 중복"             = unique(p$name[duplicated(p$name)]),
    "id 중복"               = unique(p$id[duplicated(p$id)])
  )
  list(unchecked = p[unchecked, c("id", "name", "category", "cost", "cost_source")],
       n_unchecked = sum(unchecked), n = nrow(p), issues = issues)
}

if (sys.nframe() == 0 || interactive()) {
  p <- read.csv("data/places.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
  if (!"cost_source" %in% names(p)) p$cost_source <- ""
  r <- check_places(p)
  cat(sprintf("전체 %d곳 중 비용 확인 완료 %d곳, 미확인 %d곳\n", r$n, r$n - r$n_unchecked, r$n_unchecked))
  for (nm in names(r$issues)) if (length(r$issues[[nm]]) > 0)
    cat("⚠", nm, ":", paste(r$issues[[nm]], collapse = ", "), "\n")
  if (r$n_unchecked > 0) {
    write_csv_bom(r$unchecked, "data/cost_todo.csv")
    cat("확인해야 할 목록을 data/cost_todo.csv 에 저장했어요. 확인 후 places.csv의 cost, cost_source를 고치세요.\n")
    print(head(r$unchecked, 10), row.names = FALSE)
  }
}
