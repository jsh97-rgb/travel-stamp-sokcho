# data/places_candidates.csv 에서 use 열에 O(또는 Y, 1, TRUE)를 적은 줄만 data/places.csv에 합칩니다.
# 실행 (프로젝트 폴더에서):  source("tools/merge_places.R")
source("R/geo.R", encoding = "UTF-8")

merge_candidates <- function(places, cand) {
  ok <- toupper(trimws(as.character(cand$use))) %in% c("O", "Y", "1", "TRUE", "예")
  add <- cand[ok, , drop = FALSE]
  if (nrow(add) == 0) return(list(places = places, added = add, skipped = 0L))
  # 좌표·비용·시간 검증
  bad <- is.na(add$lat) | is.na(add$lon) | add$lat < 33 | add$lat > 39 | add$lon < 124 | add$lon > 132 |
         is.na(add$cost) | add$cost < 0 | is.na(add$hours) | add$hours <= 0 | add$hours > 6 |
         !nzchar(trimws(add$name)) | !nzchar(trimws(add$category))
  if (any(bad)) message("값이 이상해서 건너뜀: ", paste(add$name[bad], collapse = ", "))
  add <- add[!bad, , drop = FALSE]
  add <- add[!add$name %in% places$name, , drop = FALSE]
  if (nrow(add) == 0) return(list(places = places, added = add, skipped = sum(bad)))
  n0 <- suppressWarnings(max(as.integer(sub("^p", "", places$id)), na.rm = TRUE))
  new <- data.frame(id = sprintf("p%02d", n0 + seq_len(nrow(add))), name = add$name, category = add$category,
                    lat = add$lat, lon = add$lon, cost = add$cost, hours = add$hours,
                    rain_ok = as.logical(add$rain_ok), stringsAsFactors = FALSE)
  for (extra in setdiff(names(places), names(new))) {
    new[[extra]] <- if (extra %in% names(add)) add[[extra]] else NA      # 태그·출처 등은 후보 값 그대로
  }
  list(places = rbind(places, new[, names(places), drop = FALSE]), added = new, skipped = sum(bad))
}

if (sys.nframe() == 0 || interactive()) {
  places <- read.csv("data/places.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
  cand <- read.csv("data/places_candidates.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
  res <- merge_candidates(places, cand)
  file.copy("data/places.csv", "data/places_backup.csv", overwrite = TRUE)   # 백업
  write_csv_bom(res$places, "data/places.csv")
  cat(sprintf("%d곳을 추가했어요. (전체 %d곳, 백업: data/places_backup.csv)\n", nrow(res$added), nrow(res$places)))
}
