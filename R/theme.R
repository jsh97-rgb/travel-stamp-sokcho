# 기분(테마)으로 장소 고르기 -------------------------------------------------------
# "바다 보고 싶다" 같은 기분 -> 태그로 바꿔서 places.csv의 tags 열과 맞춰 봄.
# 태그는 장소 특징을 보고 붙인 '대략적인 분류'예요 (공식 데이터 아님).
# 카카오 키가 있으면 같은 기분으로 카카오 장소 검색 결과도 후보에 더합니다.

REGION <- "속초"

# 라벨 / 태그 / 카카오 검색어 / 실내 위주 여부
THEMES <- data.frame(
  label = c("🌊 바다", "🍜 먹거리", "🚶 산책", "☕ 카페·쉼", "🏔 자연", "🖼 실내 구경", "📸 사진"),
  tags  = c("바다", "먹거리|시장", "산책|조용", "카페|쉼|온천", "자연|전망", "실내|구경|전시", "사진|전망"),
  query = c("속초 바다 명소", "속초 맛집", "속초 산책로", "속초 오션뷰 카페", "속초 설악산 명소", "속초 박물관 전시", "속초 포토스팟"),
  rain_ok = c(FALSE, TRUE, FALSE, TRUE, FALSE, TRUE, FALSE),
  stringsAsFactors = FALSE
)

# 자유 입력 문장 속 단어 -> 태그
THEME_WORDS <- list(
  "바다" = c("바다", "해변", "해수욕", "파도", "항구"), "산책" = c("산책", "걷", "둘레길", "길을"),
  "전망" = c("전망", "뷰", "탁 트", "야경", "노을", "일출", "해돋이"),
  "카페" = c("카페", "커피", "디저트"), "쉼" = c("쉬고", "쉬어", "쉼", "힐링", "여유", "피곤"), "온천" = c("온천", "찜질", "사우나"),
  "시장" = c("시장"), "먹거리" = c("맛집", "먹", "음식", "회", "닭강정", "순대", "시장"),
  "전시" = c("전시", "미술", "박물관", "갤러리"), "실내" = c("실내", "비 오", "비오", "추워", "더워"),
  "자연" = c("산", "설악", "호수", "자연", "단풍", "숲"), "구경" = c("구경", "마을", "체험", "서점"),
  "사진" = c("사진", "포토", "인생샷"), "조용" = c("조용", "한적")
)

# 태그 -> "이 장소에 가는 목적" 문장 (대안을 설명할 때 씀)
PURPOSE <- c("바다" = "바다 보기", "먹거리" = "맛있는 거 먹기", "시장" = "시장 구경", "산책" = "걷기",
             "조용" = "조용히 있기", "카페" = "카페에서 쉬기", "쉼" = "쉬어가기", "온천" = "온천에서 쉬기",
             "자연" = "자연 속에 있기", "전망" = "탁 트인 풍경 보기", "실내" = "실내에서 구경하기",
             "구경" = "구경하기", "전시" = "전시 보기", "사진" = "사진 남기기")

split_tags <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x) || !nzchar(x)) return(character(0))
  unlist(strsplit(x, "|", fixed = TRUE), use.names = FALSE)
}

# 장소의 대표 목적 (tags의 첫 번째 태그)
main_purpose <- function(tags) {
  t <- split_tags(tags)
  if (length(t) == 0) return(NA_character_)
  t[1]
}
purpose_text <- function(tag) if (is.na(tag) || !tag %in% names(PURPOSE)) "들러 보기" else PURPOSE[[tag]]

# 선택한 기분 칩 + 자유 입력 -> 태그 목록
theme_tags <- function(chips = character(0), text = "") {
  tg <- character(0)
  for (lab in chips) tg <- c(tg, split_tags(THEMES$tags[match(lab, THEMES$label)]))
  text <- trimws(if (is.null(text)) "" else text)
  if (nzchar(text)) for (tag in names(THEME_WORDS)) {
    if (any(vapply(THEME_WORDS[[tag]], function(w) grepl(w, text, fixed = TRUE), logical(1)))) tg <- c(tg, tag)
  }
  unique(tg)
}

# 카카오로도 찾을 검색어: 선택한 칩의 검색어 + 자유 입력(앞에 지역명을 붙임)
theme_queries <- function(chips = character(0), text = "") {
  q <- THEMES$query[match(chips, THEMES$label)]
  text <- trimws(if (is.null(text)) "" else text)
  if (nzchar(text)) q <- c(q, paste(REGION, text))
  unique(q[!is.na(q)])
}

# 장소 표에서 태그가 겹치는 순서대로 고름. 태그가 많이 맞을수록 앞에
theme_pick <- function(places, tags, max_n = 8) {
  if (length(tags) == 0 || is.null(places$tags) || nrow(places) == 0) return(character(0))
  score <- vapply(places$tags, function(t) sum(split_tags(t) %in% tags), numeric(1))
  idx <- order(-score, places$cost)
  idx <- idx[score[idx] > 0]
  out <- head(places$id[idx], max_n)
  attr(out, "score") <- unname(score[idx][seq_along(out)])
  out
}

# 태그가 가장 많이 맞는 상위 장소(최대 n곳)는 '꼭 가고 싶은 곳'으로 취급
theme_must <- function(picked, n = 3) {
  sc <- attr(picked, "score")
  if (length(picked) == 0 || is.null(sc)) return(character(0))
  head(as.character(picked)[sc == max(sc)], n)
}
