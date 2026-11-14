# 계획이 틀어졌을 때: 이유에 맞는 대안 + "왜 이 대안인지" 설명 -----------------------
# 원래 장소의 '목적'(tags의 첫 태그, 예: 바다 보기)을 가능한 한 지키면서,
# 틀어진 이유(비, 휴무·대기, 시간, 체력, 예산, 기분)에 맞는 곳을 고릅니다.
# 주의: 대안 장소의 실제 영업 여부·대기 시간은 알 수 없어요 (데이터에 없음).

REASONS <- c(rain = "☔ 비가 와요", closed = "🚪 문 닫았어요 / 줄이 길어요", late = "⏰ 시간이 모자라요",
             tired = "😮‍💨 좀 지쳤어요", money = "💸 돈을 아끼고 싶어요", mood = "🎲 그냥 다른 게 하고 싶어요")
REST_TAGS <- c("카페", "쉼", "온천")

walk_text <- function(km) {
  if (km <= 1.2) sprintf("걸어서 %d분", max(1L, as.integer(ceiling(km * CFG$detour / 4.5 * 60))))
  else sprintf("약 %.1fkm", km)
}

# course의 i번째 장소 대신 갈 곳 n개. 반환 표에는 why(설명 문장), keeps(목적 유지 여부)가 붙음
plan_b <- function(course, i, places, reason = "closed", n = 2, exclude_ids = character(0)) {
  orig <- course[i, ]
  cand <- places[!places$id %in% c(course$id, exclude_ids), , drop = FALSE]
  empty <- cbind(cand[0, ], data.frame(dist_km = numeric(), keeps = logical(), why = character(), stringsAsFactors = FALSE))
  if (nrow(cand) == 0) return(empty)
  cand$dist_km <- haversine_m(orig$lat, orig$lon, cand$lat, cand$lon) / 1000
  o_tags <- split_tags(orig$tags)
  o_main <- main_purpose(orig$tags)
  c_tags <- lapply(cand$tags, split_tags)
  cand$keeps <- vapply(c_tags, function(t) !is.na(o_main) && o_main %in% t, logical(1))
  shared <- vapply(c_tags, function(t) sum(t %in% o_tags), numeric(1))
  rest <- vapply(c_tags, function(t) any(t %in% REST_TAGS), logical(1))
  score <- 2 * cand$keeps + 0.5 * shared - 0.5 * cand$dist_km
  ok <- rep(TRUE, nrow(cand))
  if (reason == "rain") {
    ok <- cand$rain_ok
  } else if (reason == "late") {
    ok <- cand$hours <= min(1, orig$hours)
    score <- 2 * cand$keeps + 0.5 * shared - 1.5 * cand$dist_km      # 가까운 게 더 중요
  } else if (reason == "tired") {
    ok <- rest
    score <- 1 * cand$keeps - 1.0 * cand$dist_km
  } else if (reason == "money") {
    ok <- cand$cost < orig$cost | cand$cost == 0
    score <- score + (cand$cost == 0) - cand$cost / 20000
  } else if (reason == "mood") {
    ok <- !cand$keeps
    score <- runif(nrow(cand)) - 0.3 * cand$dist_km
  }
  cand <- cand[ok, , drop = FALSE]; score <- score[ok]
  if (nrow(cand) == 0) return(empty)
  cand <- head(cand[order(-score), , drop = FALSE], n)

  o_txt <- purpose_text(o_main)
  cand$why <- vapply(seq_len(nrow(cand)), function(k) {
    a <- cand[k, ]
    goal <- if (a$keeps) sprintf("'%s'는 그대로", o_txt)
            else sprintf("'%s' 대신 '%s'", o_txt, purpose_text(main_purpose(a$tags)))
    fit <- switch(reason,
      rain   = "비를 피할 수 있는 곳",
      closed = "지금 바로 가 볼 만한 비슷한 곳",
      late   = sprintf("%s이면 충분한 곳", fmt_duration(a$hours)),
      tired  = "앉아서 쉴 수 있는 곳",
      money  = if (a$cost == 0) "돈이 안 드는 곳" else sprintf("%s 덜 드는 곳", fmt_won(orig$cost - a$cost)),
      mood   = "분위기를 바꿔 볼 곳",
      "가까운 곳")
    sprintf("%s · %s · %s", goal, fit, walk_text(a$dist_km))
  }, character(1))
  cand
}
