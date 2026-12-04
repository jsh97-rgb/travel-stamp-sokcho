# 지역 쿠폰 (시제품) ---------------------------------------------------------
# ⚠ 예시 화면입니다. 실제 발급·사용·정산은 지자체 및 가맹점 연동이 있어야 하며,
#   여기 있는 가게 이름은 모두 가상의 예시입니다.
# 다녀온 시군구(도감에 채워진 지역)가 있으면 해당 쿠폰이 열립니다.

COUPONS <- data.frame(
  code   = c("51210", "51210", "51820", "51830"),
  region = c("속초시", "속초시", "고성군", "양양군"),
  shop   = c("협력 카페 A", "협력 식당 B", "협력 관광지 C", "협력 체험 D"),
  title  = c("음료 1잔 무료", "해산물 정식 10% 할인", "관광지 입장권 할인", "서핑 강습 10% 할인"),
  stringsAsFactors = FALSE
)

# visited: 다녀온 시군구 코드 벡터, used: 사용 처리한 쿠폰 번호(행 번호) 벡터
coupon_status <- function(i, visited, used) {
  if (i %in% used) return("used")
  if (COUPONS$code[i] %in% visited) "open" else "locked"
}

coupon_card <- function(i, status) {
  cp <- COUPONS[i, ]
  btn <- switch(status,
    open   = actionButton(paste0("cp_use_", i), "사용하기 (예시)", class = "btn btn-primary btn-sm"),
    used   = span(class = "cp-tag used", "사용 처리 완료"),
    locked = span(class = "cp-tag locked", paste0(cp$region, "에 다녀오면 열려요")))
  div(class = paste("cp-card", status),
      div(class = "cp-head", span(class = "cp-shop", cp$shop), span(class = "cp-region", cp$region)),
      div(class = "cp-title", cp$title),
      div(class = "cp-foot", btn))
}
