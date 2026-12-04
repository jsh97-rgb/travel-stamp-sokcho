# 지역 관광 쿠폰 (시제품) ---------------------------------------------------
# ⚠ 예시 화면입니다. 실제 발급·사용·정산은 지자체 및 가맹점 연동이 있어야 하며,
#   가게 이름과 상품은 모두 가상의 예시입니다. 그림도 실제 사진이 아닌 일러스트예요.
#   실제 사진을 쓰려면 www/coupons/ 폴더에 jpg를 넣고 img 경로를 바꾸면 됩니다.
# 다녀온 시군구(도감에 채워진 지역)가 있으면 그 지역 쿠폰이 열립니다.

COUPONS <- data.frame(
  code   = c("11170", "41115", "51210", "51820", "51830"),
  region = c("서울 용산구", "수원 팔달구", "속초시", "고성군", "양양군"),
  spot   = c("남산", "화성", "속초 해변", "고성 해안", "양양 해변"),
  shop   = c("협력 투어 A", "협력 투어 B", "협력 체험 C", "협력 여행사 D", "협력 서핑 E"),
  title  = c("남산 전망대 관광 상품 10% 할인", "화성 성곽 투어 입장 할인",
             "속초 해변 관광 상품 할인", "고성 해안 드라이브 상품 할인", "서핑 강습 10% 할인"),
  img    = c("coupons/namsan.svg", "coupons/hwaseong.svg", "coupons/sokcho.svg",
             "coupons/goseong.svg", "coupons/yangyang.svg"),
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
    locked = span(class = "cp-tag locked", paste0(cp$region, "을(를) 도감에 채우면 열려요")))
  div(class = paste("cp-card", status),
      tags$img(src = cp$img, alt = paste(cp$spot, "일러스트"), class = "cp-img", loading = "lazy"),
      div(class = "cp-body",
          div(class = "cp-head", span(class = "cp-shop", cp$shop), span(class = "cp-region", cp$region)),
          div(class = "cp-title", cp$title),
          div(class = "cp-foot", btn)))
}
