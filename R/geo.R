# 좌표·시간 관련 보조 함수 -------------------------------------------------

# 두 좌표 사이의 거리(m): Haversine 공식 (벡터 입력 가능)
haversine_m <- function(lat1, lon1, lat2, lon2) {
  r <- 6371000
  to_rad <- pi / 180
  dlat <- (lat2 - lat1) * to_rad
  dlon <- (lon2 - lon1) * to_rad
  a <- sin(dlat / 2)^2 +
    cos(lat1 * to_rad) * cos(lat2 * to_rad) * sin(dlon / 2)^2
  2 * r * asin(pmin(1, sqrt(a)))
}

# 시각(시간 단위 실수) -> "HH:MM"
fmt_clock <- function(h) {
  m <- round(h * 60)
  sprintf("%02d:%02d", (m %/% 60) %% 24, m %% 60)
}

# 시간 길이(시간 단위 실수) -> "N시간 M분"
fmt_duration <- function(h) {
  m <- round(h * 60)
  if (m < 60) return(sprintf("%d분", m))
  if (m %% 60 == 0) return(sprintf("%d시간", m %/% 60))
  sprintf("%d시간 %d분", m %/% 60, m %% 60)
}

# 엑셀에서 한글이 깨지지 않는 CSV 저장 (UTF-8 + BOM). 로케일과 무관하게 동작.
write_csv_bom <- function(df, file) {
  df[] <- lapply(df, function(x) { x <- as.character(x); x[is.na(x)] <- ""; x })   # 빈 값은 NA가 아니라 빈칸으로
  q <- function(x) paste0('"', gsub('"', '""', enc2utf8(x), fixed = TRUE), '"')
  rows <- vapply(seq_len(nrow(df)), function(i) paste(q(unlist(df[i, ], use.names = FALSE)), collapse = ","),
                 character(1))
  txt <- paste0(paste(c(paste(q(names(df)), collapse = ","), rows), collapse = "\r\n"), "\r\n")
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), charToRaw(enc2utf8(txt))), file)
}

# 분 -> "7분쯤" (10분 넘으면 5분 단위로 느슨하게)
fmt_min <- function(m) {
  m <- max(1, round(m))
  if (m >= 10) m <- round(m / 5) * 5
  if (m >= 60) return(paste0(fmt_duration(m / 60), "쯤"))
  sprintf("%d분쯤", as.integer(m))
}

# 원 단위 금액 -> "12,000원"
fmt_won <- function(x) paste0(format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE), "원")

# 시각을 느슨하게: 30분 단위로 "오전 10시쯤", "오후 2시 반쯤"
fmt_loose <- function(h) {
  m <- round(h * 2) * 30
  hh <- (m %/% 60) %% 24
  ap <- ifelse(hh < 12, "오전", "오후")
  h12 <- ifelse(hh %% 12 == 0, 12, hh %% 12)
  paste0(ap, " ", h12, "시", ifelse(m %% 60 == 0, "", " 반"), "쯤")
}

# 금액을 느슨하게: 0원은 "무료", 그 외는 "약 1.2만원" / "약 8천원"
fmt_about <- function(x) {
  r <- round(x, -3)
  man <- sub("\\.0$", "", sprintf("%.1f", r / 10000))
  ifelse(x <= 0, "무료",
         ifelse(r <= 0, "천원 미만",
                ifelse(r >= 10000, paste0("약 ", man, "만원"), paste0("약 ", r / 1000, "천원"))))
}
