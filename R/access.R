# 속초까지 가는 길 (고속·시외버스) ----------------------------------------------
# data/access.csv 의 값은 시간표 모음 사이트에서 옮긴 어림값입니다 (평일 기준, checked 열의 시점).
# 요금·시간표는 바뀌므로 화면에도 "예약 사이트에서 확인"이라고 적습니다. 예약·결제는 앱에서 하지 않아요.

ACCESS_BOOK <- list(
  kobus   = list(label = "고속버스 예매", url = "https://www.kobus.co.kr"),
  bustago = list(label = "시외버스 예매", url = "https://www.bustago.or.kr"))

load_access <- function(path = "data/access.csv") {
  cols <- c("id", "origin", "route", "to_name", "minutes", "fare", "trips", "first_bus", "last_bus", "note", "book", "source", "checked")
  if (!file.exists(path)) {
    return(setNames(data.frame(matrix(character(), 0, length(cols)), stringsAsFactors = FALSE), cols))
  }
  df <- read.csv(path, stringsAsFactors = FALSE, encoding = "UTF-8", colClasses = "character")
  names(df)[1] <- sub("^.*id$", "id", names(df)[1])           # 파일 앞 BOM이 붙어 있어도 안전하게
  for (cn in setdiff(cols, names(df))) df[[cn]] <- ""
  df[is.na(df)] <- ""
  df$minutes <- suppressWarnings(as.numeric(df$minutes)); df$fare <- suppressWarnings(as.numeric(df$fare))
  df[!is.na(df$minutes) & !is.na(df$fare), cols, drop = FALSE]
}

# 첫차를 타면 몇 시쯤 도착하는지 ("09:15쯤"을 느슨한 시각으로). 첫차 정보가 없으면 ""
access_arrival <- function(row) {
  if (!nzchar(row$first_bus) || !grepl("^[0-9]{1,2}:[0-9]{2}$", row$first_bus)) return("")
  hm <- as.numeric(strsplit(row$first_bus, ":", fixed = TRUE)[[1]])
  sprintf("첫차(%s)를 타면 %s 도착해요", row$first_bus, fmt_loose(hm[1] + hm[2] / 60 + row$minutes / 60))
}

access_round_trip <- function(row) 2 * row$fare

access_book_link <- function(row) ACCESS_BOOK[[if (row$book %in% names(ACCESS_BOOK)) row$book else "kobus"]]
