# 익명 도장 기록 저장/조회 (Supabase REST) ------------------------------------
# SUPABASE_URL, SUPABASE_KEY(anon 키)가 있을 때만 켜집니다. 없으면 샘플 로그만 씁니다.
# 저장하는 것: 임의 여행번호, 코스 내 순서, 계획 장소 수, 장소ID, 도장 시각의 '시'(0~23), 대안 선택 여부
# 저장하지 않는 것: 좌표, 사진, 이름, 정확한 시각

store_url <- function() sub("/+$", "", trimws(Sys.getenv("SUPABASE_URL", "")))
store_key <- function() trimws(Sys.getenv("SUPABASE_KEY", ""))
store_on  <- function() nzchar(store_url()) && nzchar(store_key())

LOG_COLS <- c("trip_id", "stop_order", "trip_stops", "place_id", "hour", "from_alt")

new_trip_id <- function() paste0("T", paste(sample(c(letters, 0:9), 12, replace = TRUE), collapse = ""))

# 이번 여행의 도장 기록 -> 저장용 표 (sample_logs.csv와 같은 열)
log_rows <- function(stamps, course, trip_id = new_trip_id()) {
  if (is.null(stamps) || nrow(stamps) == 0 || is.null(course)) return(NULL)
  data.frame(
    trip_id = trip_id, stop_order = as.integer(stamps$order), trip_stops = nrow(course),
    place_id = stamps$place_id,
    hour = as.integer(format(stamps$time, "%H", tz = "Asia/Seoul")),
    from_alt = as.integer(stamps$changed), stringsAsFactors = FALSE)
}

# 새 방식 키(sb_publishable_...)는 JWT가 아니라서 apikey 헤더로만 보내고,
# 예전 anon 키(eyJ...로 시작하는 JWT)는 Authorization 헤더도 같이 보냅니다.
store_headers <- function(key) {
  if (grepl("^eyJ", key)) httr::add_headers(apikey = key, Authorization = paste("Bearer", key))
  else httr::add_headers(apikey = key)
}

store_save <- function(rows, url = store_url(), key = store_key(), table = "trip_logs") {
  if (is.null(rows) || nrow(rows) == 0) return(list(ok = FALSE, message = "저장할 기록이 없어요."))
  if (!nzchar(url) || !nzchar(key)) return(list(ok = FALSE, message = "Supabase 키가 설정되지 않았어요."))
  body <- jsonlite::toJSON(rows[, LOG_COLS], dataframe = "rows", auto_unbox = TRUE)
  resp <- tryCatch(
    httr::POST(paste0(url, "/rest/v1/", table), store_headers(key),
               httr::add_headers(Prefer = "return=minimal"),
               httr::content_type_json(), body = body, httr::timeout(10)),
    error = function(e) NULL)
  if (is.null(resp)) return(list(ok = FALSE, message = "기록 서버에 연결하지 못했어요."))
  code <- httr::status_code(resp)
  if (code %in% c(200, 201, 204)) return(list(ok = TRUE, message = NULL, n = nrow(rows)))
  msg <- if (code %in% c(401, 403)) "기록 서버 키 또는 접근 권한(RLS 정책)을 확인해 주세요."
         else sprintf("기록 저장 오류 (HTTP %d)", code)
  list(ok = FALSE, message = msg)
}

# 모인 기록 불러오기 (최근 순, 최대 limit행)
store_load <- function(limit = 20000, url = store_url(), key = store_key(), table = "trip_logs") {
  if (!nzchar(url) || !nzchar(key)) return(list(ok = FALSE, message = "Supabase 키가 설정되지 않았어요."))
  resp <- tryCatch(
    httr::GET(paste0(url, "/rest/v1/", table), store_headers(key),
              query = list(select = paste(LOG_COLS, collapse = ","), limit = limit, order = "created_at.desc"),
              httr::timeout(15)),
    error = function(e) NULL)
  if (is.null(resp)) return(list(ok = FALSE, message = "기록 서버에 연결하지 못했어요."))
  code <- httr::status_code(resp)
  if (code >= 400) return(list(ok = FALSE, message = if (code %in% c(401, 403)) "기록 서버 키 또는 접근 권한(RLS 정책)을 확인해 주세요." else sprintf("기록 조회 오류 (HTTP %d)", code)))
  d <- tryCatch(jsonlite::fromJSON(httr::content(resp, as = "text", encoding = "UTF-8")), error = function(e) NULL)
  if (is.null(d)) return(list(ok = FALSE, message = "기록 응답을 읽지 못했어요."))
  if (length(d) == 0) return(list(ok = TRUE, logs = data.frame(trip_id = character(), stop_order = integer(),
      trip_stops = integer(), place_id = character(), hour = integer(), from_alt = integer(), stringsAsFactors = FALSE)))
  d <- as.data.frame(d, stringsAsFactors = FALSE)[, LOG_COLS]
  d$stop_order <- as.integer(d$stop_order); d$trip_stops <- as.integer(d$trip_stops)
  d$hour <- as.integer(d$hour); d$from_alt <- as.integer(d$from_alt)
  list(ok = TRUE, logs = d)
}
