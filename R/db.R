# 계정 · 방문 · 사진 저장소 ------------------------------------------------------
# SUPABASE_URL / SUPABASE_KEY 가 있으면 Supabase 표와 사진 저장소(Storage)를 씁니다.
# 없으면 data/local/ 폴더에 파일로 저장합니다 (내 컴퓨터 테스트용).
# 주의: Render 무료 서버는 재시작하면 파일이 지워지므로, 배포하려면 Supabase를 꼭 연결하세요.

PHOTO_BUCKET <- "travel-photos"
LOCAL_DIR <- Sys.getenv("PNP_LOCAL_DIR", "data/local")

DB_COLS <- list(
  pnp_users  = c("id", "login_id", "pw_hash", "pw_salt", "name", "email", "q_id", "a_hash",
                 "provider", "provider_id", "created_at"),
  pnp_visits = c("id", "user_id", "sigungu", "source", "trip", "place", "created_at"),
  pnp_photos = c("id", "user_id", "sigungu", "path", "url", "name", "created_at")
)

db_on <- function() store_on()

new_id <- function(n = 20) paste(sample(c(letters, 0:9), n, replace = TRUE), collapse = "")
now_text <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "Asia/Seoul")

empty_table <- function(table) {
  cols <- DB_COLS[[table]]
  as.data.frame(stats::setNames(rep(list(character(0)), length(cols)), cols), stringsAsFactors = FALSE)
}

# ---- 표 읽기/쓰기 (Supabase REST 또는 로컬 파일) ----
local_path <- function(table) file.path(LOCAL_DIR, paste0(table, ".rds"))
local_read <- function(table) {
  f <- local_path(table)
  if (file.exists(f)) readRDS(f) else empty_table(table)
}
local_write <- function(table, df) {
  dir.create(LOCAL_DIR, recursive = TRUE, showWarnings = FALSE)
  saveRDS(df, local_path(table))
}

sb_eq <- function(filters) {
  stats::setNames(lapply(filters, function(v) paste0("eq.", v)), names(filters))
}

db_fail <- function(table, msg) list(ok = FALSE, data = empty_table(table), message = msg)

# 조건(filters: 이름 = 값)에 맞는 행 가져오기
db_select <- function(table, filters = list()) {
  if (!db_on()) {
    d <- local_read(table)
    for (k in names(filters)) d <- d[as.character(d[[k]]) == as.character(filters[[k]]), , drop = FALSE]
    return(list(ok = TRUE, data = d))
  }
  resp <- tryCatch(
    httr::GET(paste0(store_url(), "/rest/v1/", table), store_headers(store_key()),
              query = c(list(select = "*", limit = 5000), sb_eq(filters)), httr::timeout(10)),
    error = function(e) NULL)
  if (is.null(resp)) return(db_fail(table, "저장소에 연결하지 못했어요."))
  if (httr::status_code(resp) >= 400) return(db_fail(table, sprintf("저장소 오류 (HTTP %d)", httr::status_code(resp))))
  d <- tryCatch(jsonlite::fromJSON(httr::content(resp, as = "text", encoding = "UTF-8"),
                                   bigint_as_char = TRUE), error = function(e) NULL)
  if (is.null(d)) return(db_fail(table, "저장소 응답을 읽지 못했어요."))
  if (length(d) == 0) return(list(ok = TRUE, data = empty_table(table)))
  d <- as.data.frame(d, stringsAsFactors = FALSE)
  cols <- intersect(DB_COLS[[table]], names(d))
  list(ok = TRUE, data = d[, cols, drop = FALSE])
}

# 행 추가 (여러 행도 가능). row는 데이터 프레임
db_insert <- function(table, row) {
  if (!db_on()) {
    local_write(table, rbind(local_read(table), row[, DB_COLS[[table]], drop = FALSE]))
    return(list(ok = TRUE))
  }
  body <- jsonlite::toJSON(row[, DB_COLS[[table]], drop = FALSE], dataframe = "rows", auto_unbox = TRUE)
  resp <- tryCatch(
    httr::POST(paste0(store_url(), "/rest/v1/", table), store_headers(store_key()),
               httr::add_headers(Prefer = "return=minimal"),
               httr::content_type_json(), body = body, httr::timeout(10)),
    error = function(e) NULL)
  if (is.null(resp)) return(list(ok = FALSE, message = "저장소에 연결하지 못했어요."))
  if (httr::status_code(resp) %in% c(200, 201, 204)) return(list(ok = TRUE))
  list(ok = FALSE, message = sprintf("저장 오류 (HTTP %d)", httr::status_code(resp)))
}

# 행 수정: id가 같은 행의 fields 값을 바꿈
db_update <- function(table, id, fields) {
  if (!db_on()) {
    d <- local_read(table)
    i <- which(d$id == id)
    for (k in names(fields)) d[[k]][i] <- as.character(fields[[k]])
    local_write(table, d)
    return(list(ok = TRUE))
  }
  resp <- tryCatch(
    httr::PATCH(paste0(store_url(), "/rest/v1/", table), store_headers(store_key()),
                query = list(id = paste0("eq.", id)), httr::content_type_json(),
                httr::add_headers(Prefer = "return=minimal"),
                body = jsonlite::toJSON(as.list(fields), auto_unbox = TRUE), httr::timeout(10)),
    error = function(e) NULL)
  if (is.null(resp) || httr::status_code(resp) >= 300) return(list(ok = FALSE, message = "수정하지 못했어요."))
  list(ok = TRUE)
}

# 조건에 맞는 행 지우기
db_delete <- function(table, filters) {
  if (!db_on()) {
    d <- local_read(table)
    keep <- rep(TRUE, nrow(d))
    for (k in names(filters)) keep <- keep & as.character(d[[k]]) == as.character(filters[[k]])
    local_write(table, d[!keep, , drop = FALSE])
    return(list(ok = TRUE))
  }
  resp <- tryCatch(
    httr::DELETE(paste0(store_url(), "/rest/v1/", table), store_headers(store_key()),
                 query = sb_eq(filters), httr::timeout(10)),
    error = function(e) NULL)
  if (is.null(resp) || httr::status_code(resp) >= 300) return(list(ok = FALSE, message = "지우지 못했어요."))
  list(ok = TRUE)
}

# ---- 사진 파일 ----
# 올리고 나면 화면에서 쓸 주소(url)를 돌려줍니다. 실패하면 NULL.
photo_put <- function(file, path, mime) {
  if (db_on()) {
    resp <- tryCatch(
      httr::POST(paste0(store_url(), "/storage/v1/object/", PHOTO_BUCKET, "/", path),
                 store_headers(store_key()), httr::add_headers(`x-upsert` = "false"),
                 httr::content_type(mime), body = httr::upload_file(file), httr::timeout(30)),
      error = function(e) NULL)
    if (is.null(resp) || httr::status_code(resp) >= 300) return(NULL)
    return(paste0(store_url(), "/storage/v1/object/public/", PHOTO_BUCKET, "/", path))
  }
  dir.create(file.path(LOCAL_DIR, "photos"), recursive = TRUE, showWarnings = FALSE)
  if (!file.copy(file, file.path(LOCAL_DIR, "photos", path), overwrite = TRUE)) return(NULL)
  paste0("local_photos/", path)
}

photo_delete <- function(path) {
  if (db_on()) {
    tryCatch(httr::DELETE(paste0(store_url(), "/storage/v1/object/", PHOTO_BUCKET, "/", path),
                          store_headers(store_key()), httr::timeout(10)), error = function(e) NULL)
  } else {
    unlink(file.path(LOCAL_DIR, "photos", path))
  }
  invisible(TRUE)
}
