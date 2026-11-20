# 계정 · 로그인 · 아이디/비밀번호 찾기 · 간편 로그인 ------------------------------
# 비밀번호는 원문을 저장하지 않고 소금(salt)을 섞어 여러 번 해시한 값만 저장합니다.
# 비밀번호 찾기는 이메일 발송 대신 '본인 확인 질문' 답으로 확인합니다 (메일 서비스 없이 동작).
# 간편 로그인: 카카오(필수 키: KAKAO_REST_KEY), 네이버·구글은 키가 있을 때만 켜짐.

QUESTIONS <- c("가장 기억에 남는 여행지는?", "졸업한 초등학교 이름은?",
               "가장 좋아하는 음식은?", "어머니 성함은?")
PROVIDERS <- c(kakao = "카카오", naver = "네이버", google = "구글")
PROVIDER_LABEL <- c(local = "직접 가입", PROVIDERS)
AUTH_MSG <- "아이디 또는 비밀번호가 맞지 않아요."

fail <- function(msg) list(ok = FALSE, message = msg)

hash_pw <- function(pw, salt) {
  h <- paste(salt, pw)
  for (i in 1:5000) h <- digest::digest(paste(salt, h), algo = "sha256", serialize = FALSE)
  h
}

norm_answer <- function(a) tolower(gsub("[[:space:]]", "", a))
valid_login_id <- function(x) grepl("^[a-z0-9]{4,20}$", x)
valid_email <- function(x) grepl("^[^@[:space:]]+@[^@[:space:]]+\\.[^@[:space:]]+$", x)

# 화면·세션에 들고 다니는 최소 정보 (비밀번호 해시는 빼고)
user_public <- function(row) list(id = row$id[1], login_id = row$login_id[1],
                                  name = row$name[1], provider = row$provider[1])

# 아이디 일부 가리기: ab****
mask_id <- function(x) {
  n <- nchar(x)
  ifelse(n <= 2, paste0(substr(x, 1, 1), "*"), paste0(substr(x, 1, 2), strrep("*", pmax(n - 2, 1))))
}

# ---- 회원가입 ----
signup_user <- function(login_id, pw, pw2, name, email, q_id, answer) {
  id <- tolower(trimws(login_id)); name <- trimws(name); email <- tolower(trimws(email))
  if (!valid_login_id(id)) return(fail("아이디는 영문 소문자·숫자 4~20자로 적어 주세요."))
  if (nchar(pw) < 8) return(fail("비밀번호는 8자 이상으로 적어 주세요."))
  if (!identical(pw, pw2)) return(fail("비밀번호가 서로 달라요."))
  if (!nzchar(name) || nchar(name) > 12) return(fail("이름은 1~12자로 적어 주세요."))
  if (!valid_email(email)) return(fail("이메일 형식을 확인해 주세요."))
  if (!nzchar(norm_answer(answer))) return(fail("본인 확인 질문의 답을 적어 주세요."))
  ex <- db_select("pnp_users", list(login_id = id))
  if (!isTRUE(ex$ok)) return(fail(ex$message))
  if (nrow(ex$data) > 0) return(fail("이미 있는 아이디예요."))
  salt <- new_id(16)
  row <- data.frame(id = new_id(), login_id = id, pw_hash = hash_pw(pw, salt), pw_salt = salt,
                    name = name, email = email, q_id = as.character(q_id),
                    a_hash = hash_pw(norm_answer(answer), salt), provider = "local", provider_id = "",
                    created_at = now_text(), stringsAsFactors = FALSE)
  res <- db_insert("pnp_users", row)
  if (!isTRUE(res$ok)) return(fail(res$message))
  list(ok = TRUE, user = user_public(row))
}

# ---- 로그인 ----
login_user <- function(login_id, pw) {
  id <- tolower(trimws(login_id))
  if (!nzchar(id) || !nzchar(pw)) return(fail("아이디와 비밀번호를 적어 주세요."))
  r <- db_select("pnp_users", list(login_id = id))
  if (!isTRUE(r$ok)) return(fail(r$message))
  if (nrow(r$data) != 1 || r$data$provider[1] != "local") return(fail(AUTH_MSG))
  u <- r$data[1, ]
  if (!identical(hash_pw(pw, u$pw_salt), u$pw_hash)) return(fail(AUTH_MSG))
  list(ok = TRUE, user = user_public(u))
}

# ---- 아이디 찾기 (이름 + 가입 이메일) ----
find_login_id <- function(name, email) {
  r <- db_select("pnp_users", list(email = tolower(trimws(email))))
  if (!isTRUE(r$ok)) return(fail(r$message))
  d <- r$data[r$data$name == trimws(name), , drop = FALSE]
  if (nrow(d) == 0) return(fail("입력하신 정보와 맞는 아이디가 없어요."))
  lines <- ifelse(d$provider == "local", mask_id(d$login_id),
                  paste0(mask_id(d$login_id), " (", PROVIDER_LABEL[d$provider], " 간편 로그인)"))
  list(ok = TRUE, ids = lines)
}

# ---- 비밀번호 찾기 1단계: 아이디로 질문 가져오기 ----
pw_question <- function(login_id) {
  r <- db_select("pnp_users", list(login_id = tolower(trimws(login_id))))
  if (!isTRUE(r$ok)) return(fail(r$message))
  if (nrow(r$data) != 1 || r$data$provider[1] != "local") return(fail("아이디를 찾을 수 없어요."))
  list(ok = TRUE, id = r$data$id[1], question = QUESTIONS[as.integer(r$data$q_id[1])])
}

# ---- 비밀번호 찾기 2단계: 답 확인 후 새 비밀번호 ----
reset_password <- function(login_id, answer, pw, pw2) {
  r <- db_select("pnp_users", list(login_id = tolower(trimws(login_id))))
  if (!isTRUE(r$ok) || nrow(r$data) != 1) return(fail("아이디를 다시 확인해 주세요."))
  u <- r$data[1, ]
  if (!identical(hash_pw(norm_answer(answer), u$pw_salt), u$a_hash)) return(fail("본인 확인 답이 맞지 않아요."))
  if (nchar(pw) < 8) return(fail("새 비밀번호는 8자 이상으로 적어 주세요."))
  if (!identical(pw, pw2)) return(fail("새 비밀번호가 서로 달라요."))
  res <- db_update("pnp_users", u$id, list(pw_hash = hash_pw(pw, u$pw_salt)))
  if (!isTRUE(res$ok)) return(fail(res$message))
  list(ok = TRUE)
}

# ---- 간편 로그인 ----
app_url <- function() sub("/+$", "", trimws(Sys.getenv("APP_URL", "http://127.0.0.1:3838")))

social_cfg <- function(p) {
  switch(p,
    kakao = list(id = trimws(Sys.getenv("KAKAO_REST_KEY", "")), secret = trimws(Sys.getenv("KAKAO_CLIENT_SECRET", "")),
                 auth = "https://kauth.kakao.com/oauth/authorize", token = "https://kauth.kakao.com/oauth/token",
                 need_secret = FALSE),
    naver = list(id = trimws(Sys.getenv("NAVER_CLIENT_ID", "")), secret = trimws(Sys.getenv("NAVER_CLIENT_SECRET", "")),
                 auth = "https://nid.naver.com/oauth2.0/authorize", token = "https://nid.naver.com/oauth2.0/token",
                 need_secret = TRUE),
    google = list(id = trimws(Sys.getenv("GOOGLE_CLIENT_ID", "")), secret = trimws(Sys.getenv("GOOGLE_CLIENT_SECRET", "")),
                  auth = "https://accounts.google.com/o/oauth2/v2/auth", token = "https://oauth2.googleapis.com/token",
                  need_secret = TRUE),
    NULL)
}

social_on <- function(p) {
  cfg <- social_cfg(p)
  !is.null(cfg) && nzchar(cfg$id) && (!cfg$need_secret || nzchar(cfg$secret))
}

# 로그인 버튼이 보내는 주소 (state에 어느 회사인지 넣어 돌아올 때 알아봄)
social_url <- function(p) {
  cfg <- social_cfg(p)
  q <- list(client_id = cfg$id, redirect_uri = app_url(), response_type = "code",
            state = paste0(p, "-", new_id(12)))
  if (p == "google") { q$scope <- "openid email profile"; q$prompt <- "select_account" }
  paste0(cfg$auth, "?", paste(names(q), vapply(q, utils::URLencode, "", reserved = TRUE), sep = "=", collapse = "&"))
}

# 돌아온 code로 토큰을 받고 프로필 가져오기
social_fetch <- function(p, code, state) {
  cfg <- social_cfg(p)
  body <- switch(p,
    kakao = list(grant_type = "authorization_code", client_id = cfg$id, redirect_uri = app_url(),
                 code = code, client_secret = cfg$secret),
    naver = list(grant_type = "authorization_code", client_id = cfg$id, client_secret = cfg$secret,
                 code = code, state = state),
    google = list(code = code, client_id = cfg$id, client_secret = cfg$secret, redirect_uri = app_url(),
                  grant_type = "authorization_code"))
  body <- body[vapply(body, nzchar, logical(1))]
  tok <- tryCatch(
    if (p == "naver") httr::GET(cfg$token, query = body, httr::timeout(10))
    else httr::POST(cfg$token, body = body, encode = "form", httr::timeout(10)),
    error = function(e) NULL)
  if (is.null(tok) || httr::status_code(tok) >= 400) return(fail("간편 로그인 토큰을 받지 못했어요. 다시 시도해 주세요."))
  access <- tryCatch(jsonlite::fromJSON(httr::content(tok, as = "text", encoding = "UTF-8"))$access_token,
                     error = function(e) NULL)
  if (is.null(access) || !nzchar(access)) return(fail("간편 로그인 토큰을 읽지 못했어요."))
  auth <- httr::add_headers(Authorization = paste("Bearer", access))
  prof <- tryCatch(switch(p,
    kakao = httr::GET("https://kapi.kakao.com/v2/user/me", auth, httr::timeout(10)),
    naver = httr::GET("https://openapi.naver.com/v1/nid/me", auth, httr::timeout(10)),
    google = httr::GET("https://openidconnect.googleapis.com/v1/userinfo", auth, httr::timeout(10))),
    error = function(e) NULL)
  if (is.null(prof) || httr::status_code(prof) >= 400) return(fail("프로필을 가져오지 못했어요."))
  j <- jsonlite::fromJSON(httr::content(prof, as = "text", encoding = "UTF-8"), bigint_as_char = TRUE)
  if (p == "kakao") {
    pid <- as.character(j$id); name <- j$properties$nickname; email <- j$kakao_account$email
  } else if (p == "naver") {
    pid <- as.character(j$response$id); name <- j$response$name; email <- j$response$email
  } else {
    pid <- as.character(j$sub); name <- j$name; email <- j$email
  }
  list(ok = TRUE, pid = pid, name = if (is.null(name) || !nzchar(name)) "간편회원" else substr(name, 1, 12),
       email = if (is.null(email)) "" else tolower(email))
}

# 간편 로그인 한 번 = 같은 회사 아이디면 그대로, 처음이면 계정을 만들어 줌
social_login <- function(p, code, state) {
  if (!p %in% names(PROVIDERS) || !social_on(p)) return(fail("이 간편 로그인은 아직 설정되지 않았어요."))
  pr <- social_fetch(p, code, state)
  if (!isTRUE(pr$ok)) return(pr)
  r <- db_select("pnp_users", list(provider = p, provider_id = pr$pid))
  if (!isTRUE(r$ok)) return(fail(r$message))
  if (nrow(r$data) == 1) return(list(ok = TRUE, user = user_public(r$data)))
  row <- data.frame(id = new_id(), login_id = paste0(p, "_", pr$pid), pw_hash = "", pw_salt = "",
                    name = pr$name, email = pr$email, q_id = "", a_hash = "", provider = p,
                    provider_id = pr$pid, created_at = now_text(), stringsAsFactors = FALSE)
  res <- db_insert("pnp_users", row)
  if (!isTRUE(res$ok)) return(fail(res$message))
  list(ok = TRUE, user = user_public(row))
}
