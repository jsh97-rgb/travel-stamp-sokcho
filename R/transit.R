# 대중교통(지하철·버스) 경로 조회 ---------------------------------------------------
# 키가 있는 서비스를 씁니다. 둘 다 있으면 ODsay를 먼저 씁니다.
#   ODSAY_API_KEY  : ODsay 대중교통 길찾기 (서버 IP 등록이 필요할 수 있어요)
#   TMAP_APP_KEY   : SK open API TMAP 대중교통 경로안내
# 키가 없거나 조회에 실패한 구간은 기존 '직선거리 기반 추정'을 그대로 씁니다.
# 출발 시각(막차·배차)은 반영하지 않고, '가장 빠른 경로'(총 소요시간 최소)를 고릅니다.

ODSAY_URL <- "https://api.odsay.com/v1/api/searchPubTransPathT"
TMAP_URL  <- "https://apis.openapi.sk.com/transit/routes"
WALK_KMH  <- 4.5
NEAR_M    <- 400     # 이 거리 안이면 API를 부르지 않고 걸어가는 것으로 계산

odsay_key <- function() trimws(Sys.getenv("ODSAY_API_KEY", ""))
tmap_key  <- function() trimws(Sys.getenv("TMAP_APP_KEY", ""))
transit_provider <- function() {
  if (nzchar(odsay_key())) "odsay" else if (nzchar(tmap_key())) "tmap" else "none"
}
transit_on <- function() transit_provider() != "none"
transit_label <- function() c(odsay = "ODsay", tmap = "TMAP", none = "")[[transit_provider()]]

.transit_cache <- new.env(parent = emptyenv())   # 좌표 쌍 -> 결과 (개인정보 없음, 호출 수 절약)

walk_leg <- function(lat1, lon1, lat2, lon2) {
  km <- haversine_m(lat1, lon1, lat2, lon2) / 1000 * CFG$detour
  list(ok = TRUE, min = max(1, ceiling(km / WALK_KMH * 60)), fare = 0, transfers = 0L,
       text = "도보", provider = "walk")
}

# ---- ODsay: 응답에서 가장 빠른 경로 고르기 ----
parse_odsay <- function(parsed) {
  if (!is.null(parsed$error)) {
    e <- parsed$error; if (is.null(names(e))) e <- e[[1]]
    code <- .s(e$code); msg <- if (nzchar(.s(e$msg))) .s(e$msg) else .s(e$message)
    return(list(ok = FALSE, code = code, message = sprintf("ODsay 오류: %s (%s)", msg, code)))
  }
  paths <- parsed$result$path
  if (is.null(paths) || length(paths) == 0) return(list(ok = FALSE, code = "", message = "ODsay: 경로가 없어요."))
  tt <- vapply(paths, function(p) suppressWarnings(as.numeric(p$info$totalTime)), numeric(1))
  if (all(is.na(tt))) return(list(ok = FALSE, code = "", message = "ODsay: 소요시간을 읽지 못했어요."))
  p <- paths[[which.min(tt)]]
  parts <- Filter(function(s) as.character(s$trafficType) %in% c("1", "2"), p$subPath)
  names_ <- vapply(parts, function(s) {
    ln <- s$lane[[1]]
    if (as.character(s$trafficType) == "1") sub("^수도권 ", "", .s(ln$name)) else paste0(.s(ln$busNo), "번 버스")
  }, character(1))
  trans <- suppressWarnings(as.integer(p$info$busTransitCount)) + suppressWarnings(as.integer(p$info$subwayTransitCount))
  trans <- if (is.na(trans)) max(0L, length(parts) - 1L) else max(0L, trans - 1L)
  list(ok = TRUE, min = min(tt, na.rm = TRUE), fare = suppressWarnings(as.numeric(p$info$payment)),
       transfers = trans, text = if (length(names_)) paste(names_, collapse = " → ") else "도보", provider = "odsay")
}

# ---- TMAP: 응답에서 가장 빠른 경로 고르기 ----
parse_tmap <- function(parsed) {
  its <- parsed$metaData$plan$itineraries
  if (is.null(its) || length(its) == 0) {
    msg <- if (!is.null(parsed$result$message)) .s(parsed$result$message) else "경로가 없어요."
    return(list(ok = FALSE, code = .s(parsed$result$status), message = paste0("TMAP: ", msg)))
  }
  tt <- vapply(its, function(i) suppressWarnings(as.numeric(i$totalTime)), numeric(1))
  if (all(is.na(tt))) return(list(ok = FALSE, code = "", message = "TMAP: 소요시간을 읽지 못했어요."))
  it <- its[[which.min(tt)]]
  parts <- Filter(function(l) !.s(l$mode) %in% c("WALK", ""), it$legs)
  names_ <- vapply(parts, function(l) {
    r <- .s(l$route)
    if (.s(l$mode) == "SUBWAY") sub("^수도권", "", r) else if (nzchar(r)) paste0(sub("^[^:]*:", "", r), "번 버스") else "버스"
  }, character(1))
  fare <- suppressWarnings(as.numeric(it$fare$regular$totalFare))
  list(ok = TRUE, min = ceiling(min(tt, na.rm = TRUE) / 60), fare = if (is.na(fare)) NA_real_ else fare,
       transfers = suppressWarnings(as.integer(it$transferCount)), text = if (length(names_)) paste(names_, collapse = " → ") else "도보",
       provider = "tmap")
}

transit_route <- function(lat1, lon1, lat2, lon2, provider = transit_provider(),
                          odsay_url = getOption("travelstamp.odsay_url", ODSAY_URL),
                          tmap_url = getOption("travelstamp.tmap_url", TMAP_URL)) {
  if (haversine_m(lat1, lon1, lat2, lon2) < NEAR_M) return(walk_leg(lat1, lon1, lat2, lon2))
  ck <- sprintf("%s|%.4f,%.4f>%.4f,%.4f", provider, lat1, lon1, lat2, lon2)
  if (exists(ck, envir = .transit_cache, inherits = FALSE)) return(get(ck, envir = .transit_cache))
  res <- NULL
  if (provider == "odsay") {
    resp <- tryCatch(httr::GET(odsay_url, query = list(SX = lon1, SY = lat1, EX = lon2, EY = lat2, OPT = 0,
                                                       SearchPathType = 0, apiKey = odsay_key()), httr::timeout(10)),
                     error = function(e) NULL)
    res <- transit_parse_resp(resp, parse_odsay, "ODsay")
    if (!isTRUE(res$ok) && identical(res$code, "-98")) res <- walk_leg(lat1, lon1, lat2, lon2)   # 너무 가까워서 결과 없음
  } else if (provider == "tmap") {
    resp <- tryCatch(httr::POST(tmap_url, httr::add_headers(appKey = tmap_key(), accept = "application/json"),
                                httr::content_type_json(),
                                body = jsonlite::toJSON(list(startX = as.character(lon1), startY = as.character(lat1),
                                                             endX = as.character(lon2), endY = as.character(lat2),
                                                             count = 5, lang = 0, format = "json"), auto_unbox = TRUE),
                                httr::timeout(10)), error = function(e) NULL)
    res <- transit_parse_resp(resp, parse_tmap, "TMAP")
  } else {
    return(list(ok = FALSE, message = "대중교통 키가 설정되지 않았어요."))
  }
  if (isTRUE(res$ok)) assign(ck, res, envir = .transit_cache)
  res
}

transit_parse_resp <- function(resp, parser, name) {
  if (is.null(resp)) return(list(ok = FALSE, message = paste0(name, " 서버에 연결하지 못했어요.")))
  code <- httr::status_code(resp)
  txt <- tryCatch(httr::content(resp, as = "text", encoding = "UTF-8"), error = function(e) "")
  parsed <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(parsed)) {
    return(list(ok = FALSE, message = sprintf("%s 응답을 읽지 못했어요. (HTTP %d) 키·허용 IP/도메인 설정을 확인해 주세요.", name, code)))
  }
  r <- parser(parsed)
  if (!isTRUE(r$ok) && code %in% c(401, 403)) r$message <- paste0(name, " 키 또는 접근 권한을 확인해 주세요.")
  r
}

# 코스의 각 구간(출발지/전날 마지막 장소 -> 첫 장소 -> ...)의 실제 이동시간·요금을 채움
# 이미 채워진 구간은 건너뜀. 실패한 구간은 NA로 두어 추정값을 씀.
refresh_transit <- function(course, start, route_fn = transit_route, cfg = CFG) {
  for (col in c("real_min", "real_fare")) if (is.null(course[[col]])) course[[col]] <- NA_real_
  if (is.null(course$transit_text)) course$transit_text <- ""
  first_day <- min(course$day)
  n_ok <- 0L; n_fail <- 0L; msgs <- character(0)
  for (d in unique(course$day)) {
    idx <- which(course$day == d)
    pos <- if (d == first_day) start else { prev <- max(which(course$day < d)); c(course$lat[prev], course$lon[prev]) }
    for (i in idx) {
      is_bus <- is.null(course$leg_mode) || course$leg_mode[i] == "bus"     # 걷거나 택시로 가는 구간은 조회 안 함
      if (is.na(course$real_min[i]) && is_bus) {
        r <- route_fn(pos[1], pos[2], course$lat[i], course$lon[i])
        if (isTRUE(r$ok) && !is.na(r$min)) {
          course$real_min[i] <- r$min
          course$real_fare[i] <- if (is.na(r$fare)) cfg$transit_fee else r$fare
          course$transit_text[i] <- if (r$transfers > 0) sprintf("%s (환승 %d회)", r$text, r$transfers) else r$text
          n_ok <- n_ok + 1L
        } else {
          n_fail <- n_fail + 1L
          course$transit_text[i] <- ""
          if (!is.null(r$message)) msgs <- c(msgs, r$message)
        }
      }
      pos <- c(course$lat[i], course$lon[i])
    }
  }
  list(course = schedule_course(course, start, cfg), n_ok = n_ok, n_fail = n_fail, message = if (length(msgs)) msgs[1] else NULL)
}
