# P형을 위한 속초 여행 · 도장 앨범 ---------------------------------------------
# 실행: R에서 shiny::runApp(port = 3838)  (이 파일이 있는 폴더에서)

# 필요한 패키지가 없으면 자동으로 설치합니다 (내 컴퓨터에서 처음 실행할 때만 동작).
needed <- c("shiny", "bslib", "leaflet", "ggplot2", "base64enc", "ragg", "httr", "jsonlite")
missing_pkgs <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0 && interactive()) {
  install.packages(missing_pkgs)
}

library(shiny)
library(bslib)
library(leaflet)
library(ggplot2)

Sys.setenv(TZ = "Asia/Seoul")                       # 서버가 UTC여도 한국 시각으로 표시
options(shiny.maxRequestSize = 40 * 1024^2)         # 사진 업로드 한도
if (requireNamespace("ragg", quietly = TRUE)) options(shiny.useragg = TRUE)  # 그래프 한글 폰트용

source("R/geo.R", encoding = "UTF-8")
source("R/course.R", encoding = "UTF-8")
source("R/viz.R", encoding = "UTF-8")
source("R/stats.R", encoding = "UTF-8")
source("R/kakao.R", encoding = "UTF-8")
source("R/store.R", encoding = "UTF-8")
source("R/weather.R", encoding = "UTF-8")
source("R/theme.R", encoding = "UTF-8")
source("R/transit.R", encoding = "UTF-8")
source("R/planb.R", encoding = "UTF-8")
source("R/tourapi.R", encoding = "UTF-8")
source("R/festival.R", encoding = "UTF-8")
source("R/stay.R", encoding = "UTF-8")
source("R/access.R", encoding = "UTF-8")
source("R/db.R", encoding = "UTF-8")
source("R/auth.R", encoding = "UTF-8")
source("R/region.R", encoding = "UTF-8")
source("R/coupon.R", encoding = "UTF-8")
source("R/nearby.R", encoding = "UTF-8")

# 로그인 설정 -------------------------------------------------------------------
# 기본은 '끔': 로그인 없이 손님으로 바로 사용합니다 (방문 기록은 이 화면을 닫으면 사라져요).
# 다시 로그인 방식으로 바꾸려면 Render 환경 변수 PNP_LOGIN 을 on 으로 바꾸고 저장하세요.
LOGIN_ON <- tolower(Sys.getenv("PNP_LOGIN", "off")) %in% c("on", "1", "true", "yes")
GUEST_USER <- list(id = "guest", login_id = "guest", name = "손님", guest = TRUE)

# 키: kakao.env 파일(내 컴퓨터) 또는 환경 변수(Render)에서 읽음. 키가 없어도 앱은 동작해요.
if (file.exists("kakao.env")) readRenviron("kakao.env")

places <- load_places("data/places.csv")
places <- tryCatch(geo_refine(places), error = function(e) places)   # 카카오 검색으로 좌표 보정 (키 있을 때)
festivals_csv <- load_festivals("data/festivals.csv")
stays_csv <- load_stays("data/stays.csv")
stays_csv <- refine_stays(stays_csv)   # 숙소 좌표도 카카오 검색으로 보정 (키 있을 때)
access_df <- load_access("data/access.csv")
access_choices <- c("선택 안 함 (자가용·현지 출발)" = "none",
                    setNames(access_df$id, sprintf("%s → 속초", access_df$origin)))
stay_choices <- function(df) {
  c("자동 추천 (가깝고 저렴한 곳)" = "auto",
    setNames(df$id, sprintf("%s · %s · 1박 %s", df$name, df$type, fmt_about(df$price))),
    "숙소 제외" = "none")
}
REGIONS <- load_regions()                             # 2026-10-01 기준 시군구 경계 (도감 지도)
REGION_CHOICES <- region_choices(REGIONS)
MAX_DEX_PHOTOS <- 60                                  # 계정당 도감 사진 한도
DEX_PHOTO_BYTES <- 5 * 1024^2
dir.create(file.path(LOCAL_DIR, "photos"), recursive = TRUE, showWarnings = FALSE)
addResourcePath("local_photos", file.path(LOCAL_DIR, "photos"))   # 저장소가 로컬일 때 사진 주소
sample_logs <- read.csv("data/sample_logs.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
choices_of <- function(df) setNames(df$id, df$name)
MAX_EXTRA <- 15          # 검색·축제로 추가할 수 있는 장소 수 (세션당)
MAX_PHOTOS <- 12
MAX_PHOTO_BYTES <- 3 * 1024^2
JITTER <- 0.3            # 뽑을 때마다 코스가 조금씩 달라지는 정도
PIN_DEFAULT <- c(38.2070, 128.5918)  # 지도에서 출발지를 고를 때 처음 핀 위치 (속초 시내)
PIN_ICON <- makeIcon("pin.svg", iconWidth = 30, iconHeight = 40, iconAnchorX = 15, iconAnchorY = 40)   # 앱 안의 그림 (외부 서버 불필요)
FAR_POINT <- c(37.5665, 126.9780)   # 연습 모드의 '속초 밖' 가상 위치 (서울시청)

# 지도 영역: 카카오 JavaScript 키가 있으면 카카오맵, 없으면 기본 지도(leaflet)
map_out <- function(id, height) {
  if (kakao_map_on()) {
    div(id = paste0("k_", id), class = "kakao-map", "지도를 불러오는 중...")
  } else {
    leafletOutput(id, height = height)
  }
}

# 버튼을 누르면 서버로 값을 보내는 짧은 onclick 문자열
send_js <- function(.target, ...) {     # 이름을 .target으로 둬서 i = 같은 인자와 헷갈리지 않게
  input_id <- .target
  args <- list(...)
  body <- paste(sprintf("%s: %s", names(args), vapply(args, function(v) {
    if (is.numeric(v)) as.character(v) else sprintf("'%s'", gsub("[^A-Za-z0-9_-]", "", v))
  }, character(1))), collapse = ", ")
  sprintf("Shiny.setInputValue('%s', {%s, t: Date.now()}, {priority: 'event'})", input_id, body)
}

# GPS 도장: 버튼을 누르는 순간에만 현재 위치를 읽어 서버로 보냄 (HTTPS 또는 localhost 필요)
GPS_JS <- r"---(
$(document).on('click', '#gps_btn', function() {
  var b = $(this);
  if (!$('#consent').is(':checked')) {
    Shiny.setInputValue('gps_err', '위치 확인 동의가 필요해요.', {priority: 'event'});
    return;
  }
  if (!navigator.geolocation) {
    Shiny.setInputValue('gps_err', '위치 기능을 쓸 수 없는 브라우저예요.', {priority: 'event'});
    return;
  }
  b.prop('disabled', true).text('위치 확인 중...');
  navigator.geolocation.getCurrentPosition(function(p) {
    b.prop('disabled', false).text('📍 도장 찍기');
    Shiny.setInputValue('gps', {lat: p.coords.latitude, lon: p.coords.longitude,
                                acc: p.coords.accuracy, t: Date.now()}, {priority: 'event'});
  }, function(e) {
    b.prop('disabled', false).text('📍 도장 찍기');
    var msg = (e.code === 1) ? '위치 권한을 허용해 주세요.'
                             : '위치 확인 실패. 다시 시도해 주세요.';
    Shiny.setInputValue('gps_err', msg, {priority: 'event'});
  }, {enableHighAccuracy: true, timeout: 10000, maximumAge: 0});
});
// 출발지 핀을 현위치로 (누르는 순간에만 위치를 읽음, 저장하지 않음)
$(document).on('click', '#pin_gps', function() {
  var b = $(this);
  if (!navigator.geolocation) {
    Shiny.setInputValue('gps_err', '위치 기능을 쓸 수 없는 브라우저예요.', {priority: 'event'});
    return;
  }
  b.prop('disabled', true);
  navigator.geolocation.getCurrentPosition(function(p) {
    b.prop('disabled', false);
    Shiny.setInputValue('pin_gps_pos', {lat: p.coords.latitude, lon: p.coords.longitude, t: Date.now()}, {priority: 'event'});
  }, function(e) {
    b.prop('disabled', false);
    Shiny.setInputValue('gps_err', (e.code === 1) ? '위치 권한을 허용해 주세요.' : '위치 확인 실패. 다시 시도해 주세요.', {priority: 'event'});
  }, {enableHighAccuracy: true, timeout: 10000, maximumAge: 0});
});
)---"

# ---- 화면 조각 ----
more_ui <- accordion(
  id = "more", open = FALSE, class = "mb-3",
  accordion_panel(
    "⚙️ 상세 설정", value = "more",
    selectInput("start", "출발지", choices = c(START_POINTS$name, "📍 지도에서 선택" = "pin")),
    conditionalPanel(
      "input.start == 'pin'",
      div(class = "map-card pick",
          if (kakao_map_on()) div(id = "k_start_pick", class = "kakao-map pick-map", "지도를 불러오는 중...")
          else leafletOutput("start_map", height = 240)),
      div(class = "pin-row",
          tags$button(id = "pin_gps", type = "button", class = "btn btn-outline-secondary btn-sm flex-shrink-0", "📡 현위치"),
          uiOutput("pin_text", inline = TRUE))),
    checkboxInput("budget_free", "예산 제한 없음", value = TRUE),
    conditionalPanel("!input.budget_free",
                     numericInput("budget", "총 예산 (만원)", value = 15, min = 1, step = 1)),
    if (kakao_search_on()) conditionalPanel(
      "input.span == 'multi'",
      textInput("stay_q", "🛏 숙소 검색", placeholder = "예: 속초 게스트하우스"),
      numericInput("stay_cost", "1박 요금 (만원)", value = 7, min = 0, step = 1),
      actionButton("stay_q_go", "숙소 검색", class = "btn-outline-primary w-100 mb-2"),
      uiOutput("stay_results")),
    div(class = "chips seg",
        radioButtons("move", "이동 수단", inline = TRUE, selected = "mix",
                     choices = c("🚌 걷기·버스" = "mix", "🚕 택시" = "taxi", "💸 절약" = "save"))),
    sliderInput("hours", "하루 활동 시간", min = 3, max = 12, value = 8, step = 1, post = "시간"),
    input_switch("rain", "☔ 우천 (실내 위주)", value = FALSE),
    if (weather_on()) tagList(
      actionButton("wx", "🌦 오늘 날씨 반영", class = "btn-outline-secondary w-100 mb-2"),
      uiOutput("wx_msg")),
    textInput("mood_text", "원하는 여행 (한 줄)", placeholder = "예: 바다 보면서 쉬기"),
    selectizeInput("sel", "후보 장소 (비우면 전체)", choices = choices_of(places),
                   multiple = TRUE, options = list(plugins = list("remove_button"), placeholder = "전체")),
    if (kakao_search_on()) tagList(
      textInput("q", "🔎 장소 검색", placeholder = "예: 속초 닭강정"),
      actionButton("q_go", "검색", class = "btn-outline-primary w-100 mb-2"),
      uiOutput("q_results"))
  )
)

ui <- page_navbar(
  id = "main_nav",
  title = NULL,
  theme = bs_theme(version = 5, primary = "#0c8599", "border-radius" = "0.9rem"),
  fillable = FALSE,
  position = "fixed-bottom",
  collapsible = FALSE,
  lang = "ko",
  window_title = "P형 속초 여행",
  header = tagList(
    tags$head(
      tags$meta(name = "theme-color", content = "#0c8599"),
      tags$meta(name = "mobile-web-app-capable", content = "yes"),
      tags$meta(name = "apple-mobile-web-app-capable", content = "yes"),
      tags$meta(name = "apple-mobile-web-app-title", content = "속초 도장"),
      tags$link(rel = "manifest", href = "manifest.json"),
      tags$link(rel = "icon", type = "image/png", href = "favicon.png"),
      tags$link(rel = "apple-touch-icon", href = "apple-touch-icon.png"),
      tags$link(rel = "stylesheet", href = "style.css"),
      tags$script(HTML("if ('serviceWorker' in navigator) { window.addEventListener('load', function() { navigator.serviceWorker.register('sw.js').catch(function() {}); }); }"))
    ),
    tags$script(HTML("$(function () { document.body.classList.add('logged-out'); });
      $(document).on('shiny:connected', function () {
        Shiny.addCustomMessageHandler('auth_state', function (m) { document.body.classList.toggle('logged-out', !m.on); });
        Shiny.addCustomMessageHandler('clear_query', function (m) { history.replaceState({}, '', window.location.pathname); });
      });")),
    tags$script(src = "region_map.js"),
    uiOutput("topbar"),
    tags$script(HTML(GPS_JS)),
    if (kakao_map_on()) tagList(
      tags$script(src = paste0("https://dapi.kakao.com/v2/maps/sdk.js?appkey=", kakao_js_key())),
      tags$script(src = "kakao_map.js")
    )
  ),

  # 코스 ---------------------------------------------------------------------
  # 시작 (로그인 · 가입 · 찾기) --------------------------------------------------
  nav_panel(
    title = tagList(span(class = "ico", "🏠"), span("시작")), value = "start",
    div(class = "start",
      div(class = "brand", h1(class = "brand-name", "PnP"), p(class = "brand-sub", "P그리고P")),
      div(class = "auth-card",
        textInput("login_id", NULL, placeholder = "아이디"),
        passwordInput("login_pw", NULL, placeholder = "비밀번호"),
        actionButton("login_go", "로그인", class = "btn-primary btn-lg w-100"),
        div(class = "auth-links",
            actionLink("open_signup", "회원가입"), span("·"),
            actionLink("open_find_id", "아이디 찾기"), span("·"),
            actionLink("open_find_pw", "비밀번호 찾기")),
        uiOutput("social_ui")),
      if (!db_on()) p(class = "store-note",
                      "⚠ 저장소(Supabase)가 연결되지 않아 계정과 기록이 임시로만 저장돼요. 배포 전에 연결하세요.")
    )
  ),

  nav_panel(
    title = tagList(span(class = "ico", "🎲"), span("코스")), value = "plan",
    div(class = "wrap",
      h2(class = "hero", "속초에서 뭐 할까요?"),
      p(class = "sub", "기분 선택 (생략 가능)"),
      div(class = "chips", checkboxGroupInput("mood", NULL, choices = THEMES$label, inline = TRUE)),
      div(class = "chips seg", radioButtons("span", NULL, inline = TRUE, selected = "day",
                                            choices = c("반나절" = "half", "하루" = "day", "여러 날" = "multi"))),
      conditionalPanel("input.span == 'multi'",
                       numericInput("days", "여행 일수", value = 2, min = 1, step = 1),
                       selectInput("stay", "🛏 숙소", choices = stay_choices(stays_csv), selected = "auto")),
      uiOutput("wish_ui"),
      div(class = "wish-search mb-2",
          textInput("wish_q", NULL, placeholder = "🔎 가고 싶은 곳 검색 (예: 닭강정, 대관람차)"),
          actionButton("wish_go", "검색", class = "btn-outline-primary w-100")),
      uiOutput("wish_results"),
      selectInput("wish_add", NULL, selected = "",
                  choices = c(stats::setNames("", "가고 싶은 곳 추가..."), stats::setNames(places$id, places$name))),
      actionButton("go", "🎲 코스 뽑기", class = "btn-primary btn-lg w-100 mb-2"),
      p(class = "sub mb-3", "누를 때마다 새 코스가 나와요."),
      if (nrow(access_df) > 0) tags$details(
        class = "fold", tags$summary("🚌 속초 가는 길"),
        selectInput("origin", NULL, choices = access_choices, selected = "none"),
        conditionalPanel("input.origin != 'none'",
                         uiOutput("access_ui"),
                         checkboxInput("access_add", "왕복 교통비 합산 · 터미널에서 출발", TRUE))),
      more_ui,
      uiOutput("course_ui"),
      conditionalPanel("output.has_course", div(class = "map-card", map_out("map_plan", 320))),
      uiOutput("basis")
    )
  ),

  # 도장 ---------------------------------------------------------------------
  nav_panel(
    title = tagList(span(class = "ico", "📍"), span("도장")), value = "stamp",
    div(class = "wrap",
      h2(class = "hero", "도착 도장"),
      p(class = "sub", "순서 무관 · 반경 150m 안에서 찍혀요"),
      input_switch("test_mode", "🧪 연습 모드", value = TRUE),
      conditionalPanel(
        "!input.test_mode",
        checkboxInput("consent", "위치 확인 동의 (좌표 저장 안 함)", FALSE),
        tags$button(id = "gps_btn", type = "button", class = "btn btn-primary btn-lg w-100 mb-3",
                    "📍 도장 찍기")
      ),
      conditionalPanel(
        "input.test_mode",
        uiOutput("fake_ui"),
        actionButton("stamp_test", "🧪 연습 도장 찍기", class = "btn-warning btn-lg w-100 mb-3")
      ),
      uiOutput("stamp_list"),
      if (store_on()) checkboxInput("share_logs", "익명 통계 제공 (장소·시간대만)", FALSE),
      actionButton("finish", "🏁 여행 종료 · 앨범 만들기", class = "btn-success btn-lg w-100 mb-3"),
      conditionalPanel("output.has_course", div(class = "map-card", map_out("map_stamp", 320)))
    )
  ),

  # 앨범 ---------------------------------------------------------------------
  nav_panel(
    title = tagList(span(class = "ico", "📷"), span("앨범")), value = "album",
    div(class = "wrap",
      conditionalPanel(
        "!output.finished",
        h2(class = "hero", "아직 앨범이 없어요"),
        p(class = "sub", "도장을 1개 이상 찍고 여행을 종료하면 생겨요."),
        actionButton("finish2", "지금 기록으로 만들기", class = "btn-primary w-100")
      ),
      conditionalPanel(
        "output.finished",
        uiOutput("album_title"),
        textInput("trip_name", NULL, placeholder = "여행 이름 (선택)", width = "100%"),
        div(class = "map-card", map_out("map_album", 340)),
        tags$details(
          class = "fold", tags$summary("📷 사진 붙이기"),
          selectInput("photo_place", "촬영 장소", choices = NULL),
          fileInput("photo_files", NULL, multiple = TRUE, accept = "image/*",
                    buttonLabel = "사진 고르기", placeholder = "장당 3MB, 최대 12장"),
          actionButton("photo_add", "앨범에 붙이기", class = "btn-primary w-100"),
          p(class = "sub mt-2", "사진은 접속 중에만 보이고 저장되지 않아요.")
        ),
        uiOutput("gallery"),
        tags$details(
          class = "fold", tags$summary("🗒 도장 기록"),
          div(class = "table-wrap", tableOutput("tbl_stamps")),
          downloadButton("dl_csv", "CSV로 저장", class = "btn-outline-secondary w-100")
        )
      )
    )
  ),

  # 축제 ---------------------------------------------------------------------
  # 도감 (다녀온 시군구 색칠) -----------------------------------------------------
  nav_panel(
    title = tagList(span(class = "ico", "🗺"), span("도감")), value = "dex",
    div(class = "wrap",
      h2(class = "hero", "나의 도감"),
      p(class = "sub", "도장을 찍은 곳은 자동으로 채워져요. 사진을 올려도 그 지역이 채워져요."),
      uiOutput("dex_progress"),
      div(class = "map-card dex-card", leafletOutput("map_dex", height = 380)),
      div(class = "dex-legend", "색칠 =", tags$i(style = "background:#20c997"), "다녀옴",
          tags$i(style = "background:#e9ecef;border:1px solid #adb5bd"), "아직"),
      p(class = "sub mt-1", "지역을 누르면 기록을 표시하거나 사진을 올릴 수 있어요."),
      uiOutput("dex_info"),
      div(class = "dex-up",
          h5(class = "sec mt-0", "📷 사진으로 채우기"),
          selectInput("dex_region", "지역", choices = c(list("지역을 고르세요" = ""), REGION_CHOICES)),
          fileInput("dex_files", NULL, multiple = TRUE, accept = "image/*", buttonLabel = "사진 고르기",
                    placeholder = "장당 5MB · 한 번에 최대 6장"),
          actionButton("dex_photo_go", "도감에 올리기", class = "btn-primary w-100")),
      uiOutput("dex_gallery")
    )
  ),

  nav_panel(
    title = tagList(span(class = "ico", "🎪"), span("축제")), value = "fest",
    div(class = "wrap",
      h2(class = "hero", "지역 축제"),
      p(class = "sub", "축제 방문은 지역 상권에 도움이 돼요."),
      div(class = "chips seg", radioButtons("fest_scope", NULL, inline = TRUE, selected = "here",
                                            choices = c("속초" = "here", "근처까지" = "near", "전국" = "all"))),
      uiOutput("fest_ui")
    )
  ),

  # 쿠폰 (시제품) -----------------------------------------------------------
  nav_panel(
    title = tagList(span(class = "ico", "🎟"), span("쿠폰")), value = "coupon",
    div(class = "wrap",
      h2(class = "hero", "지역 쿠폰"),
      div(class = "cp-notice", "⚠ 시제품 예시 화면이에요. 실제로 발급되거나 사용되지 않아요."),
      p(class = "sub", "다녀온 지역의 쿠폰이 열려요. 도감에서 지역을 채워 보세요."),
      uiOutput("coupon_ui")
    )
  ),

  # 통계 ---------------------------------------------------------------------
  nav_panel(
    title = tagList(span(class = "ico", "📊"), span("통계")), value = "stats",
    div(class = "wrap",
      h2(class = "hero", "방문 통계"),
      uiOutput("stats_intro"),
      if (store_on()) tagList(
        div(class = "chips seg", radioButtons("log_source", NULL, inline = TRUE,
                                              choices = c("샘플(가상)" = "sample", "실제 기록" = "real"))),
        actionButton("reload_logs", "🔄 새로 불러오기", class = "btn-outline-secondary btn-sm mb-2")),
      checkboxInput("include_mine", "내 여행 포함", FALSE),
      h5(class = "sec", "장소별 방문"),
      plotOutput("plot_visits", height = 340),
      h5(class = "sec", "시간대별 방문"),
      plotOutput("plot_hours", height = 260),
      h5(class = "sec", "코스 이탈 지점"),
      plotOutput("plot_complete", height = 260),
      tags$details(class = "fold", tags$summary("대안으로 바꾼 곳"),
                   div(class = "table-wrap", tableOutput("tbl_alt")))
    )
  )
)

server <- function(input, output, session) {
  rv <- reactiveValues(course = NULL, params = NULL, stamps = empty_stamps(),
                       photos = list(), finished = FALSE, saved = FALSE, real = NULL,
                       extra = places[0, ], found = empty_found(), pins = character(0),
                       label = NULL, oops = NULL, fest_live = list(), fest_err = NULL,
                       stays = stays_csv, stay_found = empty_found(), stay_i = NULL,
                       pin = PIN_DEFAULT,
                       user = if (LOGIN_ON) NULL else GUEST_USER, dex_visits = empty_table("pnp_visits"), dex_photos = empty_table("pnp_photos"),
                       dex_sel = NULL, vsaved = FALSE)

  # 기본 장소 + 검색·축제로 추가한 장소 (이 접속 안에서만 유지)
  pl <- reactive(rbind(places, rv$extra))

  output$finished <- reactive(isTRUE(rv$finished))
  outputOptions(output, "finished", suspendWhenHidden = FALSE)
  output$has_course <- reactive(!is.null(rv$course))
  outputOptions(output, "has_course", suspendWhenHidden = FALSE)

  # 계정 (로그인 · 가입 · 아이디/비밀번호 찾기 · 간편 로그인) -----------------------------
  signup_err <- reactiveVal(NULL)
  fi_res <- reactiveVal(NULL)
  fp_state <- reactiveVal(NULL)
  fp_err <- reactiveVal(NULL)

  is_guest <- function() isTRUE(rv$user$guest)   # 손님은 DB를 쓰지 않고 화면에만 기록

  reload_visits <- function() {
    if (is_guest()) return()
    r <- db_select("pnp_visits", list(user_id = rv$user$id))
    rv$dex_visits <- if (isTRUE(r$ok)) r$data else empty_table("pnp_visits")
    if (!isTRUE(r$ok)) showNotification(r$message, type = "warning", duration = 6)
  }
  reload_photos <- function() {
    if (is_guest()) return()
    r <- db_select("pnp_photos", list(user_id = rv$user$id))
    rv$dex_photos <- if (isTRUE(r$ok)) r$data else empty_table("pnp_photos")
    if (!isTRUE(r$ok)) showNotification(r$message, type = "warning", duration = 6)
  }

  do_login <- function(user) {
    rv$user <- user
    rv$vsaved <- FALSE
    reload_visits()
    reload_photos()
    session$sendCustomMessage("auth_state", list(on = TRUE))
    nav_select("main_nav", "plan")
  }

  login_try <- function(res) {
    if (isTRUE(res$ok)) {
      do_login(res$user)
    } else {
      showNotification(res$message, type = "warning", duration = 6)
    }
  }

  observeEvent(input$login_go, login_try(login_user(input$login_id, input$login_pw)))

  observeEvent(input$logout, {
    rv$user <- NULL
    rv$dex_visits <- empty_table("pnp_visits")
    rv$dex_photos <- empty_table("pnp_photos")
    rv$dex_sel <- NULL
    session$sendCustomMessage("auth_state", list(on = FALSE))
    nav_select("main_nav", "start")
  })

  output$topbar <- renderUI({
    u <- rv$user
    if (is.null(u) || is_guest()) return(NULL)
    div(class = "topbar", span(class = "tb-brand", "PnP"),
        span(class = "tb-user", paste0(u$name, "님")),
        actionLink("logout", "로그아웃", class = "small text-danger"))
  })

  # 회원가입
  observeEvent(input$open_signup, {
    signup_err(NULL)
    showModal(modalDialog(
      title = "회원가입", easyClose = TRUE, size = "m",
      textInput("su_id", "아이디 (영문 소문자·숫자 4~20자)"),
      passwordInput("su_pw", "비밀번호 (8자 이상)"),
      passwordInput("su_pw2", "비밀번호 확인"),
      textInput("su_name", "이름 (닉네임, 12자 이내)"),
      textInput("su_email", "이메일 (아이디 찾기에 써요)"),
      selectInput("su_q", "본인 확인 질문 (비밀번호 찾기에 써요)", choices = stats::setNames(seq_along(QUESTIONS), QUESTIONS)),
      textInput("su_a", "질문의 답"),
      uiOutput("su_msg"),
      footer = tagList(modalButton("닫기"), actionButton("su_go", "가입하기", class = "btn-primary"))))
  })
  output$su_msg <- renderUI(if (!is.null(signup_err())) p(class = "text-danger small mb-0", signup_err()))
  observeEvent(input$su_go, {
    res <- signup_user(input$su_id, input$su_pw, input$su_pw2, input$su_name, input$su_email, input$su_q, input$su_a)
    if (!isTRUE(res$ok)) { signup_err(res$message); return() }
    removeModal()
    showNotification("가입을 환영해요! 🎉", type = "message")
    do_login(res$user)
  })

  # 아이디 찾기 (이름 + 이메일)
  observeEvent(input$open_find_id, {
    fi_res(NULL)
    showModal(modalDialog(
      title = "아이디 찾기", easyClose = TRUE,
      textInput("fi_name", "가입할 때 적은 이름"),
      textInput("fi_email", "가입한 이메일"),
      uiOutput("fi_result"),
      footer = tagList(modalButton("닫기"), actionButton("fi_go", "찾기", class = "btn-primary"))))
  })
  observeEvent(input$fi_go, fi_res(find_login_id(input$fi_name, input$fi_email)))
  output$fi_result <- renderUI({
    r <- fi_res()
    if (is.null(r)) return(NULL)
    if (!isTRUE(r$ok)) return(p(class = "text-danger small", r$message))
    div(class = "dex-info", p(class = "small mb-1", "찾은 아이디 (일부만 보여 드려요)"),
        lapply(r$ids, function(s) p(class = "fw-bold mb-1", s)))
  })

  # 비밀번호 찾기 (아이디 -> 본인 확인 질문 -> 새 비밀번호)
  observeEvent(input$open_find_pw, {
    fp_state(NULL); fp_err(NULL)
    showModal(modalDialog(
      title = "비밀번호 찾기", easyClose = TRUE,
      textInput("fp_id", "아이디"),
      actionButton("fp_look", "다음 (본인 확인)", class = "btn-outline-primary w-100 mb-2"),
      uiOutput("fp_step"),
      uiOutput("fp_msg"),
      footer = modalButton("닫기")))
  })
  observeEvent(input$fp_look, {
    r <- pw_question(input$fp_id)
    if (!isTRUE(r$ok)) { fp_state(NULL); fp_err(r$message); return() }
    fp_err(NULL)
    fp_state(r)
  })
  output$fp_step <- renderUI({
    s <- fp_state()
    if (is.null(s)) return(NULL)
    tagList(
      p(class = "sub mb-1", paste0("질문: ", s$question)),
      textInput("fp_a", "답"),
      passwordInput("fp_pw", "새 비밀번호 (8자 이상)"),
      passwordInput("fp_pw2", "새 비밀번호 확인"),
      actionButton("fp_go", "비밀번호 바꾸기", class = "btn-primary w-100"))
  })
  # 오류 문구는 따로 그려서, 입력한 값이 지워지지 않게 함
  output$fp_msg <- renderUI(if (!is.null(fp_err())) p(class = "text-danger small", fp_err()))
  observeEvent(input$fp_go, {
    if (is.null(fp_state())) return()
    r <- reset_password(input$fp_id, input$fp_a, input$fp_pw, input$fp_pw2)
    if (!isTRUE(r$ok)) { fp_err(r$message); return() }
    removeModal()
    showNotification("비밀번호를 바꿨어요. 새 비밀번호로 로그인해 주세요.", type = "message", duration = 8)
  })

  # 간편 로그인 버튼 (키가 없는 곳은 '준비 중'으로 표시)
  # 설정된 간편 로그인만 보여줌 (준비 중인 곳은 숨김)
  output$social_ui <- renderUI({
    on <- Filter(social_on, names(PROVIDERS))
    if (!length(on)) return(NULL)
    tagList(
      div(class = "auth-or", "간편 로그인"),
      div(class = "social-row", lapply(on, function(p) {
        tags$a(href = social_url(p), class = paste("btn social", p), paste0(PROVIDERS[[p]], "로 시작"))
      })))
  })

  # 쿠폰 (시제품) ------------------------------------------------------------
  coupon_used <- reactiveVal(integer(0))

  output$coupon_ui <- renderUI({
    visited <- if (is.null(rv$user)) character(0) else dex_codes()
    used <- coupon_used()
    cards <- lapply(seq_len(nrow(COUPONS)), function(i) {
      st <- if (is.null(rv$user)) "locked" else coupon_status(i, visited, used)
      coupon_card(i, st)
    })
    tagList(
      if (LOGIN_ON && is.null(rv$user)) p(class = "sub", "로그인하면 다녀온 지역에 따라 쿠폰이 열려요."),
      cards)
  })

  # 로그인 끔 모드: 시작 화면 없이 바로 코스 화면으로 (손님으로 사용)
  observe({
    if (!LOGIN_ON) {
      session$sendCustomMessage("auth_state", list(on = TRUE))
      nav_select("main_nav", "plan")
    }
  })

  lapply(seq_len(nrow(COUPONS)), function(i) {
    observeEvent(input[[paste0("cp_use_", i)]], {
      coupon_used(unique(c(coupon_used(), i)))
      showNotification(paste0("[예시] ", COUPONS$shop[i], " 쿠폰을 사용 처리했어요. 실제 사용은 되지 않아요."),
                       type = "message", duration = 6)
    }, ignoreInit = TRUE)
  })

  # 간편 로그인에서 돌아온 주소 처리 (?code=...&state=카카오-...)
  observeEvent(session$clientData$url_search, {
    q <- shiny::parseQueryString(session$clientData$url_search)
    if (is.null(q$code) && is.null(q$error)) return()
    session$sendCustomMessage("clear_query", list())
    if (!is.null(q$error)) { showNotification("간편 로그인을 취소했어요.", type = "warning"); return() }
    st <- if (is.null(q$state)) "" else q$state
    login_try(social_login(sub("-.*$", "", st), q$code, st))
  })

  add_extra <- function(row) {
    if (row$id %in% pl()$id) return(TRUE)
    if (nrow(rv$extra) >= MAX_EXTRA) {
      showNotification(sprintf("직접 추가는 %d곳까지예요.", MAX_EXTRA), type = "warning")
      return(FALSE)
    }
    rv$extra <- rbind(rv$extra, row[, names(places), drop = FALSE])
    updateSelectizeInput(session, "sel", choices = choices_of(pl()), selected = input$sel)
    TRUE
  }

  # 가고 싶은 곳 직접 찾기 (카카오) ----------------------------------------------
  observeEvent(input$q_go, {
    res <- kakao_search(input$q)
    if (!isTRUE(res$ok)) {
      showNotification(res$message, type = "warning", duration = 8)
      return()
    }
    rv$found <- res$places
    if (nrow(res$places) == 0) showNotification("검색 결과가 없어요.", type = "message")
  })

  output$q_results <- renderUI({
    f <- rv$found
    if (nrow(f) == 0) return(NULL)
    rows <- lapply(seq_len(nrow(f)), function(i) {
      div(class = "pick-row",
          div(tags$b(f$name[i]), tags$br(), tags$small(class = "text-muted", f$address[i])),
          tags$button(type = "button", class = "btn btn-outline-primary btn-sm flex-shrink-0",
                      onclick = send_js("add_place", id = f$id[i]), "📌 넣기"))
    })
    div(class = "mb-2", rows)
  })

  observeEvent(input$add_place, {
    f <- rv$found
    row <- f[f$id == as.character(input$add_place$id), , drop = FALSE]
    if (nrow(row) != 1) return()
    if (!add_extra(as_course_place(row, cost = 0, hours = 1))) return()
    rv$pins <- union(rv$pins, row$id)
    showNotification(sprintf("📌 '%s' 추가. 코스를 다시 뽑으세요.", row$name), type = "message")
  })

  # 숙소 직접 찾기 (카카오, 숙박 업소만) ------------------------------------------
  observeEvent(input$stay_q_go, {
    res <- kakao_search(input$stay_q, group = "AD5")
    if (!isTRUE(res$ok)) {
      showNotification(res$message, type = "warning", duration = 8)
      return()
    }
    rv$stay_found <- res$places
    if (nrow(res$places) == 0) showNotification("숙소 검색 결과가 없어요.", type = "message")
  })

  output$stay_results <- renderUI({
    f <- rv$stay_found
    if (nrow(f) == 0) return(NULL)
    rows <- lapply(seq_len(nrow(f)), function(i) {
      div(class = "pick-row",
          div(tags$b(f$name[i]), tags$br(), tags$small(class = "text-muted", f$address[i])),
          tags$button(type = "button", class = "btn btn-outline-primary btn-sm flex-shrink-0",
                      onclick = send_js("stay_add", id = f$id[i]), "🛏 선택"))
    })
    div(class = "mb-2", rows)
  })

  observeEvent(input$stay_add, {
    f <- rv$stay_found
    row <- f[f$id == as.character(input$stay_add$id), , drop = FALSE]
    if (nrow(row) != 1) return()
    won <- suppressWarnings(as.numeric(input$stay_cost))
    if (is.na(won) || won < 0) won <- 0
    new <- data.frame(id = row$id, name = row$name, type = "직접 찾은 숙소", lat = row$lat, lon = row$lon,
                      price = won * 10000, note = "", stringsAsFactors = FALSE)
    rv$stays <- rbind(rv$stays[rv$stays$id != new$id, , drop = FALSE], new)
    updateSelectInput(session, "stay", choices = stay_choices(rv$stays), selected = new$id)
    showNotification(sprintf("🛏 숙소: %s. 코스를 뽑으세요.", new$name), type = "message")
  })

  # 속초까지 가는 길 -------------------------------------------------------------
  access_row <- reactive({
    id <- if (is.null(input$origin)) "none" else input$origin
    access_df[access_df$id == id, , drop = FALSE]
  })

  observeEvent(input$origin, {
    a <- access_row()
    if (nrow(a) == 1 && a$to_name %in% START_POINTS$name) updateSelectInput(session, "start", selected = a$to_name)
  }, ignoreInit = TRUE)

  output$access_ui <- renderUI({
    a <- access_row()
    if (nrow(a) != 1) return(NULL)
    bk <- access_book_link(a)
    arr <- access_arrival(a)
    times <- paste(c(a$trips, if (nzchar(a$first_bus) && nzchar(a$last_bus)) sprintf("첫차 %s · 막차 %s (%s 출발)", a$first_bus, a$last_bus, sub("[ (].*$", "", a$origin))), collapse = " · ")
    to <- START_POINTS[START_POINTS$name == a$to_name, ]
    div(class = "alt",
        div(class = "alt-name", sprintf("%s → %s", a$origin, a$to_name)),
        div(class = "alt-why", sprintf("%s · 약 %s · 편도 %s", a$route, fmt_duration(a$minutes / 60), fmt_won(a$fare))),
        div(class = "stop-meta", times),
        if (nzchar(arr)) div(class = "stop-note", arr),
        if (nzchar(a$note)) div(class = "stop-note", a$note),
        div(class = "stop-btns",
            tags$a(href = bk$url, target = "_blank", rel = "noopener", class = "btn btn-primary btn-sm", paste0("🎫 ", bk$label)),
            if (nrow(to) == 1) tags$a(href = map_link_urls(a$to_name, to$lat, to$lon)$kakao, target = "_blank",
                                      rel = "noopener", class = "btn btn-light btn-sm", "🗺 터미널 지도")),
        div(class = "fest-src", sprintf("%s 평일 기준 어림값 · 주말·성수기는 다름 · 예약은 직접 · 출처: 시간표 모음 사이트", a$checked)))
  })

  # 출발지를 지도에서 고르기 (핀) --------------------------------------------------
  valid_ll <- function(lat, lon) {
    is.numeric(lat) && is.numeric(lon) && length(lat) == 1 && length(lon) == 1 &&
      !is.na(lat) && !is.na(lon) && abs(lat) <= 90 && abs(lon) <= 180
  }
  set_pin <- function(lat, lon, redraw = TRUE) {
    if (!valid_ll(lat, lon)) return(invisible(FALSE))
    rv$pin <- c(lat, lon)
    if (redraw) {
      if (kakao_map_on()) {
        session$sendCustomMessage("kakao_pick", list(id = "start_pick", input = "start_pin", lat = lat, lon = lon))
      } else {
        leafletProxy("start_map") %>% clearMarkers() %>%
          addMarkers(lng = lon, lat = lat, layerId = "pin", icon = PIN_ICON, options = markerOptions(draggable = TRUE)) %>%
          setView(lng = lon, lat = lat, zoom = 14)
      }
    }
    invisible(TRUE)
  }

  if (kakao_map_on()) {
    observeEvent(input$start, {                          # 지도가 보일 때 카카오 지도를 만들라고 알림
      if (identical(input$start, "pin")) set_pin(rv$pin[1], rv$pin[2])
    })
    observeEvent(input$start_pin, set_pin(input$start_pin$lat, input$start_pin$lon, redraw = FALSE))
  } else {
    output$start_map <- renderLeaflet({
      pin <- isolate(rv$pin)
      leaflet() %>% addTiles() %>% setView(lng = pin[2], lat = pin[1], zoom = 13) %>%
        addMarkers(lng = pin[2], lat = pin[1], layerId = "pin", icon = PIN_ICON, options = markerOptions(draggable = TRUE))
    })
    observeEvent(input$start_map_click, {
      ck <- input$start_map_click
      if (valid_ll(ck$lat, ck$lng)) {
        rv$pin <- c(ck$lat, ck$lng)
        leafletProxy("start_map") %>% clearMarkers() %>%
          addMarkers(lng = ck$lng, lat = ck$lat, layerId = "pin", icon = PIN_ICON, options = markerOptions(draggable = TRUE))
      }
    })
    observeEvent(input$start_map_marker_dragend, {
      d <- input$start_map_marker_dragend
      if (valid_ll(d$lat, d$lng)) rv$pin <- c(d$lat, d$lng)
    })
  }
  observeEvent(input$pin_gps_pos, set_pin(input$pin_gps_pos$lat, input$pin_gps_pos$lon))   # 좌표는 저장하지 않음

  # 핀이 어디쯤인지 한 줄 ("속초해수욕장에서 300m")
  pin_label <- function(pin) {
    ref <- rbind(places[, c("name", "lat", "lon")], START_POINTS[, c("name", "lat", "lon")])
    d <- haversine_m(pin[1], pin[2], ref$lat, ref$lon)
    j <- which.min(d)
    if (d[j] > 30000) return(sprintf("속초에서 약 %dkm 떨어진 곳", as.integer(round(d[j] / 1000))))
    if (d[j] < 100) return(ref$name[j])
    sprintf("%s에서 %s", ref$name[j], if (d[j] >= 1000) sprintf("%.1fkm", d[j] / 1000) else sprintf("%dm", as.integer(round(d[j] / 10) * 10)))
  }
  output$pin_text <- renderUI(span(class = "sub", paste0("📍 ", pin_label(rv$pin), " · 지도를 눌러 변경")))

  # 코스 뽑기 --------------------------------------------------------------------
  # 여행 리스트: 가고 싶은 곳(pins)은 코스에 꼭 들어가요
  output$wish_ui <- renderUI({
    ids <- rv$pins
    if (length(ids) == 0) return(p(class = "sub mb-2", "📌 가고 싶은 곳을 고르면 코스에 꼭 들어가요."))
    rows <- pl()[pl()$id %in% ids, , drop = FALSE]
    div(class = "wish mb-2",
        h5(class = "sec mt-0", sprintf("📌 가고 싶은 곳 %d곳 (코스에 꼭 들어가요)", nrow(rows))),
        lapply(seq_len(nrow(rows)), function(i) {
          div(class = "wish-row", span(rows$name[i]),
              tags$button(type = "button", class = "btn btn-sm btn-outline-secondary",
                          onclick = sprintf("Shiny.setInputValue('wish_rm', '%s', {priority: 'event'})", rows$id[i]),
                          "✕"))
        }))
  })
  observeEvent(input$wish_add, {
    if (!nzchar(input$wish_add)) return()
    rv$pins <- union(rv$pins, input$wish_add)
    updateSelectInput(session, "wish_add", selected = "")
  })
  observeEvent(input$wish_rm, {
    rv$pins <- setdiff(rv$pins, input$wish_rm)
  })

  # 가고 싶은 곳 검색: 우리 목록(이름·분류·태그)에서 찾고, 카카오로도 찾아요
  wish_local <- reactiveVal(NULL)          # 우리 목록에서 찾은 곳 (data.frame)
  wish_found <- reactiveVal(empty_found()) # 카카오로 찾은 곳
  observeEvent(input$wish_go, {
    q <- tolower(trimws(input$wish_q))
    if (!nzchar(q)) return()
    p <- pl()
    hit <- grepl(q, tolower(p$name), fixed = TRUE) |
      grepl(q, tolower(p$category), fixed = TRUE) |
      grepl(q, tolower(ifelse(is.na(p$tags), "", p$tags)), fixed = TRUE)
    wish_local(utils::head(p[hit, , drop = FALSE], 8))
    wish_found(empty_found())
    if (kakao_search_on()) {
      res <- kakao_search(trimws(input$wish_q))
      if (!isTRUE(res$ok)) showNotification(res$message, type = "warning", duration = 8)
      else wish_found(res$places)
    }
  })
  output$wish_results <- renderUI({
    loc <- wish_local()
    kk <- wish_found()
    if (is.null(loc) && nrow(kk) == 0) return(NULL)
    local_rows <- if (!is.null(loc) && nrow(loc) > 0) lapply(seq_len(nrow(loc)), function(i) {
      div(class = "pick-row",
          div(tags$b(loc$name[i]), tags$br(), tags$small(class = "text-muted", loc$category[i])),
          tags$button(type = "button", class = "btn btn-outline-primary btn-sm flex-shrink-0",
                      onclick = send_js("wish_local", id = loc$id[i]), "📌 넣기"))
    })
    kakao_rows <- if (nrow(kk) > 0) lapply(seq_len(nrow(kk)), function(i) {
      div(class = "pick-row",
          div(tags$b(kk$name[i]), tags$br(), tags$small(class = "text-muted", kk$address[i])),
          tags$button(type = "button", class = "btn btn-outline-primary btn-sm flex-shrink-0",
                      onclick = send_js("wish_kakao", id = kk$id[i]), "📌 넣기"))
    })
    div(class = "mb-2",
        if (length(local_rows)) tagList(tags$small(class = "sub", "우리 목록"), local_rows),
        if (length(kakao_rows)) tagList(tags$small(class = "sub", "카카오 검색"), kakao_rows),
        if (is.null(loc) || nrow(loc) == 0) if (nrow(kk) == 0) p(class = "sub", "검색 결과가 없어요."))
  })
  observeEvent(input$wish_local, {
    id <- as.character(input$wish_local$id)
    if (!id %in% pl()$id) return()
    rv$pins <- union(rv$pins, id)
    showNotification("📌 가고 싶은 곳에 넣었어요. 코스를 다시 뽑으세요.", type = "message")
  })
  observeEvent(input$wish_kakao, {
    f <- wish_found()
    row <- f[f$id == as.character(input$wish_kakao$id), , drop = FALSE]
    if (nrow(row) != 1) return()
    if (!add_extra(as_course_place(row, cost = 0, hours = 1))) return()
    rv$pins <- union(rv$pins, row$id)
    showNotification(sprintf("📌 '%s' 추가. 코스를 다시 뽑으세요.", row$name), type = "message")
  })

  make_course <- function(ids, must) {
    if (identical(input$start, "pin")) {
      start <- rv$pin
    } else {
      sp <- START_POINTS[START_POINTS$name == input$start, ]
      if (nrow(sp) != 1) sp <- START_POINTS[1, ]
      start <- c(sp$lat, sp$lon)
    }
    span <- if (is.null(input$span)) "day" else input$span
    n_days <- if (span == "multi") suppressWarnings(as.integer(input$days)) else 1L
    if (is.na(n_days) || n_days < 1) {
      showNotification("여행 일수는 1 이상이어야 해요.", type = "warning")
      return(invisible(FALSE))
    }
    hrs <- if (is.null(input$hours)) 8 else input$hours
    max_hours <- if (span == "half") min(4, hrs) else hrs
    free_budget <- is.null(input$budget_free) || isTRUE(input$budget_free)
    bud <- suppressWarnings(as.numeric(input$budget))
    if (!free_budget && (is.na(bud) || bud <= 0)) {
      showNotification("예산을 1만원 이상으로 적거나 '예산 제한 없음'을 켜세요.", type = "warning")
      return(invisible(FALSE))
    }
    budget <- if (free_budget) Inf else bud * 10000
    rain <- isTRUE(input$rain)
    move <- if (is.null(input$move) || !input$move %in% c("mix", "taxi", "save")) "mix" else input$move
    access <- 0; access_name <- ""                      # 속초까지 가는 왕복 교통비 (코스 밖 비용)
    arow <- access_df[access_df$id == (if (is.null(input$origin)) "none" else input$origin), , drop = FALSE]
    if (nrow(arow) == 1 && !isFALSE(input$access_add)) {
      access <- access_round_trip(arow); access_name <- arow$origin
    }
    if (is.finite(budget) && budget - access < 10000) {
      showNotification(sprintf("왕복 교통비 %s가 예산을 거의 다 써요. 예산을 늘리거나 합산을 끄세요.",
                               fmt_about(access)), type = "warning", duration = 8)
      return(invisible(FALSE))
    }
    stay <- NULL                                        # 여러 날이면 숙소 한 곳을 정해 일정에 넣음
    want <- if (is.null(input$stay)) "auto" else input$stay
    if (n_days > 1 && want != "none" && nrow(rv$stays) > 0) {
      stay <- rv$stays[rv$stays$id == want, , drop = FALSE]
      if (nrow(stay) != 1) {
        pool <- pl()[pl()$id %in% ids, , drop = FALSE]
        stay <- pick_stay(rv$stays, pool, must, budget, n_days - 1, JITTER)
      }
    }

    ext <- tryCatch(nearby_pool(ids, pl()), error = function(e) NULL)   # 고른 곳 근처 맛집·카페
    base_pl <- if (is.null(ext)) pl() else rbind(pl(), ext)
    ids_all <- if (is.null(ext)) ids else c(ids, ext$id)
    co <- build_trip(base_pl, ids_all, intersect(must, ids), start, budget - access,
                     n_days, max_hours, 0, rain, CFG, jitter = JITTER, stay = stay, move = move)
    if (is.null(co)) {
      showNotification("조건에 맞는 코스가 없어요. 시간·예산을 늘리거나 우천을 꺼 보세요.",
                       type = "warning", duration = 8)
      return(invisible(FALSE))
    }
    n_used <- max(co$day)
    if (n_used < n_days) {
      showNotification(sprintf("장소가 %d일치뿐이라 %d일 코스로 줄였어요.", n_used, n_used),
                       type = "message", duration = 8)
    }
    if (transit_on()) {                                 # 버스 실제 경로로 이동시간·교통비 갱신
      r <- NULL
      withProgress(message = "버스 길 찾는 중...", value = 0.3, {
        r <- refresh_transit(co, start)
      })
      co <- r$course
      if (r$n_fail > 0) {
        showNotification(sprintf("%d개 구간은 버스 조회 실패로 어림값 사용. %s", r$n_fail,
                                 if (is.null(r$message)) "" else r$message), type = "warning", duration = 8)
      }
    }
    rv$course <- co
    rv$params <- list(start = start, budget = budget, lodging = 0,       # 숙박비는 코스의 숙소 행에 들어 있음
                      n_days = n_used, rain = rain, max_hours = max_hours,
                      access = access, access_name = access_name, move = move)
    rv$stamps <- empty_stamps()
    rv$photos <- list()
    rv$finished <- FALSE
    rv$saved <- FALSE
    rv$vsaved <- FALSE
    invisible(TRUE)
  }

  draw_course <- function() {
    chips <- input$mood
    txt <- input$mood_text
    tg <- theme_tags(chips, txt)
    added <- character(0)
    if (kakao_search_on() && length(tg) > 0) {          # 카카오 검색 결과도 후보에 (기분당 2곳)
      for (q in head(theme_queries(chips, txt), 3)) {
        r <- kakao_search(q, size = 5)
        if (!isTRUE(r$ok) || nrow(r$places) == 0) next
        for (i in seq_len(min(2, nrow(r$places)))) {
          row <- r$places[i, ]
          if (row$id %in% pl()$id || row$name %in% pl()$name || nrow(rv$extra) >= MAX_EXTRA) next
          new <- as_course_place(row, cost = 0, hours = 1)
          new$tags <- paste(tg, collapse = "|")
          rv$extra <- rbind(rv$extra, new)
          added <- c(added, new$id)
        }
      }
    }
    pins <- intersect(rv$pins, pl()$id)
    pool_ids <- if (length(input$sel) > 0) input$sel else pl()$id
    pool <- pl()[pl()$id %in% pool_ids, , drop = FALSE]
    if (length(tg) > 0) {
      picked <- theme_pick(pool, tg, max_n = 10)
      ids <- unique(c(as.character(picked), added, pins))
      must <- unique(c(theme_must(picked), pins))
      if (length(ids) == 0) {
        showNotification("조건에 맞는 장소가 없어요.", type = "warning")
        return(invisible(FALSE))
      }
    } else {
      ids <- unique(c(pool$id, pins))
      must <- pins
    }
    ok <- make_course(ids, must)
    if (isTRUE(ok)) {
      miss <- setdiff(pins, rv$course$id)
      if (length(miss) > 0) {
        showNotification(sprintf("📌 %s: 시간·거리·날씨 조건으로 제외됐어요.",
                                 paste(pl()$name[match(miss, pl()$id)], collapse = ", ")), type = "warning", duration = 8)
      }
      lab <- c(sub("^\\S+\\s", "", chips), if (!is.null(txt) && nzchar(trimws(txt))) trimws(txt))
      rv$label <- if (length(lab)) paste(lab, collapse = " + ") else "아무거나"
    }
    invisible(ok)
  }

  observeEvent(input$go, draw_course(), ignoreNULL = FALSE)   # 처음 열었을 때도 일단 하나 뽑아 줌

  # 날씨 (기상청 키가 있을 때만 버튼이 보임)
  rv_wx <- reactiveVal(NULL)
  observeEvent(input$wx, {
    r <- weather_today()
    if (!isTRUE(r$ok)) {
      rv_wx(r$message)
      showNotification(r$message, type = "warning", duration = 8)
      return()
    }
    rv_wx(r$msg)
    if (isTRUE(r$known)) update_switch("rain", value = isTRUE(r$rain), session = session)
  })
  output$wx_msg <- renderUI({
    m <- rv_wx()
    if (is.null(m)) return(NULL)
    p(class = "sub", m)
  })

  # 이동 구간 한 줄 ("걸어서 8분쯤" / "택시로 7분쯤 · 약 5천원" / "버스 15분 · 1,530원")
  leg_text <- function(co, i) {
    mode <- if (is.null(co$leg_mode)) "bus" else co$leg_mode[i]
    mins <- co$travel_h[i] * 60
    if (mode == "walk") return(sprintf("걸어서 %s", fmt_min(mins)))
    if (mode == "taxi") return(sprintf("택시로 %s · %s", fmt_min(mins), fmt_about(co$fare[i])))
    fare <- if (!is.na(co$fare[i]) && co$fare[i] > 0) paste0(" · ", fmt_won(co$fare[i])) else ""
    if (!is.na(co$real_min[i])) {
      how <- if (nzchar(co$transit_text[i])) co$transit_text[i] else "버스"
      return(sprintf("%s %d분%s", how, as.integer(round(co$real_min[i])), fare))
    }
    sprintf("대중교통 %s%s", fmt_min(mins), fare)
  }

  output$course_ui <- renderUI({
    co <- rv$course
    if (is.null(co) || is.null(rv$params)) return(NULL)
    s <- course_summary(co, rv$params$budget, rv$params$lodging, rv$params$n_days, CFG, extra = rv$params$access)
    over <- is.finite(rv$params$budget) && s$remain < 0
    head <- div(class = "sum",
                div(class = "sum-main", sprintf("%d곳 · %s · %s", s$n,
                                               fmt_duration(round(s$active_h * 2) / 2), fmt_about(s$spent))),
                div(class = "sum-sub", paste0(
                  "기분: ", rv$label, if (rv$params$rain) " · ☔ 실내 위주" else "",
                  if (rv$params$n_days > 1) sprintf(" · %d일", rv$params$n_days) else "",
                  if (rv$params$access > 0) sprintf(" · 🚌 왕복 %s", fmt_about(rv$params$access)) else "",
                  if (any(is_stay(co))) sprintf(" · 🛏 %d박 %s", sum(is_stay(co)), fmt_about(sum(co$cost[is_stay(co)]))) else "",
                  if (is.finite(rv$params$budget)) sprintf(" · 예산 %s 남음", fmt_about(max(0, s$remain))) else "")),
                if (over) div(class = "sum-warn", sprintf("예산 %s 초과", fmt_about(-s$remain))))
    multi <- max(co$day) > 1
    lab <- stop_labels(co)
    stay_at <- is_stay(co)
    items <- lapply(seq_len(nrow(co)), function(i) {
      done <- co$id[i] %in% rv$stamps$place_id
      links <- map_link_urls(co$name[i], co$lat[i], co$lon[i])
      day_head <- if (multi && (i == 1 || co$day[i] != co$day[i - 1])) {
        div(class = "day-h", sprintf("%d일차%s", co$day[i], if (i > 1 && stay_at[i - 1]) " · 숙소에서 출발" else ""))
      }
      if (stay_at[i]) {                                  # 숙소 카드
        return(tagList(
          day_head,
          div(class = "leg", paste0("↓ ", leg_text(co, i)), if (nzchar(co$leg_alt[i])) span(class = "leg-alt", co$leg_alt[i])),
          div(class = paste("stop stay", if (done) "done"),
              div(class = "num", if (done) "✓" else "🛏"),
              div(class = "stop-body",
                  div(class = "stop-name", co$name[i]),
                  div(class = "stop-meta", sprintf("%s 체크인 · 1박 %s", fmt_loose(co$arrive[i]), fmt_about(co$cost[i]))),
                  if (nzchar(co$note[i])) div(class = "stop-note", co$note[i]),
                  if (nzchar(co$swap_note[i])) div(class = "stop-swap", paste0("🔁 ", co$swap_note[i])),
                  div(class = "stop-btns",
                      tags$a(href = links$kakao, target = "_blank", rel = "noopener", class = "btn btn-light btn-sm", "🗺 지도"),
                      tags$a(href = links$google, target = "_blank", rel = "noopener", class = "btn btn-light btn-sm", "🧭 길찾기"),
                      if (!done) tags$button(type = "button", class = "btn btn-outline-secondary btn-sm",
                                             onclick = send_js("stay_swap", i = i), "🔁 숙소 변경"))))))
      }
      tagList(
        day_head,
        div(class = "leg", paste0("↓ ", leg_text(co, i)), if (nzchar(co$leg_alt[i])) span(class = "leg-alt", co$leg_alt[i])),
        div(class = paste("stop", if (done) "done"),
            div(class = "num", style = sprintf("background:%s", DAY_COL[(co$day[i] - 1) %% length(DAY_COL) + 1]),
                if (done) "✓" else lab[i]),
            div(class = "stop-body",
                div(class = "stop-name", co$name[i]),
                div(class = "stop-meta", sprintf("%s · %s · %s", fmt_loose(co$arrive[i]),
                                                 fmt_duration(co$hours[i]), fmt_about(co$cost[i]))),
                if (nzchar(co$note[i])) div(class = "stop-note", co$note[i]),
                if (nzchar(co$swap_note[i])) div(class = "stop-swap", paste0("🔀 ", co$swap_note[i])),
                div(class = "stop-btns",
                    tags$a(href = links$kakao, target = "_blank", rel = "noopener", class = "btn btn-light btn-sm", "🗺 지도"),
                    tags$a(href = links$google, target = "_blank", rel = "noopener", class = "btn btn-light btn-sm", "🧭 길찾기"),
                    if (!done) tags$button(type = "button", class = "btn btn-outline-danger btn-sm",
                                           onclick = send_js("oops", i = i), "🔀 계획 변경"))))
      )
    })
    tagList(head, div(class = "timeline", items))
  })

  output$basis <- renderUI({
    if (is.null(rv$course)) return(NULL)
    tags$details(
      class = "fold small",
      tags$summary("ⓘ 시간·비용 계산 기준"),
      p(class = "sub mb-1",
        sprintf("이동은 직선거리×%.1f를 도로거리로 보고, %.1fkm 안은 걸어서(시속 %.1fkm), 그 이상은 버스(대기 %d분 + 시속 %dkm, 1회 %s)로 어림했어요.",
                CFG$detour, CFG$walk_max_km, CFG$walk_kmh, CFG$bus_wait_min, CFG$speed_kmh, fmt_won(CFG$transit_fee)),
        if (transit_on()) sprintf(" 버스로 가는 구간은 %s 검색 결과(가장 빠른 길, 막차·배차는 반영 안 함)를 쓰고, 조회가 안 된 구간만 어림값이에요.", transit_label())),
      p(class = "sub mb-1", sprintf("택시는 속초 기본요금 %s(%dkm)에 %dm마다 %s을 더해 어림했어요(2024년 8월 기준). 시간요금·심야할증은 빼서 실제와 달라요.",
                                    fmt_won(CFG$taxi_base), CFG$taxi_base_km, CFG$taxi_unit_m, fmt_won(CFG$taxi_unit_won))),
      p(class = "sub mb-1", sprintf("장소 사이에 여유 %d분을 넣었어요. 입장료·식비는 샘플 값이라 실제와 달라요.",
                                    round(CFG$buffer_h * 60))),
      if (any(is_stay(rv$course))) p(class = "sub mb-0", "숙박비는 예약 사이트 기준 어림값 · 날짜·객실에 따라 다름 · 예약은 직접"))
  })

  # 지도에 그릴 데이터 (카카오맵/기본 지도가 같이 씀)
  plan_map_data <- reactive({
    co <- req(rv$course)
    df <- data.frame(label = stop_labels(co), name = co$name, lat = co$lat, lon = co$lon, day = co$day,
                     stringsAsFactors = FALSE)
    popup <- sprintf("<b>%s. %s</b><br>%s", df$label, htmltools::htmlEscape(co$name), fmt_loose(co$arrive))
    list(df = df, popup = popup, start = rv$params$start, skipped = NULL)
  })

  stamp_map_data <- reactive({
    co <- req(rv$course)
    done <- co$id %in% rv$stamps$place_id
    df <- data.frame(label = stop_labels(co), name = co$name, lat = co$lat, lon = co$lon, day = co$day,
                     col = ifelse(done, "#2f9e44", "#868e96"), stringsAsFactors = FALSE)
    list(df = df, popup = NULL, start = isolate(rv$params$start), skipped = NULL)
  })

  album_map_data <- reactive({
    req(rv$finished, rv$course, nrow(rv$stamps) > 0)
    st <- rv$stamps
    co <- rv$course
    m <- match(st$place_id, co$id)
    ok <- !is.na(m)
    st <- st[ok, , drop = FALSE]; m <- m[ok]
    req(nrow(st) > 0)
    df <- data.frame(label = seq_len(nrow(st)), name = st$name, lat = co$lat[m], lon = co$lon[m],
                     day = st$day, stringsAsFactors = FALSE)
    popup <- vapply(seq_len(nrow(st)), function(i) {
      imgs <- Filter(function(x) x$place_id == st$place_id[i], rv$photos)
      img_html <- if (length(imgs) > 0) {
        paste0(vapply(head(imgs, 3), function(x) {
          sprintf("<img src='%s' width='150' style='margin-top:6px;border-radius:6px'>", x$uri)
        }, character(1)), collapse = "")
      } else ""
      sprintf("<b>%d. %s</b><br>%s 도착%s", i, htmltools::htmlEscape(st$name[i]),
              format(st$time[i], "%H:%M"), img_html)
    }, character(1))
    skipped <- co[!co$id %in% st$place_id, c("name", "lat", "lon"), drop = FALSE]
    list(df = df, popup = popup, start = rv$params$start, skipped = skipped)
  })

  if (kakao_map_on()) {
    send_map <- function(id, d) {
      session$sendCustomMessage("kakao_route", list(
        id = id, data = kakao_payload(d$df, d$popup, d$start, d$skipped)))
    }
    observe(send_map("map_plan", plan_map_data()))
    observe(send_map("map_stamp", stamp_map_data()))
    observe(send_map("map_album", album_map_data()))
  } else {
    draw_leaflet <- function(d) route_map(d$df, d$popup, start = d$start, skipped = d$skipped)
    output$map_plan <- renderLeaflet(draw_leaflet(plan_map_data()))
    output$map_stamp <- renderLeaflet(draw_leaflet(stamp_map_data()))
    output$map_album <- renderLeaflet(draw_leaflet(album_map_data()))
  }

  # 계획이 틀어졌어요 -------------------------------------------------------------
  observeEvent(input$oops, {
    co <- req(rv$course)
    i <- suppressWarnings(as.integer(input$oops$i))
    if (is.na(i) || i < 1 || i > nrow(co) || is_stay(co)[i]) return()
    rv$oops <- list(i = i, reason = NULL, alts = NULL)
    showModal(modalDialog(title = co$name[i], uiOutput("oops_ui"), easyClose = TRUE,
                          footer = modalButton("닫기"), size = "m"))
  })

  observeEvent(input$oops_reason, {
    co <- req(rv$course); o <- req(rv$oops)
    r <- as.character(input$oops_reason$r)
    if (identical(r, "back")) { rv$oops$reason <- NULL; rv$oops$alts <- NULL; return() }
    if (!r %in% names(REASONS)) return()
    rv$oops$reason <- r
    rv$oops$alts <- plan_b(co, o$i, pl(), reason = r, n = 2)
  })

  output$oops_ui <- renderUI({
    co <- req(rv$course); o <- req(rv$oops)
    if (o$i > nrow(co)) return(NULL)
    goal <- purpose_text(main_purpose(co$tags[o$i]))
    skip_btn <- tags$button(type = "button", class = "btn btn-outline-secondary w-100 mt-2",
                            onclick = send_js("skip", i = o$i), "⏭ 건너뛰기")
    if (is.null(o$reason)) {
      return(tagList(
        p(class = "sub", sprintf("방문 목적: %s · 변경 사유를 고르세요", goal)),
        lapply(names(REASONS), function(r) {
          tags$button(type = "button", class = "btn btn-light w-100 text-start mb-2",
                      onclick = send_js("oops_reason", r = r), REASONS[[r]])
        }),
        skip_btn))
    }
    alts <- o$alts
    body <- if (is.null(alts) || nrow(alts) == 0) {
      p("조건에 맞는 대안이 없어요.")
    } else {
      lapply(seq_len(nrow(alts)), function(k) {
        a <- alts[k, ]
        div(class = "alt",
            div(class = "alt-name", a$name),
            div(class = "alt-why", a$why),
            div(class = "stop-meta", sprintf("%s · %s", fmt_duration(a$hours), fmt_about(a$cost))),
            tags$button(type = "button", class = "btn btn-primary btn-sm w-100 mt-2",
                        onclick = send_js("swap", i = o$i, id = a$id), "변경"))
      })
    }
    tagList(
      p(class = "sub", sprintf("%s → 추천 대안", REASONS[[o$reason]])),
      body,
      if (o$reason == "closed") p(class = "sub mt-2", "영업시간은 방문 전 확인하세요."),
      skip_btn,
      tags$button(type = "button", class = "btn btn-link w-100",
                  onclick = send_js("oops_reason", r = "back"), "← 사유 다시 선택"))
  })

  observeEvent(input$swap, {
    co <- req(rv$course)
    s <- input$swap
    i <- suppressWarnings(as.integer(s$i))
    new <- pl()[pl()$id == as.character(s$id), , drop = FALSE]
    if (nrow(new) != 1 || is.na(i) || i < 1 || i > nrow(co) || is_stay(co)[i]) return()
    if (new$id %in% co$id) return()
    if (co$id[i] %in% rv$stamps$place_id) {
      showNotification("도장을 찍은 곳은 바꿀 수 없어요.", type = "warning")
      return()
    }
    why <- ""
    if (!is.null(rv$oops) && !is.null(rv$oops$alts)) {
      hit <- rv$oops$alts[rv$oops$alts$id == new$id, , drop = FALSE]
      if (nrow(hit) == 1) why <- hit$why
    }
    old_name <- co$name[i]
    co <- swap_stop(co, i, new, rv$params$start, CFG)
    co$swap_note[i] <- sprintf("원래 %s%s", co$orig_name[i], if (nzchar(why)) paste0(" · ", sub(" · [^·]*$", "", why)) else "")
    if (transit_on()) co <- refresh_transit(co, rv$params$start)$course
    rv$course <- co
    rv$oops <- NULL
    removeModal()
    showNotification(sprintf("'%s' → '%s' 변경", old_name, new$name), type = "message")
  })

  observeEvent(input$skip, {
    co <- req(rv$course)
    i <- suppressWarnings(as.integer(input$skip$i))
    if (is.na(i) || i < 1 || i > nrow(co)) return()
    if (co$id[i] %in% rv$stamps$place_id) {
      showNotification("도장을 찍은 곳은 뺄 수 없어요.", type = "warning")
      return()
    }
    if (is_stay(co)[i]) return()
    new <- drop_stop(co, i, rv$params$start, CFG)
    if (is.null(new)) {
      showNotification("마지막 한 곳은 뺄 수 없어요.", type = "warning")
      return()
    }
    if (transit_on()) new <- refresh_transit(new, rv$params$start)$course
    rv$course <- new
    rv$oops <- NULL
    removeModal()
    showNotification(sprintf("'%s' 건너뜀", co$name[i]), type = "message")
  })

  # 숙소 바꾸기 -------------------------------------------------------------------
  observeEvent(input$stay_swap, {
    co <- req(rv$course)
    i <- suppressWarnings(as.integer(input$stay_swap$i))
    if (is.na(i) || i < 1 || i > nrow(co) || !is_stay(co)[i]) return()
    rv$stay_i <- i
    showModal(modalDialog(title = "🛏 숙소 변경", uiOutput("stay_ui"), easyClose = TRUE,
                          footer = modalButton("닫기"), size = "m"))
  })

  output$stay_ui <- renderUI({
    co <- req(rv$course); i <- req(rv$stay_i)
    if (i > nrow(co) || !is_stay(co)[i]) return(NULL)
    alts <- stay_alternatives(co, i, rv$stays, n = 4)
    if (nrow(alts) == 0) return(p("다른 숙소가 없어요."))
    from <- if (i > 1 && co$day[i - 1] == co$day[i]) co$name[i - 1] else co$name[i]
    tagList(
      p(class = "sub", sprintf("현재 %s · '%s'에서 가까운 순 · 전 일정 같은 숙소", co$name[i], from)),
      lapply(seq_len(nrow(alts)), function(k) {
        a <- alts[k, ]
        diff <- a$price - co$cost[i]
        div(class = "alt",
            div(class = "alt-name", a$name),
            div(class = "alt-why", sprintf("%s · %s", walk_text(a$dist_km),
                                           if (abs(diff) < 1000) "요금 비슷" else if (diff < 0) sprintf("1박 %s 저렴", fmt_about(-diff))
                                           else sprintf("1박 %s 비쌈", fmt_about(diff)))),
            div(class = "stop-meta", paste(c(a$type, if (nzchar(a$note)) a$note, sprintf("1박 %s", fmt_about(a$price))), collapse = " · ")),
            tags$button(type = "button", class = "btn btn-primary btn-sm w-100 mt-2",
                        onclick = send_js("stay_set", id = a$id), "변경"))
      }),
      p(class = "sub mt-2", "요금은 어림값 · 예약은 직접 확인"))
  })

  observeEvent(input$stay_set, {
    co <- req(rv$course)
    new <- rv$stays[rv$stays$id == as.character(input$stay_set$id), , drop = FALSE]
    st <- is_stay(co)
    if (nrow(new) != 1 || !any(st)) return()
    if (any(co$id[st] %in% rv$stamps$place_id)) {
      showNotification("숙소 도장을 찍은 뒤에는 바꿀 수 없어요.", type = "warning")
      return()
    }
    old_name <- co$name[which(st)[1]]
    co <- set_stay(co, new, rv$params$start, CFG)
    co$swap_note[is_stay(co)] <- sprintf("원래 %s", old_name)
    if (transit_on()) co <- refresh_transit(co, rv$params$start)$course
    rv$course <- co
    rv$stay_i <- NULL
    removeModal()
    updateSelectInput(session, "stay", selected = new$id)
    showNotification(sprintf("숙소 변경: %s", new$name), type = "message")
  })

  # 도장 -------------------------------------------------------------------------
  try_stamp <- function(lat, lon, acc = NA, method = "gps") {
    co <- rv$course
    if (is.null(co)) return(invisible())
    left <- co[!co$id %in% rv$stamps$place_id, , drop = FALSE]
    if (nrow(left) == 0) {
      showNotification("도장 완료! 앨범을 만들어 보세요. 🎉", type = "message")
      return(invisible())
    }
    if (!is.na(acc) && acc > 300) {
      showNotification(sprintf("위치 정확도 낮음(±%dm). 실외에서 다시 시도하세요.", round(acc)), type = "warning")
      return(invisible())
    }
    d <- haversine_m(lat, lon, left$lat, left$lon)
    j <- which.min(d)
    if (d[j] <= CFG$stamp_radius_m) {
      idx <- which(co$id == left$id[j])
      rv$stamps <- rbind(rv$stamps, data.frame(
        order = co$order[idx], place_id = co$id[idx], name = co$name[idx], day = co$day[idx],
        time = Sys.time(), method = method, changed = co$changed[idx],
        stringsAsFactors = FALSE))
      showNotification(if (is_stay(co)[idx]) sprintf("🛏 %s 체크인 도장 완료", co$name[idx])
                       else sprintf("✅ %s 도장 완료", co$name[idx]), type = "message")
    } else {
      far <- if (d[j] >= 1000) sprintf("%.1fkm", d[j] / 1000) else sprintf("%dm", as.integer(round(d[j])))
      showNotification(sprintf("가장 가까운 '%s'까지 %s (반경 %dm 안에서 가능)",
                               left$name[j], far, CFG$stamp_radius_m), type = "warning")
    }
  }

  observeEvent(input$gps, {
    if (!isTRUE(input$consent)) {
      showNotification("위치 확인 동의가 필요해요.", type = "warning")
      return()
    }
    g <- input$gps
    try_stamp(g$lat, g$lon, g$acc, "gps")   # 좌표는 판정에만 쓰고 저장하지 않음
  })
  observeEvent(input$gps_err, showNotification(input$gps_err, type = "warning"))

  output$fake_ui <- renderUI({
    co <- req(rv$course)
    ch <- c(setNames(co$id, paste0(stop_labels(co), ". ", co$name)), "속초 밖" = "far")
    selectInput("fake_place", "현위치 (연습용)", choices = ch)
  })

  observeEvent(input$stamp_test, {
    co <- req(rv$course)
    fp <- input$fake_place
    if (identical(fp, "far")) {
      lat <- FAR_POINT[1]; lon <- FAR_POINT[2]
    } else {
      r <- co[co$id == fp, , drop = FALSE]
      if (nrow(r) != 1) return()
      lat <- r$lat + 0.0002; lon <- r$lon + 0.0002   # 약 30m 떨어진 지점
    }
    try_stamp(lat, lon, NA, "test")
  })

  output$stamp_list <- renderUI({
    co <- req(rv$course)
    st <- rv$stamps
    items <- lapply(seq_len(nrow(co)), function(i) {
      hit <- st[st$place_id == co$id[i], , drop = FALSE]
      done <- nrow(hit) > 0
      div(class = paste("stamp-row", if (done) "done"),
          span(class = "stamp-mark", if (done) "✅" else "⬜"),
          span(class = "stamp-name", paste0(if (is_stay(co)[i]) "🛏 " else "", co$name[i])),
          span(class = "stamp-time", if (done) format(hit$time[1], "%H:%M") else ""))
    })
    div(class = "stamp-list mb-3",
        div(class = "sum-sub mb-1", sprintf("도장 %d / %d", sum(co$id %in% st$place_id), nrow(co))),
        items)
  })

  # 앨범 -------------------------------------------------------------------------
  finish_trip <- function() {
    if (is.null(rv$course) || nrow(rv$stamps) == 0) {
      showNotification("도장을 1개 이상 찍어야 앨범이 생겨요.", type = "warning")
      return(invisible())
    }
    rv$finished <- TRUE
    if (!isTRUE(rv$vsaved)) {                           # 도장 찍은 곳의 시군구를 도감에 채움
      n_reg <- save_trip_visits()
      rv$vsaved <- TRUE
      if (n_reg > 0) showNotification(sprintf("🗺 도감에 지역 %d곳을 채웠어요.", n_reg), type = "message", duration = 6)
    }
    if (store_on() && isTRUE(input$share_logs) && !rv$saved) {
      po <- places_only(rv$stamps, rv$course)             # 숙소 도장은 통계에 보내지 않음
      res <- store_save(log_rows(po$stamps, po$course))
      if (isTRUE(res$ok)) {
        rv$saved <- TRUE
        showNotification(sprintf("익명 통계에 도장 %d개 제공 완료", res$n), type = "message")
      } else {
        showNotification(res$message, type = "warning", duration = 8)
      }
    }
    nav_select("main_nav", "album")
  }
  observeEvent(input$finish, finish_trip())
  observeEvent(input$finish2, finish_trip())

  observe({
    st <- rv$stamps
    ch <- if (nrow(st) > 0) setNames(st$place_id, paste0(seq_len(nrow(st)), ". ", st$name)) else character()
    updateSelectInput(session, "photo_place", choices = ch)
  })

  output$album_title <- renderUI({
    req(rv$finished, rv$course, rv$params, nrow(rv$stamps) > 0)
    st <- rv$stamps
    co <- rv$course
    n <- nrow(st)
    n_p <- sum(!is_stay_id(st$place_id))                 # 숙소를 뺀 장소 도장 수
    tot <- sum(!is_stay(co))
    nm <- if (is.null(input$trip_name)) "" else trimws(input$trip_name)
    title <- if (nzchar(nm)) nm
    else if (n_p == tot && !any(st$changed)) "계획대로 흘러간 속초"
    else if (n_p == tot) "즉흥을 더해 완성한 속초"
    else sprintf("%d곳을 다녀온 속초", n_p)
    m <- match(st$place_id, co$id); m <- m[!is.na(m)]
    k <- length(m)
    dist_km <- if (k >= 2) sum(haversine_m(co$lat[m][-k], co$lon[m][-k], co$lat[m][-1], co$lon[m][-1])) / 1000 else 0
    mp <- m[!is_stay(co)[m]]
    nights <- min(sum(is_stay(co)), if (any(st$day > 1)) max(st$day) - 1 else 0)   # 도장을 안 찍어도 잔 밤은 셈
    nights <- max(nights, sum(is_stay(co)[m]))
    stay_cost <- if (any(is_stay(co))) co$cost[which(is_stay(co))[1]] * nights else 0
    cost <- sum(co$cost[mp]) + sum(co$fare[m]) + stay_cost + rv$params$access
    div(class = "text-center my-3",
        h2(class = "hero", paste0(title, " 🎉")),
        div(class = "sum-main", paste(c(sprintf("도장 %d개", n), if (k >= 2) sprintf("%.1fkm", dist_km),
                                        fmt_about(cost)), collapse = " · ")),
        div(class = "sum-sub", sprintf("%s%s", format(st$time[1], "%Y.%m.%d"),
                                       if (any(st$changed)) sprintf(" · 즉흥으로 바꾼 곳 %d", sum(st$changed)) else "")))
  })

  output$tbl_stamps <- renderTable({
    st <- rv$stamps
    req(nrow(st) > 0)
    out <- data.frame(seq_len(nrow(st)), st$name, format(st$time, "%m/%d %H:%M"),
                      ifelse(st$method == "gps", "GPS", "연습"), stringsAsFactors = FALSE)
    names(out) <- c("순서", "장소", "시각", "방식")
    out
  }, striped = TRUE, width = "100%")

  output$dl_csv <- downloadHandler(
    filename = function() paste0("travel_stamps_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) {
      st <- rv$stamps
      out <- data.frame(st$order, st$place_id, st$name, format(st$time, "%Y-%m-%d %H:%M:%S"),
                        ifelse(st$method == "gps", "GPS", "연습"),
                        ifelse(st$changed, "Y", "N"), stringsAsFactors = FALSE)
      names(out) <- c("계획순서", "장소ID", "장소", "도장시각", "방식", "계획변경")
      write_csv_bom(out, file)
    }
  )

  observeEvent(input$photo_add, {
    f <- input$photo_files
    pid <- input$photo_place
    if (is.null(f) || is.null(pid) || !nzchar(pid) || !pid %in% rv$stamps$place_id) {
      showNotification("장소와 사진을 선택하세요.", type = "warning")
      return()
    }
    added <- 0
    for (k in seq_len(nrow(f))) {
      if (length(rv$photos) >= MAX_PHOTOS) {
        showNotification(sprintf("사진은 최대 %d장이에요.", MAX_PHOTOS), type = "warning")
        break
      }
      if (f$size[k] > MAX_PHOTO_BYTES) {
        showNotification(sprintf("'%s': 3MB 초과로 제외", f$name[k]), type = "warning")
        next
      }
      if (!grepl("^image/(jpeg|png|webp|gif)$", f$type[k])) {
        showNotification(sprintf("'%s': 지원하지 않는 형식", f$name[k]), type = "warning")
        next
      }
      uri <- base64enc::dataURI(file = f$datapath[k], mime = f$type[k])
      rv$photos <- c(rv$photos, list(list(place_id = pid, uri = uri, name = f$name[k])))
      added <- added + 1
    }
    if (added > 0) showNotification(sprintf("사진 %d장 추가 📷", added), type = "message")
  })

  output$gallery <- renderUI({
    req(rv$finished)
    st <- rv$stamps
    if (length(rv$photos) == 0 || nrow(st) == 0) return(NULL)
    blocks <- lapply(seq_len(nrow(st)), function(i) {
      mine <- Filter(function(x) x$place_id == st$place_id[i], rv$photos)
      if (length(mine) == 0) return(NULL)
      div(class = "mb-3",
          div(class = "stop-name mb-1", sprintf("%d. %s", i, st$name[i])),
          div(class = "photo-grid", lapply(mine, function(x) tags$img(src = x$uri, alt = x$name))))
    })
    Filter(Negate(is.null), blocks)
  })

  # 도감 -------------------------------------------------------------------------
  # 여행 종료 때 도장 찍은 곳의 시군구를 계정 방문 기록에 저장
  save_trip_visits <- function() {
    if (is.null(rv$user) || is.null(rv$course) || nrow(rv$stamps) == 0) return(0)
    co <- rv$course
    m <- match(rv$stamps$place_id, co$id)
    codes <- vapply(m, function(j) {
      if (is.na(j)) NA_character_ else region_at(co$lat[j], co$lon[j], REGIONS)
    }, character(1))
    codes <- unique(codes[!is.na(codes)])
    if (length(codes) == 0) return(0)
    trip <- paste0("T", format(Sys.time(), "%Y%m%d%H%M"), new_id(4))
    rows <- data.frame(id = replicate(length(codes), new_id()), user_id = rv$user$id, sigungu = codes,
                       source = "stamp", trip = trip, place = "", created_at = now_text(),
                       stringsAsFactors = FALSE)
    if (is_guest()) {
      rv$dex_visits <- rbind(rv$dex_visits, rows)
    } else {
      r <- db_insert("pnp_visits", rows)
      if (!isTRUE(r$ok)) { showNotification(r$message, type = "warning"); return(0) }
      reload_visits()
    }
    length(codes)
  }

  dex_codes <- reactive(unique(c(rv$dex_visits$sigungu, rv$dex_photos$sigungu)))

  observe(session$sendCustomMessage("region_fill", list(codes = as.list(dex_codes()))))

  output$map_dex <- renderLeaflet({
    leaflet(options = leafletOptions(minZoom = 5, maxZoom = 10, attributionControl = FALSE)) %>%
      setView(lng = 127.9, lat = 36.2, zoom = 6)
  })
  outputOptions(output, "map_dex", suspendWhenHidden = FALSE)

  observeEvent(input$region_click, {
    code <- input$region_click$code
    if (!is.null(code) && code %in% REGIONS$meta$code) rv$dex_sel <- code
  })

  output$dex_progress <- renderUI({
    m <- REGIONS$meta
    got_codes <- intersect(dex_codes(), m$code)
    n <- length(got_codes); total <- nrow(m); pct <- round(100 * n / total)
    chips <- lapply(unique(m$sido), function(s) {
      inside <- m$code[m$sido == s]
      got <- sum(inside %in% got_codes)
      span(class = paste("dex-chip", if (got > 0) "on"), sprintf("%s %d/%d", sido_short(s), got, length(inside)))
    })
    tagList(
      div(class = "sum-main", sprintf("%d / %d 지역 채움 (%d%%)", n, total, pct)),
      div(class = "dex-bar", div(style = sprintf("width:%d%%", pct))),
      div(class = "dex-chips", chips))
  })

  output$dex_info <- renderUI({
    code <- rv$dex_sel
    if (is.null(code) || is.null(rv$user)) return(NULL)
    nm <- region_name(code, REGIONS)
    if (!nzchar(nm)) return(NULL)
    v <- rv$dex_visits[rv$dex_visits$sigungu == code, , drop = FALSE]
    n_stamp <- sum(v$source == "stamp"); n_manual <- sum(v$source == "manual")
    n_photo <- sum(rv$dex_photos$sigungu == code)
    bits <- c(if (n_stamp > 0) sprintf("도장 %d곳", n_stamp), if (n_manual > 0) "직접 표시",
              if (n_photo > 0) sprintf("사진 %d장", n_photo))
    div(class = "dex-info",
        div(class = "stop-name", nm),
        div(class = "stop-meta", if (length(bits)) paste(bits, collapse = " · ") else "아직 기록이 없어요"),
        div(class = "stop-btns",
            actionButton("dex_toggle", if (n_manual > 0) "↩ 직접 표시 지우기" else "✓ 다녀왔어요 표시",
                         class = "btn btn-sm btn-primary"),
            actionButton("dex_to_up", "📷 사진 올리기", class = "btn btn-sm btn-outline-primary")))
  })

  observeEvent(input$dex_toggle, {
    req(rv$user, rv$dex_sel)
    code <- rv$dex_sel
    if (is_guest()) {                                   # 손님: 화면에만 표시
      mem <- rv$dex_visits
      is_manual <- mem$sigungu == code & mem$source == "manual"
      rv$dex_visits <- if (any(is_manual)) mem[!is_manual, , drop = FALSE] else
        rbind(mem, data.frame(id = new_id(), user_id = "guest", sigungu = code, source = "manual",
                              trip = "", place = "", created_at = now_text(), stringsAsFactors = FALSE))
      return()
    }
    if (any(rv$dex_visits$sigungu == code & rv$dex_visits$source == "manual")) {
      db_delete("pnp_visits", list(user_id = rv$user$id, sigungu = code, source = "manual"))
    } else {
      r <- db_insert("pnp_visits", data.frame(id = new_id(), user_id = rv$user$id, sigungu = code,
                                              source = "manual", trip = "", place = "", created_at = now_text(),
                                              stringsAsFactors = FALSE))
      if (!isTRUE(r$ok)) showNotification(r$message, type = "warning")
    }
    reload_visits()
  })

  observeEvent(input$dex_to_up, {
    updateSelectInput(session, "dex_region", selected = rv$dex_sel)
    showNotification("아래 '사진으로 채우기'에서 사진을 고르세요.", type = "message")
  })

  observeEvent(input$dex_photo_go, {
    if (is_guest()) { showNotification("사진 올리기는 로그인 후에 쓸 수 있어요.", type = "warning"); return() }
    if (is.null(rv$user)) return()
    f <- input$dex_files; code <- input$dex_region
    if (is.null(f)) { showNotification("사진을 먼저 골라 주세요.", type = "warning"); return() }
    if (is.null(code) || !nzchar(code)) { showNotification("지역을 골라 주세요.", type = "warning"); return() }
    if (nrow(f) > 6) { showNotification("한 번에 최대 6장까지 올릴 수 있어요.", type = "warning"); return() }
    room <- MAX_DEX_PHOTOS - nrow(rv$dex_photos)
    if (room <= 0) { showNotification(sprintf("사진은 최대 %d장까지예요. 몇 장 지우고 올려 주세요.", MAX_DEX_PHOTOS), type = "warning"); return() }
    added <- 0
    withProgress(message = "사진 올리는 중...", value = 0, {
      for (k in seq_len(nrow(f))) {
        incProgress(1 / nrow(f))
        if (added >= room) break
        if (f$size[k] > DEX_PHOTO_BYTES) { showNotification(sprintf("'%s': 5MB 초과로 제외", f$name[k]), type = "warning"); next }
        if (!grepl("^image/(jpeg|png|webp|gif)$", f$type[k])) { showNotification(sprintf("'%s': 지원하지 않는 형식", f$name[k]), type = "warning"); next }
        ext <- switch(f$type[k], "image/jpeg" = "jpg", "image/png" = "png", "image/webp" = "webp", "gif")
        id <- new_id(16)
        path <- paste0(rv$user$id, "_", id, ".", ext)
        url <- photo_put(f$datapath[k], path, f$type[k])
        if (is.null(url)) { showNotification(sprintf("'%s': 사진을 올리지 못했어요.", f$name[k]), type = "warning"); next }
        r <- db_insert("pnp_photos", data.frame(id = id, user_id = rv$user$id, sigungu = code, path = path,
                                                url = url, name = substr(f$name[k], 1, 60), created_at = now_text(),
                                                stringsAsFactors = FALSE))
        if (!isTRUE(r$ok)) { photo_delete(path); showNotification(r$message, type = "warning"); next }
        added <- added + 1
      }
    })
    reload_photos()
    if (added > 0) showNotification(sprintf("📷 사진 %d장을 도감에 올렸어요.", added), type = "message")
  })

  observeEvent(input$dex_photo_del, {
    if (is.null(rv$user)) return()
    id <- as.character(input$dex_photo_del$id)
    hit <- rv$dex_photos[rv$dex_photos$id == id, , drop = FALSE]
    if (nrow(hit) != 1) return()
    db_delete("pnp_photos", list(id = id, user_id = rv$user$id))
    photo_delete(hit$path[1])
    reload_photos()
    showNotification("사진을 지웠어요.", type = "message")
  })

  output$dex_gallery <- renderUI({
    ph <- rv$dex_photos
    if (is.null(rv$user) || nrow(ph) == 0) return(p(class = "sub", "아직 올린 사진이 없어요."))
    tagList(lapply(unique(ph$sigungu), function(cd) {
      d <- ph[ph$sigungu == cd, , drop = FALSE]
      div(class = "mb-3",
          div(class = "stop-name mb-1", region_name(cd, REGIONS),
              span(class = "sub mb-0", sprintf(" · %d장", nrow(d)))),
          div(class = "photo-grid", lapply(seq_len(nrow(d)), function(i) {
            div(class = "ph", tags$img(src = d$url[i], alt = d$name[i], loading = "lazy"),
                tags$button(type = "button", class = "ph-del", title = "지우기",
                            onclick = send_js("dex_photo_del", id = d$id[i]), "×"))
          })))
    }))
  })

  # 축제 -------------------------------------------------------------------------
  fest_all <- reactive({
    scope <- if (is.null(input$fest_scope)) "here" else input$fest_scope
    key <- if (scope == "all") "all" else "gw"
    live <- rv$fest_live[[key]]
    f <- festivals_csv
    if (!is.null(live) && nrow(live) > 0) f <- rbind(live, f[!f$name %in% live$name, , drop = FALSE])
    festival_view(f, scope)
  })

  # 축제 탭을 열거나 범위를 바꾸면 (키가 있을 때) 관광공사 자료를 한 번 가져옴
  observe({
    req(identical(input$main_nav, "fest"), nzchar(tourapi_key()))
    scope <- if (is.null(input$fest_scope)) "here" else input$fest_scope
    key <- if (scope == "all") "all" else "gw"
    if (!is.null(isolate(rv$fest_live[[key]]))) return()
    r <- tour_festivals(area_code = if (key == "all") NULL else 32)
    if (isTRUE(r$ok)) {
      rv$fest_live[[key]] <- if (is.null(r$festivals)) festivals_csv[0, ] else r$festivals
      rv$fest_err <- NULL
    } else {
      rv$fest_live[[key]] <- festivals_csv[0, ]
      rv$fest_err <- r$message
    }
  })

  output$fest_ui <- renderUI({
    f <- fest_all()
    if (is.null(f) || nrow(f) == 0) return(p(class = "sub", "표시할 축제가 없어요. 범위를 넓혀 보세요."))
    cards <- lapply(seq_len(nrow(f)), function(i) {
      x <- f[i, ]
      can_add <- x$status != "past" && !is.na(x$lat) && !is.na(x$lon)
      fid <- festival_place(x)$id
      pinned <- fid %in% rv$pins
      div(class = paste("fest", x$status),
          div(class = "fest-top",
              span(class = paste("badge-st", x$status), festival_badge(x$status, x$dday)),
              span(class = "fest-area", x$area)),
          div(class = "stop-name", x$name),
          div(class = "stop-meta", sprintf("%s · %s", x$when, x$place)),
          if (nzchar(x$note)) div(class = "stop-note", x$note),
          div(class = "stop-btns",
              tags$a(href = paste0("https://map.kakao.com/link/search/", utils::URLencode(x$query, reserved = TRUE)),
                     target = "_blank", rel = "noopener", class = "btn btn-light btn-sm", "🗺 지도"),
              if (can_add) tags$button(type = "button",
                                       class = paste("btn btn-sm", if (pinned) "btn-primary" else "btn-outline-primary"),
                                       onclick = send_js("fest_add", k = i),
                                       if (pinned) "📌 코스에 넣음" else "＋ 코스에 넣기")),
          if (!x$live) div(class = "fest-src", paste0("출처: ", x$source)))
    })
    past <- f$status == "past"
    tagList(
      if (!any(!past)) p(class = "sub", "진행 중이거나 예정된 축제가 없어요."),
      cards[!past],
      if (any(past)) tags$details(class = "fold", tags$summary(sprintf("지난 축제 %d개", sum(past))),
                                  cards[past]),
      p(class = "sub mt-2",
        if (any(f$live)) "관광공사 자료 + 사전 확인 목록 · 일정은 바뀔 수 있어요."
        else "뉴스로 확인한 목록 · 방문 전 일정을 확인하세요."),
      if (!is.null(rv$fest_err)) p(class = "sub", paste0("(관광공사 자료 조회 실패: ", rv$fest_err, ")")))
  })

  observeEvent(input$fest_add, {
    f <- fest_all()
    k <- suppressWarnings(as.integer(input$fest_add$k))
    if (is.null(f) || is.na(k) || k < 1 || k > nrow(f)) return()
    x <- f[k, ]
    if (is.na(x$lat) || is.na(x$lon)) return()
    row <- festival_place(x)
    if (row$id %in% rv$pins) {                       # 한 번 더 누르면 빼기
      rv$pins <- setdiff(rv$pins, row$id)
      showNotification(sprintf("'%s' 코스에서 제외", x$name), type = "message")
      return()
    }
    if (!add_extra(row)) return()
    rv$pins <- union(rv$pins, row$id)
    nav_select("main_nav", "plan")
    draw_course()
    showNotification(sprintf("📌 '%s' 포함해 코스를 다시 뽑았어요.", x$name), type = "message")
  })

  # 통계 -------------------------------------------------------------------------
  load_real <- function() {
    res <- store_load()
    if (isTRUE(res$ok)) {
      rv$real <- res$logs
      if (nrow(res$logs) == 0) showNotification("모인 기록이 없어요.", type = "message")
    } else {
      showNotification(res$message, type = "warning", duration = 8)
      updateRadioButtons(session, "log_source", selected = "sample")
    }
  }
  observeEvent(input$log_source, if (identical(input$log_source, "real")) load_real())
  observeEvent(input$reload_logs, if (identical(input$log_source, "real")) load_real())

  use_real <- reactive(store_on() && identical(input$log_source, "real") && !is.null(rv$real) && nrow(rv$real) > 0)

  output$stats_intro <- renderUI({
    if (use_real()) {
      p(class = "sub", sprintf("실제로 모인 기록 (여행 %d건, 도장 %d개) · 건수가 적으면 변동이 커요.",
                               length(unique(rv$real$trip_id)), nrow(rv$real)))
    } else {
      p(class = "sub", "가상 샘플(여행 150건) · 실제 방문 기록 아님")
    }
  })

  logs_now <- reactive({
    po <- places_only(rv$stamps, rv$course)
    prep_logs(if (use_real()) rv$real else sample_logs, if (isTRUE(input$include_mine)) po$stamps, po$course)
  })

  output$plot_visits <- renderPlot({
    d <- visit_counts(logs_now(), pl())
    ggplot(d, aes(name, n, fill = type)) +
      geom_col() + coord_flip() +
      scale_fill_manual(values = c("원래 계획" = "#0c8599", "대안으로 선택" = "#adb5bd")) +
      labs(x = NULL, y = "도장 수", fill = NULL) + theme_trip()
  })

  output$plot_hours <- renderPlot({
    d <- hour_counts(logs_now())
    ggplot(d, aes(hour, n)) +
      geom_col(fill = "#0c8599") +
      scale_x_continuous(breaks = seq(9, 21, 2)) +
      labs(x = "시각 (시)", y = "도장 수") + theme_trip()
  })

  output$plot_complete <- renderPlot({
    d <- completion_by_stop(logs_now())
    ggplot(d, aes(stop_order, rate)) +
      geom_line(color = "#0c8599", linewidth = 1.1) +
      geom_point(color = "#0c8599", size = 3) +
      scale_x_continuous(breaks = d$stop_order) +
      scale_y_continuous(limits = c(0, 100)) +
      labs(x = "코스의 N번째 장소", y = "도장이 이어진 비율(%)") + theme_trip()
  })

  output$tbl_alt <- renderTable({
    alt_rate(logs_now(), pl())
  }, striped = TRUE, width = "100%")
}

shinyApp(ui, server)
