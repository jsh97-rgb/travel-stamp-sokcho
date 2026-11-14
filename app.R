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
options(shiny.maxRequestSize = 12 * 1024^2)         # 사진 업로드 한도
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

# 키: kakao.env 파일(내 컴퓨터) 또는 환경 변수(Render)에서 읽음. 키가 없어도 앱은 동작해요.
if (file.exists("kakao.env")) readRenviron("kakao.env")

places <- load_places("data/places.csv")
festivals_csv <- load_festivals("data/festivals.csv")
stays_csv <- load_stays("data/stays.csv")
stay_choices <- function(df) {
  c("알아서 골라 줘 (가깝고 부담 적은 곳)" = "auto",
    setNames(df$id, sprintf("%s · %s · 1박 %s", df$name, df$type, fmt_about(df$price))),
    "숙소는 빼고 (이미 정했어요)" = "none")
}
sample_logs <- read.csv("data/sample_logs.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
choices_of <- function(df) setNames(df$id, df$name)
MAX_EXTRA <- 15          # 검색·축제로 추가할 수 있는 장소 수 (세션당)
MAX_PHOTOS <- 12
MAX_PHOTO_BYTES <- 3 * 1024^2
JITTER <- 0.3            # 뽑을 때마다 코스가 조금씩 달라지는 정도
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
    Shiny.setInputValue('gps_err', '먼저 위치 확인에 동의해 주세요.', {priority: 'event'});
    return;
  }
  if (!navigator.geolocation) {
    Shiny.setInputValue('gps_err', '이 브라우저는 위치 기능을 지원하지 않아요.', {priority: 'event'});
    return;
  }
  b.prop('disabled', true).text('위치 확인 중...');
  navigator.geolocation.getCurrentPosition(function(p) {
    b.prop('disabled', false).text('📍 도착! 도장 찍기');
    Shiny.setInputValue('gps', {lat: p.coords.latitude, lon: p.coords.longitude,
                                acc: p.coords.accuracy, t: Date.now()}, {priority: 'event'});
  }, function(e) {
    b.prop('disabled', false).text('📍 도착! 도장 찍기');
    var msg = (e.code === 1) ? '위치 권한이 거부되었어요. 브라우저 설정에서 허용해 주세요.'
                             : '위치를 가져오지 못했어요. 잠시 후 다시 시도해 주세요.';
    Shiny.setInputValue('gps_err', msg, {priority: 'event'});
  }, {enableHighAccuracy: true, timeout: 10000, maximumAge: 0});
});
)---"

# ---- 화면 조각 ----
more_ui <- accordion(
  id = "more", open = FALSE, class = "mb-3",
  accordion_panel(
    "⚙️ 더 정하고 싶다면 (안 해도 돼요)", value = "more",
    selectInput("start", "출발지", choices = START_POINTS$name),
    checkboxInput("budget_free", "예산 신경 안 쓰기", value = TRUE),
    conditionalPanel("!input.budget_free",
                     numericInput("budget", "총 예산 (만원)", value = 15, min = 1, step = 1)),
    if (kakao_search_on()) conditionalPanel(
      "input.span == 'multi'",
      textInput("stay_q", "🛏 숙소 직접 찾기", placeholder = "예: 속초 게스트하우스"),
      numericInput("stay_cost", "그 숙소 1박 요금 (만원)", value = 7, min = 0, step = 1),
      actionButton("stay_q_go", "숙소 찾기", class = "btn-outline-primary w-100 mb-2"),
      uiOutput("stay_results")),
    sliderInput("hours", "하루에 돌아다닐 시간", min = 3, max = 12, value = 8, step = 1, post = "시간"),
    input_switch("rain", "☔ 비 오는 날 (실내 위주)", value = FALSE),
    if (weather_on()) tagList(
      actionButton("wx", "🌦 오늘 날씨로 맞추기", class = "btn-outline-secondary w-100 mb-2"),
      uiOutput("wx_msg")),
    textInput("mood_text", "한 줄로 말해도 돼요", placeholder = "예: 바다 보면서 쉬고 싶다"),
    selectizeInput("sel", "이 중에서만 고르기 (비우면 전체에서)", choices = choices_of(places),
                   multiple = TRUE, options = list(plugins = list("remove_button"), placeholder = "전체")),
    if (kakao_search_on()) tagList(
      textInput("q", "🔎 가고 싶은 곳 직접 찾기", placeholder = "예: 속초 닭강정"),
      actionButton("q_go", "찾기", class = "btn-outline-primary w-100 mb-2"),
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
    tags$script(HTML(GPS_JS)),
    if (kakao_map_on()) tagList(
      tags$script(src = paste0("https://dapi.kakao.com/v2/maps/sdk.js?appkey=", kakao_js_key())),
      tags$script(src = "kakao_map.js")
    )
  ),

  # 코스 ---------------------------------------------------------------------
  nav_panel(
    title = tagList(span(class = "ico", "🎲"), span("코스")), value = "plan",
    div(class = "wrap",
      h2(class = "hero", "속초, 지금 뭐 하고 싶어요?"),
      p(class = "sub", "골라도 되고, 안 골라도 돼요."),
      div(class = "chips", checkboxGroupInput("mood", NULL, choices = THEMES$label, inline = TRUE)),
      div(class = "chips seg", radioButtons("span", NULL, inline = TRUE, selected = "day",
                                            choices = c("반나절" = "half", "하루" = "day", "여러 날" = "multi"))),
      conditionalPanel("input.span == 'multi'",
                       numericInput("days", "며칠? (제한 없음)", value = 2, min = 1, step = 1),
                       selectInput("stay", "🛏 어디서 잘까요?", choices = stay_choices(stays_csv), selected = "auto")),
      actionButton("go", "🎲 코스 뽑기", class = "btn-primary btn-lg w-100 mb-2"),
      p(class = "sub mb-3", "마음에 안 들면 또 누르세요. 누를 때마다 달라져요."),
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
      h2(class = "hero", "도착하면 도장 꾹"),
      p(class = "sub", "순서는 상관없어요. 간 곳부터 찍으면 돼요."),
      input_switch("test_mode", "🧪 연습 모드 (속초에 없을 때)", value = TRUE),
      conditionalPanel(
        "!input.test_mode",
        checkboxInput("consent", "위치 확인에 동의해요 (찍는 순간만 확인, 좌표는 저장 안 해요)", FALSE),
        tags$button(id = "gps_btn", type = "button", class = "btn btn-primary btn-lg w-100 mb-3",
                    "📍 도착! 도장 찍기")
      ),
      conditionalPanel(
        "input.test_mode",
        uiOutput("fake_ui"),
        actionButton("stamp_test", "🧪 연습 도장 찍기", class = "btn-warning btn-lg w-100 mb-3")
      ),
      uiOutput("stamp_list"),
      if (store_on()) checkboxInput("share_logs", "익명 통계에 보태기 (장소·시간대만 보내요)", FALSE),
      actionButton("finish", "🏁 여행 끝! 앨범 만들기", class = "btn-success btn-lg w-100 mb-3"),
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
        p(class = "sub", "도장을 하나라도 찍고 여행을 끝내면 만들어져요."),
        actionButton("finish2", "지금까지 기록으로 만들기", class = "btn-primary w-100")
      ),
      conditionalPanel(
        "output.finished",
        uiOutput("album_title"),
        textInput("trip_name", NULL, placeholder = "여행 이름 붙이기 (안 써도 돼요)", width = "100%"),
        div(class = "map-card", map_out("map_album", 340)),
        tags$details(
          class = "fold", tags$summary("📷 사진 붙이기"),
          selectInput("photo_place", "어디서 찍었나요?", choices = NULL),
          fileInput("photo_files", NULL, multiple = TRUE, accept = "image/*",
                    buttonLabel = "사진 고르기", placeholder = "장당 3MB, 최대 12장"),
          actionButton("photo_add", "앨범에 붙이기", class = "btn-primary w-100"),
          p(class = "sub mt-2", "사진은 지금 접속 중에만 보여요. 서버에 남기지 않아요.")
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
  nav_panel(
    title = tagList(span(class = "ico", "🎪"), span("축제")), value = "fest",
    div(class = "wrap",
      h2(class = "hero", "동네 축제, 겸사겸사"),
      p(class = "sub", "축제 한 번 들르면 지역 가게에도 힘이 돼요."),
      div(class = "chips seg", radioButtons("fest_scope", NULL, inline = TRUE, selected = "here",
                                            choices = c("속초" = "here", "근처까지" = "near", "전국" = "all"))),
      uiOutput("fest_ui")
    )
  ),

  # 통계 ---------------------------------------------------------------------
  nav_panel(
    title = tagList(span(class = "ico", "📊"), span("통계")), value = "stats",
    div(class = "wrap",
      h2(class = "hero", "도장이 모이면"),
      uiOutput("stats_intro"),
      if (store_on()) tagList(
        div(class = "chips seg", radioButtons("log_source", NULL, inline = TRUE,
                                              choices = c("샘플(가상)" = "sample", "실제 기록" = "real"))),
        actionButton("reload_logs", "🔄 새로 불러오기", class = "btn-outline-secondary btn-sm mb-2")),
      checkboxInput("include_mine", "내 이번 여행도 넣어 보기", FALSE),
      h5(class = "sec", "어디에 많이 갔을까"),
      plotOutput("plot_visits", height = 340),
      h5(class = "sec", "몇 시에 많이 찍었을까"),
      plotOutput("plot_hours", height = 260),
      h5(class = "sec", "어디서 그만뒀을까"),
      plotOutput("plot_complete", height = 260),
      tags$details(class = "fold", tags$summary("즉흥으로 바꿔 간 곳"),
                   div(class = "table-wrap", tableOutput("tbl_alt")))
    )
  )
)

server <- function(input, output, session) {
  rv <- reactiveValues(course = NULL, params = NULL, stamps = empty_stamps(),
                       photos = list(), finished = FALSE, saved = FALSE, real = NULL,
                       extra = places[0, ], found = empty_found(), pins = character(0),
                       label = NULL, oops = NULL, fest_live = list(), fest_err = NULL,
                       stays = stays_csv, stay_found = empty_found(), stay_i = NULL)

  # 기본 장소 + 검색·축제로 추가한 장소 (이 접속 안에서만 유지)
  pl <- reactive(rbind(places, rv$extra))

  output$finished <- reactive(isTRUE(rv$finished))
  outputOptions(output, "finished", suspendWhenHidden = FALSE)
  output$has_course <- reactive(!is.null(rv$course))
  outputOptions(output, "has_course", suspendWhenHidden = FALSE)

  add_extra <- function(row) {
    if (row$id %in% pl()$id) return(TRUE)
    if (nrow(rv$extra) >= MAX_EXTRA) {
      showNotification(sprintf("직접 넣을 수 있는 곳은 %d곳까지예요.", MAX_EXTRA), type = "warning")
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
    if (nrow(res$places) == 0) showNotification("못 찾았어요. 다른 말로 찾아볼까요?", type = "message")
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
    showNotification(sprintf("📌 '%s' 꼭 넣을게요. 다시 뽑아 보세요.", row$name), type = "message")
  })

  # 숙소 직접 찾기 (카카오, 숙박 업소만) ------------------------------------------
  observeEvent(input$stay_q_go, {
    res <- kakao_search(input$stay_q, group = "AD5")
    if (!isTRUE(res$ok)) {
      showNotification(res$message, type = "warning", duration = 8)
      return()
    }
    rv$stay_found <- res$places
    if (nrow(res$places) == 0) showNotification("숙소를 못 찾았어요. 다른 말로 찾아볼까요?", type = "message")
  })

  output$stay_results <- renderUI({
    f <- rv$stay_found
    if (nrow(f) == 0) return(NULL)
    rows <- lapply(seq_len(nrow(f)), function(i) {
      div(class = "pick-row",
          div(tags$b(f$name[i]), tags$br(), tags$small(class = "text-muted", f$address[i])),
          tags$button(type = "button", class = "btn btn-outline-primary btn-sm flex-shrink-0",
                      onclick = send_js("stay_add", id = f$id[i]), "🛏 여기서 잘래요"))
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
    showNotification(sprintf("🛏 숙소를 '%s'(으)로 정했어요. 코스를 뽑아 보세요.", new$name), type = "message")
  })

  # 코스 뽑기 --------------------------------------------------------------------
  make_course <- function(ids, must) {
    sp <- START_POINTS[START_POINTS$name == input$start, ]
    if (nrow(sp) != 1) sp <- START_POINTS[1, ]
    start <- c(sp$lat, sp$lon)
    span <- if (is.null(input$span)) "day" else input$span
    n_days <- if (span == "multi") suppressWarnings(as.integer(input$days)) else 1L
    if (is.na(n_days) || n_days < 1) {
      showNotification("며칠인지 1 이상의 숫자로 적어 주세요.", type = "warning")
      return(invisible(FALSE))
    }
    hrs <- if (is.null(input$hours)) 8 else input$hours
    max_hours <- if (span == "half") min(4, hrs) else hrs
    free_budget <- is.null(input$budget_free) || isTRUE(input$budget_free)
    bud <- suppressWarnings(as.numeric(input$budget))
    if (!free_budget && (is.na(bud) || bud <= 0)) {
      showNotification("예산을 1만원 이상으로 적거나 '예산 신경 안 쓰기'를 켜 주세요.", type = "warning")
      return(invisible(FALSE))
    }
    budget <- if (free_budget) Inf else bud * 10000
    rain <- isTRUE(input$rain)
    stay <- NULL                                        # 여러 날이면 숙소 한 곳을 정해 일정에 넣음
    want <- if (is.null(input$stay)) "auto" else input$stay
    if (n_days > 1 && want != "none" && nrow(rv$stays) > 0) {
      stay <- rv$stays[rv$stays$id == want, , drop = FALSE]
      if (nrow(stay) != 1) {
        pool <- pl()[pl()$id %in% ids, , drop = FALSE]
        stay <- pick_stay(rv$stays, pool, must, budget, n_days - 1, JITTER)
      }
    }

    co <- build_trip(pl(), ids, intersect(must, ids), start, budget,
                     n_days, max_hours, 0, rain, CFG, jitter = JITTER, stay = stay)
    if (is.null(co)) {
      showNotification("지금 조건으로는 갈 곳이 없어요. 시간이나 예산을 늘리거나, 비 오는 날을 꺼 보세요.",
                       type = "warning", duration = 8)
      return(invisible(FALSE))
    }
    n_used <- max(co$day)
    if (n_used < n_days) {
      showNotification(sprintf("갈 곳이 %d일치뿐이라 %d일 코스로 만들었어요.", n_used, n_used),
                       type = "message", duration = 8)
    }
    if (transit_on()) {                                 # 버스 실제 경로로 이동시간·교통비 갱신
      r <- NULL
      withProgress(message = "버스 길 찾는 중...", value = 0.3, {
        r <- refresh_transit(co, start)
      })
      co <- r$course
      if (r$n_fail > 0) {
        showNotification(sprintf("%d개 구간은 버스 조회가 안 돼서 어림값을 썼어요. %s", r$n_fail,
                                 if (is.null(r$message)) "" else r$message), type = "warning", duration = 8)
      }
    }
    rv$course <- co
    rv$params <- list(start = start, budget = budget, lodging = 0,       # 숙박비는 코스의 숙소 행에 들어 있음
                      n_days = n_used, rain = rain, max_hours = max_hours)
    rv$stamps <- empty_stamps()
    rv$photos <- list()
    rv$finished <- FALSE
    rv$saved <- FALSE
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
        showNotification("그 기분에 맞는 곳을 못 찾았어요. 다른 걸 골라 볼까요?", type = "warning")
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
        showNotification(sprintf("📌 %s은(는) 시간·거리·날씨 조건 때문에 이번엔 못 넣었어요.",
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

  # 이동 구간 한 줄 ("↓ 걸어서 8분" / "↓ 버스 15분")
  leg_text <- function(co, i) {
    if (!is.na(co$real_min[i])) {
      how <- if (nzchar(co$transit_text[i])) co$transit_text[i] else "이동"
      return(sprintf("%s %d분", how, as.integer(round(co$real_min[i]))))
    }
    km <- co$travel_km[i]
    if (km <= 1.2) sprintf("걸어서 %d분쯤", max(1L, as.integer(ceiling(km / 4.5 * 60))))
    else sprintf("이동 %d분쯤", as.integer(max(5, round(co$travel_h[i] * 60 / 5) * 5)))
  }

  output$course_ui <- renderUI({
    co <- rv$course
    if (is.null(co) || is.null(rv$params)) return(NULL)
    s <- course_summary(co, rv$params$budget, rv$params$lodging, rv$params$n_days, CFG)
    over <- is.finite(rv$params$budget) && s$remain < 0
    head <- div(class = "sum",
                div(class = "sum-main", sprintf("%d곳 · %s · %s", s$n,
                                               fmt_duration(round(s$active_h * 2) / 2), fmt_about(s$spent))),
                div(class = "sum-sub", paste0(
                  "기분: ", rv$label, if (rv$params$rain) " · ☔ 실내 위주" else "",
                  if (rv$params$n_days > 1) sprintf(" · %d일", rv$params$n_days) else "",
                  if (any(is_stay(co))) sprintf(" · 🛏 %d박 %s", sum(is_stay(co)), fmt_about(sum(co$cost[is_stay(co)]))) else "",
                  if (is.finite(rv$params$budget)) sprintf(" · 예산 %s 남음", fmt_about(max(0, s$remain))) else "")),
                if (over) div(class = "sum-warn", sprintf("예산을 %s 넘었어요.", fmt_about(-s$remain))))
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
          div(class = "leg", paste0("↓ ", leg_text(co, i))),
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
                                             onclick = send_js("stay_swap", i = i), "🔁 숙소 바꾸기"))))))
      }
      tagList(
        day_head,
        div(class = "leg", paste0("↓ ", leg_text(co, i))),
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
                                           onclick = send_js("oops", i = i), "🔀 틀어졌어요"))))
      )
    })
    tagList(head, div(class = "timeline", items))
  })

  output$basis <- renderUI({
    if (is.null(rv$course)) return(NULL)
    tags$details(
      class = "fold small",
      tags$summary("ⓘ 시간·비용은 이렇게 어림했어요"),
      p(class = "sub mb-1",
        if (transit_on()) sprintf("이동은 %s 버스 검색 결과(가장 빠른 길, 막차·배차는 반영 안 함)이고, 조회가 안 된 구간만 어림값이에요.", transit_label())
        else sprintf("이동은 직선거리×%.1f, 평균 %dkm/h, 교통비 1회 %s으로 어림했어요.", CFG$detour, CFG$speed_kmh, fmt_won(CFG$transit_fee))),
      p(class = "sub mb-1", sprintf("장소 사이에 여유 %d분을 넣었어요. 입장료·식비는 샘플 값이라 실제와 달라요.",
                                    round(CFG$buffer_h * 60))),
      if (any(is_stay(rv$course))) p(class = "sub mb-0", "숙박비는 예약 사이트에서 본 어림값이에요. 날짜·객실에 따라 크게 달라지고, 빈 방이 있는지는 알 수 없으니 예약은 직접 해 주세요."))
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
                            onclick = send_js("skip", i = o$i), "⏭ 그냥 건너뛰기")
    if (is.null(o$reason)) {
      return(tagList(
        p(class = "sub", sprintf("여기 가려던 이유는 '%s'였어요. 무슨 일이에요?", goal)),
        lapply(names(REASONS), function(r) {
          tags$button(type = "button", class = "btn btn-light w-100 text-start mb-2",
                      onclick = send_js("oops_reason", r = r), REASONS[[r]])
        }),
        skip_btn))
    }
    alts <- o$alts
    body <- if (is.null(alts) || nrow(alts) == 0) {
      p("이 조건에 맞는 다른 곳이 없어요. 건너뛰어도 괜찮아요.")
    } else {
      lapply(seq_len(nrow(alts)), function(k) {
        a <- alts[k, ]
        div(class = "alt",
            div(class = "alt-name", a$name),
            div(class = "alt-why", a$why),
            div(class = "stop-meta", sprintf("%s · %s", fmt_duration(a$hours), fmt_about(a$cost))),
            tags$button(type = "button", class = "btn btn-primary btn-sm w-100 mt-2",
                        onclick = send_js("swap", i = o$i, id = a$id), "여기로 바꾸기"))
      })
    }
    tagList(
      p(class = "sub", sprintf("%s → 이렇게 해 보면 어때요?", REASONS[[o$reason]])),
      body,
      if (o$reason == "closed") p(class = "sub mt-2", "여는 시간은 가기 전에 한 번 확인해 주세요."),
      skip_btn,
      tags$button(type = "button", class = "btn btn-link w-100",
                  onclick = send_js("oops_reason", r = "back"), "← 다른 이유 고르기"))
  })

  observeEvent(input$swap, {
    co <- req(rv$course)
    s <- input$swap
    i <- suppressWarnings(as.integer(s$i))
    new <- pl()[pl()$id == as.character(s$id), , drop = FALSE]
    if (nrow(new) != 1 || is.na(i) || i < 1 || i > nrow(co) || is_stay(co)[i]) return()
    if (new$id %in% co$id) return()
    if (co$id[i] %in% rv$stamps$place_id) {
      showNotification("이미 도장을 찍은 곳은 못 바꿔요.", type = "warning")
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
    showNotification(sprintf("'%s' 대신 '%s'(으)로 바꿨어요.", old_name, new$name), type = "message")
  })

  observeEvent(input$skip, {
    co <- req(rv$course)
    i <- suppressWarnings(as.integer(input$skip$i))
    if (is.na(i) || i < 1 || i > nrow(co)) return()
    if (co$id[i] %in% rv$stamps$place_id) {
      showNotification("이미 도장을 찍은 곳이에요.", type = "warning")
      return()
    }
    if (is_stay(co)[i]) return()
    new <- drop_stop(co, i, rv$params$start, CFG)
    if (is.null(new)) {
      showNotification("마지막 한 곳이라 뺄 수 없어요. 코스를 다시 뽑아 보세요.", type = "warning")
      return()
    }
    if (transit_on()) new <- refresh_transit(new, rv$params$start)$course
    rv$course <- new
    rv$oops <- NULL
    removeModal()
    showNotification(sprintf("'%s'은(는) 건너뛸게요. 괜찮아요!", co$name[i]), type = "message")
  })

  # 숙소 바꾸기 -------------------------------------------------------------------
  observeEvent(input$stay_swap, {
    co <- req(rv$course)
    i <- suppressWarnings(as.integer(input$stay_swap$i))
    if (is.na(i) || i < 1 || i > nrow(co) || !is_stay(co)[i]) return()
    rv$stay_i <- i
    showModal(modalDialog(title = "🛏 숙소 바꾸기", uiOutput("stay_ui"), easyClose = TRUE,
                          footer = modalButton("닫기"), size = "m"))
  })

  output$stay_ui <- renderUI({
    co <- req(rv$course); i <- req(rv$stay_i)
    if (i > nrow(co) || !is_stay(co)[i]) return(NULL)
    alts <- stay_alternatives(co, i, rv$stays, n = 4)
    if (nrow(alts) == 0) return(p("바꿀 수 있는 다른 숙소가 없어요."))
    from <- if (i > 1 && co$day[i - 1] == co$day[i]) co$name[i - 1] else co$name[i]
    tagList(
      p(class = "sub", sprintf("지금은 '%s'. '%s'에서 가까운 순서예요. 며칠 묵어도 같은 숙소로 잡아요.", co$name[i], from)),
      lapply(seq_len(nrow(alts)), function(k) {
        a <- alts[k, ]
        diff <- a$price - co$cost[i]
        div(class = "alt",
            div(class = "alt-name", a$name),
            div(class = "alt-why", sprintf("%s · %s", walk_text(a$dist_km),
                                           if (abs(diff) < 1000) "요금 비슷" else if (diff < 0) sprintf("1박 %s 덜 들어요", fmt_about(-diff))
                                           else sprintf("1박 %s 더 들어요", fmt_about(diff)))),
            div(class = "stop-meta", paste(c(a$type, if (nzchar(a$note)) a$note, sprintf("1박 %s", fmt_about(a$price))), collapse = " · ")),
            tags$button(type = "button", class = "btn btn-primary btn-sm w-100 mt-2",
                        onclick = send_js("stay_set", id = a$id), "여기로 바꾸기"))
      }),
      p(class = "sub mt-2", "요금은 어림값이고 빈 방은 알 수 없어요. 예약은 직접 확인해 주세요."))
  })

  observeEvent(input$stay_set, {
    co <- req(rv$course)
    new <- rv$stays[rv$stays$id == as.character(input$stay_set$id), , drop = FALSE]
    st <- is_stay(co)
    if (nrow(new) != 1 || !any(st)) return()
    if (any(co$id[st] %in% rv$stamps$place_id)) {
      showNotification("이미 숙소 도장을 찍어서 못 바꿔요.", type = "warning")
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
    showNotification(sprintf("숙소를 '%s'(으)로 바꿨어요.", new$name), type = "message")
  })

  # 도장 -------------------------------------------------------------------------
  try_stamp <- function(lat, lon, acc = NA, method = "gps") {
    co <- rv$course
    if (is.null(co)) return(invisible())
    left <- co[!co$id %in% rv$stamps$place_id, , drop = FALSE]
    if (nrow(left) == 0) {
      showNotification("도장을 다 모았어요! 이제 앨범을 만들어 보세요. 🎉", type = "message")
      return(invisible())
    }
    if (!is.na(acc) && acc > 300) {
      showNotification(sprintf("위치가 흐릿해요(±%dm). 밖이나 창가에서 다시 해 보세요.", round(acc)), type = "warning")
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
      showNotification(if (is_stay(co)[idx]) sprintf("🛏 %s 도착! 오늘은 푹 쉬어요.", co$name[idx])
                       else sprintf("✅ %s 도장 꾹!", co$name[idx]), type = "message")
    } else {
      far <- if (d[j] >= 1000) sprintf("%.1fkm", d[j] / 1000) else sprintf("%dm", as.integer(round(d[j])))
      showNotification(sprintf("아직 멀어요. 가장 가까운 '%s'까지 %s 남았어요. (%dm 안에서 찍혀요)",
                               left$name[j], far, CFG$stamp_radius_m), type = "warning")
    }
  }

  observeEvent(input$gps, {
    if (!isTRUE(input$consent)) {
      showNotification("먼저 위치 확인에 동의해 주세요.", type = "warning")
      return()
    }
    g <- input$gps
    try_stamp(g$lat, g$lon, g$acc, "gps")   # 좌표는 판정에만 쓰고 저장하지 않음
  })
  observeEvent(input$gps_err, showNotification(input$gps_err, type = "warning"))

  output$fake_ui <- renderUI({
    co <- req(rv$course)
    ch <- c(setNames(co$id, paste0(stop_labels(co), ". ", co$name, " 근처")), "속초 밖 (멀리)" = "far")
    selectInput("fake_place", "지금 여기 있다고 치고", choices = ch)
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
      showNotification("아직 도장이 없어요. 하나만 찍어도 앨범이 돼요.", type = "warning")
      return(invisible())
    }
    rv$finished <- TRUE
    if (store_on() && isTRUE(input$share_logs) && !rv$saved) {
      po <- places_only(rv$stamps, rv$course)             # 숙소 도장은 통계에 보내지 않음
      res <- store_save(log_rows(po$stamps, po$course))
      if (isTRUE(res$ok)) {
        rv$saved <- TRUE
        showNotification(sprintf("익명 통계에 도장 %d개를 보탰어요. 고마워요!", res$n), type = "message")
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
    cost <- sum(co$cost[mp]) + sum(co$fare[m]) + stay_cost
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
      showNotification("장소를 고르고 사진을 선택해 주세요.", type = "warning")
      return()
    }
    added <- 0
    for (k in seq_len(nrow(f))) {
      if (length(rv$photos) >= MAX_PHOTOS) {
        showNotification(sprintf("사진은 %d장까지 붙일 수 있어요.", MAX_PHOTOS), type = "warning")
        break
      }
      if (f$size[k] > MAX_PHOTO_BYTES) {
        showNotification(sprintf("'%s'은(는) 3MB가 넘어서 건너뛰었어요.", f$name[k]), type = "warning")
        next
      }
      if (!grepl("^image/(jpeg|png|webp|gif)$", f$type[k])) {
        showNotification(sprintf("'%s'은(는) 지원하지 않는 형식이에요.", f$name[k]), type = "warning")
        next
      }
      uri <- base64enc::dataURI(file = f$datapath[k], mime = f$type[k])
      rv$photos <- c(rv$photos, list(list(place_id = pid, uri = uri, name = f$name[k])))
      added <- added + 1
    }
    if (added > 0) showNotification(sprintf("사진 %d장을 붙였어요. 📷", added), type = "message")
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
    if (is.null(f) || nrow(f) == 0) return(p(class = "sub", "지금 보여 줄 축제가 없어요. 범위를 넓혀 볼까요?"))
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
      if (!any(!past)) p(class = "sub", "지금 열리거나 곧 열릴 축제는 없어요."),
      cards[!past],
      if (any(past)) tags$details(class = "fold", tags$summary(sprintf("지난 축제 %d개 (보통 해마다 열려요)", sum(past))),
                                  cards[past]),
      p(class = "sub mt-2",
        if (any(f$live)) "관광공사 자료와 미리 확인해 둔 목록을 함께 보여 줘요. 일정은 바뀔 수 있어요."
        else "뉴스로 확인해 둔 목록이에요. 일정은 바뀔 수 있으니 가기 전에 확인하세요."),
      if (!is.null(rv$fest_err)) p(class = "sub", paste0("(관광공사 자료를 못 불러왔어요: ", rv$fest_err, ")")))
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
      showNotification(sprintf("'%s'은(는) 코스에서 뺄게요.", x$name), type = "message")
      return()
    }
    if (!add_extra(row)) return()
    rv$pins <- union(rv$pins, row$id)
    nav_select("main_nav", "plan")
    draw_course()
    showNotification(sprintf("📌 '%s'을(를) 넣어서 코스를 다시 뽑았어요.", x$name), type = "message")
  })

  # 통계 -------------------------------------------------------------------------
  load_real <- function() {
    res <- store_load()
    if (isTRUE(res$ok)) {
      rv$real <- res$logs
      if (nrow(res$logs) == 0) showNotification("아직 모인 기록이 없어요.", type = "message")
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
      p(class = "sub", sprintf("실제로 모인 기록이에요 (여행 %d건, 도장 %d개). 적을 땐 그래프가 많이 흔들려요.",
                               length(unique(rv$real$trip_id)), nrow(rv$real)))
    } else {
      p(class = "sub", "아래는 가상으로 만든 샘플(여행 150건)이에요. 실제 방문 기록이 아니에요.")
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
