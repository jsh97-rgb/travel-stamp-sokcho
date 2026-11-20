FROM rocker/r-ver:4.4.1

ENV LANG=en_US.UTF-8 \
    LC_ALL=en_US.UTF-8 \
    TZ=Asia/Seoul

# leaflet이 sf를 요구해서 지리 라이브러리가 필요하고,
# 그래프(ggplot2)의 한글 표시를 위해 나눔 폰트를 설치합니다.
RUN apt-get update && apt-get install -y --no-install-recommends \
      fonts-nanum fontconfig \
      libgdal-dev libgeos-dev libproj-dev libudunits2-dev \
      libcurl4-openssl-dev libssl-dev libxml2-dev \
      libfreetype6-dev libpng-dev libjpeg-dev libtiff-dev \
      libharfbuzz-dev libfribidi-dev \
    && fc-cache -f \
    && rm -rf /var/lib/apt/lists/*

# 사용하는 패키지만 설치 (빌드 시간 단축)
RUN install2.r --error --skipinstalled \
      shiny bslib leaflet ggplot2 base64enc ragg httr jsonlite systemfonts htmltools digest

WORKDIR /app
COPY . /app

# Render가 PORT 환경변수로 포트를 알려줍니다. host는 반드시 0.0.0.0
ENV PORT=3838
EXPOSE 3838
CMD ["Rscript", "-e", "shiny::runApp('/app', host = '0.0.0.0', port = as.numeric(Sys.getenv('PORT', '3838')))"]
