library(shiny)
library(shinydashboard)
library(quantmod)
library(dplyr)
library(ggplot2)
library(lubridate)
library(highcharter)
library(shinycssloaders)

# UI
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(title = "만스피를 향하여!"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("지수 비교", tabName = "graph", icon = icon("chart-line")),
      menuItem("3저 체크", tabName = "lowcheck", icon = icon("search-dollar")),
      menuItem("참고 자료", tabName = "research", icon = icon("file-pdf")),
      menuItem("만든이", tabName = "about", icon = icon("user"))
    )
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper { 
          background-color: #f4f6f9; 
        }
        
        .box { 
          border-radius: 8px; 
          box-shadow: 0 2px 8px rgba(0,0,0,0.1);
          margin-bottom: 20px;
          transition: transform 0.2s, box-shadow 0.2s;
        }
        
        .box:hover {
          transform: translateY(-2px);
          box-shadow: 0 4px 12px rgba(0,0,0,0.15);
        }
        
        .box-title {
          font-weight: 600;
          font-size: 16px;
        }
        
        a {
          transition: all 0.2s;
        }
        
        a:hover {
          text-decoration: underline !important;
          opacity: 0.8;
        }
        
        @media (max-width: 768px) {
          .main-header .logo {
            font-size: 16px;
          }
          .box {
            padding: 10px;
          }
          .content {
            padding: 10px;
          }
        }
        
        @media (min-width: 768px) and (max-width: 1024px) {
          .content {
            padding: 15px;
          }
        }
        
        @media (min-width: 1024px) {
          .content {
            padding: 20px;
          }
        }
        
        .btn {
          transition: all 0.3s;
        }
        
        .btn:hover {
          transform: scale(1.05);
        }
        
        .note-box {
          background-color: #fff3cd;
          border-left: 4px solid #ffc107;
          padding: 15px;
          margin-top: 15px;
          border-radius: 4px;
        }
      "))
    ),
    
    tabItems(
      # 지수 비교 탭
      tabItem(
        tabName = "graph",
        fluidRow(
          box(
            title = "3저 호황 vs. 현재 코스피 비교",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            withSpinner(
              highchartOutput("kospiPlot", height = "500px"),
              type = 4,
              color = "#3c8dbc"
            ),
            div(
              class = "note-box",
              icon("info-circle", style = "color: #856404; margin-right: 10px;"),
              strong("기준점:"),
              " 과거 데이터는 ",
              strong("1983년 6월 1일", style = "color: #F5B041;"),
              " 시작, 현재 데이터는 ",
              strong("2023년 1월 1일", style = "color: #2C3E50;"),
              " 시작으로 설정하여 두 시기의 시작점이 동일한 수준에서 비교됩니다. ",
              br(), br(),
              "KB증권의 리포트를 참고하여, 1983-1988년 3저 호황 시기의 코스피 추이를 2023년 이후 현재 코스피 추이와 비교한 그래프입니다.",
              br(),
              strong("노란색 선:", style = "color: #F5B041;"), " 1985-1990년 (현재 코스피 환산) / ",
              strong("검은색 선:", style = "color: #2C3E50;"), " 현재 코스피"
            )
          )
        )
      ),
      
      # 3저 체크 탭
      tabItem(
        tabName = "lowcheck",
        fluidRow(
          box(
            title = "3저(低) 지표 확인",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            radioButtons(
              "indicator",
              "지표 선택:",
              choices = list(
                "달러 인덱스" = "dollar",
                "미국 3개월 국채 금리" = "interest",
                "WTI 유가" = "oil"
              ),
              selected = "dollar",
              inline = TRUE
            ),
            withSpinner(
              highchartOutput("indicatorPlot", height = "500px"),
              type = 4,
              color = "#3c8dbc"
            )
          )
        )
      ),
      
      # 리서치 자료 탭
      tabItem(
        tabName = "research",
        fluidRow(
          box(
            title = "KB증권 리서치 자료 링크",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            h4("📄 PDF 문서:"),
            tags$ul(
              tags$li(
                tags$a(
                  "2025년 9월 발간 자료",
                  href = "https://rcv.kbsec.com/streamdocs/pdfview?id=B520190322125512762443&wInfo=S0Lspp3qtow=&url=aHR0cDovL3JkYXRhLmtic2VjLmNvbS9wZGZfZGF0YS8yMDI1MDkxNjA4MzcwMDI5MEsucGRm",
                  target = "_blank",
                  style = "font-size: 16px;"
                ),
                " - 2025년 9월 발간"
              ),
              tags$li(
                tags$a(
                  "2026년 1월 발간 자료",
                  href = "https://rcv.kbsec.com/streamdocs/pdfview?id=B520190322125512762443&wInfo=S0Lspp3qtow=&url=aHR0cDovL3JkYXRhLmtic2VjLmNvbS9wZGZfZGF0YS8yMDI2MDExMjE0MDU1MzM0N0sucGRm",
                  target = "_blank",
                  style = "font-size: 16px;"
                ),
                " - 2026년 1월 발간"
              )
            ),
            br(),
            p("링크를 클릭하면 새 탭에서 PDF 문서가 열립니다.", style = "color: #999;")
          )
        )
      ),
      
      # 만든이 탭
      tabItem(
        tabName = "about",
        fluidRow(
          box(
            title = "👤 만든이",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            div(
              style = "padding: 20px; font-size: 16px;",
              h3("이현열", style = "color: #3c8dbc; margin-bottom: 30px;"),
              
              div(
                style = "margin-bottom: 20px;",
                icon("youtube", style = "color: #FF0000; font-size: 20px;"),
                span(" ", style = "margin-right: 10px;"),
                strong("유튜브:"),
                " ",
                tags$a(
                  "헨리의 퀀트대학",
                  href = "https://youtube.com/@quant_univ",
                  target = "_blank",
                  style = "color: #3c8dbc; text-decoration: none;"
                )
              ),
              
              div(
                style = "margin-bottom: 20px;",
                icon("blog", style = "color: #03C75A; font-size: 20px;"),
                span(" ", style = "margin-right: 10px;"),
                strong("블로그:"),
                " ",
                tags$a(
                  "헨리의 퀀트대학",
                  href = "https://blog.naver.com/leebisu",
                  target = "_blank",
                  style = "color: #3c8dbc; text-decoration: none;"
                )
              ),
              
              div(
                style = "margin-bottom: 20px;",
                icon("linkedin", style = "color: #0077B5; font-size: 20px;"),
                span(" ", style = "margin-right: 10px;"),
                strong("링크드인:"),
                " ",
                tags$a(
                  "프로필 보기",
                  href = "https://www.linkedin.com/in/hyunyul-lee-34952096/",
                  target = "_blank",
                  style = "color: #3c8dbc; text-decoration: none;"
                )
              )
            )
          )
        )
      )
    )
  )
)

# Server
server <- function(input, output, session) {
  
  # 코스피 데이터 - 한 번만 로드 (캐싱)
  kospi_data <- reactiveVal(NULL)
  
  observe({
    if (is.null(kospi_data())) {
      # 처음 한 번만 실행
      historical_data <- read.csv("g_rm_old.csv", stringsAsFactors = FALSE)
      
      symbol <- "^KS11"
      getSymbols(symbol, from = '2023-01-01', warnings = FALSE, auto.assign = TRUE, env = .GlobalEnv)
      kospi_raw <- get(gsub("\\^", "", symbol), envir = .GlobalEnv)
      kospi <- Cl(kospi_raw)
      
      # 과거 데이터 정리
      historical_df <- historical_data %>%
        mutate(
          date = as.Date(datadate), 
          value = suppressWarnings(as.numeric(close))
        ) %>%
        filter(!is.na(value)) %>%
        filter(date >= as.Date("1983-06-01") & date <= as.Date("1988-05-31")) %>%
        arrange(date)
      
      # 최근 데이터 정리
      recent_df <- data.frame(date = index(kospi), value = as.numeric(kospi)) %>%
        na.omit() %>%
        arrange(date)
      
      # 데이터 시작점
      base_historical <- as.Date("1983-06-01")
      base_recent <- as.Date("2023-01-01")
      
      # 지수 기반 스케일링 + 월 단위 매칭 (개선)
      scale_factor <- recent_df$value[1] / historical_df$value[1]
      
      historical_df <- historical_df %>%
        mutate(
          # 연도와 월 차이 계산
          year_diff = as.numeric(year(date) - year(base_historical)),
          month_diff = as.numeric(month(date) - month(base_historical)),
          day_original = day(date),
          
          # 새로운 날짜 계산: 기준 연도 + 연도차이, 기준 월 + 월차이, 원래 일자
          target_year = year(base_recent) + year_diff,
          target_month = month(base_recent) + month_diff,
          
          # 월이 12를 넘으면 조정
          target_year = target_year + (target_month - 1) %/% 12,
          target_month = ((target_month - 1) %% 12) + 1,
          
          # 해당 월의 마지막 날 확인 (2월 29일 등 처리)
          max_day = days_in_month(make_date(target_year, target_month, 1)),
          actual_day = pmin(day_original, max_day),
          
          # 최종 날짜
          date_display = make_date(target_year, target_month, actual_day),
          
          value_scaled = round(value * scale_factor, 2),
          original_date = date
        ) %>%
        select(-year_diff, -month_diff, -day_original, -target_year, -target_month, -max_day, -actual_day)
      
      # 2025년 이후 데이터만 필터링
      historical_df_filtered <- historical_df %>%
        filter(date_display >= as.Date("2025-01-01"))
      
      recent_df_filtered <- recent_df %>%
        filter(date >= as.Date("2025-01-01"))
      
      # 저장
      kospi_data(list(
        historical = historical_df_filtered,
        recent = recent_df_filtered
      ))
    }
  })
  
  # 3저 지표 데이터 - 캐싱
  indicator_cache <- reactiveValues(
    dollar = NULL,
    interest = NULL,
    oil = NULL
  )
  
  indicator_data <- reactive({
    req(input$indicator)
    
    # 이미 로드했으면 캐시에서 가져오기
    if (!is.null(indicator_cache[[input$indicator]])) {
      return(indicator_cache[[input$indicator]])
    }
    
    # 처음 로드
    if (input$indicator == "dollar") {
      getSymbols("DX-Y.NYB", from = '1980-01-01', warnings = FALSE, auto.assign = TRUE, env = .GlobalEnv)
      data_raw <- get("DX-Y.NYB", envir = .GlobalEnv)
      data_ts <- Cl(data_raw)
      name <- "달러 인덱스"
      
    } else if (input$indicator == "interest") {
      getSymbols("DTB3", src = "FRED", from = '1980-01-01', warnings = FALSE, auto.assign = TRUE, env = .GlobalEnv)
      data_ts <- get("DTB3", envir = .GlobalEnv)
      name <- "미국 3개월 국채 금리"
      
    } else {  # oil
      getSymbols("WTISPLC", src = "FRED", from = '1980-01-01', warnings = FALSE, auto.assign = TRUE, env = .GlobalEnv)
      data_ts <- get("WTISPLC", envir = .GlobalEnv)
      name <- "WTI 유가"
    }
    
    # 데이터프레임으로 변환
    df <- data.frame(
      date = index(data_ts),
      value = as.numeric(data_ts)
    ) %>%
      na.omit() %>%
      arrange(date)
    
    result <- list(data = df, name = name)
    
    # 캐시에 저장
    indicator_cache[[input$indicator]] <- result
    
    return(result)
  })
  
  # 코스피 그래프 렌더링
  output$kospiPlot <- renderHighchart({
    req(kospi_data())
    data <- kospi_data()
    
    highchart(type = "stock") %>%
      hc_tooltip(
        useHTML = TRUE,
        formatter = JS("function() {
        var s = '<b>' + Highcharts.dateFormat('%Y-%m-%d', this.x) + '</b><br/>';
        this.points.forEach(function(point) {
          s += '<span style=\"color:' + point.color + '\">●</span> ' + 
               point.series.name + ': <b>' + 
               Highcharts.numberFormat(point.y, 2, '.', ',') + '</b><br/>';
        });
        return s;
      }"),
        shared = TRUE
      ) %>%
      hc_add_series(
        data = data$historical,
        type = "line",
        hcaes(x = datetime_to_timestamp(date_display), y = value_scaled),
        name = "1985-1990년 (현재 코스피 환산)",
        color = "#F5B041",
        lineWidth = 2
      ) %>%
      hc_add_series(
        data = data$recent,
        type = "line",
        hcaes(x = datetime_to_timestamp(date), y = value),
        name = "현재 코스피",
        color = "#2C3E50",
        lineWidth = 2
      ) %>%
      hc_rangeSelector(
        buttons = list(
          list(type = "month", count = 3, text = "3개월"),
          list(type = "month", count = 6, text = "6개월"),
          list(type = "year", count = 1, text = "1년"),
          list(type = "all", text = "전체")
        ),
        selected = 3
      ) %>%
      hc_xAxis(
        title = list(text = ""),
        labels = list(
          useHTML = TRUE,
          formatter = JS("function() {
          var current = Highcharts.dateFormat('%Y-%m', this.value);
          var diff = new Date('2023-01-01').getTime() - new Date('1983-06-01').getTime();
          var original_date = new Date(this.value - diff);
          var past = Highcharts.dateFormat('%Y-%m', original_date);
          
          return '<div style=\"text-align: center;\">' +
                 '<div style=\"color: #2C3E50; margin-bottom: 2px;\">' + current + '</div>' +
                 '<div style=\"color: #F5B041; font-size: 9px;\">' + past + '</div>' +
                 '</div>';
        }")
        )
      ) %>%
      hc_yAxis(
        title = list(text = ""),
        labels = list(format = "{value:,.0f}")
      ) %>%
      hc_legend(enabled = TRUE, align = "center", verticalAlign = "top") %>%
      hc_chart(zoomType = "x") %>%
      hc_exporting(enabled = TRUE)
  })
  
  # 3저 지표 그래프 렌더링
  output$indicatorPlot <- renderHighchart({
    req(input$indicator)
    
    indicator_name <- input$indicator
    ind_data <- indicator_data()
    
    # 3저 기간 음영 (1985-1990)
    low_period_start <- as.numeric(as.POSIXct("1985-01-01", tz = "UTC")) * 1000
    low_period_end <- as.numeric(as.POSIXct("1990-12-31", tz = "UTC")) * 1000
    
    # 현재 기간 음영 (2024-현재)
    current_period_start <- as.numeric(as.POSIXct("2024-01-01", tz = "UTC")) * 1000
    current_period_end <- as.numeric(as.POSIXct(Sys.Date(), tz = "UTC")) * 1000
    
    highchart(type = "stock") %>%
      hc_boost(enabled = TRUE) %>%
      hc_tooltip(
        valueDecimals = 2,
        xDateFormat = "%Y-%m-%d"
      ) %>%
      hc_xAxis(
        title = list(text = ""),
        plotBands = list(
          list(
            from = low_period_start,
            to = low_period_end,
            color = "rgba(128, 128, 128, 0.15)",
            label = list(
              text = "3저 호황",
              style = list(color = "#666", fontSize = "12px")
            )
          ),
          list(
            from = current_period_start,
            to = current_period_end,
            color = "rgba(128, 128, 128, 0.15)",
            label = list(
              text = "3저 호황",
              style = list(color = "#666", fontSize = "12px")
            )
          )
        ),
        dateTimeLabelFormats = list(
          month = "%Y-%m",
          year = "%Y"
        )
      ) %>%
      hc_add_series(
        data = ind_data$data,
        type = "line",
        hcaes(x = datetime_to_timestamp(date), y = value),
        name = ind_data$name,
        id = indicator_name,
        color = "#3c8dbc",
        lineWidth = 2,
        turboThreshold = 0
      ) %>%
      hc_yAxis(
        title = list(text = ""),
        labels = list(format = "{value:,.2f}")
      ) %>%
      hc_rangeSelector(enabled = FALSE) %>%
      hc_navigator(enabled = FALSE) %>%
      hc_scrollbar(enabled = FALSE) %>%
      hc_legend(enabled = TRUE, align = "center", verticalAlign = "top") %>%
      hc_chart(zoomType = "x") %>%
      hc_exporting(enabled = TRUE)
  })
  
}

# Run app
shinyApp(ui = ui, server = server)