# =======================================================
# 0. CARREGAMENTO DE PACOTES (Revisado para Leaflet)
# =======================================================
library(shiny)
library(shinydashboard)
library(dplyr)
library(readr)
library(readxl) 
library(lubridate) 
library(reshape2) 
library(janitor) 
library(sf)     
library(geobr)  
# REMOVIDOS: library(tmap), library(tmaptools), library(terra)
library(leaflet)       # NOVO: Mapa interativo
library(DT)     
library(stringr)
library(tidyr)
library(ggplot2)

# =======================================================
# 1. BLOCO DE TRATAMENTO DE DADOS E GEOLOCALIZAÇÃO
# =======================================================

# A. LEITURA DOS DADOS PRÉ-PROCESSADOS
if (file.exists("dados_dashboard.rds")) {
  dados_preparados <- readRDS("dados_dashboard.rds")
  dados_bahia <- dados_preparados$dados_bahia
  mapa_dados_bahia <- dados_preparados$mapa_dados_bahia
} else {
  stop("O arquivo 'dados_dashboard.rds' não foi encontrado. Por favor, gere-o e envie-o!")
}

# B. PREPARAÇÃO DE DADOS GEOGRÁFICOS
limites_bahia <- geobr::read_municipality(code_muni = "BA", year = 2020) %>% 
  janitor::clean_names() %>%
  select(geom, code_muni, name_muni) %>%
  rename(COD_MUNICIPIO = code_muni, MUNICIPIO_NOME = name_muni) %>%
  mutate(COD_MUNICIPIO = as.character(COD_MUNICIPIO), MUNICIPIO_NOME = as.character(MUNICIPIO_NOME))

# Cria listas globais para filtros
lista_municipios <- sort(unique(dados_bahia$nm_mun))
lista_fontes <- unique(dados_bahia$Fonte)
lista_anos <- sort(unique(dados_bahia$ano), decreasing = TRUE)


# =======================================================
# 2. INTERFACE DO USUÁRIO (UI)
# =======================================================

header <- dashboardHeader(title = "ANÁLISE INTERATIVA DE PM2.5 - ESTADO DA BAHIA (2022-2023)")

sidebar <- dashboardSidebar(
  sidebarMenu(
    menuItem("Mapas Temáticos", tabName = "mapas", icon = icon("globe-americas")),
    menuItem("Sazonalidade (Boxplots)", tabName = "sazonalidade", icon = icon("calendar-alt")),
    menuItem("Tendência Mensal", tabName = "tendencia", icon = icon("chart-line")),
    menuItem("Comparação de Fontes", tabName = "comparacao", icon = icon("balance-scale"))
  ),
  
  # Controles de Análise (Input)
  div(style = "padding: 20px;",
      h4("Controles de Análise"),
      selectInput("fonte", "Fonte de Dados (Boxplot e Mapa):", choices = lista_fontes, selected = "Donkelar"),
      checkboxGroupInput("ano", "Ano (Boxplot e Mapa):", choices = lista_anos, selected = lista_anos),
      selectInput("municipio", "Município (Gráfico de Tendência):", choices = lista_municipios, selected = "Salvador")
  )
)

body <- dashboardBody(
  tabItems(
    # --- TAB MAPAS ---
    tabItem(tabName = "mapas",
            h2("Média Anual de PM2.5 por Município (Visão Consolidada)"),
            fluidRow(
              box(
                title = "Mapa Interativo", 
                status = "primary", 
                solidHeader = TRUE, 
                width = 12,
                # Mudança para leafletOutput
                leafletOutput("mapa_bahia", height = "600px") 
              )
            ),
            h3("Dados Consolidados (Tabela)"),
            dataTableOutput("tabela_dados")
    ),
    
    # [OUTRAS ABAS (Sazonalidade, Tendência, Comparação) INALTERADAS]
    tabItem(tabName = "sazonalidade",
            h2("Distribuição Mensal de PM2.5 por Município/Fonte"),
            fluidRow(
              box(title = "Sazonalidade CAMS vs. OMS (Linha de Limite)", width = 6, plotOutput("boxplot_cams")),
              box(title = "Sazonalidade Donkelar (Boxplot Duplo)", width = 6, plotOutput("boxplot_donkelar"))
            ),
            h4("2. Análise Sazonal (Fonte CAMS)"),
            p("O boxplot para CAMS mostra a sazonalidade, mas com uma distribuição de valores mais estreita. Os valores médios e máximos nos meses de pico são mais controlados em comparação com Donkelar, o que é típico de dados de satélite que suavizam picos extremos e localizados."),
            
            h4("3. Análise Geográfica por Fonte e Divergência"),
            p("A média anual de PM2.5 por município e fonte é crítica para entender a validade dos dados. O mapa (na aba anterior) permite a visualização direta dessa divergência."),
            
            h4("4. Média Anual de PM2.5 por Município e Fonte"),
            dataTableOutput("tabela_dados_sazonalidade")
    ),
    
    tabItem(tabName = "tendencia",
            h2("Tendência Mensal da Média Estadual (Filtro por Ano/Fonte)"),
            fluidRow(
              box(title = "Tendência Mensal Média Estadual", width = 12, plotOutput("tendencia_estadual"))
            ),
            h2("Tendência Mensal em Município Selecionado"),
            fluidRow(
              box(title = "Tendência Mensal por Município (Comparação 2022 vs 2023)", width = 12, plotOutput("tendencia_municipal"))
            )
    ),
    
    tabItem(tabName = "comparacao",
            h2("Comparação Média Mensal entre CAMS e Donkelar"),
            fluidRow(
              box(title = "Comparação Média Mensal Consolidada", width = 12, plotOutput("comparacao_fontes"))
            )
    )
  )
)

ui <- dashboardPage(header, sidebar, body)


# =======================================================
# 3. LÓGICA DO SERVIDOR (SERVER)
# =======================================================

server <- function(input, output, session) {
  
  # Rótulo de Unidade Simplificado
  pm_y_label_simples <- "PM2.5 (ug/m3)" 
  
  # ----------------------------------------------------
  # A. MAPA TEMÁTICO REATIVO (CONVERTIDO PARA LEAFLET)
  # ----------------------------------------------------
  
  # Prepara os dados do mapa reativamente
  map_data_react <- reactive({
    dados_filtrados_mapa <- mapa_dados_bahia %>%
      sf::st_drop_geometry() %>%
      filter(Fonte == input$fonte,
             ano %in% input$ano) %>%
      group_by(COD_MUNICIPIO, MUNICIPIO_NOME) %>%
      summarise(
        pm25_anual_medio = mean(pm25_anual_medio, na.rm = TRUE),
        .groups = 'drop'
      )
    
    limites_bahia %>%
      left_join(dados_filtrados_mapa, by = c("COD_MUNICIPIO", "MUNICIPIO_NOME")) %>%
      mutate(
        popup_info = paste0(
          "<b>", MUNICIPIO_NOME, "</b><br>",
          "Média PM2.5 (ug/m3): ", round(pm25_anual_medio, 2)
        )
      )
  })
  
  output$mapa_bahia <- renderLeaflet({
    mapa_final <- map_data_react()
    
    # Cria paleta de cores para PM2.5
    domain_range <- range(mapa_final$pm25_anual_medio, na.rm = TRUE)
    pal <- colorNumeric(
      palette = "YlOrRd",
      domain = domain_range
    )
    
    # Plota o mapa com Leaflet
    leaflet(mapa_final) %>%
      addTiles() %>% # Base map (OpenStreetMap)
      addPolygons(
        fillColor = ~pal(pm25_anual_medio),
        weight = 1,
        opacity = 1,
        color = "gray",
        dashArray = "3",
        fillOpacity = 0.7,
        highlightOptions = highlightOptions(
          weight = 3,
          color = "#666",
          dashArray = "",
          fillOpacity = 0.9,
          bringToFront = TRUE),
        label = ~MUNICIPIO_NOME,
        popup = ~popup_info
      ) %>%
      # Adiciona Legenda
      addLegend(pal = pal, 
                values = domain_range, 
                opacity = 0.7, 
                title = pm_y_label_simples,
                position = "bottomright")
  })
  
  # ----------------------------------------------------
  # B. TABELAS (DT)
  # ----------------------------------------------------
  output$tabela_dados <- renderDataTable({
    dados_bahia %>%
      select(nm_mun, Fonte, ano, mes, media_pm25, min_pm25, max_pm25) %>%
      rename(
        Município = nm_mun, 
        Mês = mes, 
        Média_PM25 = media_pm25, 
        Mínimo_PM25 = min_pm25, 
        Máximo_PM25 = max_pm25
      ) %>%
      datatable(options = list(pageLength = 10))
  })
  
  output$tabela_dados_sazonalidade <- renderDataTable({
    dados_bahia %>%
      group_by(nm_mun, Fonte, ano) %>%
      summarise(
        Media_PM25_Mensal = mean(media_pm25, na.rm = TRUE),
        Min_PM25_Mensal = min(min_pm25, na.rm = TRUE),
        Max_PM25_Mensal = max(max_pm25, na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      rename(
        Município = nm_mun, 
        Média_PM25_Mensal = Media_PM25_Mensal, 
        Min_PM25_Mensal = Min_PM25_Mensal,
        Max_PM25_Mensal = Max_PM25_Mensal
      ) %>%
      datatable(options = list(pageLength = 10))
  })
  
  # ----------------------------------------------------
  # C. GRÁFICOS (PLOT) (Inalterado)
  # ----------------------------------------------------
  
  output$boxplot_cams <- renderPlot({
    dados_bahia %>%
      filter(Fonte == "CAMS") %>%
      mutate(mes = factor(mes, levels = 1:12)) %>%
      ggplot(aes(x = mes, y = media_pm25, fill = factor(ano))) +
      geom_boxplot() +
      geom_hline(yintercept = 5, linetype = "dashed", color = "red") + 
      scale_fill_manual(values = c("2022" = "red", "2023" = "cyan")) +
      labs(
        title = "Distribuição Mensal de PM2.5 na Bahia: CAMS 2022 vs. 2023",
        y = pm_y_label_simples, 
        x = "Mês",
        fill = "Ano"
      ) +
      theme_minimal()
  })
  
  output$boxplot_donkelar <- renderPlot({
    dados_filtrados <- dados_bahia %>%
      filter(Fonte == "Donkelar", ano %in% input$ano) %>%
      mutate(
        mes = factor(mes, levels = 1:12),
        Ano_Label = paste("Donkelar -", ano)
      )
    
    ggplot(dados_filtrados, aes(x = mes, y = media_pm25)) +
      geom_boxplot(aes(fill = factor(ano))) +
      facet_wrap(~ Ano_Label, scales = "free_y") +
      scale_fill_manual(values = c("2022" = "darkblue", "2023" = "gold")) +
      labs(
        title = NULL,
        y = pm_y_label_simples, 
        x = "Mês"
      ) +
      theme_minimal() +
      theme(legend.position = "none")
  })
  
  output$tendencia_estadual <- renderPlot({
    dados_filtrados <- dados_bahia %>%
      filter(Fonte == input$fonte, ano %in% input$ano) %>%
      group_by(ano, mes) %>%
      summarise(
        media_estadual = mean(media_pm25, na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      mutate(data = as.Date(paste0(ano, "-", mes, "-01")))
    
    ggplot(dados_filtrados, aes(x = data, y = media_estadual, color = factor(ano))) +
      geom_line() +
      geom_point() +
      scale_x_date(date_breaks = "3 months", date_labels = "%b %Y") +
      labs(
        title = paste("Tendência Mensal da Média Estadual (Fonte:", input$fonte, ")"),
        y = pm_y_label_simples, 
        x = "Mês/Ano",
        color = "Ano"
      ) +
      theme_minimal()
  })
  
  output$tendencia_municipal <- renderPlot({
    req(input$municipio)
    
    dados_filtrados <- dados_bahia %>%
      filter(nm_mun == input$municipio) %>%
      group_by(ano, mes, Fonte) %>%
      summarise(
        media_mensal = mean(media_pm25, na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      mutate(data = as.Date(paste0(ano, "-", mes, "-01")))
    
    ggplot(dados_filtrados, aes(x = data, y = media_mensal, color = factor(ano))) +
      geom_line() +
      geom_point() +
      facet_wrap(~ Fonte) +
      scale_x_date(date_breaks = "3 months", date_labels = "%b %Y") +
      labs(
        title = paste("Tendência Mensal de PM2.5 em", input$municipio),
        y = pm_y_label_simples, 
        x = "Mês/Ano",
        color = "Ano"
      ) +
      theme_minimal()
  })
  
  output$comparacao_fontes <- renderPlot({
    dados_filtrados <- dados_bahia %>%
      group_by(ano, mes, Fonte) %>%
      summarise(
        media_consolidada = mean(media_pm25, na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      mutate(
        data = as.Date(paste0(ano, "-", mes, "-01")),
        mes_rotulo = factor(mes, levels = 1:12, labels = month.abb[1:12])
      )
    
    ggplot(dados_filtrados, aes(x = mes_rotulo, y = media_consolidada, group = Fonte, color = Fonte)) +
      geom_line() +
      geom_point() +
      facet_wrap(~ ano, scales = "free_x") +
      labs(
        title = "Comparação Média Mensal entre CAMS e Donkelar por Ano",
        y = pm_y_label_simples,
        x = "Mês"
      ) +
      theme_minimal()
  })
}

shinyApp(ui = ui, server = server)