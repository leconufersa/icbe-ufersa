
####DASHBOARD ICBE


# ==============================================================================
#PACOTES E BIBLIOTECAS
# ==============================================================================

install.packages(c(
  "shiny", "bslib", "readxl", "dplyr", "tidyr",
  "stringr", "lubridate", "plotly", "DT", "scales"
))

library(shiny)
library(bslib)
library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)
library(plotly)
library(DT)
library(htmltools)

# ==============================================================================
# 1. LEITURA E PREPARAÇÃO DOS DADOS
# ==============================================================================
caminho_arquivo <- "icbe_github.xlsx"
#caminho_arquivo <- "G:/Drives compartilhados/Projeto ICBE/ICBE Resultados/Resultados_icbe.xlsx"
# Caso publique na web (shinyapps.io), deixe a planilha na mesma pasta do app.R e use:
# caminho_arquivo <- "icbe_github.xlsx"

df_raw <- read_excel(caminho_arquivo, sheet = "Planilha1") %>%
  select(-starts_with("..."))

converter_data_excel <- function(x) {
  num <- suppressWarnings(as.numeric(x))
  ifelse(
    !is.na(num),
    as.character(as.Date(num, origin = "1899-12-30")),
    as.character(parse_date_time(x, orders = c("ymd", "dmy", "mdy")))
  ) %>% as.Date()
}

dados <- df_raw %>%
  pivot_longer(
    cols = -c(Cidade, Categoria, Item, var),
    names_to = "data_str",
    values_to = "valor"
  ) %>%
  mutate(
    Data = floor_date(converter_data_excel(data_str), unit = "month"),
    Cidade = str_squish(Cidade),
    Categoria = str_squish(Categoria),
    Item = str_squish(Item),
    Item = if_else(Item == "Óleo", "Óleo de soja", Item),
    Subtipo = case_when(
      Item == "Cesta" ~ "Total Cesta",
      Item %in% c("Norte", "Sul", "Centro", "Leste", "Oeste") ~ "Zona / Canal",
      Categoria == "Indicador" ~ "Indicador Socioeconômico",
      TRUE ~ "Item Alimentar"
    )
  ) %>%
  filter(!is.na(Data)) %>%
  select(Cidade, Categoria, Subtipo, Item, var, Data, valor) %>%
  arrange(Cidade, Categoria, Item, Data)

# Calcula a série "Ano" (acumulado no ano frente a dez/ano anterior) para "Geral"
geral_cesta <- dados %>%
  filter(Cidade == "Geral", Categoria == "Preço", Item == "Cesta") %>%
  arrange(Data) %>%
  mutate(ano_num = year(Data))

dez_anterior <- geral_cesta %>%
  filter(month(Data) == 12) %>%
  transmute(ano_num = ano_num + 1, base_dez = valor)

geral_ano <- geral_cesta %>%
  left_join(dez_anterior, by = "ano_num") %>%
  mutate(
    Categoria = "Ano",
    Subtipo = "Total Cesta",
    var = "geral_a_cesta",
    valor = (valor / base_dez) - 1
  ) %>%
  select(Cidade, Categoria, Subtipo, Item, var, Data, valor)

dados <- bind_rows(dados, geral_ano)

# Listas auxiliares e funções de formatação
cidades_disp     <- c("Geral", "Mossoró", "Angicos", "Caraúbas", "Pau dos Ferros")
cidades_ind_disp <- c("Mossoró", "Angicos", "Caraúbas", "Pau dos Ferros")
datas_disp       <- sort(unique(dados$Data))
itens_disp       <- sort(unique(dados$Item[dados$Subtipo == "Item Alimentar"]))

fmt_brl <- function(x) {
  ifelse(is.na(x), "—", paste0("R$ ", formatC(x, format = "f", digits = 2, big.mark = ".", decimal.mark = ",")))
}

fmt_pct <- function(x) {
  ifelse(is.na(x), "—", paste0(formatC(x * 100, format = "f", digits = 2, decimal.mark = ","), "%"))
}

# ==============================================================================
# 2. INTERFACE DO DASHBOARD (UI)
# ==============================================================================
ui <- page_sidebar(
  title = "ICBE (Índice Cesta Básica Essencial) - Laboratório de Engenharia Econômica/UFERSA",
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#1B4965"),
  
  sidebar = sidebar(
    width = 280,
    selectInput("cidade", "Localidade:", choices = cidades_disp, selected = "Mossoró"),
    selectInput(
      "mes_ref", "Mês de Referência:",
      choices = setNames(as.character(rev(datas_disp)), format(rev(datas_disp), "%m/%Y")),
      selected = as.character(max(datas_disp))
    ),
    sliderInput(
      "periodo", "Período dos Gráficos:",
      min = min(datas_disp), max = max(datas_disp),
      value = c(min(datas_disp), max(datas_disp)),
      timeFormat = "%m/%Y"
    ),
    checkboxGroupInput("cidades_comp", "Comparar Cidades:", choices = cidades_disp, selected = cidades_disp)
  ),
  
  navset_card_underline(
    # --------------------------------------------------------------------------
    # ABA 1: VISÃO GERAL
    # --------------------------------------------------------------------------
    nav_panel(
      "Visão Geral",
      layout_column_wrap(
        width = 1/4,
        value_box(title = "Custo da Cesta (CBEI)", value = textOutput("kpi_cesta"), theme = "primary"),
        value_box(title = "Variação Mensal", value = textOutput("kpi_var_mes"), theme = "info"),
        value_box(title = "Acumulado no Ano", value = textOutput("kpi_var_ano"), theme = "secondary"),
        value_box(title = "Acumulado 12 Meses", value = textOutput("kpi_var_12m"), theme = "warning")
      ),
      layout_columns(
        col_widths = c(7, 5),
        card(card_header("Evolução da Cesta por Cidade (R$)"), plotlyOutput("plot_evolucao_cesta", height = "360px")),
        card(card_header("Participação (%) no Mês"), plotlyOutput("plot_participacao", height = "360px"))
      ),
      card(card_header("Variação Mensal (%) da Cesta"), plotlyOutput("plot_var_mensal", height = "250px"))
    ),
    
    # --------------------------------------------------------------------------
    # ABA 2: ANÁLISE POR ITEM
    # --------------------------------------------------------------------------
    nav_panel(
      "Análise por Item",
      layout_columns(
        col_widths = c(4, 8),
        card(
          card_header("Filtros do Item"),
          selectInput("item_sel", "Produto:", choices = itens_disp, selected = "Carne"),
          selectInput(
            "metrica_item", "Métrica:",
            choices = c(
              "Preço Médio (R$)" = "Preço",
              "Despesa Mensal (R$)" = "Despesa",
              "Participação (%)" = "Participação",
              "Variação Mensal (%)" = "Variação",
              "Acumulado no Ano (%)" = "Ano",
              "Variação 12 Meses (%)" = "12meses"
            )
          )
        ),
        card(card_header("Evolução do Produto"), plotlyOutput("plot_item_evolucao", height = "360px"))
      ),
      card(card_header("Resumo dos Itens no Mês"), DTOutput("tabela_itens_mes"))
    ),
    
    # --------------------------------------------------------------------------
    # ABA 3: PODER DE COMPRA (POR CIDADE)
    # --------------------------------------------------------------------------
    nav_panel(
      "Poder de Compra",
      layout_columns(
        col_widths = c(4, 8),
        selectInput(
          "cidade_ind", "Cidade (Indicadores Socioeconômicos):",
          choices = cidades_ind_disp,
          selected = "Mossoró"
        ),
        div(
          class = "text-muted small pt-4",
          "Os indicadores abaixo são calculados individualmente para cada município pesquisado."
        )
      ),
      layout_column_wrap(
        width = 1/4,
        value_box(
          title = "Cesta Básica Essencial Familiar - CBEF",
          value = textOutput("kpi_cbef"),
          theme = "primary"
        ),
        value_box(
          title = "Renda Familiar Necessária",
          value = textOutput("kpi_renda_nec"),
          theme = "success"
        ),
        value_box(
          title = "% Cesta Básica Essencial Individual sobre SM",
          value = textOutput("kpi_cbei_sm"),
          theme = "danger"
        ),
        value_box(
          title = "Cesta Básica Essencial Individual em horas trabalhadas",
          value = textOutput("kpi_horas"),
          theme = "dark"
        )
      ),
      card(
        card_header("Evolução do Poder de Compra (em número de Cestas Básicas - CBEI)"),
        plotlyOutput("plot_poder_compra", height = "420px")
      )
    )
  )
)

# ==============================================================================
# 3. SERVIDOR (SERVER)
# ==============================================================================
server <- function(input, output, session) {
  
  mes_data <- reactive(as.Date(input$mes_ref))
  
  # Sincroniza o seletor de cidade da aba Poder de Compra quando o filtro global muda
  observeEvent(input$cidade, {
    if (input$cidade %in% cidades_ind_disp) {
      updateSelectInput(session, "cidade_ind", selected = input$cidade)
    }
  })
  
  get_kpi <- function(cid, cat, itm, dt = mes_data()) {
    res <- dados %>%
      filter(Cidade == cid, Categoria == cat, Item == itm, Data == dt) %>%
      pull(valor)
    if (length(res) == 0) NA_real_ else res[1]
  }
  
  # --- KPIs Visão Geral ---
  output$kpi_cesta   <- renderText(fmt_brl(get_kpi(input$cidade, "Preço", "Cesta")))
  output$kpi_var_mes <- renderText(fmt_pct(get_kpi(input$cidade, "Variação", "Cesta")))
  output$kpi_var_ano <- renderText(fmt_pct(get_kpi(input$cidade, "Ano", "Cesta")))
  output$kpi_var_12m <- renderText(fmt_pct(get_kpi(input$cidade, "12meses", "Cesta")))
  
  # --- Gráficos Visão Geral ---
  output$plot_evolucao_cesta <- renderPlotly({
    df_p <- dados %>%
      filter(Categoria == "Preço", Item == "Cesta", Cidade %in% input$cidades_comp,
             Data >= input$periodo[1], Data <= input$periodo[2])
    
    plot_ly(df_p, x = ~Data, y = ~valor, color = ~Cidade, type = "scatter", mode = "lines+markers",
            hovertemplate = "<b>%{fullData.name}</b><br>Mês: %{x|%m/%Y}<br>Cesta: R$ %{y:.2f}<extra></extra>") %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "R$", tickprefix = "R$ "), hovermode = "x unified")
  })
  
  output$plot_participacao <- renderPlotly({
    cid_part <- if (input$cidade == "Geral") "Mossoró" else input$cidade
    df_part <- dados %>%
      filter(Cidade == cid_part, Categoria == "Participação", Data == mes_data()) %>%
      arrange(valor)
    
    validate(need(nrow(df_part) > 0, "Sem dados de participação para este mês."))
    
    plot_ly(df_part, x = ~valor * 100, y = ~reorder(Item, valor), type = "bar", orientation = "h",
            hovertemplate = "<b>%{y}</b><br>Participação: %{x:.2f}%<extra></extra>") %>%
      layout(
        title = list(text = paste("Localidade:", cid_part), font = list(size = 12)),
        xaxis = list(title = "%", ticksuffix = "%"),
        yaxis = list(title = "")
      )
  })
  
  output$plot_var_mensal <- renderPlotly({
    df_v <- dados %>%
      filter(Cidade == input$cidade, Categoria == "Variação", Item == "Cesta",
             Data >= input$periodo[1], Data <= input$periodo[2], !is.na(valor)) %>%
      mutate(cor = if_else(valor >= 0, "#D9534F", "#2E8B57"))
    
    plot_ly(df_v, x = ~Data, y = ~valor * 100, type = "bar", marker = list(color = ~cor),
            hovertemplate = "Mês: %{x|%m/%Y}<br>Variação: %{y:.2f}%<extra></extra>") %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "%", ticksuffix = "%"))
  })
  
  # --- Aba 2: Análise por Item ---
  output$plot_item_evolucao <- renderPlotly({
    df_i <- dados %>%
      filter(Categoria == input$metrica_item, Item == input$item_sel, Cidade %in% input$cidades_comp,
             Data >= input$periodo[1], Data <= input$periodo[2], !is.na(valor))
    
    is_pct <- input$metrica_item %in% c("Participação", "Variação", "Ano", "12meses")
    y_vals <- if (is_pct) df_i$valor * 100 else df_i$valor
    
    plot_ly(df_i, x = ~Data, y = y_vals, color = ~Cidade, type = "scatter", mode = "lines+markers") %>%
      layout(
        xaxis = list(title = ""),
        yaxis = list(
          title = input$metrica_item,
          tickprefix = if (!is_pct) "R$ " else "",
          ticksuffix = if (is_pct) "%" else ""
        ),
        hovermode = "x unified"
      )
  })
  
  output$tabela_itens_mes <- renderDT({
    cid_tab <- if (input$cidade == "Geral") "Mossoró" else input$cidade
    
    df_t <- dados %>%
      filter(
        Cidade == cid_tab,
        Subtipo == "Item Alimentar",
        Data == mes_data(),
        Categoria %in% c("Preço", "Despesa", "Participação", "Variação", "Ano", "12meses")
      ) %>%
      select(Item, Categoria, valor) %>%
      pivot_wider(names_from = Categoria, values_from = valor) %>%
      arrange(desc(Despesa)) %>%
      select(
        Item,
        Preço,
        Despesa,
        Participação,
        `Variação Mensal` = Variação,
        `Variação no Ano` = Ano,
        `Variação em 12 Meses` = `12meses`
      )
    
    cabecalho <- withTags(table(
      class = "display",
      thead(
        tr(
          th(rowspan = 2, "Item"),
          th(rowspan = 2, "Preço"),
          th(rowspan = 2, "Despesa"),
          th(rowspan = 2, "Participação"),
          th(colspan = 3, style = "text-align: center; border-bottom: 1px solid #ddd;", "Variação")
        ),
        tr(
          th("Mensal"),
          th("No ano"),
          th("Em 12 meses")
        )
      )
    ))
    
    datatable(
      df_t,
      container = cabecalho,
      rownames = FALSE,
      options = list(pageLength = 12, dom = "t")
    ) %>%
      formatCurrency(c("Preço", "Despesa"), currency = "R$ ", mark = ".", dec.mark = ",") %>%
      formatPercentage(
        c("Participação", "Variação Mensal", "Variação no Ano", "Variação em 12 Meses"),
        digits = 2,
        dec.mark = ","
      )
  })
  
  # --- Aba 3: Poder de Compra (4 Caixas + Gráfico de 3 Indicadores) ---
  output$kpi_cbef      <- renderText(fmt_brl(get_kpi(input$cidade_ind, "Indicador", "Cesta Básica Essencial Familiar - CBEF")))
  output$kpi_renda_nec <- renderText(fmt_brl(get_kpi(input$cidade_ind, "Indicador", "Renda familiar necessária")))
  output$kpi_cbei_sm   <- renderText(fmt_pct(get_kpi(input$cidade_ind, "Indicador", "% Cesta Básica Essencial Individual sobre SM")))
  output$kpi_horas     <- renderText({
    h <- get_kpi(input$cidade_ind, "Indicador", "Cesta Básica Essencial Individual em horas trabalhadas")
    if (is.na(h)) "—" else paste0(formatC(h, format = "f", digits = 1, decimal.mark = ","), " h")
  })
  
  output$plot_poder_compra <- renderPlotly({
    indicadores_grafico <- c(
      "Poder de compra do SM em CBEI",
      "Poder de compra do Bolsa Família em CBEI",
      "Poder de compra PIB per capita"
    )
    
    df_pc <- dados %>%
      filter(
        Cidade == input$cidade_ind,
        Categoria == "Indicador",
        Item %in% indicadores_grafico,
        Data >= input$periodo[1],
        Data <= input$periodo[2],
        !is.na(valor)
      ) %>%
      mutate(Item = factor(Item, levels = indicadores_grafico))
    
    plot_ly(
      df_pc,
      x = ~Data,
      y = ~valor,
      color = ~Item,
      colors = c("#1B4965", "#2E8B57", "#E07A5F"),
      type = "scatter",
      mode = "lines+markers",
      hovertemplate = "<b>%{fullData.name}</b><br>Mês: %{x|%m/%Y}<br>Cestas (CBEI): %{y:.2f}<extra></extra>"
    ) %>%
      layout(
        title = list(text = paste("Município:", input$cidade_ind), font = list(size = 13)),
        xaxis = list(title = ""),
        yaxis = list(title = "Número de Cestas (CBEI)"),
        legend = list(orientation = "h", y = -0.18),
        hovermode = "x unified"
      )
  })
}

shinyApp(ui, server)