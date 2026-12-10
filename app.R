
####DASHBOARD ICBE


# ==============================================================================
#PACOTES E BIBLIOTECAS
# ==============================================================================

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
# Para rodar direto da pasta de rede sem copiar a planilha, troque pela linha abaixo:
# caminho_arquivo <- "G:/Drives compartilhados/Projeto ICBE/ICBE Resultados/icbe_github.xlsx"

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

dados_base <- df_raw %>%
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
      Item %in% c("Norte", "Sul", "Centro", "Leste", "Oeste", "Aplicativos") ~ "Zona / Canal",
      Categoria == "Indicador" ~ "Indicador Socioeconômico",
      TRUE ~ "Item Alimentar"
    )
  ) %>%
  filter(!is.na(Data)) %>%
  select(Cidade, Categoria, Subtipo, Item, var, Data, valor)

# Consolida "Geral" para as categorias que só existem por município
pares_existentes_geral <- dados_base %>%
  filter(Cidade == "Geral") %>%
  distinct(Categoria, Item)

geral_complementar <- dados_base %>%
  filter(
    Cidade %in% c("Mossoró", "Angicos", "Caraúbas", "Pau dos Ferros"),
    Subtipo != "Zona / Canal"
  ) %>%
  anti_join(pares_existentes_geral, by = c("Categoria", "Item")) %>%
  group_by(Categoria, Subtipo, Item, Data) %>%
  summarise(
    valor = if (all(is.na(valor))) NA_real_ else mean(valor, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Cidade = "Geral",
    var = paste0("geral_", tolower(gsub("[^A-Za-z0-9]", "_", Item)))
  ) %>%
  select(Cidade, Categoria, Subtipo, Item, var, Data, valor)

dados <- bind_rows(dados_base, geral_complementar) %>%
  arrange(Cidade, Categoria, Item, Data)

# Listas auxiliares e funções de formatação
cidades_disp <- c("Geral", "Mossoró", "Angicos", "Caraúbas", "Pau dos Ferros")
datas_disp   <- sort(unique(dados$Data))
itens_disp   <- sort(unique(dados$Item[dados$Subtipo == "Item Alimentar"]))

cores_cidades <- c(
  "Geral" = "#0B3D91",
  "Mossoró" = "#1F77B4",
  "Angicos" = "#2CA02C",
  "Caraúbas" = "#FF7F0E",
  "Pau dos Ferros" = "#9467BD"
)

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
  title = "Índice Cesta Básica Essencial (ICBE) - Laboratório de Engenharia Econômica/UFERSA",
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#1B4965"),
  fillable = FALSE,

  tags$head(
    tags$style(HTML("
      .bslib-value-box {
        min-height: 112px !important;
      }
      .bslib-value-box .value-box-area {
        padding: 0.85rem 1.1rem !important;
        justify-content: center !important;
      }
      .bslib-value-box .value-box-title {
        font-size: 0.90rem !important;
        line-height: 1.25 !important;
        margin-bottom: 0.35rem !important;
      }
      .bslib-value-box .value-box-value {
        font-size: 1.75rem !important;
        font-weight: 700 !important;
        line-height: 1.15 !important;
      }
      .card {
        margin-bottom: 1.1rem !important;
      }
    "))
  ),

  sidebar = sidebar(
    width = 250,
    open = "desktop",
    selectInput("cidade", "Localidade:", choices = cidades_disp, selected = "Geral"),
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
        fill = FALSE,
        value_box(title = "Custo da Cesta (CBEI)", value = textOutput("kpi_cesta"), theme = "primary"),
        value_box(title = "Variação Mensal", value = textOutput("kpi_var_mes"), theme = "info"),
        value_box(title = "Acumulado no Ano", value = textOutput("kpi_var_ano"), theme = "secondary"),
        value_box(title = "Acumulado 12 Meses", value = textOutput("kpi_var_12m"), theme = "warning")
      ),
      card(
        full_screen = TRUE,
        fillable = FALSE,
        card_header("Evolução do Custo da Cesta por Cidade (R$)"),
        plotlyOutput("plot_evolucao_cesta", height = "460px")
      ),
      card(
        full_screen = TRUE,
        fillable = FALSE,
        card_header("Participação (%) de Cada Item no Orçamento — Mês de Referência"),
        plotlyOutput("plot_participacao", height = "520px")
      ),
      card(
        full_screen = TRUE,
        fillable = FALSE,
        card_header("Variação Mensal (%) da Cesta na Localidade"),
        plotlyOutput("plot_var_mensal", height = "420px")
      )
    ),

    # --------------------------------------------------------------------------
    # ABA 2: ANÁLISE POR ITEM (TABELA -> GRÁFICO -> FILTRO HORIZONTAL ABAIXO)
    # --------------------------------------------------------------------------
    nav_panel(
      "Análise por Item",
      card(
        full_screen = TRUE,
        fillable = FALSE,
        card_header(textOutput("titulo_tabela_itens")),
        DTOutput("tabela_itens_mes")
      ),
      card(
        full_screen = TRUE,
        fillable = FALSE,
        card_header(textOutput("titulo_grafico_item")),
        plotlyOutput("plot_item_evolucao", height = "480px")
      ),
      card(
        fillable = FALSE,
        card_header("Filtros do Item"),
        layout_columns(
          col_widths = c(6, 6),
          selectInput("item_sel", "Produto:", choices = itens_disp, selected = "Carne", width = "100%"),
          selectInput(
            "metrica_item", "Tipo de Informação:",
            choices = c(
              "Preço" = "Preço",
              "Variação mensal" = "Variação",
              "Variação anual" = "Ano",
              "Variação em 12 meses" = "12meses"
            ),
            selected = "Preço",
            width = "100%"
          )
        )
      )
    ),

    # --------------------------------------------------------------------------
    # ABA 3: PODER DE COMPRA
    # --------------------------------------------------------------------------
    nav_panel(
      "Poder de Compra",
      layout_column_wrap(
        width = 1/4,
        fill = FALSE,
        value_box(
          title = "Cesta Básica Essencial Familiar (CBEF)",
          value = textOutput("kpi_cbef"),
          theme = "primary"
        ),
        value_box(
          title = "Renda Familiar Necessária",
          value = textOutput("kpi_renda_nec"),
          theme = "success"
        ),
        value_box(
          title = "% Cesta Individual sobre Salário Mínimo",
          value = textOutput("kpi_cbei_sm"),
          theme = "danger"
        ),
        value_box(
          title = "Cesta Individual em Horas Trabalhadas",
          value = textOutput("kpi_horas"),
          theme = "dark"
        )
      ),
      card(
        full_screen = TRUE,
        fillable = FALSE,
        card_header("Evolução do Poder de Compra (em número de Cestas Básicas - CBEI)"),
        plotlyOutput("plot_poder_compra", height = "500px")
      )
    )
  )
)

# ==============================================================================
# 3. SERVIDOR (SERVER)
# ==============================================================================
server <- function(input, output, session) {

  mes_data <- reactive(as.Date(input$mes_ref))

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

  # --- Gráfico 1: Evolução da Cesta ---
  output$plot_evolucao_cesta <- renderPlotly({
    df_p <- dados %>%
      filter(Categoria == "Preço", Item == "Cesta", Cidade %in% input$cidades_comp,
             Data >= input$periodo[1], Data <= input$periodo[2], !is.na(valor))

    plot_ly(
      df_p, x = ~Data, y = ~valor, color = ~Cidade, colors = cores_cidades,
      type = "scatter", mode = "lines+markers",
      line = list(width = 2.6), marker = list(size = 6),
      hovertemplate = "<b>%{fullData.name}</b><br>Mês: %{x|%m/%Y}<br>Cesta: R$ %{y:.2f}<extra></extra>"
    ) %>%
      layout(
        font = list(size = 13),
        xaxis = list(title = "", showgrid = TRUE, gridcolor = "#F0F0F0"),
        yaxis = list(title = list(text = "Valor da Cesta (R$)", standoff = 14), tickprefix = "R$ ", gridcolor = "#F0F0F0"),
        legend = list(orientation = "h", x = 0, y = 1.13),
        margin = list(l = 90, r = 25, t = 55, b = 45),
        hovermode = "x unified"
      )
  })

  # --- Gráfico 2: Participação (%) ---
  output$plot_participacao <- renderPlotly({
    df_part <- dados %>%
      filter(Cidade == input$cidade, Categoria == "Participação", Data == mes_data()) %>%
      arrange(valor)

    validate(need(nrow(df_part) > 0, "Sem dados de participação para este mês."))

    plot_ly(
      df_part, x = ~valor * 100, y = ~reorder(Item, valor),
      type = "bar", orientation = "h",
      marker = list(color = "#1B4965"),
      text = ~paste0(formatC(valor * 100, format = "f", digits = 2, decimal.mark = ","), "%"),
      textposition = "outside",
      hovertemplate = "<b>%{y}</b><br>Participação: %{x:.2f}%<extra></extra>"
    ) %>%
      layout(
        font = list(size = 13),
        title = list(text = paste("Localidade:", input$cidade), font = list(size = 14)),
        xaxis = list(title = "Participação (%)", ticksuffix = "%", range = c(0, max(df_part$valor * 100, na.rm = TRUE) * 1.15)),
        yaxis = list(title = "", tickfont = list(size = 13)),
        margin = list(l = 120, r = 50, t = 50, b = 45)
      )
  })

  # --- Gráfico 3: Variação Mensal (%) ---
  output$plot_var_mensal <- renderPlotly({
    df_v <- dados %>%
      filter(Cidade == input$cidade, Categoria == "Variação", Item == "Cesta",
             Data >= input$periodo[1], Data <= input$periodo[2], !is.na(valor)) %>%
      mutate(cor = if_else(valor >= 0, "#D9534F", "#2E8B57"))

    plot_ly(
      df_v, x = ~Data, y = ~valor * 100, type = "bar",
      marker = list(color = ~cor),
      hovertemplate = "Mês: %{x|%m/%Y}<br>Variação: %{y:.2f}%<extra></extra>"
    ) %>%
      layout(
        font = list(size = 13),
        title = list(text = paste("Localidade:", input$cidade), font = list(size = 14)),
        xaxis = list(title = ""),
        yaxis = list(title = list(text = "Variação Mensal (%)", standoff = 14), ticksuffix = "%", gridcolor = "#F0F0F0"),
        margin = list(l = 85, r = 25, t = 50, b = 45)
      )
  })

  # --- Aba 2: Análise por Item ---
  output$titulo_tabela_itens <- renderText({
    paste0("Resumo dos Itens no Mês — ", input$cidade, " (", format(mes_data(), "%m/%Y"), ")")
  })

  output$tabela_itens_mes <- renderDT({
    # Linha 1: Resumo da Cesta Total
    df_cesta_row <- dados %>%
      filter(
        Cidade == input$cidade,
        Subtipo == "Total Cesta",
        Data == mes_data(),
        Categoria %in% c("Preço", "Variação", "Ano", "12meses")
      ) %>%
      select(Item, Categoria, valor) %>%
      pivot_wider(names_from = Categoria, values_from = valor) %>%
      mutate(Despesa = Preço) %>%
      select(
        Item,
        Preço,
        Despesa,
        `Variação Mensal` = Variação,
        `Variação no Ano` = Ano,
        `Variação em 12 Meses` = `12meses`
      )

    # Linhas seguintes: Itens Alimentares (sem a coluna Participação)
    df_itens_rows <- dados %>%
      filter(
        Cidade == input$cidade,
        Subtipo == "Item Alimentar",
        Data == mes_data(),
        Categoria %in% c("Preço", "Despesa", "Variação", "Ano", "12meses")
      ) %>%
      select(Item, Categoria, valor) %>%
      pivot_wider(names_from = Categoria, values_from = valor) %>%
      arrange(desc(Despesa)) %>%
      select(
        Item,
        Preço,
        Despesa,
        `Variação Mensal` = Variação,
        `Variação no Ano` = Ano,
        `Variação em 12 Meses` = `12meses`
      )

    df_t <- bind_rows(df_cesta_row, df_itens_rows)

    cabecalho <- withTags(table(
      class = "display",
      thead(
        tr(
          th(rowspan = 2, "Item"),
          th(rowspan = 2, "Preço"),
          th(rowspan = 2, "Despesa"),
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
      options = list(pageLength = 15, dom = "t", scrollX = TRUE)
    ) %>%
      formatCurrency(c("Preço", "Despesa"), currency = "R$ ", mark = ".", dec.mark = ",") %>%
      formatPercentage(
        c("Variação Mensal", "Variação no Ano", "Variação em 12 Meses"),
        digits = 2,
        dec.mark = ","
      ) %>%
      formatStyle(
        "Item",
        target = "row",
        fontWeight = styleEqual("Cesta", "bold"),
        backgroundColor = styleEqual("Cesta", "#EEF4F8")
      )
  })

  rotulo_metrica_item <- reactive({
    switch(
      input$metrica_item,
      "Preço"    = "Preço (R$)",
      "Variação" = "Variação mensal (%)",
      "Ano"      = "Variação anual (%)",
      "12meses"  = "Variação em 12 meses (%)"
    )
  })

  output$titulo_grafico_item <- renderText({
    paste0("Evolução Comparativa do Produto — ", input$item_sel, " (", rotulo_metrica_item(), ")")
  })

  output$plot_item_evolucao <- renderPlotly({
    df_i <- dados %>%
      filter(Categoria == input$metrica_item, Item == input$item_sel, Cidade %in% input$cidades_comp,
             Data >= input$periodo[1], Data <= input$periodo[2], !is.na(valor))

    is_pct <- input$metrica_item %in% c("Variação", "Ano", "12meses")
    y_vals <- if (is_pct) df_i$valor * 100 else df_i$valor

    plot_ly(
      df_i, x = ~Data, y = y_vals, color = ~Cidade, colors = cores_cidades,
      type = "scatter", mode = "lines+markers",
      line = list(width = 2.6), marker = list(size = 6),
      hovertemplate = if (is_pct) {
        "<b>%{fullData.name}</b><br>Mês: %{x|%m/%Y}<br>Valor: %{y:.2f}%<extra></extra>"
      } else {
        "<b>%{fullData.name}</b><br>Mês: %{x|%m/%Y}<br>Preço: R$ %{y:.2f}<extra></extra>"
      }
    ) %>%
      layout(
        font = list(size = 13),
        xaxis = list(title = "", gridcolor = "#F0F0F0"),
        yaxis = list(
          title = list(text = rotulo_metrica_item(), standoff = 14),
          tickprefix = if (!is_pct) "R$ " else "",
          ticksuffix = if (is_pct) "%" else "",
          gridcolor = "#F0F0F0"
        ),
        legend = list(orientation = "h", x = 0, y = 1.13),
        margin = list(l = 90, r = 25, t = 55, b = 45),
        hovermode = "x unified"
      )
  })

  # --- Aba 3: Poder de Compra ---
  output$kpi_cbef      <- renderText(fmt_brl(get_kpi(input$cidade, "Indicador", "Cesta Básica Essencial Familiar - CBEF")))
  output$kpi_renda_nec <- renderText(fmt_brl(get_kpi(input$cidade, "Indicador", "Renda familiar necessária")))
  output$kpi_cbei_sm   <- renderText(fmt_pct(get_kpi(input$cidade, "Indicador", "% Cesta Básica Essencial Individual sobre SM")))
  output$kpi_horas     <- renderText({
    h <- get_kpi(input$cidade, "Indicador", "Cesta Básica Essencial Individual em horas trabalhadas")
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
        Cidade == input$cidade,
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
      line = list(width = 2.8),
      marker = list(size = 6),
      hovertemplate = "<b>%{fullData.name}</b><br>Mês: %{x|%m/%Y}<br>Cestas (CBEI): %{y:.2f}<extra></extra>"
    ) %>%
      layout(
        font = list(size = 13),
        title = list(text = paste("Localidade:", input$cidade), font = list(size = 14)),
        xaxis = list(title = "", gridcolor = "#F0F0F0"),
        yaxis = list(title = list(text = "Número de Cestas (CBEI)", standoff = 14), gridcolor = "#F0F0F0"),
        legend = list(orientation = "h", x = 0, y = 1.13),
        margin = list(l = 90, r = 25, t = 65, b = 45),
        hovermode = "x unified"
      )
  })
}

shinyApp(ui, server)
