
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
      .seletor-horizontal-grafico .shiny-options-group {
        display: flex;
        flex-wrap: wrap;
        gap: 1.25rem;
        margin-top: 0.25rem;
      }
      .texto-institucional p {
        text-align: justify;
        line-height: 1.65;
        font-size: 1rem;
        margin-bottom: 1rem;
      }
      .texto-institucional ul {
        line-height: 1.75;
        font-size: 1rem;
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
        value_box(title = "Cesta Básica Esssencial Individual (CBEI)", value = textOutput("kpi_cesta"), theme = "primary"),
        value_box(title = "Variação Mensal", value = textOutput("kpi_var_mes"), theme = "info"),
        value_box(title = "Acumulado no Ano", value = textOutput("kpi_var_ano"), theme = "secondary"),
        value_box(title = "Acumulado 12 Meses", value = textOutput("kpi_var_12m"), theme = "warning")
      ),
      card(
        full_screen = TRUE,
        fillable = FALSE,
        card_header(textOutput("titulo_grafico_cesta")),
        div(
          class = "seletor-horizontal-grafico pb-2 border-bottom mb-2",
          radioButtons(
            "metrica_cesta",
            label = "Exibir evolução de:",
            choices = c(
              "Preço (R$)" = "Preço",
              "Variação mensal (%)" = "Variação",
              "Acumulado no ano (%)" = "Ano",
              "Acumulado 12 meses (%)" = "12meses"
            ),
            selected = "Preço",
            inline = TRUE
          )
        ),
        plotlyOutput("plot_evolucao_cesta", height = "520px")
      )
    ),

    # --------------------------------------------------------------------------
    # ABA 2: ANÁLISE POR ITEM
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
    ),

    # --------------------------------------------------------------------------
    # ABA 4: INFORMAÇÕES
    # --------------------------------------------------------------------------
    nav_panel(
      "Informações",
      card(
        fillable = FALSE,
        card_header("Sobre o Projeto Índice Cesta Básica Essencial (ICBE)"),
        div(
          class = "texto-institucional p-2",
          p("O projeto de extensão Índice Cesta Básica Essencial desenvolve um indicador que monitora o custo da cesta básica — conforme Decreto-Lei 399/1938 — nos municípios de Mossoró, Angicos, Caraúbas e Pau dos Ferros, onde a Universidade Federal Rural do Semi-Árido está presente. O objetivo é fornecer informações sobre o principal componente do orçamento familiar, além de subsidiar comparações do custo de vida entre cidades. A coleta ocorre mensalmente em 16 estabelecimentos de autosserviço em Mossoró, distribuídos em 05 zonas, com limite de 3 estabelecimentos por rede. Nos demais municípios são pesquisados três estabelecimentos. São elaborados também indicadores de poder de compra e um comparativo com outras cidades nordestinas que realizam pesquisa similar."),
          p("São coletadas informações em estabelecimentos comerciais de autosserviço com venda de mercadorias variadas referentes aos produtos definidos no Decreto-Lei 399/1938 que compõem a cesta básica essencial. A Cesta estimada para o consumo mensal de um indivíduo adulto é composta pelos itens: carne bovina, leite integral, feijão carioca, arroz parboilizado, farinha de mandioca, tomate, pão francês, café em pó, banana prata, açúcar cristal, óleo de soja, margarina."),
          p("Entre as informações presentes nos boletins destacam-se gasto mensal, preço médio, variações mensais, anual e acumulada no ano de cada item da cesta. Além disso, são elaborados indicadores de poder de compra e um comparativo com outras cidades nordestinas que realizam o mesmo levantamento."),
          p("A iniciativa é conduzida pelo Laboratório de Engenharia Econômica (LECON), vinculado ao curso de Engenharia de Produção do Departamento de Engenharias e Ciências Ambientais (DECAM). A equipe acadêmica é composta por:"),
          tags$ul(
            tags$li(tags$strong("Prof. Dr. Thiago Costa Carvalho"), " – Coordenador Geral"),
            tags$li(tags$strong("Prof.ª Dra. Cristiane de Mesquita Tabosa"), " - Campus Mossoró"),
            tags$li(tags$strong("Prof. Dr. José Alderir da Silva"), " - Campus Angicos"),
            tags$li(tags$strong("Prof. Dr. Fabiano da Costa Dantas"), " - Campus Caraúbas"),
            tags$li(tags$strong("Prof. Dr. Anderson Queiroz Lemos"), " - Campus Pau dos Ferros")
          ),
          tags$hr(),
          tags$h6(tags$strong("Informações e Contatos:")),
          tags$ul(
            tags$li(
              "Site oficial: ",
              tags$a(
                href = "https://engproducao.ufersa.edu.br/icbe/",
                target = "_blank",
                "https://engproducao.ufersa.edu.br/icbe/"
              )
            ),
            tags$li(
              "Instagram: ",
              tags$a(
                href = "https://www.instagram.com/lecon_ufersa/",
                target = "_blank",
                "https://www.instagram.com/lecon_ufersa/"
              )
            )
          )
        )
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

  # --- Gráfico Principal da Visão Geral ---
  rotulo_metrica_cesta <- reactive({
    switch(
      input$metrica_cesta,
      "Preço"    = "Valor da Cesta (R$)",
      "Variação" = "Variação Mensal (%)",
      "Ano"      = "Acumulado no Ano (%)",
      "12meses"  = "Acumulado em 12 Meses (%)"
    )
  })

  output$titulo_grafico_cesta <- renderText({
    paste0("Evolução da Cesta por Cidade — ", rotulo_metrica_cesta())
  })

  output$plot_evolucao_cesta <- renderPlotly({
    df_p <- dados %>%
      filter(Categoria == input$metrica_cesta, Item == "Cesta", Cidade %in% input$cidades_comp,
             Data >= input$periodo[1], Data <= input$periodo[2], !is.na(valor))

    is_pct <- input$metrica_cesta %in% c("Variação", "Ano", "12meses")
    y_vals <- if (is_pct) df_p$valor * 100 else df_p$valor

    plot_ly(
      df_p, x = ~Data, y = y_vals, color = ~Cidade, colors = cores_cidades,
      type = "scatter", mode = "lines+markers",
      line = list(width = 2.6), marker = list(size = 6),
      hovertemplate = if (is_pct) {
        "<b>%{fullData.name}</b><br>Mês: %{x|%m/%Y}<br>Valor: %{y:.2f}%<extra></extra>"
      } else {
        "<b>%{fullData.name}</b><br>Mês: %{x|%m/%Y}<br>Cesta: R$ %{y:.2f}<extra></extra>"
      }
    ) %>%
      layout(
        font = list(size = 13),
        xaxis = list(title = "", showgrid = TRUE, gridcolor = "#F0F0F0"),
        yaxis = list(
          title = list(text = rotulo_metrica_cesta(), standoff = 14),
          tickprefix = if (!is_pct) "R$ " else "",
          ticksuffix = if (is_pct) "%" else "",
          gridcolor = "#F0F0F0"
        ),
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.18),
        margin = list(l = 90, r = 25, t = 25, b = 85),
        hovermode = "x unified"
      )
  })

  # --- Aba 2: Análise por Item ---
  output$titulo_tabela_itens <- renderText({
    paste0("Resumo dos Itens no Mês — ", input$cidade, " (", format(mes_data(), "%m/%Y"), ")")
  })

  output$tabela_itens_mes <- renderDT({
    # Linha 1: Resumo da Cesta Total (com Participação = 100%)
    df_cesta_row <- dados %>%
      filter(
        Cidade == input$cidade,
        Subtipo == "Total Cesta",
        Data == mes_data(),
        Categoria %in% c("Preço", "Variação", "Ano", "12meses")
      ) %>%
      select(Item, Categoria, valor) %>%
      pivot_wider(names_from = Categoria, values_from = valor) %>%
      mutate(
        Despesa = Preço,
        Participação = 1
      ) %>%
      select(
        Item,
        Preço,
        Despesa,
        Participação,
        `Variação Mensal` = Variação,
        `Variação no Ano` = Ano,
        `Variação em 12 Meses` = `12meses`
      )

    # Linhas seguintes: Itens Alimentares (com Participação %)
    df_itens_rows <- dados %>%
      filter(
        Cidade == input$cidade,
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

    df_t <- bind_rows(df_cesta_row, df_itens_rows)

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
      options = list(pageLength = 15, dom = "t", scrollX = TRUE)
    ) %>%
      formatCurrency(c("Preço", "Despesa"), currency = "R$ ", mark = ".", dec.mark = ",") %>%
      formatPercentage(
        c("Participação", "Variação Mensal", "Variação no Ano", "Variação em 12 Meses"),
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
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.18),
        margin = list(l = 90, r = 25, t = 25, b = 85),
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
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.18),
        margin = list(l = 90, r = 25, t = 45, b = 85),
        hovermode = "x unified"
      )
  })
}

shinyApp(ui, server)
