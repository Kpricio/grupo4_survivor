# ==== PARTE DO MATHEUS: Visão geral e Resumo da temporada ====
# Todos os objetos começam com "mt_" para não conflitar com o código do grupo.
library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)
library(readr)

# ---- Dados ----
mt_url <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2021/2021-06-01/"
summary    <- read_csv(paste0(mt_url, "summary.csv"), show_col_types = FALSE)
castaways  <- read_csv(paste0(mt_url, "castaways.csv"), show_col_types = FALSE)
viewers    <- read_csv(paste0(mt_url, "viewers.csv"), show_col_types = FALSE)
jury_votes <- read_csv(paste0(mt_url, "jury_votes.csv"), show_col_types = FALSE)

# audiência média pela tabela viewers (ignora vazios, inclui reuniões)
mt_audiencia <- viewers %>%
  group_by(season) %>%
  summarise(episodios = n(),
            sem_audiencia = sum(is.na(viewers)),
            media = mean(viewers, na.rm = TRUE))

mt_temporadas <- summary %>%
  mutate(ano = as.integer(format(premiered, "%Y"))) %>%
  left_join(mt_audiencia, by = "season") %>%
  arrange(season)

mt_opcoes <- setNames(mt_temporadas$season,
                      paste(mt_temporadas$season, mt_temporadas$season_name, sep = " - "))

# ---- Funções de estilo ----
mt_milhoes <- function(x) {
  if (is.na(x)) return("sem dado")
  paste(format(round(x, 2), nsmall = 2, decimal.mark = ","), "milhões")
}

mt_titulo <- function(texto) {
  card_header(tags$div(texto,
                       style = "width: 100%; text-align: center; font-size: 1.4rem; font-weight: bold; color: #EAE6DF;"))
}

mt_linha <- function(rotulo, valor) {
  p(style = "color: #EAE6DF; font-weight: bold;", paste(rotulo, "-", valor))
}

mt_tema_grafico <- theme_minimal(base_size = 14) +
  theme(
    text = element_text(colour = "#ffffff", face = "bold"),
    axis.text = element_text(colour = "#ffffff", face = "bold"),
    axis.title = element_text(colour = "lightblue"),
    panel.grid.major = element_line(colour = scales::alpha("#FFFFFF", 0.10)),
    panel.grid.minor = element_blank(),
    panel.background = element_rect(fill = "transparent", colour = NA),
    plot.background = element_rect(fill = "transparent", colour = NA),
    legend.background = element_rect(fill = "transparent", colour = NA),
    legend.position = "top")

mt_altura <- function(n) max(380, 26 * n + 90)

# estilo vale só para as abas do Matheus (contraste das tabelas e caixas)
mt_css <- tags$style(HTML("
  .mt-tabela table { --bs-table-bg: #2B1719; --bs-table-color: #EAE6DF;
                     --bs-table-border-color: #5a4548; margin: 0; }
  .mt-tabela th, .mt-tabela td { background-color: #2B1719 !important;
                                 color: #EAE6DF !important; }
  .mt-tabela th { color: #9BB61B !important; position: sticky; top: 0; }
  .mt-caixas .bslib-value-box, .mt-caixas .bslib-value-box * { color: #FFFFFF !important; }
"))

mt_tabela <- function(id, altura = "420px") {
  div(class = "mt-tabela", style = paste0("max-height:", altura, "; overflow:auto;"),
      tableOutput(id))
}

# =================== VISÃO GERAL ===================
overviewUI <- function(id) {
  ns <- NS(id)
  div(
    class = "p-3 mt-caixas",
    mt_css,
    layout_columns(
      fill = FALSE,
      value_box("Temporadas", nrow(mt_temporadas),
                p(paste("estreias de", min(mt_temporadas$ano), "a", max(mt_temporadas$ano))),
                theme = "primary"),
      value_box("Episódios", nrow(viewers), p("registros, incluindo reuniões"), theme = "secondary"),
      value_box("Audiência média", mt_milhoes(mean(viewers$viewers, na.rm = TRUE)),
                p("de espectadores por episódio"), theme = "dark"),
      value_box("Pessoas diferentes", n_distinct(castaways$full_name), p("por nome completo"),
                theme = "primary")
    ),
    card(mt_titulo("Linha do tempo: audiência média por temporada"),
         card_body(plotOutput(ns("g_tempo"), height = "380px")),
         full_screen = TRUE),
    layout_columns(
      col_widths = c(4, 8),
      card(mt_titulo("Destaque da temporada"),
           card_body(selectInput(ns("temp"), "Temporada", choices = mt_opcoes, width = "100%"),
                     uiOutput(ns("destaque"))),
           full_screen = TRUE),
      card(mt_titulo("Galeria de vencedores"),
           card_body(mt_tabela(ns("tabela"))),
           full_screen = TRUE)
    )
  )
}

overviewServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    sel <- reactive(filter(mt_temporadas, season == as.integer(input$temp)))
    
    output$g_tempo <- renderPlot({
      ggplot(mt_temporadas, aes(premiered, media)) +
        geom_line(colour = "#9BB61B", linewidth = 1) +
        geom_point(colour = "#9BB61B", size = 2.5) +
        geom_point(data = sel(), colour = "#F5B700", size = 6) +
        geom_text(aes(label = season), vjust = -1, size = 3.5, colour = "#ffffff") +
        scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
        scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
        labs(x = "Estreia", y = "Milhões de espectadores") +
        mt_tema_grafico
    }, bg = "transparent")
    
    output$destaque <- renderUI({
      t <- sel()
      tagList(
        mt_linha("Ano de estreia", t$ano),
        mt_linha("Vencedor(a)", t$full_name),
        mt_linha("Placar final", t$final_vote),
        mt_linha("Participantes", n_distinct(castaways$full_name[castaways$season == t$season])),
        mt_linha("Episódios", t$episodios),
        mt_linha("Audiência média", mt_milhoes(t$media)),
        if (t$sem_audiencia > 0)
          mt_linha("Registros sem audiência", t$sem_audiencia)
      )
    })
    
    output$tabela <- renderTable({
      mt_temporadas %>%
        transmute(Temporada = as.integer(season), Nome = season_name, Ano = ano,
                  `Vencedor(a)` = full_name, `Vice(s)` = runner_ups,
                  `Placar final` = final_vote)
    }, width = "100%")
  })
}

# =================== RESUMO DA TEMPORADA ===================
resumoUI <- function(id) {
  ns <- NS(id)
  div(
    class = "p-3",
    mt_css,
    layout_columns(
      col_widths = c(3, 3, 6),
      card(card_body(selectInput(ns("temp"), "Temporada", choices = mt_opcoes))),
      card(mt_titulo("Resumo da temporada"), card_body(uiOutput(ns("info")))),
      card(mt_titulo("Tribos originais e resultado"),
           card_body(plotOutput(ns("g_tribos"), height = "340px")),
           full_screen = TRUE)
    ),
    card(mt_titulo("Caminho de cada participante pelas tribos"),
         card_body(mt_tabela(ns("tab_tribos"))),
         full_screen = TRUE),
    layout_columns(
      col_widths = c(6, 6),
      card(mt_titulo("Votos recebidos"),
           card_body(uiOutput(ns("ui_votos"))),
           full_screen = TRUE),
      card(mt_titulo("Votos do júri"),
           card_body(uiOutput(ns("aviso_juri")), uiOutput(ns("ui_juri"))),
           full_screen = TRUE)
    )
  )
}

resumoServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    info <- reactive(filter(mt_temporadas, season == as.integer(input$temp)))
    
    # uma linha por pessoa (o último registro de quem saiu mais de uma vez)
    elenco <- reactive({
      castaways %>%
        filter(season == as.integer(input$temp)) %>%
        arrange(order) %>%
        group_by(full_name) %>%
        slice_tail(n = 1) %>%
        ungroup() %>%
        mutate(
          tribo = coalesce(original_tribe, "Sem registro"),
          situacao = factor(case_when(
            result == "Sole Survivor" ~ "Vencedor(a)",
            grepl("runner-up", result, ignore.case = TRUE) ~ "Finalista",
            TRUE ~ "Saiu antes do final"),
            levels = c("Vencedor(a)", "Finalista", "Saiu antes do final")))
    })
    
    juri <- reactive(filter(jury_votes, season == as.integer(input$temp)))
    
    output$info <- renderUI({
      t <- info()
      vencedor <- filter(elenco(), situacao == "Vencedor(a)")
      tagList(
        mt_linha("Vencedor(a)", t$full_name),
        mt_linha("Tribo original", paste(vencedor$tribo, collapse = ", ")),
        mt_linha("Participantes", nrow(elenco())),
        mt_linha("Tribos originais",
                 n_distinct(elenco()$original_tribe, na.rm = TRUE)),
        mt_linha("Placar final", t$final_vote)
      )
    })
    
    output$g_tribos <- renderPlot({
      ggplot(count(elenco(), tribo, situacao), aes(n, tribo, fill = situacao)) +
        geom_col(position = position_stack(reverse = TRUE)) +
        geom_text(aes(label = n), position = position_stack(vjust = 0.5, reverse = TRUE),
                  colour = "#1a1a1a", fontface = "bold") +
        scale_fill_manual(values = c("Vencedor(a)" = "#F5B700", "Finalista" = "#E8793A",
                                     "Saiu antes do final" = "#9BB61B")) +
        scale_x_continuous(breaks = function(l) unique(floor(pretty(l)))) +
        labs(x = "Participantes", y = NULL, fill = NULL) +
        mt_tema_grafico
    }, bg = "transparent")
    
    output$tab_tribos <- renderTable({
      elenco() %>%
        arrange(tribo, desc(order)) %>%
        transmute(Participante = full_name,
                  `Tribo original` = tribo,
                  `1ª troca` = swapped_tribe,
                  `2ª troca` = swapped_tribe2,
                  `Tribo após a fusão` = merged_tribe,
                  Resultado = as.character(situacao))
    }, na = "-", width = "100%")
    
    output$ui_votos <- renderUI(
      plotOutput(ns("g_votos"), height = mt_altura(nrow(elenco()))))
    
    output$g_votos <- renderPlot({
      ggplot(elenco(), aes(total_votes_received, reorder(full_name, total_votes_received))) +
        geom_col(fill = "#9BB61B") +
        geom_text(aes(label = total_votes_received), hjust = -0.3, colour = "#ffffff") +
        scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
        labs(x = "Votos recebidos", y = NULL) +
        mt_tema_grafico
    }, bg = "transparent")
    
    output$aviso_juri <- renderUI({
      totais <- juri() %>% group_by(finalist) %>% summarise(v = sum(vote))
      placar <- paste(sort(totais$v, decreasing = TRUE), collapse = "-")
      if (placar != info()$final_vote)
        p(style = "color: #F5B700; font-weight: bold;",
          paste0("Atenção: os votos detalhados somam ", placar,
                 ", mas o placar final registrado é ", info()$final_vote, "."))
    })
    
    output$ui_juri <- renderUI(
      plotOutput(ns("g_juri"), height = mt_altura(n_distinct(juri()$castaway))))
    
    output$g_juri <- renderPlot({
      juri() %>%
        ggplot(aes(finalist, castaway, fill = vote == 1)) +
        geom_tile(colour = "#2B1719", linewidth = 1.5) +
        geom_text(aes(label = ifelse(vote == 1, "Votou", "")),
                  colour = "#1a1a1a", fontface = "bold") +
        scale_fill_manual(values = c("TRUE" = "#9BB61B",
                                     "FALSE" = scales::alpha("#FFFFFF", 0.08)),
                          guide = "none") +
        scale_x_discrete(position = "top") +
        labs(x = "Finalista", y = "Jurado(a)") +
        mt_tema_grafico + theme(panel.grid.major = element_blank())
    }, bg = "transparent")
  })
}

# ==== APP SEPARADO (no arquivo do grupo, não copie daqui para baixo) ====
# mesmo tema do arquivo do grupo
mt_tema_app <- bs_theme(fg = "#14B09A", primary = "#5C8D4E", 
                        info = "#6B5335", font_scale = NULL, `enable-gradients` = TRUE, 
                        `enable-shadows` = TRUE, preset = "solar", bg = "#2B1719",
                        "navbar-bg" = "#2B1719", "navbar-dark_brand_color" = "#1B3B2B",
                        "navbar-dark-color" = "#FFFFFF", "navbar-dark-active-color" = "#9BB61B",
                        "card-color" = "#2B1719", "card-cap-color" = "#2B1719") %>%
  bs_add_rules("
  #bslib-full-screen-overlay {
    background-color: #2B1719 !important;
  }

  .bslib-card[data-full-screen='true'],
  .bslib-card[data-full-screen='true'] > .card-body {
    background-color: transparent !important;
  }

  .bslib-full-screen-exit {
    color: #9BB61B !important;
  }

  .bslib-full-screen-enter {
    background-color: #2B1719 !important;
    color: #EAE6DF !important;
  }

  .card label,
  .card .control-label,
  .card .form-check-label,
  .card .shiny-input-container > label {
    color: #EAE6DF !important;
  }
")

ui <- page_navbar(
  title = tags$span("Survivors!",
                    style = "color: #ffffff; font-family: 'Georgia', serif; font-size: 1.4rem; font-weight: 1000;"),
  theme = mt_tema_app,
  inverse = TRUE,
  fillable = FALSE,
  nav_panel("Visão geral", overviewUI("visao")),
  nav_panel("Resumo da temporada", resumoUI("resumo"))
)

server <- function(input, output, session) {
  overviewServer("visao")
  resumoServer("resumo")
}

shinyApp(ui, server)