library(shiny)
library(bslib)
library(tidyverse)
library(plotly)
library(DT)

temporadas <- sort(unique(viewers$season))

regiao_de <- function(pais) {
  case_when(
    pais %in% c("Malaysia", "Thailand", "Cambodia", "China", "Philippines") ~ "Ásia",
    pais %in% c("Australia", "Polynesia", "Vanuatu", "Islands", "Cook Islands",
                "Samoa", "Fiji", "Palau") ~ "Oceania",
    pais %in% c("Kenya", "Gabon") ~ "África",
    pais %in% c("Brazil", "Panama", "Guatemala", "Nicaragua") ~ "Américas",
    TRUE ~ "Outras"
  )
}

preparar_temporadas <- function(dados) {
  dados %>%
    mutate(
      dias_gravacao    = as.numeric(filming_ended - filming_started) + 1,
      dias_exibicao    = as.numeric(ended - premiered),
      dias_ate_estreia = as.numeric(premiered - filming_ended),
      regiao           = regiao_de(country)
    )
}

preparar_elenco <- function(dados) {
  dados %>%
    mutate(
      resultado_grupo = case_when(
        str_detect(result, "Sole Survivor") ~ "Vencedor(a)",
        str_detect(result, "unner-up")      ~ "Finalista",
        !is.na(jury_status)                 ~ "Jurado",
        TRUE                                ~ "Eliminado(a) antes do júri"
      ),
      resultado_grupo = factor(resultado_grupo,
                               levels = c("Vencedor(a)", "Finalista", "Jurado", "Eliminado(a) antes do júri"))
    )
}

df_summary   <- summary %>% preparar_temporadas()
df_castaways <- castaways %>% preparar_elenco()

# Tema compartilhado

cores <- list(
  primaria   = "#C2410C",  
  secundaria = "#0F766E",  
  escura     = "#1F2A37",  
  destaque   = "#F5B700",  
  floresta   = "#0B3D3A", 
  areia      = "#FAF7F2",  
  neutra     = "#CBD5E1",  
  vazio      = "#EADFCB"   #bege pra aqueles que não tem participante, todas as outras cores são temporárias
)

tema_survivor <- bs_theme(
  version      = 5,
  bg           = cores$areia,
  fg           = cores$escura,
  primary      = cores$primaria,
  secondary    = cores$secundaria,
  dark         = cores$floresta,
  base_font    = font_google("Poppins"),
  heading_font = font_google("Poppins")
) %>%
  bs_add_rules(paste0("
    .navbar { background-color: ", cores$floresta, " !important; }
    .navbar .navbar-brand { color: #F5EFE0 !important; font-weight: 600; }
    .navbar .nav-link { color: #CFE3DF !important; }
    .navbar .nav-link.active {
      color: ", cores$destaque, " !important;
      border-bottom: 2px solid ", cores$destaque, ";
    }
    .sidebar { background-color: #F3EDE0 !important; }
    .card {
      background-color: #FFFFFF;
      border: none;
      box-shadow: 0 2px 10px rgba(31, 42, 55, 0.08);
    }
    .card-header { background-color: transparent; font-weight: 600; }
    .nav-tabs .nav-link.active {
      color: ", cores$primaria, ";
      border-bottom: 2px solid ", cores$primaria, ";
    }
    table.dataTable thead th {
      background-color: ", cores$floresta, ";
      color: #FFFFFF;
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
}
  "))

opcoes_dt <- list(
  pageLength = 10,
  scrollX    = TRUE,
  language   = list(url = "//cdn.datatables.net/plug-ins/1.13.6/i18n/pt-BR.json")
)


paleta <- function(n) {
  grDevices::colorRampPalette(
    c("#0F766E", "#5EAAA8", "#F5B700", "#E8590C", "#9A3412")
  )(max(n, 2))
}

estilo_plotly <- function(p) {
  p %>%
    layout(
      font          = list(family = "Poppins", color = cores$escura),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      hoverlabel    = list(font = list(family = "Poppins")),
      xaxis         = list(gridcolor = "#E9ECEF", zerolinecolor = "#E9ECEF"),
      yaxis         = list(gridcolor = "#E9ECEF", zerolinecolor = "#E9ECEF")
    ) %>%
    config(displaylogo = FALSE)
}

# primeira aba aba produção das temporadas
# coordenadas países
coords_pais <- data.frame(
  country = c("Malaysia", "Australia", "Kenya", "Polynesia", "Thailand", "Brazil",
              "Panama", "Vanuatu", "Guatemala", "China", "Palau", "Nicaragua",
              "Samoa", "Gabon", "Islands", "Cook Islands", "Philippines",
              "Cambodia", "Fiji"),
  lat = c(6.3, -19.0, 0.6, -8.9, 7.0, -3.0, 8.5, -17.7, 16.9, 29.3, 7.5, 12.5,
          -13.9, -1.0, -18.9, -18.9, 13.8, 10.7, -17.7),
  lon = c(117.0, 145.0, 37.9, -140.1, 99.0, -60.0, -79.0, 168.3, -89.9, 115.5,
          134.6, -87.0, -171.8, 11.5, -159.8, -159.8, 123.9, 103.3, 177.1)
)

metricas_globo <- c(
  "Número de temporadas"                      = "temporadas",
  "Intervalo médio gravação → estreia (dias)" = "gap_medio",
  "Primeira temporada gravada no país"        = "primeira"
)

ordem_tipo <- c("Novatos", "Veteranos", "Novatos e veteranos", "Outro")

mod_temporadas_ui <- function(id, dados) {
  ns <- NS(id)
  
  div(
    class = "p-3",
    
    card(
      card_body(
        layout_columns(
          col_widths = c(3, 3, 2, 2, 2),
          sliderInput(ns("temporadas"), "Temporadas",
                      min = min(dados$season), max = max(dados$season),
                      value = range(dados$season), step = 1, sep = ""),
          selectizeInput(ns("paises"), "País de gravação",
                         choices = sort(unique(dados$country)),
                         multiple = TRUE,
                         options = list(placeholder = "Todos os países")),
          selectInput(ns("metrica_globo"), "filtro das bolhas", choices = metricas_globo),
          radioButtons(ns("projecao"), "Mapa",
                       choices = c("Globo 3D" = "globo", "Plano" = "plano"),
                       inline = TRUE)
        )
      )
    ),
    
    card(
      full_screen = TRUE,
      card_header("Onde 'Survivor' foi gravado"),
      p(class = "text-muted px-3 mb-0",
        "Arraste para girar o globo. Tamanho da bolha = temporadas gravadas no país."),
      textOutput(ns("nota_mapa"), container = function(...) p(class = "text-muted px-3 mb-0", ...)),
      plotlyOutput(ns("globo"), height = "600px")
    ),
    
    card(
      full_screen = TRUE,
      card_header("Painel por país de gravação"),
      DTOutput(ns("tabela"))
    )
  )
}

mod_temporadas_server <- function(id, dados) {
  moduleServer(id, function(input, output, session) {
    
    filtrado <- reactive({
      req(input$temporadas)
      d <- dados %>%
        filter(season >= input$temporadas[1], season <= input$temporadas[2])
      if (!is.null(input$paises)) d <- d %>% filter(country %in% input$paises)
      if (!is.null(input$tipo))   d <- d %>% filter(tipo_elenco %in% input$tipo)
      d
    })
    
    # Países do filtro que não têm coordenada cadastrada
    output$nota_mapa <- renderText({
      sem <- setdiff(unique(filtrado()$country), coords_pais$country)
      if (length(sem) == 0) "" else
        paste("Sem coordenada no mapa (aparecem só na tabela):", paste(sem, collapse = ", "))
    })
    
    # globo 3d
    output$globo <- renderPlotly({
      d <- filtrado() %>% arrange(season); req(nrow(d) > 0)
      met <- input$metrica_globo
      rot <- names(metricas_globo)[metricas_globo == met]
      
      p <- d %>%
        group_by(country) %>%
        summarise(
          temporadas = n(),
          lista      = paste(season, collapse = ", "),
          local      = first(location),
          gap_medio  = round(mean(dias_ate_estreia, na.rm = TRUE)),
          primeira   = min(season),
          .groups = "drop"
        ) %>%
        left_join(coords_pais, by = "country") %>%
        filter(!is.na(lat))
      req(nrow(p) > 0)
      
      p$z   <- p[[met]]
      p$tam <- 14 + 5 * p$temporadas
      p$tip <- paste0("<b>", p$country, "</b><br>", p$local,
                      "<br>Temporadas (", p$temporadas, "): ", p$lista,
                      "<br>Intervalo médio até a estreia: ", p$gap_medio, " dias")
      
      proj <- if (input$projecao == "globo") {
        list(type = "orthographic", rotation = list(lon = 140, lat = -5))
      } else {
        list(type = "natural earth")
      }
      
      plot_ly(p, type = "scattergeo", mode = "markers",
              lat = ~lat, lon = ~lon, text = ~tip, hoverinfo = "text",
              marker = list(size = ~tam, color = ~z, colorscale = escala_calor,
                            showscale = TRUE, colorbar = list(title = rot, len = 0.7),
                            opacity = 0.92,
                            line = list(color = "white", width = 1.5))) %>%
        layout(geo = list(
          projection = proj,
          showland = TRUE, landcolor = "#E9E1D0",
          showocean = TRUE, oceancolor = "#D6ECEA",
          showcountries = TRUE, countrycolor = "#FFFFFF",
          showcoastlines = TRUE, coastlinecolor = "#C9BFA8",
          bgcolor = "rgba(0,0,0,0)"),
          margin = list(l = 0, r = 0, t = 0, b = 0)) %>%
        estilo_plotly()
    })
    
    # tabela
    output$tabela <- renderDT({
      d <- filtrado() %>% arrange(season); req(nrow(d) > 0)
      
      res <- d %>%
        group_by(country) %>%
        summarise(
          temporadas = n(),
          lista      = paste(season, collapse = ", "),
          locais     = paste(unique(location), collapse = " | "),
          gap        = round(mean(dias_ate_estreia, na.rm = TRUE)),
          grav       = round(mean(dias_gravacao, na.rm = TRUE), 1),
          .groups = "drop"
        ) %>%
        arrange(desc(temporadas), country) %>%
        select(
          "País"                                 = country,
          "Temporadas"                           = temporadas,
          "Quais temporadas"                     = lista,
          "Locais de gravação"                   = locais,
          "Intervalo médio até a estreia (dias)" = gap,
          "Duração média da gravação (dias)"     = grav
        )
      
      maxi <- function(x) max(1, x, na.rm = TRUE)
      barra <- function(tab, coluna, cor) {
        formatStyle(tab, coluna,
                    background = styleColorBar(c(0, maxi(res[[coluna]])), cor),
                    backgroundSize = "98% 70%",
                    backgroundRepeat = "no-repeat",
                    backgroundPosition = "center")
      }
      
      datatable(res, rownames = FALSE, class = "hover compact",
                options = modifyList(opcoes_dt, list(pageLength = 8, dom = "tp"))) %>%
        barra("Temporadas", "#F5B700") %>%
        barra("Intervalo médio até a estreia (dias)", "#9CCFC9") %>%
        barra("Duração média da gravação (dias)", "#E7D6BD")
    })
  })
}
# perfil do elenco
cores_res <- c(
  "Vencedor(a)"                = "#F5B700",  # todas as cores são temporárias
  "Finalista"                  = "#C2410C",  
  "Jurado"                     = "#0F766E",  
  "Eliminado(a) antes do júri" = "#CBD5E1"   
)

escala_calor <- list(
  list(0,    "#FFF7E6"),
  list(0.25, "#FDD069"),
  list(0.5,  "#F28C28"),
  list(0.75, "#C2410C"),
  list(1,    "#7C2D12")
)

metricas_mapa <- c(
  "Número de participantes" = "participantes",
  "Idade média"             = "idade_media",
  "% que chegou ao júri"    = "pct_juri",
  "Número de vencedores"    = "vencedores"
)

# Resume o elenco por estado 
resumir_estados <- function(d) {
  d %>%
    filter(!is.na(state)) %>%
    mutate(sigla = ifelse(state == "District of Columbia", "DC",
                          state.abb[match(state, state.name)])) %>%
    filter(!is.na(sigla)) %>%
    group_by(state, sigla) %>%
    summarise(
      participantes = n(),
      idade_media   = round(mean(age, na.rm = TRUE), 1),
      vencedores    = sum(resultado_grupo == "Vencedor(a)"),
      pct_juri      = round(mean(resultado_grupo != "Eliminado(a) antes do júri") * 100, 1),
      .groups = "drop"
    )
}
mod_elenco_ui <- function(id, dados) {
  ns <- NS(id)
  idades <- range(dados$age, na.rm = TRUE)
  
  layout_sidebar(
    sidebar = sidebar(
      title = "Filtros",
      sliderInput(ns("temporadas"), "Temporadas",
                  min = min(dados$season), max = max(dados$season),
                  value = range(dados$season), step = 1, sep = ""),
      sliderInput(ns("idade"), "Faixa de idade",
                  min = idades[1], max = idades[2], value = idades, step = 1),
      selectizeInput(ns("personalidade"), "Tipo de personalidade",
                     choices = sort(unique(na.omit(dados$personality_type))),
                     multiple = TRUE,
                     options = list(placeholder = "Todos os tipos")),
      selectizeInput(ns("resultado"), "Resultado",
                     choices = names(cores_res),
                     multiple = TRUE,
                     options = list(placeholder = "Todos os resultados")),
      hr(),
      selectInput(ns("metrica_mapa"), "Mapa: o que colorir", choices = metricas_mapa),
      radioButtons(ns("modo_calor"), "Grade: mostrar",
                   choices = c("Percentual da linha" = "pct", "Número de pessoas" = "n")),
      checkboxInput(ns("pontos"), "Violino: mostrar cada participante", value = TRUE)
    ),
    
    layout_columns(
      fill = FALSE,
      value_box("Participantes", textOutput(ns("vb_n")), theme = "primary"),
      value_box("Idade média", textOutput(ns("vb_media")), theme = "secondary"),
      value_box("Estado mais frequente", textOutput(ns("vb_estado")), theme = "dark"),
      value_box("Personalidade mais comum", textOutput(ns("vb_pers")), theme = "primary")
    ),
    
    navset_card_tab(
      full_screen = TRUE,
      title = "Quem participa de 'Survivor'?",
      
      nav_panel(
        "De onde vêm",
        p(class = "text-muted",
          "Mapa de calor dos estados de origem. Passe o mouse para ver os detalhes de cada estado. Estados em bege não tiveram participantes com os filtros atuais."),
        plotlyOutput(ns("mapa"), height = "460px"),
        h6("Ranking de estados"),
        DTOutput(ns("tabela_estados"))
      ),
      
      nav_panel(
        "Personalidade × resultado",
        p(class = "text-muted",
          "Cada linha é um tipo de personalidade. A cor mostra a intensidade relativa dentro de cada coluna; os números são os valores reais."),
        plotlyOutput(ns("mapa_calor"), height = "600px"),
        h6("Resumo por tipo de personalidade"),
        DTOutput(ns("tabela_pers"))
      ),
      
      nav_panel(
        "Idade e resultado",
        p(class = "text-muted",
          "Distribuição de idade de quem venceu, chegou à final, ao júri ou foi eliminado antes. A linha tracejada é a média."),
        plotlyOutput(ns("violino"), height = "460px"),
        h6("Participantes"),
        DTOutput(ns("tabela"))
      )
    )
  )
}

mod_elenco_server <- function(id, dados) {
  moduleServer(id, function(input, output, session) {
    
    filtrado <- reactive({
      req(input$temporadas, input$idade)
      d <- dados %>%
        filter(season >= input$temporadas[1], season <= input$temporadas[2],
               age >= input$idade[1], age <= input$idade[2])
      if (!is.null(input$personalidade)) {
        d <- d %>% filter(personality_type %in% input$personalidade)
      }
      if (!is.null(input$resultado)) {
        d <- d %>% filter(resultado_grupo %in% input$resultado)
      }
      d
    })
    
    por_estado <- reactive(resumir_estados(filtrado()))
    
    # caixas de resumo
    output$vb_n <- renderText(nrow(filtrado()))
    
    output$vb_media <- renderText({
      d <- filtrado(); req(nrow(d) > 0)
      paste(round(mean(d$age, na.rm = TRUE), 1), "anos")
    })
    
    output$vb_estado <- renderText({
      est <- na.omit(filtrado()$state); req(length(est) > 0)
      names(sort(table(est), decreasing = TRUE))[1]
    })
    
    output$vb_pers <- renderText({
      p <- na.omit(filtrado()$personality_type); req(length(p) > 0)
      names(sort(table(p), decreasing = TRUE))[1]
    })
    
    # heatmap
    output$mapa <- renderPlotly({
      e <- por_estado(); req(nrow(e) > 0)
      met <- input$metrica_mapa
      rot <- names(metricas_mapa)[metricas_mapa == met]
      e$z <- e[[met]]
      e$tip <- paste0("<b>", e$state, "</b><br>",
                      "Participantes: ", e$participantes, "<br>",
                      "Idade média: ", e$idade_media, " anos<br>",
                      "Chegaram ao júri: ", e$pct_juri, "%<br>",
                      "Vencedores: ", e$vencedores)
      
      # aqueles que estão sem nenhum participante no filtro atual
      todos <- data.frame(
        sigla = c(state.abb, "DC"),
        state = c(state.name, "District of Columbia")
      )
      vazios <- todos %>% filter(!sigla %in% e$sigla)
      vazios$z <- 0
      vazios$tip <- paste0("<b>", vazios$state, "</b><br>Sem participantes")
      
      p <- plot_ly()
      
      # c1 estados sem participantes 
      if (nrow(vazios) > 0) {
        p <- p %>%
          add_trace(data = vazios, type = "choropleth", locationmode = "USA-states",
                    locations = ~sigla, z = ~z,
                    colorscale = list(list(0, cores$vazio), list(1, cores$vazio)),
                    showscale = FALSE, text = ~tip, hoverinfo = "text",
                    marker = list(line = list(color = "white", width = 1)))
      }
      
      # c2 estados com participantes (escala de calor)
      p %>%
        add_trace(data = e, type = "choropleth", locationmode = "USA-states",
                  locations = ~sigla, z = ~z, text = ~tip, hoverinfo = "text",
                  colorscale = escala_calor,
                  marker = list(line = list(color = "white", width = 1)),
                  colorbar = list(title = rot)) %>%
        layout(geo = list(scope = "usa",
                          projection = list(type = "albers usa"),
                          showlakes = TRUE, lakecolor = "#FFFFFF",
                          bgcolor = "rgba(0,0,0,0)", landcolor = cores$vazio),
               margin = list(l = 0, r = 0, t = 0, b = 0)) %>%
        estilo_plotly()
    })
    
    output$tabela_estados <- renderDT({
      d <- por_estado() %>%
        arrange(desc(participantes)) %>%
        select(
          "Estado"               = state,
          "Participantes"        = participantes,
          "Idade média"          = idade_media,
          "Vencedores"           = vencedores,
          "% que chegou ao júri" = pct_juri
        )
      datatable(d, rownames = FALSE, options = opcoes_dt)
    })
    
    # grade de calor 
    output$mapa_calor <- renderPlotly({
      d <- filtrado() %>% filter(!is.na(personality_type)); req(nrow(d) > 0)
      niveis <- names(cores_res)
      modo <- input$modo_calor
      
      cont <- d %>%
        mutate(resultado_grupo = as.character(resultado_grupo)) %>%
        count(personality_type, resultado_grupo) %>%
        tidyr::complete(personality_type, resultado_grupo = niveis, fill = list(n = 0)) %>%
        group_by(personality_type) %>%
        mutate(total = sum(n), pct = n / total * 100) %>%
        ungroup()
      
      cont$valor <- if (modo == "pct") cont$pct else cont$n
      cont <- cont %>%
        group_by(resultado_grupo) %>%
        mutate(intensidade = ifelse(max(valor) > 0, valor / max(valor), 0)) %>%
        ungroup()
      
      cont$rotulo <- if (modo == "pct") paste0(round(cont$valor), "%") else as.character(cont$n)
      cont$tip <- paste0("<b>", cont$personality_type, "</b><br>",
                         cont$resultado_grupo, ": ", cont$n, " de ", cont$total,
                         " (", round(cont$pct, 1), "%)")
      
      ordem <- cont %>% distinct(personality_type, total) %>%
        arrange(desc(total)) %>% pull(personality_type)
      
      anot <- lapply(seq_len(nrow(cont)), function(i) {
        list(x = cont$resultado_grupo[i], y = cont$personality_type[i],
             text = cont$rotulo[i], showarrow = FALSE,
             font = list(size = 12,
                         color = if (cont$intensidade[i] > 0.55) "white" else cores$escura))
      })
      
      plot_ly(cont, x = ~resultado_grupo, y = ~personality_type, z = ~intensidade,
              type = "heatmap", colorscale = escala_calor, showscale = FALSE,
              xgap = 3, ygap = 3, text = ~tip, hoverinfo = "text") %>%
        layout(annotations = anot,
               xaxis = list(title = "", side = "top",
                            categoryorder = "array", categoryarray = niveis),
               yaxis = list(title = "", categoryorder = "array",
                            categoryarray = rev(ordem))) %>%
        estilo_plotly()
    })
    
    output$tabela_pers <- renderDT({
      d <- filtrado() %>%
        filter(!is.na(personality_type)) %>%
        group_by(personality_type) %>%
        summarise(
          participantes = n(),
          vencedores    = sum(resultado_grupo == "Vencedor(a)"),
          finalistas    = sum(resultado_grupo == "Finalista"),
          jurados       = sum(resultado_grupo == "Jurado"),
          pct_juri      = round(mean(resultado_grupo != "Eliminado(a) antes do júri") * 100, 1),
          .groups = "drop"
        ) %>%
        arrange(desc(participantes)) %>%
        select(
          "Personalidade"        = personality_type,
          "Participantes"        = participantes,
          "Vencedores"           = vencedores,
          "Finalistas"           = finalistas,
          "Jurados"              = jurados,
          "% que chegou ao júri" = pct_juri
        )
      datatable(d, rownames = FALSE, options = opcoes_dt)
    })
    
    # violino 
    output$violino <- renderPlotly({
      d <- filtrado() %>% filter(!is.na(age)); req(nrow(d) > 0)
      d$grupo <- as.character(d$resultado_grupo)
      d$tip <- paste0(d$full_name, " (temp. ", d$season, ")")
      
      plot_ly(d, x = ~grupo, y = ~age, color = ~grupo, colors = cores_res,
              type = "violin",
              box = list(visible = TRUE),
              meanline = list(visible = TRUE),
              points = if (isTRUE(input$pontos)) "all" else FALSE,
              jitter = 0.35, pointpos = 0,
              marker = list(opacity = 0.5, size = 4),
              text = ~tip, hoverinfo = "y+text") %>%
        layout(showlegend = FALSE,
               xaxis = list(title = "", categoryorder = "array",
                            categoryarray = names(cores_res)),
               yaxis = list(title = "Idade")) %>%
        estilo_plotly()
    })
    
    output$tabela <- renderDT({
      d <- filtrado() %>%
        arrange(season, order) %>%
        select(
          "Temporada"         = season,
          "Participante"      = full_name,
          "Idade"             = age,
          "Cidade"            = city,
          "Estado"            = state,
          "Personalidade"     = personality_type,
          "Resultado"         = result,
          "Dia da eliminação" = day,
          "Votos recebidos"   = total_votes_received
        )
      datatable(d, rownames = FALSE, options = opcoes_dt)
    })
  })
}
# ==== PARTE DO MATHEUS: Visão geral e Resumo da temporada ====
# Todos os objetos começam com "mt_" para não conflitar com o código do grupo.
# ---- Dados ----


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

# ==== FIM DA PARTE DO MATHEUS ====


ui <- page_navbar(
  title = tags$span(
    "Survivors!",
    style = "color: #ffffff; font-family: 'Georgia', serif; font-size: 1.4rem;
    font-weight: 1000; text-align: center;"
  ),
  theme = bs_theme(fg = "#14B09A", primary = "#5C8D4E", 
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
"),
  inverse = TRUE,
  fillable = FALSE,
  
  
  
  #PAINEL 1 um ------------------------------------------------------------------------------------------
  
  nav_panel("Visão geral", overviewUI("visao")),
  
  #PAINEL 2 dois ------------------------------------------------------------------------------------------
  
  tabPanel("Audiência por temporada",
           sidebarLayout(
             sidebarPanel(
               selectizeInput("temps_aud", "Temporadas:", choices = temporadas,
                              selected = c(1, 20, 40), multiple = TRUE)
             ),
             mainPanel(
               uiOutput("medias_aud"),
               plotOutput("plot_audiencia", click = "click_ep"),
               helpText("Clique em um ponto para ver os detalhes do episódio."),
               uiOutput("info_episodio")
             )
           )
  ),
  
  
  
  #PAINEL 3 tres ------------------------------------------------------------------------------------------
  
  tabPanel("Estreia, final e reunião",
           sidebarLayout(
             sidebarPanel(
               radioButtons("var_y", "Comparar a audiência da estreia com:",
                            choices = c("Final" = "viewers_finale",
                                        "Reunião" = "viewers_reunion",
                                        "Média da temporada" = "viewers_mean")),
               checkboxInput("mostrar_reta", "Mostrar reta de regressão", TRUE),
               radioButtons("metodo_cor", "Método de correlação:",
                            choices = c("Pearson" = "pearson", "Spearman" = "spearman")),
               sliderInput("temp_min", "Usar temporadas a partir da:",
                           min = min(temporadas), max = max(temporadas) - 5,
                           value = min(temporadas), step = 1)
             ),
             mainPanel(
               plotOutput("plot_estreia", click = "click_temp"),
               helpText("Clique em um ponto para ver os detalhes da temporada."),
               uiOutput("info_temporada"),
               uiOutput("cor_estreia")
             ))),
  
  #PAINEL 4 quatro ----------------------------------------------------------------------------------------------------
  
  nav_panel("Produção das temporadas", mod_temporadas_ui("temporadas", df_summary)),
  
  #PAINEL 5 cinco ------------------------------------------------------------------------------------------
  
  nav_panel("Perfil do elenco", mod_elenco_ui("elenco", df_castaways)),
  
  #PAINEL 6 seis ------------------------------------------------------------------------------------------
  
  nav_panel("Resumo da temporada", resumoUI("resumo")),
  
  #PAINEL 7 sete ------------------------------------------------------------------------------------------
  
  nav_panel(title = "Desafios",
            layout_columns(
              col_widths = c(3,3,6),
              card(
                card_body(
                  selectInput(
                    inputId = "Desa",
                    choices = unique(challenges$season_name),
                    selected = "Survivor: Borneo",
                    label = "Temporada"
                  ),
                  radioButtons(
                    inputId = "EixoTempo",
                    label = "Eixo temporal",
                    choices = c("Episódio" = "episode", "Dia da temporada" = "day"),
                    selected = "episode"
                  ),
                  selectInput(
                    inputId = "DesafioP",
                    label = "Desafio",
                    choices = c("Todos" = "Todos", sort(unique(na.omit(challenges$challenge_type)))),
                    selected = "Todos"
                  ),
                  checkboxInput(
                    inputId = "Outronao",
                    label = "Desligar Valor 'Outro'",
                    value = FALSE
                  ))),
              card(
                card_header(tags$div(
                  "Resumo do Ganhador",
                  style = "width: 100%; text-align: center; font-size: 1.6rem; font-weight: bold; color: white;"
                )),
                card_body(
                  p(style = "color: #EAE6DF; font-weight: bold;","Temporada - ", textOutput("nome_Temp", inline = TRUE)),
                  p(style = "color: #EAE6DF; font-weight: bold;","Ganhador - ", textOutput("nome_Venc", inline = TRUE)),
                  p(style = "color: #EAE6DF; font-weight: bold;","Idade - ", textOutput("Idade", inline = TRUE)),
                  p(style = "color: #EAE6DF; font-weight: bold;","País do Ganhador - ", textOutput("nome_PVenc", inline = TRUE)),
                  p(style = "color: #EAE6DF; font-weight: bold;","Personalidade do Ganhador - ", textOutput("Venc_pers", inline = TRUE)),
                  p(style = "color: #EAE6DF; font-weight: bold;","Tribo Original - ", textOutput("Tribs_v", inline = TRUE))
                )),
              
              card(card_body(plotOutput("Grafico_desafio",)),full_screen = TRUE)),
            layout_columns(
              card(card_body(plotlyOutput("Grafico_Tempo")),full_screen = TRUE),
              card(card_body(plotOutput("Grafico_ranking")),full_screen = TRUE))
            
            
            
            
            
            
            
            
            
            
            
            
            
            
  ),
  
  #PAINEL 8 oito ------------------------------------------------------------------------------------------
  
  nav_panel(title = "Oito",
            layout_columns(
              card(card_header(
                tags$div(
                  "TITULO CARD 1",
                  style = "width: 100%; text-align: center; font-size: 1.4rem; font-weight: bold;"
                )),
                
                card_body(p("lorem ipsum dolor sit amet")),
                
                full_screen = TRUE),
              layout_columns(
                card(card_header(
                  tags$div(
                    "TITULO CARD 2",
                    style = "width: 100%; text-align: center; font-size: 1.4rem; font-weight: bold;"
                  )),
                  
                  card_body(p("lorem ipsum dolor sit amet")),
                  
                  full_screen = TRUE),
                
                card(card_header(
                  tags$div(
                    "TITULO CARD 3",
                    style = "width: 100%; text-align: center; font-size: 1.4rem; font-weight: bold;"
                  )),
                  
                  card_body(p("lorem ipsum dolor sit amet")),
                  
                  full_screen = TRUE)
              )),
            layout_columns(
              card(card_header(
                tags$div(
                  "TITULO CARD 4",
                  style = "width: 100%; text-align: center; font-size: 1.4rem; font-weight: bold;"
                )),
                
                card_body(p("lorem ipsum dolor sit amet")),
                
                full_screen = TRUE),
              card(card_header(
                tags$div(
                  "TITULO CARD 5",
                  style = "width: 100%; text-align: center; font-size: 1.4rem; font-weight: bold;"
                )),
                
                card_body(p("lorem ipsum dolor sit amet")),
                
                full_screen = TRUE))
            
            
            
            
            
            
            
            
            
            
            
            
            
            
  ),
  
  #PAINEL 9 nove ------------------------------------------------------------------------------------------
  
  nav_panel(title = "Nove",
            layout_columns(
              card(card_header(
                tags$div(
                  "TITULO CARD 1",
                  style = "width: 100%; text-align: center; font-size: 1.4rem; font-weight: bold;"
                )),
                
                card_body(p("lorem ipsum dolor sit amet")),
                
                full_screen = TRUE),
              layout_columns(
                card(card_header(
                  tags$div(
                    "TITULO CARD 2",
                    style = "width: 100%; text-align: center; font-size: 1.4rem; font-weight: bold;"
                  )),
                  
                  card_body(p("lorem ipsum dolor sit amet")),
                  
                  full_screen = TRUE),
                
                card(card_header(
                  tags$div(
                    "TITULO CARD 3",
                    style = "width: 100%; text-align: center; font-size: 1.4rem; font-weight: bold;"
                  )),
                  
                  card_body(p("lorem ipsum dolor sit amet")),
                  
                  full_screen = TRUE)
              )),
            layout_columns(
              card(card_header(
                tags$div(
                  "TITULO CARD 4",
                  style = "width: 100%; text-align: center; font-size: 1.4rem; font-weight: bold;"
                )),
                
                card_body(p("lorem ipsum dolor sit amet")),
                
                full_screen = TRUE),
              card(card_header(
                tags$div(
                  "TITULO CARD 5",
                  style = "width: 100%; text-align: center; font-size: 1.4rem; font-weight: bold;"
                )),
                
                card_body(p("lorem ipsum dolor sit amet")),
                
                full_screen = TRUE))
            
            
            
            
            
            
            
            
            
            
            
            
            
            
  ),
  
  #PAINEL 10 dez ------------------------------------------------------------------------------------------
  
  nav_panel(title = "Dez",
            layout_columns(
              card(card_header(
                tags$div(
                  "TITULO CARD 1",
                  style = "width: 100%; text-align: center; font-size: 1.4rem; font-weight: bold;"
                )),
                
                card_body(p("lorem ipsum dolor sit amet")),
                
                full_screen = TRUE),
              layout_columns(
                card(card_header(
                  tags$div(
                    "TITULO CARD 2",
                    style = "width: 100%; text-align: center; font-size: 1.4rem; font-weight: bold;"
                  )),
                  
                  card_body(p("lorem ipsum dolor sit amet")),
                  
                  full_screen = TRUE),
                
                card(card_header(
                  tags$div(
                    "TITULO CARD 3",
                    style = "width: 100%; text-align: center; font-size: 1.4rem; font-weight: bold;"
                  )),
                  
                  card_body(p("lorem ipsum dolor sit amet")),
                  
                  full_screen = TRUE)
              )),
            layout_columns(
              card(card_header(
                tags$div(
                  "TITULO CARD 4",
                  style = "width: 100%; text-align: center; font-size: 1.4rem; font-weight: bold;"
                )),
                
                card_body(p("lorem ipsum dolor sit amet")),
                
                full_screen = TRUE),
              card(card_header(
                tags$div(
                  "TITULO CARD 5",
                  style = "width: 100%; text-align: center; font-size: 1.4rem; font-weight: bold;"
                )),
                
                card_body(p("lorem ipsum dolor sit amet")),
                
                full_screen = TRUE))
            
            
            
            
            
            
            
            
            
            
            
            
            
            
  ),
  
  
  
  
  
  
  
  nav_spacer(),
  
  #DA PRA COLOCAR LINKS AQUI, É DA ABA QUE FICA LA NO CANTO SUPERIOR DIREITO
  
  nav_menu(
    title = "Links",
    align = "right",
    nav_item(tags$a("Posit", href = "https://posit.co")),
    nav_item(tags$a("Shiny", href = "https://shiny.posit.co"))
  )
)

server <- function(input, output, session) {
  
  #PAINEL 2 E 3 DOIS E TRES INICIO************************************************************************************************
  # audiência por temporada 
  dados_aud <- reactive({
    req(input$temps_aud)
    viewers %>%
      filter(season %in% input$temps_aud) %>%
      mutate(temporada = factor(season))
  })
  
  # Visor com as médias das temporadas selecionadas
  output$medias_aud <- renderUI({
    d <- dados_aud()
    media_viewers <- mean(d$viewers, na.rm = TRUE)
    media_nota    <- mean(d$rating_18_49, na.rm = TRUE)
    
    caixa <- function(valor, legenda) {
      div(
        style = "flex:1; text-align:center; padding:12px; background:#f5f5f5;
                 border-radius:8px;",
        div(style = "font-size:40px; font-weight:bold; line-height:1;", valor),
        div(style = "font-size:14px; color:#666; margin-top:6px;", legenda)
      )
    }
    
    n_temp <- n_distinct(d$season)
    div(
      style = "margin-bottom:15px;",
      div(
        style = "display:flex; gap:12px;",
        caixa(format(round(media_viewers, 2), nsmall = 2),
              "Média de audiência (milhões)"),
        caixa(format(round(media_nota, 2), nsmall = 2),
              "Média da nota (rating 18-49)")
      ),
      div(style = "font-size:12px; color:#888; margin-top:4px; text-align:center;",
          paste0("Baseado em ", n_temp, ifelse(n_temp == 1, " temporada", " temporadas"),
                 " (", nrow(d), " episódios)"))
    )
  })
  
  output$plot_audiencia <- renderPlot({
    ggplot(dados_aud(), aes(episode, viewers, color = temporada, group = temporada)) +
      geom_line() + geom_point(size = 3) +
      labs(x = "Episódio", y = "Audiência (milhões)", color = "Temporada") +
      theme_minimal(base_size = 14)
  })
  
  # Detalhes do episódio clicado
  output$info_episodio <- renderUI({
    req(input$click_ep)
    ep <- nearPoints(dados_aud(), input$click_ep,
                     xvar = "episode", yvar = "viewers",
                     threshold = 15, maxpoints = 1)
    req(nrow(ep) == 1)
    
    wellPanel(
      fluidRow(
        column(5,
               if (tem_img) {
                 tags$img(src = arquivo_img, style = "max-width:100%; border-radius:6px;")
               } else {
                 div(style = "padding:30px; text-align:center; background:#eee; border-radius:6px;",
                     em("Imagem não encontrada:"), br(), code(paste0("www/", arquivo_img)))
               }
        ),
        column(7,
               h4(ep$title),
               p(strong("Temporada: "), ep$season, " (", ep$season_name, ")"),
               p(strong("Episódio na temporada: "), ep$episode,
                 " | ", strong("Episódio geral: "), ep$episode_number_overall),
               p(strong("Data de exibição: "), format(ep$episode_date, "%d/%m/%Y")),
               p(strong("Audiência: "), ep$viewers, " milhões"),
               p(strong("Rating (18-49): "), ep$rating_18_49),
               p(strong("Share (18-49): "), ep$share_18_49)
        )
      )
    )
  })
  
  # estreia, final e reunião
  dados_estreia <- reactive({
    df_summary %>%
      filter(season >= input$temp_min) %>%
      drop_na(viewers_premier, all_of(input$var_y))
  })
  
  output$plot_estreia <- renderPlot({
    p <- ggplot(dados_estreia(), aes(viewers_premier, .data[[input$var_y]], color = season)) +
      geom_point(size = 3) +
      geom_text(aes(label = season), vjust = -0.8, size = 3, show.legend = FALSE) +
      scale_color_viridis_c() +
      labs(x = "Audiência da estreia (milhões)", y = input$var_y, color = "Temporada") +
      theme_minimal(base_size = 14)
    if (input$mostrar_reta) p <- p + geom_smooth(method = "lm", se = TRUE, color = "black")
    p
  })
  
  # Detalhes da temporada clicada
  output$info_temporada <- renderUI({
    req(input$click_temp)
    t <- nearPoints(dados_estreia(), input$click_temp,
                    xvar = "viewers_premier", yvar = input$var_y,
                    threshold = 15, maxpoints = 1)
    req(nrow(t) == 1)
    
    wellPanel(
      h4(paste0("Temporada ", t$season, ": ", t$season_name)),
      p(strong("Local: "), t$location, " (", t$country, ")"),
      p(strong("Formato das tribos: "), t$tribe_setup),
      p(strong("Vencedor(a): "), t$full_name),
      p(strong("Audiência da estreia: "), t$viewers_premier, " milhões"),
      p(strong("Audiência do final: "), t$viewers_finale, " milhões"),
      p(strong("Audiência da reunião: "), t$viewers_reunion, " milhões")
    )
  })
  
  # Número da correlação em destaque
  output$cor_estreia <- renderUI({
    d <- dados_estreia()
    req(nrow(d) >= 3)
    r <- cor(d$viewers_premier, d[[input$var_y]], method = input$metodo_cor)
    
    div(
      style = "text-align:center; padding:15px; margin-top:10px;
               background:#f5f5f5; border-radius:8px;",
      div(style = "font-size:56px; font-weight:bold; line-height:1;",
          format(round(r, 2), nsmall = 2)),
      div(style = "font-size:14px; color:#666; margin-top:6px;",
          paste("Correlação de", tools::toTitleCase(input$metodo_cor)))
    )
  })
  #PAINEL 2 E 3 DOIS E TRES FIM************************************************************************************************
  
  #PAINEL 4 E 5 QUATRO E CINCO***********************************************************************************************
  
  mod_temporadas_server("temporadas", df_summary)
  mod_elenco_server("elenco", df_castaways)
  
  #PAINEL SETE 7 INICIO***********************************************************************************************
  
  #grafico desafio------------------------------------------------------------------------------------------------------------
  
  output$Grafico_desafio <- renderPlot({
    req(input$Desa)
    filtrodesafio <- challenges %>%
      filter(season_name == input$Desa) %>%
      distinct(season, episode, day, winning_tribe, .keep_all = TRUE)
    
    if (input$DesafioP != "Todos") {
      filtrodesafio <- filtrodesafio %>% filter(challenge_type == input$DesafioP)
    }
    if (input$Outronao != FALSE) {
      filtrodesafio <- filtrodesafio %>% filter_out(winning_tribe == 'Outro')
    }
    
    ggplot(filtrodesafio) +
      aes(x = winning_tribe) +
      labs(title = paste0("Vitórias por Tribo - ", input$Desa), x = "Tribos", y = "Vitórias",) +
      geom_bar(fill = "#1C58C2") +
      geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.1, color = "White", fontface = "bold", size.unit = "cm", size = 0.5) +
      theme_minimal() +
      theme(
        axis.text.y = element_text(face = "bold", size = 12L, color = "#ffffff"),
        axis.text.x = element_text(face = "bold", size = 12L, color = "#ffffff"),
        axis.title.x = element_text(face = "bold", size = 12L, color = "LightBlue"),
        axis.title.y = element_text(face = "bold", size = 12L, color = "LightBlue"),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = "transparent", colour = NA),
        plot.background = element_rect(fill = "transparent", colour = NA),
        legend.background = element_rect(fill = "transparent", colour = NA),
        legend.box.background = element_rect(fill = "transparent", colour = NA),
        title = element_text(color = "White", face = "bold")
        
      ) +
      facet_wrap(vars(season_name), scales = "free")
  }, bg = "transparent")
  
  #grafico tempo -------------------------------------------------------------------------------------------------------------
  
  output$Grafico_Tempo <- renderPlotly({
    req(input$Desa, input$EixoTempo, input$DesafioP)
    
    base_tempo <- challenges %>%
      filter(season_name == input$Desa)
    
    if (input$DesafioP != "Todos") {
      base_tempo <- base_tempo %>% filter(challenge_type == input$DesafioP)
    }
    if (input$Outronao != FALSE) {
      base_tempo <- base_tempo %>% filter_out(winning_tribe == "Outro")
    }
    
    rotulo_tempo <- if (input$EixoTempo == "day") "Dia da temporada" else "Episódio"
    
    Vitorias_tempo <- base_tempo %>%
      distinct(season, episode, day, winning_tribe, .keep_all = TRUE) %>%
      arrange(.data[[input$EixoTempo]], episode, day) %>%
      group_by(winning_tribe) %>%
      mutate(
        vitorias_acumuladas = row_number(),
        tooltip_txt = paste0(
          "<b>", rotulo_tempo, ":</b> ", .data[[input$EixoTempo]], "<br>",
          "<b>Vitórias acumuladas:</b> ", vitorias_acumuladas, "<br>",
          "<b>Tribo:</b> ", winning_tribe
        )
      ) %>%
      ungroup()
    
    p <- ggplot(
      Vitorias_tempo,
      aes(
        x = .data[[input$EixoTempo]],
        y = vitorias_acumuladas,
        color = winning_tribe,
        group = winning_tribe
      )
    ) +
      geom_step(linewidth = 1) +
      geom_point(aes(text = tooltip_txt), size = 2.5) +
      labs(
        x = rotulo_tempo,
        y = "Vitórias acumuladas",
        color = "Tribo",
        title = paste0("Evolução das vitórias - ", input$DesafioP)
      ) +
      theme_minimal() +
      theme(
        panel.background = element_rect(fill = "transparent", colour = NA),
        plot.background = element_rect(fill = "transparent", colour = NA),
        legend.background = element_rect(fill = "transparent", colour = NA),
        legend.box.background = element_rect(fill = "transparent", colour = NA),
        text = element_text(colour = "#ffffff", face = "bold"),
        axis.text.y = element_text(face = "bold", size = 12L, color = "#ffffff"),
        axis.text.x = element_text(face = "bold", size = 12L, color = "#ffffff"),
        panel.grid = element_line(
          color = scales::alpha("#FFFFFF", 0.10),
          linewidth = 0.3
        )
      )
    
    ggplotly(p, tooltip = "text") %>%
      layout(
        hoverlabel = list(
          bgcolor = "#2B1719",
          bordercolor = "#9BB61B",
          align = "left",
          font = list(color = "#EAE6DF", size = 13)
        )
      )
  })
  
  #grafico ranking ---------------------------------------------------------------------------------------------------------
  output$Grafico_ranking <- renderPlot({
    req(input$Desa, input$DesafioP)
    
    dados_filtrados <- challenges %>%
      filter(season_name == input$Desa)
    
    if (input$DesafioP != "Todos") {
      dados_filtrados <- dados_filtrados %>%
        filter(challenge_type == input$DesafioP)
    }
    
    if (isTRUE(input$Outronao)) {
      dados_filtrados <- dados_filtrados %>%
        filter(winners != "Outro")
    }
    
    ranking_jogadores <- dados_filtrados %>%
      distinct(season, episode, day, challenge_type, winners, .keep_all = TRUE) %>%
      count(winners, challenge_type, name = "n_vitorias") %>%
      group_by(winners) %>%
      mutate(total = sum(n_vitorias)) %>%
      ungroup()
    
    top_jogadores <- ranking_jogadores %>%
      distinct(winners, total) %>%
      arrange(desc(total), winners) %>%
      slice_head(n = 15) %>%
      pull(winners)
    
    ranking_jogadores <- ranking_jogadores %>%
      filter(winners %in% top_jogadores)
    
    req(nrow(ranking_jogadores) > 0)
    
    totais <- ranking_jogadores %>%
      distinct(winners, total)
    
    ggplot(
      ranking_jogadores,
      aes(x = reorder(winners, total), y = n_vitorias, fill = challenge_type)
    ) +
      geom_col(position = "stack", width = 0.7, color = "black") +
      geom_text(
        data = totais,
        aes(x = winners, y = total, label = total),
        hjust = -0.3,
        fontface = "bold",
        inherit.aes = FALSE,
        color = "white"
      ) +
      coord_flip() +
      scale_fill_manual(
        values = c("reward" = "#3aacc9", "immunity" = "#3ac99e"),
        labels = c("reward" = "Recompensa", "immunity" = "Imunidade"),
        name = "Tipo"
      ) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
      labs(
        title = paste("Ranking de vitórias por jogador —", input$Desa),
        x = NULL,
        y = "Vitórias"
      ) +
      theme_minimal() +
      theme(
        panel.background = element_rect(fill = "transparent", colour = NA),
        plot.background = element_rect(fill = "transparent", colour = NA),
        legend.background = element_rect(fill = "transparent", colour = NA),
        legend.box.background = element_rect(fill = "transparent", colour = NA),
        text = element_text(colour = "#ffffff", face = "bold"),
        axis.text.y = element_text(face = "bold", size = 12L, color = "#ffffff"),
        axis.text.x = element_text(face = "bold", size = 12L, color = "#ffffff"),
        panel.grid = element_line(
          color = scales::alpha("#FFFFFF", 0.10),
          linewidth = 0.3
        )
      )
  }, bg = "transparent")
  
  #atribuiçoes extras -------------------------------------------------------------------------------- nome da temporada
  output$nome_Temp <- renderText({
    req(input$Desa)
    input$Desa })
  #--------------------------------------------------------------------------------------------------- nome do vencedor
  output$nome_Venc <- renderText({
    req(input$Desa)
    summary$full_name[summary$season_name == input$Desa] })
  #--------------------------------------------------------------------------------------------------- nome do pais do vencedor
  output$nome_PVenc <- renderText({
    req(input$Desa)
    summary$country[summary$season_name == input$Desa] }) 
  
  #--------------------------------------------------------------------------------------------------- personalidade do vencedor
  output$Venc_pers <- renderText({
    req(input$Desa)
    NomesVencs <- summary$full_name[summary$season_name == input$Desa]
    castaways$personality_type[castaways$season_name == input$Desa & castaways$full_name == NomesVencs] })
  #--------------------------------------------------------------------------------------------------- Idade
  output$Idade <- renderText({
    req(input$Desa)
    NomesVencs <- summary$full_name[summary$season_name == input$Desa]
    castaways$age[castaways$season_name == input$Desa & castaways$full_name == NomesVencs] })
  #--------------------------------------------------------------------------------------------------- Tribo do vencedor
  output$Tribs_v <- renderText({
    req(input$Desa)
    NomesVencs <- summary$full_name[summary$season_name == input$Desa]
    castaways$original_tribe[castaways$season_name == input$Desa & castaways$full_name == NomesVencs] })
  #PAINEL SETE 7 FIM ***********************************************************************************************
  
  # PARTE DO MATHEUS
  overviewServer("visao")
  resumoServer("resumo")
  
}

shinyApp(ui, server)