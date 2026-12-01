library(shiny)
library(tidyverse)
library(plotly)
library(bslib)
library(DT)

#ABA 1 - trabalhando com os dados

jury_votes <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2021/2021-06-01/jury_votes.csv",
  show_col_types = FALSE
  )

resumo_finais <- jury_votes %>%
  group_by(season, season_name, finalist) %>%
  summarise(votos = sum(vote)) %>%
  ungroup() %>%
  group_by(season, season_name) %>%
  summarise(
    n_finalistas = n(),
    formato_final = ifelse(n_finalistas == 2, "Final 2", "Final 3"),
    total_votos = sum(votos),
    votos_vencedor = max(votos),
    votos_segundo = sort(votos, decreasing = TRUE) [2],
    margem = votos_vencedor - votos_segundo,
    pct_vencedor = round((votos_vencedor / total_votos) * 100, 1)
  ) %>%
    ungroup() %>%
  mutate(
    tipo_vitoria = case_when(
    pct_vencedor == 100 ~ "Unânime (100%)",
    margem == 1 ~ "Apertada (dif. de 1 voto)",
    TRUE ~ "Normal"
  
  )
  )

#ABA 2 - trabalhando com os dados

castaways <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2021/2021-06-01/castaways.csv",
  show_col_types = FALSE
)

elenco_status <- castaways %>%
  arrange(season, order) %>%
  group_by(season, season_name, full_name) %>%
  slice_tail(n = 1) %>% # remover duplicatas
  ungroup() %>%
  arrange(full_name, season) %>%
  group_by(full_name) %>%
  mutate(
    num_participacao = row_number(),
    status_jogador = ifelse(num_participacao == 1, "Novato", "Veterano")
  ) %>%
  ungroup()

resumo_vet <- elenco_status %>%
  group_by(season, season_name) %>%
  summarise(
    total_elenco = n(),
    n_novatos = sum(status_jogador == "Novato"),
    n_veteranos = sum(status_jogador == "Veterano"),
    pct_veteranos = round((n_veteranos / total_elenco) * 100, 1),
    vencedor = first(full_name[result == "Sole Survivor"]),
    vencedor_tipo = first(status_jogador[result == "Sole Survivor"])
  ) %>%
  ungroup() %>%
  mutate(
    tipo_temporada = case_when(
      n_veteranos == 0 ~ "Só novatos",
      n_novatos == 0 ~ "Só veteranos",
      TRUE ~ "Mista"
    )
  )

#Tabela - opções DT

opcoes_dt <- list(
  pageLength = 10,
  scrollX    = TRUE,
  language   = list(url = "//cdn.datatables.net/plug-ins/1.13.6/i18n/pt-BR.json")
)

#UI
ui <- page_navbar(
  title = "Survivor | 40 temporadas em dados",
  fillable = FALSE,

#ABA 1 - Disputa nas Finais    
  nav_panel(
    "Disputa nas finais",
    layout_sidebar(
      sidebar = sidebar(
      title = "Filtros",
      sliderInput(
        inputId = "f_temporadas",
        label = "Temporadas",
        min = 1, max = 40, value = c(1,40)
      ),
        checkboxGroupInput(
          inputId = "f_formato",
          label = "Formato da Final:",
          choices = c("Final 2", "Final 3"),
          selected = c("Final 2", "Final 3")
          )
         ),
      #resumo KPIS
      layout_columns(
        fill = FALSE,
        value_box("Temporadas no filtro", textOutput("vb_n")),
        value_box("Média % do vencedor", textOutput("vb_media")),
        value_box("Unânimes | Apertadas", textOutput("vb_extremos"))
      ),
      # Card gráfico 1
      card(
        full_screen = TRUE,
        card_header("Percentual de votos do vencedor por temporada"),
        p("Passe o mouse sobre as barras para ver o placar e a diferença para o 2° lugar."),
        plotlyOutput("graf_temporadas")
      ),
      #card gráfico 2
      card(
        full_screen = TRUE,
        card_header("Distribuição por tipo de vitória"),
        p("Compare Final com 2 ou 3 participantes no filtro ao lado para ver como muda a taxa de vitórias unânimes e apertadas"),
        plotlyOutput("graf_tipos")
      ), 
      
      # Card da Tabela interativa
      card(
        full_screen = TRUE,
        card_header("Detalhamento das finais"),
        DTOutput("tabela_finais")
      
       )
     )
   ),
  
  #ABA 2 - Novatos vs  Veteranos
  nav_panel(
    "Novatos vs. Veteranos",
    layout_sidebar(
      sidebar = sidebar(
        title = "Filtros",
        sliderInput(
          inputId = "vet_temp",
          label = "Temporadas",
          min = 1, max = 40, value = c(1, 40)
        ),
        checkboxGroupInput(
          inputId = "vet_tipo",
          label = "Tipo de temporada",
          choices = c("Só novatos", "Mista", "Só veteranos"),
          selected = c("Só novatos", "Mista", "Só veteranos")
        )
      ),
      #Resumo KPIS
      layout_columns(
        fill = FALSE,
        value_box("Temporadas no filtro", textOutput("vet_vb_n")),
        value_box(
          "Veteranos campeões (Mistas - quando há veteranos e novatos participando)",
          textOutput("vet_vb_mistas")
        )
      ),
      # card do gráfico de linhas
      card(
        full_screen = TRUE,
        card_header("% de veteranos no elenco e quem venceu cada temporada"),
        p("A linha mostra a parcela de veteranos no elenco; a cor do ponto indica se o campeão foi Novato ou Veterano."),
        plotlyOutput("vet_graf_evolucao")
      ),
      #card da tabela interativa
      card(
        full_screen = TRUE,
        card_header ("Detalhamento por temporada"),
        DTOutput("vet_tabela")
      )
    )
  )
  
  
)


server <- function(input, output, session) {
  
  #ABA 1 - Finais
  
  dados_filtrados <- reactive({
    resumo_finais %>%
      filter(
        season >= input$f_temporadas[1],
        season <= input$f_temporadas[2],
        formato_final %in% input$f_formato
      )
  })
  
  #Kpis
  output$vb_n <- renderText({
    nrow(dados_filtrados())
  })
  
  output$vb_media <- renderText({
    df <- dados_filtrados()
    req(nrow(df)>0)
    paste0(round(mean(df$pct_vencedor),1),"%")
  })
  
  output$vb_extremos <- renderText({
    df <- dados_filtrados()
    req(nrow(df)>0)
    paste0(sum(df$pct_vencedor == 100), " | ", sum(df$margem == 1))
  })
  
  #Gráfico 1: Colunas por temporada
  output$graf_temporadas <- renderPlotly({
    df <- dados_filtrados()
    req(nrow(df) > 0)
    
    p <- ggplot(df) +
      aes(
        x = season,
        y = pct_vencedor,
        fill = tipo_vitoria,
        text = paste0(
          "<b>Temporada ", season, ": ", season_name, "</b><br>",
          "Formato: ", formato_final, "<br>",
          "Tipo: ", tipo_vitoria, "<br>",
          "Vencedor: ", pct_vencedor, "% (", votos_vencedor, " de ", total_votos, " votos)<br>",
          "Diferença p/ 2º lugar: ", margem, " voto(s)"
        )
      ) +
      geom_col() +
      labs(
        x = "Temporada",
        y = "% de votos do vencedor",
        fill = "Tipo de vitória"
      ) +
      theme_minimal()
      
    ggplotly(p, tooltip = "text")
    
  })
  
  #Gráfico 2: Barras horizontais
  output$graf_tipos <- renderPlotly({
    df <- dados_filtrados()
    req(nrow(df) > 0)
    
    resumo_tipos <- df%>%
      count(tipo_vitoria) %>%
      mutate(pct = round((n / sum(n)) * 100,1))
    
    p <- ggplot(resumo_tipos) +
      aes(
        x = reorder(tipo_vitoria, pct),
        y = pct,
        fill = tipo_vitoria,
        text = paste0(
          "<b>", tipo_vitoria, "</b><br>",
          n, " temporadas (", pct, "%)"
        )
      ) +
      geom_col()+
      coord_flip()+
      labs(
        x = "",
        y = "Porcentagem de temporadas (%)",
        fill = "Tipo de vitória"
      )+
      theme_minimal()
    
    ggplotly(p, tooltip = "text")
    

    
  })

  # Tabela interativa DT
  output$tabela_finais <- renderDT({
    df <- dados_filtrados()
    req(nrow(df) > 0)
    
    tab <- df %>%
      arrange(season) %>%
      select(
        "Temporada"      = season,
        "Nome"           = season_name,
        "Formato"        = formato_final,
        "Jurados"        = total_votos,
        "Votos vencedor" = votos_vencedor,
        "Margem"         = margem,
        "% Vencedor"     = pct_vencedor,
        "Tipo de vitória" = tipo_vitoria
      )
  
  
  
    datatable(tab, rownames = FALSE, class = "hover compact", options = opcoes_dt)
  })

  # ABA 2 - Novatos vs Veteranos
  
  vet_temp_filt <- reactive({
    req(input$vet_tipo)
    resumo_vet %>%
      filter(
        season >= input$vet_temp[1],
        season <= input$vet_temp[2],
        tipo_temporada %in% input$vet_tipo
      )
  })
  
  output$vet_vb_n <- renderText({
    nrow(vet_temp_filt())
  })

  output$vet_vb_mistas <- renderText({
    df <- vet_temp_filt() %>% filter(tipo_temporada == "Mista")
    if (nrow(df) == 0) return ("Sem mistas")
    n_vet <- sum(df$vencedor_tipo == "Veterano", na.rm = TRUE)
    pct <- round((n_vet / nrow(df)) * 100, 1)
    paste0(n_vet, " de ", nrow(df), " (", pct, "%)")
  })
  
  output$vet_graf_evolucao <- renderPlotly({
    df <- vet_temp_filt()
    req(nrow(df) > 0)
  
    # GRÁFICO DE LINHAS  
    p <- ggplot(df, aes(x = season, y = pct_veteranos))+
      geom_line()+
      geom_point(
        aes(
          color = vencedor_tipo,
          text = paste0(
            "<b>Temporada ", season, ": ", season_name, "</b><br>",
            "Tipo: ", tipo_temporada, "<br>",
            "Veteranos no elenco: ", n_veteranos, " de ", total_elenco, " (", pct_veteranos, "%)<br>",
            "Campeão(ã): ", vencedor, " (<b>", vencedor_tipo, "</b>)"
          )
        ),
        size = 3.5
      ) +
      labs(
        x = "Temporada",
        y = "% de veteranos no elenco",
        color = "Quem venceu?"
      ) +
          theme_minimal()
        
        ggplotly(p, tooltip = "text")
  })
    output$vet_tabela <- renderDT({
      df <- vet_temp_filt()
      req(nrow(df) > 0)
      
      tab <- df %>%
        arrange(season) %>%
        select(
          "Temporada"      = season,
          "Nome"           = season_name,
          "Tipo"           = tipo_temporada,
          "Total elenco"   = total_elenco,
          "Novatos"        = n_novatos,
          "Veteranos"      = n_veteranos,
          "% Veteranos"    = pct_veteranos,
          "Campeão(ã)"     = vencedor,
          "Status campeão" = vencedor_tipo
        )
      
      datatable(tab, rownames = FALSE, class = "hover compact", options = opcoes_dt)
    

    })
    
}

shinyApp(ui, server)