options(scipen=999)

shinyServer(function(input, output, session) {
  
  output$confirmados <- renderValueBox({
    valueBox(
      total_confirmados, "Total de casos confirmados", icon = icon("chart-line"),
      color = "aqua"
    )
  })
  
  output$obitos <- renderValueBox({
    valueBox(
      total_obitos, "Total de óbitos", icon = icon("chart-line"),
      color = "red"
    )
  })
  
  output$recuperados <- renderValueBox({
    valueBox(
      total_recuperados, "Total de recuperados", icon = icon("chart-line"),
      color = "green"
    )
  })
  
  output$titulo_mapa = renderText({
    visao = switch(input$visao_mapa,
                   perc = "% dos óbitos do país por UF",
                   por_100mil = "Óbitos por 100 mil habitantes por UF",
                   letalidade = "Letalidade por UF")
    paste0("Brasil - ", visao, " | Letalidade: ", taxa_letalidade)
  })
  
  output$mapa_br = renderLeaflet({
    
    decimal = function(x) formatC(x, format = "f", digits = 1, decimal.mark = ",")
    
    # valores usados nas cores e nos rótulos, conforme a visão escolhida
    valores = switch(input$visao_mapa,
                     perc = as.numeric(mapa_corona$mortes),
                     por_100mil = mapa_corona$obitos_100mil,
                     letalidade = mapa_corona$letalidade)
    rotulos = switch(input$visao_mapa,
                     perc = mapa_corona$obitos_perc,
                     por_100mil = formatC(valores, format = "f", digits = 0, big.mark = ".", decimal.mark = ","),
                     letalidade = paste0(decimal(valores), "%"))
    
    cores_mapa = colorQuantile(c("#FFF5F0", "#FEE0D2", "#FCBBA1", "#FC9272", "#FB6A4A", "#EF3B2C"), #paleta Reds sem os tons "#CB181D" "#99000D"
                               domain = unique(valores), n=5)
    
    legenda = paste0("<strong>Estado: </strong>", 
                     mapa_corona$estado,
                     "<br><strong>Mortes: </strong>",
                     mortes_mapa,
                     "<br><strong>Confirmados: </strong>", 
                     casos_mapa,
                     "<br><strong>Recuperados: </strong>", 
                     recuperados_mapa)
    
    mapa = leaflet(mapa_corona, options = leafletOptions(zoomControl = TRUE, minZoom = 4, maxZoom = 4.5, dragging = TRUE)) %>%
      addPolygons(fillColor = cores_mapa(valores), 
                  fillOpacity = 0.9, 
                  color = "#4F4F4F", #contornos
                  weight = 1, 
                  popup = legenda) %>%
      addProviderTiles("Esri.WorldPhysical") %>% # o servidor de mapas da Stamen foi desativado
      addLabelOnlyMarkers(~long, ~lat, label = rotulos, 
                          labelOptions = labelOptions(noHide = T, direction = 'center', textOnly = T,
                                                      style = list("font-size" = "13px"))) %>% suspendScroll()
    
    mapa
    
  })
  
  output$dados_corona = downloadHandler(
    filename = function() {
      paste("covid19-UFs", Sys.Date(), ".csv", sep="")
    },
    content = function(file) {
      write.csv(corona_brazil[, c(1:5)], file)
    }
  )
  
  
  output$acumulado = renderPlotly({
    milhar = function(x) format(x, big.mark = ".", decimal.mark = ",", trim = TRUE, scientific = FALSE)
    # texto exibido ao passar o mouse, ex.: "Óbitos: 699.310"
    dica = function(nome, valores) paste0("Data: ", format(covid_total_dia$data, "%d/%m/%Y"),
                                          "<br>", nome, ": ", milhar(valores))
    
    g1 = ggplot(covid_total_dia) +
      geom_line(aes(x = data, y = mortes, group = 1, text = dica("Óbitos", mortes)), color='red') +
      geom_line(aes(x = data, y = casos, group = 1, text = dica("Confirmados", casos)), color='blue') +
      geom_line(aes(x = data, y = recuperados, group = 1, text = dica("Recuperados", recuperados)), color='#008000') +
      
      labs(x = "Dias do mês", y = "Confirmados, recuperados e óbitos") +
      scale_x_date(date_labels = '%m/%y', breaks = "3 months") +
      # eixo em milhões: "10 mi" no lugar de 10000000
      scale_y_continuous(labels = function(x) ifelse(x == 0, "0", paste(milhar(x / 1e6), "mi"))) +
      ggtitle("") +
      theme_minimal()
    ggplotly(g1, tooltip = "text")
  })
  
  
  # média móvel de 7 dias: mais de mil barras diárias não cabem na largura da tela.
  # o valor de cada dia continua disponível ao passar o mouse
  grafico_diario = function(valores, cor, titulo_y) {
    media = as.numeric(stats::filter(valores, rep(1/7, 7), sides = 1))
    milhar = function(x) format(round(x), big.mark = ".", decimal.mark = ",", trim = TRUE)
    plot_ly(x = covid_novos_dia$data, y = media, type = "scatter", mode = "lines",
            fill = "tozeroy", fillcolor = toRGB(cor, 0.25), line = list(color = cor, width = 1.5),
            text = paste0("Data: ", format(covid_novos_dia$data, "%d/%m/%Y"),
                          "<br>No dia: ", milhar(valores),
                          "<br>Média de 7 dias: ", milhar(media)),
            hoverinfo = "text") %>%
      layout(separators = ",.", xaxis = list(title = "Data", tickformat = "%m/%y", dtick = "M3"),
             yaxis = list(title = paste(titulo_y, "(média de 7 dias)")))
  }
  
  output$obitos_dia = renderPlotly({
    grafico_diario(covid_novos_dia$`novas mortes`, "red", "Óbitos novos")
  })
  
  
  output$casos_novos_dia = renderPlotly({
    grafico_diario(covid_novos_dia$`novos casos`, "blue", "Casos novos")
  })
  
  output$casos_regiao = renderPlotly({
    regioes = aggregate(df_aux["Total de casos confirmados"], df_aux["Região"], sum)
    names(regioes) = c("regiao", "casos")
    regioes = regioes[order(regioes$casos), ] # a maior fica no topo
    percentual = paste0(format(round(100 * regioes$casos / sum(regioes$casos), 1), decimal.mark = ",", trim = TRUE), "%")
    plot_ly(x = regioes$casos, y = factor(regioes$regiao, levels = regioes$regiao),
            type = "bar", orientation = "h", marker = list(color = "#1f77b4"),
            text = percentual, textposition = "outside", cliponaxis = FALSE,
            hovertext = paste0(regioes$regiao, ": ", format(regioes$casos, big.mark = ".", decimal.mark = ",", trim = TRUE), " casos"),
            hoverinfo = "text") %>%
      layout(separators = ",.", xaxis = list(title = "", range = c(0, max(regioes$casos) * 1.2)),
             yaxis = list(title = ""), margin = list(l = 100))
  })
  
  output$noticias_br =  DT::renderDT({NOTICIAS}, escape = FALSE)
  
})