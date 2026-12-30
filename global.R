# instala automaticamente o que estiver faltando (só demora na primeira execução)
pacotes = c("DT", "dplyr", "rvest", "xml2", "readxl", "shiny", "sf", "plotly", "ggplot2", "leaflet",
            "jsonlite", "fuzzyjoin", "formattable", "shinydashboard", "leaflet.extras", "shinycustomloader")
faltando = pacotes[!pacotes %in% rownames(installed.packages())]
if (length(faltando) > 0) install.packages(faltando)

library(DT)
library(dplyr)
library(rvest)
library(xml2)
library(readxl)
library(shiny)
library(sf)
library(plotly)
library(ggplot2)
library(leaflet)
library(jsonlite)
library(fuzzyjoin)
library(formattable)
library(shinydashboard)
library(leaflet.extras)
library(shinycustomloader)


#coordenadas de cada estado
#informação necessária para addLabelOnlyMarkers em output$mapa_br
#FONTE: https://gist.github.com/ricardobeat/674646

lat_long_UFs = fromJSON("coordenadas.json", flatten=TRUE)
lat_long_UFs = lat_long_UFs[, c(1,3,4)]
names(lat_long_UFs)[1] = "uid"
names(lat_long_UFs)[2] = "lat"
names(lat_long_UFs)[3] = "long"

estados_uid = read_excel("estados_uid_template.xlsx")

#fonte de dados covid19
covid_csv = read.csv("https://raw.githubusercontent.com/wcota/covid19br/master/cases-brazil-total.csv")
covid_csv = covid_csv[, c(2,3,6,12)]
#covid_csv = covid_csv[-1,]
covid_csv = subset(covid_csv, state != "TOTAL") #linha desnecessária
covid_csv$state = as.character(covid_csv$state)
corona_brazil = estados_uid %>% regex_inner_join(covid_csv, by = c(state = "state"))
corona_brazil$state.x = as.character(corona_brazil$state.x)
corona_brazil$state.y = NULL
names(corona_brazil)[2] = "estado"
names(corona_brazil)[3] = "casos"
names(corona_brazil)[4] = "mortes"
names(corona_brazil)[5] = "recuperados"

corona_brazil[is.na(corona_brazil)] = 0

corona_brazil_obitos_freq = 100 * prop.table(corona_brazil$mortes)
corona_brazil = cbind(corona_brazil, obitos_perc = round(corona_brazil_obitos_freq, digits = 1))

total_confirmados = sum(corona_brazil$casos)
total_recuperados = sum(corona_brazil$recuperados)
total_obitos = sum(corona_brazil$mortes)
taxa_letalidade = (total_obitos * 100) / total_confirmados

total_confirmados = accounting(total_confirmados, format="d", big.mark=".", decimal.mark=",")
total_recuperados = accounting(total_recuperados, format="d", big.mark=".", decimal.mark=",")
total_obitos = accounting(total_obitos, format="d", big.mark=".", decimal.mark=",")
taxa_letalidade = paste0(format(taxa_letalidade, digits=2, decimal.mark=","), "%")

corona_brazil = left_join(corona_brazil, lat_long_UFs, by="uid")

shp = st_read("www/BRUFE250GC_SIR.shp", quiet=TRUE) # shp disponibilizado pelo IBGE
shp = st_transform(shp, 4326) # sistema de coordenadas esperado pelo leaflet
shp$CD_GEOCUF = as.numeric(as.character(shp$CD_GEOCUF))
mapa_corona = merge(shp, corona_brazil, by.x = "CD_GEOCUF", by.y = "uid") # merge dos dados da API com o shp

# população por UF (IBGE, Censo 2022), indexada pelo código da UF
populacao = c(
  "11" = 1581196, "12" = 830018, "13" = 3941613, "14" = 636707,
  "15" = 8120131, "16" = 733759, "17" = 1511460, "21" = 6776699,
  "22" = 3271199, "23" = 8794957, "24" = 3302729, "25" = 3974687,
  "26" = 9058931, "27" = 3127683, "28" = 2210004, "29" = 14141626,
  "31" = 20539989, "32" = 3833712, "33" = 16055174, "35" = 44411238,
  "41" = 11444380, "42" = 7610361, "43" = 10882965, "50" = 2757013,
  "51" = 3658649, "52" = 7056495, "53" = 2817381)

# valores numéricos para as visões do mapa
mapa_corona$obitos_100mil = 100000 * mapa_corona$mortes / unname(populacao[as.character(mapa_corona$CD_GEOCUF)])
mapa_corona$letalidade = ifelse(mapa_corona$casos > 0, 100 * mapa_corona$mortes / mapa_corona$casos, 0)

#atualização(22/11/2020): números ficaram extensos, é preciso vírgula
casos_mapa = accounting(mapa_corona$casos, format="d", big.mark=".", decimal.mark=",")
recuperados_mapa = accounting(mapa_corona$recuperados, format="d", big.mark=".", decimal.mark=",")
mortes_mapa = accounting(mapa_corona$mortes, format="d", big.mark=".", decimal.mark=",")

df_aux = data.frame(mapa_corona$NM_REGIAO, mapa_corona$casos)
names(df_aux) = c("Região", "Total de casos confirmados")

mapa_corona$obitos_perc = paste0(format(mapa_corona$obitos_perc, digits=2, decimal.mark=","), "%")

#avanço dos casos(acumulado)
covid_total_dia = read.csv("https://raw.githubusercontent.com/wcota/covid19br/master/cases-brazil-states.csv")
covid_total_dia = subset(covid_total_dia, state != "TOTAL") #linha desnecessária
covid_total_dia = covid_total_dia[, c(2,7,9,15)]
covid_total_dia[,1] = as.Date(covid_total_dia[,1])

names(covid_total_dia)[1] = "data"
names(covid_total_dia)[2] = "mortes"
names(covid_total_dia)[3] = "casos"
names(covid_total_dia)[4] = "recuperados"
covid_total_dia[is.na(covid_total_dia)] = 0

mortes_aux = covid_total_dia %>% group_by(data) %>% summarise(mortes = sum(mortes))
casos_aux = covid_total_dia %>% group_by(data) %>% summarise(casos = sum(casos))
casos_aux = casos_aux[,2]
recuperados_aux = covid_total_dia %>% group_by(data) %>% summarise(recuperados = sum(recuperados))
recuperados_aux = recuperados_aux[,2]
covid_total_dia = cbind(mortes_aux, casos_aux, recuperados_aux)


#avanço dos novos casos(por dia de notificação)
covid_novos_dia = read.csv("https://raw.githubusercontent.com/wcota/covid19br/master/cases-brazil-states.csv")
covid_novos_dia = subset(covid_novos_dia, state != "TOTAL") #linha desnecessária
covid_novos_dia = covid_novos_dia[, c(2,6,8)]
covid_novos_dia[,1] = as.Date(covid_novos_dia[,1])

names(covid_novos_dia)[1] = "data"
names(covid_novos_dia)[2] = "novas mortes"
names(covid_novos_dia)[3] = "novos casos"

nvs_mortes_aux = covid_novos_dia %>% group_by(data) %>% summarise(`novas mortes` = sum(`novas mortes`))
nvs_casos_aux = covid_novos_dia %>% group_by(data) %>% summarise(`novos casos` = sum(`novos casos`))
nvs_casos_aux = nvs_casos_aux[,2]
covid_novos_dia = cbind(nvs_mortes_aux, nvs_casos_aux)


#total de testes pra covid19 feitos no Brasil
testes_br = read.csv("https://raw.githubusercontent.com/wcota/covid19br/master/cases-brazil-total.csv")
testes_br = subset(testes_br, state == "TOTAL") #só essa linha interessa
testes_br = accounting(testes_br$tests, format="d", big.mark=".", decimal.mark=",")


# notícias sobre o corona - BBC Brasil, O Globo e UOL
# as páginas antigas dessas fontes não funcionam mais com o scraping original,
# então a busca é feita pelo RSS do Google Notícias, limitada ao período dos dados
buscar_noticias = function() {
  consulta = paste("coronavirus (site:bbc.com/portuguese OR site:oglobo.globo.com OR site:uol.com.br)",
                   "after:2020-02-25 before:2023-03-19")
  url = paste0("https://news.google.com/rss/search?q=", URLencode(consulta, reserved=TRUE),
               "&hl=pt-BR&gl=BR&ceid=BR:pt-419")
  itens = xml_find_all(read_xml(url), "//item")
  if (length(itens) == 0) stop("nenhuma notícia retornada")
  
  titulo = xml_text(xml_find_first(itens, "title"))
  link = xml_text(xml_find_first(itens, "link"))
  # pubDate vem em inglês, ex.: "Wed, 30 Sep 2020 07:00:00 GMT"
  partes = strsplit(xml_text(xml_find_first(itens, "pubDate")), " ")
  data = as.Date(sapply(partes, function(p) sprintf("%s-%02d-%s", p[4], match(p[3], month.abb), p[2])))
  
  noticias = paste0(titulo, "  |  ", format(data, "%d/%m/%Y"),
                    "  |  <a href='", link, "' target='_blank'>Acessar Notícia</a>")
  noticias[order(data, decreasing=TRUE)]
}

# se a busca falhar, o restante da dashboard continua funcionando
NOTICIAS = data.frame(tryCatch(buscar_noticias(), error = function(e) {
  message("Não foi possível carregar as notícias: ", conditionMessage(e))
  "Não foi possível carregar as notícias no momento."
}))
names(NOTICIAS) = "<span class='fontes-noticias'>Fontes: BBC Brasil, O Globo e UOL</span>"

#limpar memória
rm(list = subset(ls(), !(ls() %in% c("casos_mapa", "recuperados_mapa", "mortes_mapa", "corona_brazil", "covid_total_dia", "covid_novos_dia", "df_aux", "evolucao_json", "mapa_corona",
                                     "NOTICIAS", "taxa_letalidade", "testes_br", "total_confirmados", "total_recuperados", "total_obitos"))))