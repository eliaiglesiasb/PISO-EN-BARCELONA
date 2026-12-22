library(shiny)
library(shinydashboard)
library(tidyverse)
library(plotly)
library(leaflet)
library(sf)
library(reactable)

alquiler_original <- read_delim("Datos/Taula estadistica.csv",
                                delim = ";",
                                na = "-",
                                locale = locale(encoding = "latin1"),
                                col_types = cols(.default = "c"))

head(alquiler_original)
str(alquiler_original)
unique(alquiler_original$Territorio)

distritos <- c("Ciutat Vella", "Eixample", "Sants-Montjuïc", "Les Corts",
               "Sarrià-Sant Gervasi", "Gràcia", "Horta-Guinardó", "Nou Barris",
               "Sant Andreu", "Sant Martí")

alquiler <- alquiler_original %>%
  pivot_longer(cols = -Territorio, names_to = "anyo", values_to = "alquiler") %>%
  rename(territorio = Territorio) %>%
  mutate(
    anyo = as.numeric(anyo),
    alquiler = as.numeric(str_replace(alquiler, ",", ".")),
    nivel = case_when(
      territorio %in% c("Catalunya", "Metropolità de Barcelona", "Barcelona") ~ "Ámbito general",
      territorio == "Sant Andreu (Barrio)" ~ "Barrio",
      territorio == "Sant Andreu (Distrito)" ~ "Distrito",
      territorio %in% distritos ~ "Distrito",
      TRUE ~ "Barrio"
    ),
    territorio = str_remove(territorio, " \\((Barrio|Distrito)\\)$"),
    territorio = str_remove(territorio, " - AEI.*$"),
    territorio = str_squish(territorio),
    territorio = case_when(
      territorio == "el Poble Sec" ~ "el Poble-sec",
      TRUE ~ territorio
    )
  ) %>%
  filter(!is.na(alquiler))

alquiler %>%
  group_by(nivel) %>%
  summarise(territorios = n_distinct(territorio), desde = min(anyo), hasta = max(anyo))



barrios <- st_read("Datos/barris.geojson", quiet = TRUE) %>%
  select(codi_barri = BARRI, codi_districte = DISTRICTE, barrio = NOM) %>%
  mutate(distrito = distritos[as.numeric(codi_districte)]) %>%
  arrange(codi_barri)

nombres_alquiler <- unique(alquiler$territorio[alquiler$nivel == "Barrio"])
setdiff(nombres_alquiler, barrios$barrio)
setdiff(barrios$barrio, nombres_alquiler)


renta_secciones <- read_csv("Datos/renta_secciones_bcn.csv",
                            col_types = cols(tract_code = "c", district_code = "c",
                                             mun_code = "c", prov_code = "c"))
demografia_secciones <- read_csv("Datos/demografia_secciones_bcn.csv",
                                 col_types = cols(tract_code = "c", district_code = "c",
                                                  mun_code = "c", prov_code = "c"))

secciones_barrios <- read_csv("Datos/secciones_barrios.csv", col_types = cols(.default = "c")) %>%
  mutate(tract_code = str_c("08019", DISTRICTE, SEC_CENS)) %>%
  select(tract_code, codi_barri = BARRI)

renta_unida <- renta_secciones %>%
  select(tract_code, anyo = year, net_income_hh, net_income_pc) %>%
  left_join(demografia_secciones %>%
              select(tract_code, anyo = year, population, mean_hh_size),
            by = c("tract_code", "anyo")) %>%
  left_join(secciones_barrios, by = "tract_code") %>%
  mutate(hogares = population / mean_hh_size)

renta_unida %>% filter(is.na(net_income_hh))
renta_unida <- renta_unida %>% filter(!is.na(net_income_hh) & !is.na(net_income_pc))

renta_barrios <- renta_unida %>%
  group_by(codi_barri, anyo) %>%
  summarise(renta_hogar = sum(net_income_hh * hogares) / sum(hogares),
            renta_persona = sum(net_income_pc * population) / sum(population),
            poblacion = sum(population),
            .groups = "drop")

renta_ciudad <- renta_unida %>%
  group_by(anyo) %>%
  summarise(renta_hogar = sum(net_income_hh * hogares) / sum(hogares),
            renta_persona = sum(net_income_pc * population) / sum(population))

datos_barrios <- alquiler %>%
  filter(nivel == "Barrio") %>%
  select(barrio = territorio, anyo, alquiler) %>%
  left_join(barrios %>% st_drop_geometry() %>% select(codi_barri, barrio, distrito),
            by = "barrio") %>%
  left_join(renta_barrios, by = c("codi_barri", "anyo")) %>%
  mutate(esfuerzo = alquiler * 12 / renta_hogar * 100,
         esfuerzo_solo = alquiler * 12 / renta_persona * 100) %>%
  relocate(codi_barri, barrio, distrito)

datos_ciudad <- alquiler %>%
  filter(territorio == "Barcelona") %>%
  select(anyo, alquiler) %>%
  inner_join(renta_ciudad, by = "anyo") %>%
  mutate(esfuerzo = alquiler * 12 / renta_hogar * 100,
         esfuerzo_solo = alquiler * 12 / renta_persona * 100)

summary(datos_barrios)

contratos <- read_delim("Datos/Contractes-i-preus-lloguer-mitja.csv",
                        delim = ";",
                        col_types = cols(.default = "c")) %>%
  select(periodo = row, variable = col, valor = value) %>%
  mutate(
    valor = as.numeric(str_replace(valor, ",", ".")),
    trimestre = as.numeric(str_extract(periodo, "(?<=T)\\d")),
    anyo = as.numeric(str_extract(periodo, "\\d{4}$")),
    variable = case_when(
      str_detect(variable, "contractes") ~ "contratos",
      TRUE ~ "alquiler"
    )
  ) %>%
  pivot_wider(names_from = variable, values_from = valor) %>%
  arrange(anyo, trimestre)

head(contratos)

ciudades <- read_delim("Datos/VariaconAnualAlquiler.csv",
                       delim = ";",
                       col_types = cols(.default = "c"),
                       name_repair = "minimal") %>%
  set_names(c("ciudad", "var_anual", "var_2015_2024")) %>%
  mutate(across(starts_with("var"), ~ as.numeric(str_replace(., ",", "."))))

head(ciudades)

## TESTIMONIOS: una fila por persona.
## La zona es el barrio o el distrito, escrito igual que en el mapa.
testimonios <- tribble(
  ~nombre, ~zona, ~contexto, ~cita,
  
  "Luca Ragaglini",
  "Eixample",
  "Estudiante italiano de Erasmus y coautor del reportaje, llegó a Barcelona a finales de agosto de 2026. Había solicitado alojamiento en la Vila Universitària de la UAB, pero quedó en lista de espera y terminó optando por una habitación en un coliving en la ciudad.",
  "Tras entrar en la lista de espera de la Vila Universitària de la UAB, tuve muchas dificultades para encontrar alojamiento. Solo para permanecer en la lista de espera tuve que abonar una fianza de 300 euros, sin tener ninguna garantía de conseguir una plaza. Por este motivo, decidí buscar alojamiento por mi cuenta y solicitar la devolución de ese dinero. Sin embargo, los precios de las habitaciones en Barcelona eran muy elevados, superando los 600 euros mensuales incluso en barrios como el Raval. Finalmente, encontré alojamiento en el Eixample, en pleno centro de Barcelona, ya que las demás alternativas tampoco resultaban convenientes: ofrecían precios elevados y, en muchos casos, estaban situadas lejos tanto del centro de Barcelona como del campus universitario de Bellaterra.",
  
  "Testimonio anónimo",
  "Sant Andreu",
  "Barcelonés de 24 años que ha preferido no revelar su identidad. Estudia un máster, trabaja a media jornada y vive con sus padres en Sant Andreu. Quería independizarse sin salir de la ciudad, pero ha terminado aplazándolo.",
  "Nací en Barcelona y siempre pensé que podría quedarme a vivir aquí. Empecé mirando pisos para mí solo, pero con los precios del alquiler que vi, lo descarté enseguida. Después busqué habitación y tampoco me salían las cuentas: rondaban los 600 euros, sin contar la fianza y los gastos. Con un sueldo de media jornada, se me iría casi todo en dormir fuera de casa. Sé que no soy el único, tengo compañeros en la misma situación, que también siguen en casa de sus padres porque no pueden pagar un alquiler. Tengo la suerte de poder seguir viviendo con ellos, pero a mi edad me gustaría que fuera una elección y no la única opción."
)


## AQUI SOTA COMENÇA LA APP ÈLIA

azul <- "#3344dd"
naranja <- "#f4632a"
verde <- "#12a37a"
violeta <- "#b455d6"
gris <- "#c3c7d4"

numero <- function(x, decimales = 0) {
  format(round(x, decimales), big.mark = ".", decimal.mark = ",",
         nsmall = decimales, trim = TRUE, scientific = FALSE)
}
euros <- function(x) paste(numero(x), "€")
porcentaje <- function(x, decimales = 0) paste0(numero(x, decimales), " %")

tema <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.text = element_text(color = "#55587a"),
        axis.title = element_text(size = 9, color = "#55587a"))

variables_mapa <- c("Alquiler medio (€/mes)" = "alquiler",
                    "Renta media por hogar (€/año)" = "renta_hogar",
                    "% de la renta del hogar que se va en alquiler" = "esfuerzo",
                    "% de la renta si vives solo/a" = "esfuerzo_solo")

territorios <- list(
  "Ámbito general" = c("Catalunya", "Metropolità de Barcelona"),
  "Distritos" = sort(unique(alquiler$territorio[alquiler$nivel == "Distrito"]))
)

ultimo_completo <- 2025

tarjeta_testimonio <- function(nombre, zona, contexto, cita) {
  
  # Sant Andreu es distrito y barrio a la vez: si coinciden, usamos el distrito
  dato <- alquiler %>%
    filter(territorio == zona, anyo == ultimo_completo) %>%
    arrange(desc(nivel)) %>%
    slice(1)
  
  shinydashboard::box(
    width = 12,
    h3(nombre, style = "margin-top:0px;"),
    p(contexto),
    p(class = "cita", paste0("«", cita, "»")),
    if (nrow(dato) == 1) {
      p(class = "nota", paste0("Alquiler medio de un piso entero en ", zona, " (",
                               str_to_lower(dato$nivel), ") en ", ultimo_completo, ": ",
                               euros(dato$alquiler), "/mes."))
    }
  )
}

tarjetas <- pmap(testimonios, tarjeta_testimonio)



header <- shinydashboard::dashboardHeader(title = "Piso en Barcelona")


sidebar <- shinydashboard::dashboardSidebar(
  shinydashboard::sidebarMenu(
    shinydashboard::menuItem("Evolución", tabName = "evolucion", icon = icon("chart-line")),
    shinydashboard::menuItem("Mapa por barrios", tabName = "mapa", icon = icon("map-location-dot")),
    shinydashboard::menuItem("Alquiler y renta", tabName = "renta", icon = icon("scale-balanced")),
    shinydashboard::menuItem("¿Dónde puedo vivir?", tabName = "calculadora", icon = icon("house")),
    shinydashboard::menuItem("Otras ciudades", tabName = "ciudades", icon = icon("city")),
    shinydashboard::menuItem("Testimonios", tabName = "testimonios", icon = icon("comments")),
    shinydashboard::menuItem("Datos y método", tabName = "metodo", icon = icon("circle-info"))
  )
)


body <- shinydashboard::dashboardBody(
  
  tags$style(HTML("
    @import url('https://fonts.googleapis.com/css2?family=Archivo:wdth,wght@75..100,400..900&display=swap');

    body, h1, h2, h3, h4, .main-header .logo { font-family: 'Archivo', Arial, sans-serif !important; }
    .wrapper { max-width: 480px; margin: 0 auto; overflow: visible !important; }
    .content-wrapper {
      margin-left: 0 !important;
      transform: none !important;
      font-size: 16px;
      color: #1d1b4b;
      background-color: #dfe2ea !important;
      background-image: url(\"data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='96' height='96' viewBox='0 0 200 200' fill='%23dfe2ea' stroke='%23cfd3de' stroke-width='14'%3E%3Cpath stroke-width='10' d='M5 5h190v190H5z'/%3E%3Ccircle cx='69' cy='69' r='30'/%3E%3Ccircle cx='131' cy='69' r='30'/%3E%3Ccircle cx='69' cy='131' r='30'/%3E%3Ccircle cx='131' cy='131' r='30'/%3E%3Ccircle cx='100' cy='100' r='35'/%3E%3C/svg%3E\");
    }
    .content { padding: 0; }
    .tab-content > .tab-pane { height: calc(100vh - 50px); height: calc(100dvh - 50px); padding: 28px 12px 110px 12px; overflow-x: hidden; overflow-y: auto; }
    .content .row > [class*='col-'] { float: none; width: 100%; }

    .skin-black .main-header .logo { width: 100%; color: white !important; font-size: 20px; font-weight: 800; background-color: #1d1b4b !important; }
    .main-header .navbar { display: none; }

    #shiny-tab-evolucion { --color: #ff9dbb; }
    #shiny-tab-mapa { --color: #8be0b4; }
    #shiny-tab-renta { --color: #9fcbff; }
    #shiny-tab-calculadora { --color: #ffd94d; }
    #shiny-tab-ciudades { --color: #ffb26b; }
    #shiny-tab-testimonios { --color: #cdb8ff; }
    #shiny-tab-metodo { --color: #ffffff; }

    .content h2 { position: relative; margin: 0 0 18px 0; padding: 32px 18px 18px 18px; border: 2px solid #1d1b4b; background-color: var(--color); font-size: 42px; line-height: 1; font-weight: 850; font-stretch: 75%; }
    .content h2::before { content: ''; position: absolute; top: -15px; left: 50%; width: 96px; height: 26px; margin-left: -48px; background-color: rgba(255, 255, 255, 0.75); box-shadow: 0 1px 3px rgba(29, 27, 75, 0.3); transform: rotate(-3deg); }
    .entradilla { position: relative; margin: -26px 0 18px 0; padding: 0 18px 20px 18px; border: 2px solid #1d1b4b; border-top: 0; background-color: var(--color); font-size: 17px; }

    .main-sidebar { position: fixed !important; top: auto !important; bottom: 0; left: 50% !important; width: 100% !important; max-width: 480px; min-height: 0 !important; padding: 0 !important; transform: translateX(-50%) !important; z-index: 1200; }
    .main-sidebar .sidebar { height: auto !important; padding: 0; overflow: visible !important; }
    .main-sidebar .sidebar-menu { display: flex; margin: 0; overflow: visible; background-color: white; border-top: 2px solid #1d1b4b; }
    .main-sidebar .sidebar-menu > li { flex: 1 1 0; min-width: 0; border-left: 2px dashed #b3b8c8; }
    .skin-black .main-sidebar .sidebar-menu > li > a { display: flex; flex-direction: column; align-items: center; justify-content: center; gap: 4px; height: 76px; padding: 0 1px; border: 0; font-size: min(11.5px, 2.95vw); line-height: 1.05; font-weight: 600; font-stretch: 75%; text-align: center; white-space: normal; color: #1d1b4b !important; background-color: white !important; transition: transform 0.2s; }
    .main-sidebar .sidebar-menu > li > a > i { width: auto !important; font-size: 19px; }
    .main-sidebar .sidebar-menu > li > a > span { position: static !important; display: block !important; width: auto !important; margin: 0 !important; padding: 0 !important; background: transparent !important; white-space: normal !important; }
    .skin-black .main-sidebar .sidebar-menu > li.active > a { height: 88px; margin: 0 -2px -12px -2px; border: 2px solid #1d1b4b; border-bottom: 0; transform: translateY(-12px); position: relative; z-index: 2; }
    .skin-black .sidebar-menu > li.active:nth-child(1) > a { background-color: #ff9dbb !important; }
    .skin-black .sidebar-menu > li.active:nth-child(2) > a { background-color: #8be0b4 !important; }
    .skin-black .sidebar-menu > li.active:nth-child(3) > a { background-color: #9fcbff !important; }
    .skin-black .sidebar-menu > li.active:nth-child(4) > a { background-color: #ffd94d !important; }
    .skin-black .sidebar-menu > li.active:nth-child(5) > a { background-color: #ffb26b !important; }
    .skin-black .sidebar-menu > li.active:nth-child(6) > a { background-color: #cdb8ff !important; }
    .skin-black .sidebar-menu > li.active:nth-child(7) > a { background-color: #d5d9e4 !important; }

    .box { padding: 2px 0; border-top: 0; border-radius: 4px; box-shadow: none; }
    .box-header .box-title, .box h3, .box h4 { font-size: 22px; line-height: 1.15; font-weight: 800; font-stretch: 80%; color: #1d1b4b; }
    .nota { margin-top: 8px; font-size: 14px; color: #55587a; }

    .info-box { border-radius: 4px; box-shadow: none; }
    .info-box.bg-light-blue { background-color: #1d1b4b !important; }
    .info-box-text { text-transform: none; white-space: normal; }
    .info-box-number { font-size: 34px; line-height: 1.1; font-weight: 850; font-stretch: 75%; }

    .irs--shiny .irs-line { background: #d5d9e4; border: 0; }
    .irs--shiny .irs-bar { background: #1d1b4b; border: 0; }
    .irs--shiny .irs-handle { border: 3px solid #1d1b4b; background-color: #ffd94d !important; }
    .irs--shiny .irs-single, .irs--shiny .irs-from, .irs--shiny .irs-to { background-color: #1d1b4b; font-weight: 700; }
    .selectize-input { border: 2px solid #1d1b4b !important; border-radius: 4px !important; font-size: 16px !important; }

    .cita { margin: 15px 0; padding: 18px; border-radius: 4px; background-color: #cdb8ff; font-size: 18px; line-height: 1.5; }
  ")),
  
  shinydashboard::tabItems(
    
    shinydashboard::tabItem(
      "evolucion",
      h2("¿Qué tan difícil es encontrar piso en Barcelona?"),
      p(class = "entradilla", textOutput("entradilla_evolucion", inline = TRUE)),
      
      fluidRow(
        infoBoxOutput("infobox_alquiler", width = 4),
        infoBoxOutput("infobox_subida", width = 4),
        infoBoxOutput("infobox_esfuerzo", width = 4)
      ),
      
      fluidRow(
        shinydashboard::box(
          width = 12, title = "Alquiler medio mensual",
          fluidRow(
            column(width = 6,
                   selectizeInput("select_territorios",
                                  label = "Compara Barcelona con (máximo 3):",
                                  choices = territorios,
                                  selected = "Catalunya",
                                  multiple = TRUE,
                                  options = list(maxItems = 3))),
            column(width = 6,
                   sliderInput("slider_anyos",
                               label = "Selecciona periodo:",
                               min = min(alquiler$anyo), max = max(alquiler$anyo),
                               value = c(min(alquiler$anyo), max(alquiler$anyo)),
                               step = 1, sep = ""))
          ),
          plotlyOutput("grafico_lineas", height = 420),
          p(class = "nota", "2026 solo incluye de enero a junio. Catalunya y el ámbito metropolitano empiezan en 2005.")
        )
      ),
      
      fluidRow(
        shinydashboard::box(
          width = 12, title = "Contratos de alquiler firmados cada año en Catalunya",
          plotlyOutput("grafico_contratos", height = 320),
          p(class = "nota", "Dato de toda Catalunya, no solo de Barcelona. Años completos, de 2005 a 2025.")
        )
      )
    ),
    
    shinydashboard::tabItem(
      "mapa",
      h2("Las diferencias entre barrios"),
      p(class = "entradilla", "Elige qué quieres ver y haz clic en un barrio para conocer su evolución."),
      
      fluidRow(
        shinydashboard::box(
          width = 7,
          fluidRow(
            column(width = 6,
                   selectInput("select_variable",
                               label = "Selecciona una variable:",
                               choices = variables_mapa,
                               selected = "alquiler")),
            column(width = 6,
                   sliderInput("slider_mapa",
                               label = "Selecciona un año:",
                               min = 2014, max = 2026, value = 2024,
                               step = 1, sep = "", ticks = FALSE))
          ),
          leaflet::leafletOutput("mapa_leaflet", height = 560),
          p(class = "nota", "Los tramos de color son los mismos todos los años, así que puedes comparar un año con otro. En gris, barrios sin dato.")
        ),
        shinydashboard::box(
          width = 5,
          h3(textOutput("titulo_barrio"), style = "margin-top:0px;"),
          plotlyOutput("grafico_barrio", height = 280),
          reactableOutput("tabla_reactable")
        )
      )
    ),
    
    shinydashboard::tabItem(
      "renta",
      h2("El alquiler sube más rápido que los ingresos"),
      p(class = "entradilla", textOutput("entradilla_renta", inline = TRUE)),
      
      fluidRow(
        shinydashboard::box(
          width = 6, title = "Crecimiento desde 2015 en Barcelona (2015 = 100)",
          plotlyOutput("grafico_indice", height = 420)
        ),
        shinydashboard::box(
          width = 6, title = "Esfuerzo según el distrito (cada punto es un barrio)",
          plotlyOutput("grafico_boxplot", height = 420)
        )
      ),
      fluidRow(
        shinydashboard::box(
          width = 12, title = "Renta del hogar y alquiler de cada barrio",
          fluidRow(
            column(width = 6,
                   selectInput("select_distrito",
                               label = "Destaca un distrito:",
                               choices = territorios[["Distritos"]],
                               selected = "Ciutat Vella")),
            column(width = 6,
                   sliderInput("slider_renta",
                               label = "Selecciona un año:",
                               min = 2015, max = 2024, value = 2024,
                               step = 1, sep = "", ticks = FALSE))
          ),
          plotlyOutput("grafico_puntos", height = 460),
          p(class = "nota", "El tamaño de cada punto es la población del barrio. El año seleccionado también cambia el gráfico de distritos.")
        )
      )
    ),
    
    shinydashboard::tabItem(
      "calculadora",
      h2("¿Dónde puedo vivir con mi sueldo?"),
      p(class = "entradilla", "Pon tus ingresos y descubre en qué barrios podrías pagar el alquiler medio de 2025."),
      
      fluidRow(
        shinydashboard::box(
          width = 4,
          sliderInput("slider_sueldo",
                      label = "Sueldo neto mensual de cada persona (€):",
                      min = 600, max = 4000, value = 1400, step = 50, sep = "."),
          sliderInput("slider_personas",
                      label = "¿Entre cuántas personas pagáis el piso?",
                      min = 1, max = 5, value = 1, step = 1, ticks = FALSE),
          sliderInput("slider_maximo",
                      label = "¿Qué % de los ingresos queréis gastar como máximo?",
                      min = 20, max = 60, value = 30, step = 5, post = " %"),
          p(class = "nota", "Se suele recomendar no pasar del 30 %. El alquiler medio mezcla pisos de todos los tamaños y no incluye suministros.")
        ),
        column(
          width = 8,
          fluidRow(
            infoBoxOutput("infobox_maximo", width = 6),
            infoBoxOutput("infobox_barrios", width = 6)
          ),
          shinydashboard::box(
            width = NULL,
            leaflet::leafletOutput("mapa_calculadora", height = 560)
          )
        )
      ),
      fluidRow(
        shinydashboard::box(
          width = 12, title = "Los 15 barrios con el alquiler medio más bajo",
          plotlyOutput("grafico_baratos", height = 460)
        )
      )
    ),
    
    shinydashboard::tabItem(
      "ciudades",
      h2("¿Pasa lo mismo en otras ciudades?"),
      p(class = "entradilla", "Las 20 capitales de provincia donde más ha subido el alquiler desde 2015, según el INE."),
      fluidRow(
        shinydashboard::box(
          width = 12,
          radioButtons("radio_ciudades",
                       label = "Selecciona un periodo:",
                       choices = c("2015-2024" = "var_2015_2024", "2023-2024" = "var_anual"),
                       inline = TRUE),
          plotlyOutput("grafico_ciudades", height = 560),
          p(class = "nota", "Este índice sigue el precio de todos los pisos alquilados, también los de contratos antiguos. En parte por eso sube menos que el alquiler medio de los contratos nuevos de las otras pestañas.")
        )
      )
    ),
    
    shinydashboard::tabItem(
      "testimonios",
      h2("Las personas detrás de los datos"),
      p(class = "entradilla", "La experiencia de dos jóvenes que han buscado alojamiento en Barcelona."),
      fluidRow(tarjetas)
    ),
    
    shinydashboard::tabItem(
      "metodo",
      h2("Datos y método"),
      fluidRow(
        shinydashboard::box(
          width = 12,
          h4(strong("Fuentes")),
          p(strong("Descargados directamente de la web")),
          tags$ul(
            tags$li(strong("Alquiler medio por barrio y distrito: "),
                    "Generalitat de Catalunya, a partir de las fianzas del Incasòl, consultado en el ",
                    tags$a("Portal de Dades del Ajuntament de Barcelona",
                           href = "https://portaldades.ajuntament.barcelona.cat/es/estad%C3%ADsticas/b37xv8wcjh", .noWS = "outside"), "."),
            tags$li(strong("Variación del alquiler por ciudades: "),
                    tags$a("INE, Índice de Precios de la Vivienda en Alquiler 2024",
                           href = "https://www.ine.es/dyngs/Prensa/IPVA2024.htm", .noWS = "outside"), "."),
            tags$li(strong("Contratos de alquiler en Catalunya: "),
                    tags$a("Idescat", href = "https://www.idescat.cat/indicadors/?id=basics&n=22279&col=1", .noWS = "outside"),
                    ", con datos del Incasòl.")
          ),
          p(strong("Descargados a través de GitHub")),
          tags$ul(
            tags$li(strong("Renta, población y tamaño del hogar: "),
                    "INE, Atlas de Distribución de Renta de los Hogares, a través de ",
                    tags$a("ineAtlas.data", href = "https://github.com/pablogguz/ineAtlas.data", .noWS = "outside"), "."),
            tags$li(strong("Mapa de barrios y secciones censales: "),
                    "Ajuntament de Barcelona, CartoBCN, a través de ",
                    tags$a("bcn-geodata", href = "https://github.com/martgnz/bcn-geodata", .noWS = "outside"), ".")
          ),
          h4(strong("Cómo se ha calculado")),
          tags$ul(
            tags$li("La renta de cada barrio es la media de sus secciones censales, ponderada por el número de hogares (o de habitantes, en la renta por persona)."),
            tags$li("El esfuerzo es el alquiler medio de 12 meses dividido entre la renta neta media anual.")
          ),
          h4(strong("Qué hay que tener en cuenta")),
          tags$ul(
            tags$li("La renta incluye a todos los hogares, también a los propietarios. El esfuerzo real de quien vive de alquiler puede ser distinto."),
            tags$li("Son medias: unos pocos pisos muy caros pueden subirlas."),
            tags$li("En barrios pequeños (la Marina del Prat Vermell, la Clota, Vallbona, Torre Baró...) el dato da saltos bruscos de un año a otro. Hay que leerlo con prudencia."),
            tags$li("2026 solo incluye los contratos de enero a junio.")
          )
        )
      )
    )
  )
)

ui <- dashboardPage(title = "Piso en Barcelona", skin = "black", header, sidebar, body)



server <- function(input, output, session) {
  
  
  alquiler_bcn <- alquiler %>% filter(territorio == "Barcelona")
  precio_2015 <- alquiler_bcn$alquiler[alquiler_bcn$anyo == 2015]
  precio_ultimo <- alquiler_bcn$alquiler[alquiler_bcn$anyo == ultimo_completo]
  subida <- (precio_ultimo / precio_2015 - 1) * 100
  ciudad_2024 <- datos_ciudad %>% filter(anyo == 2024)
  
  output$entradilla_evolucion <- renderText({
    paste0("En 2015 el alquiler medio en la ciudad era de ", euros(precio_2015),
           " al mes. En ", ultimo_completo, " ya era de ", euros(precio_ultimo),
           ". Para una persona con la renta media, pagarlo sola supondría el ",
           porcentaje(ciudad_2024$esfuerzo_solo), " de sus ingresos (dato de 2024).")
  })
  
  output$infobox_alquiler <- shinydashboard::renderInfoBox({
    shinydashboard::infoBox(paste("Alquiler medio en Barcelona,", ultimo_completo),
                            paste0(euros(precio_ultimo), "/mes"),
                            icon = icon("house"), color = "light-blue", fill = TRUE)
  })
  
  output$infobox_subida <- shinydashboard::renderInfoBox({
    shinydashboard::infoBox(paste0("Subida desde 2015 (hasta ", ultimo_completo, ")"),
                            paste0("+", porcentaje(subida)),
                            icon = icon("arrow-trend-up"), color = "yellow")
  })
  
  output$infobox_esfuerzo <- shinydashboard::renderInfoBox({
    shinydashboard::infoBox("Parte de la renta si vives solo/a, 2024",
                            porcentaje(ciudad_2024$esfuerzo_solo),
                            icon = icon("wallet"), color = "red")
  })
  
  alquiler_filtrado <- reactive({
    alquiler %>%
      filter(nivel != "Barrio",
             territorio %in% c("Barcelona", input$select_territorios),
             anyo >= min(input$slider_anyos) & anyo <= max(input$slider_anyos))
  })
  
  output$grafico_lineas <- renderPlotly({
    
    orden <- c("Barcelona", input$select_territorios)
    colores <- c(azul, naranja, verde, violeta)[1:length(orden)]
    names(colores) <- orden
    
    plot <- alquiler_filtrado() %>%
      mutate(territorio = factor(territorio, levels = orden)) %>%
      ggplot(aes(x = anyo, y = alquiler, color = territorio, group = territorio,
                 text = paste0(territorio, ", ", anyo, ": ", euros(alquiler)))) +
      geom_line() +
      geom_point(size = 1.5) +
      scale_color_manual(values = colores) +
      scale_x_continuous(breaks = function(x) unique(round(pretty(x)))) +
      scale_y_continuous(labels = numero) +
      labs(x = "", y = "€ al mes", color = "") +
      tema
    
    ggplotly(plot, tooltip = "text") %>%
      layout(legend = list(orientation = "h", y = -0.12))
  })
  
  output$grafico_contratos <- renderPlotly({
    
    plot <- contratos %>%
      group_by(anyo) %>%
      summarise(contratos = sum(contratos), trimestres = n()) %>%
      filter(trimestres == 4) %>%
      ggplot(aes(x = anyo, y = contratos,
                 text = paste0(anyo, ": ", numero(contratos), " contratos"))) +
      geom_col(fill = azul, width = 0.7) +
      scale_x_continuous(breaks = seq(2005, 2025, 5)) +
      scale_y_continuous(labels = numero) +
      labs(x = "", y = "Contratos") +
      tema
    
    ggplotly(plot, tooltip = "text")
  })
  
  
  observeEvent(input$select_variable, {
    if (input$select_variable == "alquiler") {
      updateSliderInput(session, "slider_mapa", min = 2014, max = 2026)
    } else {
      updateSliderInput(session, "slider_mapa", min = 2015, max = 2024,
                        value = min(max(input$slider_mapa, 2015), 2024))
    }
  })
  
  barrio_elegido <- reactive({
    input$mapa_leaflet_shape_click$id
  })
  
  formato_variable <- function(x, variable) {
    texto <- if (variable %in% c("alquiler", "renta_hogar")) euros(x) else porcentaje(x, 1)
    ifelse(is.na(x), "sin dato", texto)
  }
  
  output$mapa_leaflet <- renderLeaflet({
    
    variable <- input$select_variable
    
    datos_mapa <- barrios %>%
      left_join(datos_barrios %>%
                  filter(anyo == input$slider_mapa) %>%
                  select(codi_barri, valor = all_of(variable)),
                by = "codi_barri")
    
    todos <- datos_barrios[[variable]]
    cortes <- quantile(todos, probs = seq(0, 1, length.out = 7), na.rm = TRUE)
    redondeo <- case_when(variable == "alquiler" ~ 10,
                          variable == "renta_hogar" ~ 1000,
                          TRUE ~ 1)
    cortes <- unique(c(floor(cortes[1] / redondeo) * redondeo,
                       round(cortes[2:6] / redondeo) * redondeo,
                       ceiling(cortes[7] / redondeo) * redondeo))
    
    pal <- colorBin(palette = c("#dde1ff", "#7f8cf2", "#1f2a9c"),
                    domain = todos, bins = cortes, na.color = "#d9d9d9")
    
    leaflet(datos_mapa) %>%
      addProviderTiles("Esri.WorldGrayCanvas") %>%
      setView(lng = 2.155, lat = 41.395, zoom = 12) %>%
      addPolygons(
        fillColor = ~pal(valor),
        fillOpacity = 0.8,
        weight = 1,
        color = "white",
        highlightOptions = highlightOptions(weight = 3, color = naranja, bringToFront = TRUE),
        label = ~paste0(barrio, ": ", formato_variable(valor, variable)),
        layerId = ~codi_barri
      ) %>%
      addLegend(
        colors = pal((head(cortes, -1) + tail(cortes, -1)) / 2),
        labels = paste(numero(head(cortes, -1)), "-", numero(tail(cortes, -1))),
        opacity = 0.8,
        title = ifelse(variable %in% c("alquiler", "renta_hogar"), "€", "%"),
        position = "bottomright"
      )
  })
  
  output$titulo_barrio <- renderText({
    if (is.null(barrio_elegido())) {
      "Haz clic en un barrio del mapa"
    } else {
      barrios$barrio[barrios$codi_barri == barrio_elegido()]
    }
  })
  
  output$grafico_barrio <- renderPlotly({
    
    datos_grafico <- alquiler_bcn %>%
      filter(anyo >= 2014) %>%
      select(territorio, anyo, alquiler)
    colores <- c("Barcelona" = azul)
    
    if (!is.null(barrio_elegido())) {
      datos_un_barrio <- datos_barrios %>%
        filter(codi_barri == barrio_elegido()) %>%
        select(territorio = barrio, anyo, alquiler)
      datos_grafico <- bind_rows(datos_grafico, datos_un_barrio)
      colores[unique(datos_un_barrio$territorio)] <- naranja
    }
    
    plot <- datos_grafico %>%
      ggplot(aes(x = anyo, y = alquiler, color = territorio, group = territorio,
                 text = paste0(territorio, ", ", anyo, ": ", euros(alquiler)))) +
      geom_line() +
      geom_point(size = 1.5) +
      scale_color_manual(values = colores) +
      scale_x_continuous(breaks = seq(2014, 2026, 2)) +
      scale_y_continuous(labels = numero) +
      labs(x = "", y = "Alquiler (€ al mes)", color = "") +
      tema
    
    ggplotly(plot, tooltip = "text") %>%
      layout(legend = list(orientation = "h", y = -0.15))
  })
  
  output$tabla_reactable <- renderReactable({
    
    if (is.null(barrio_elegido())) {
      datos_tabla <- datos_barrios %>%
        filter(anyo == input$slider_mapa) %>%
        arrange(desc(alquiler)) %>%
        select(Barrio = barrio, alquiler, renta_hogar, esfuerzo)
    } else {
      datos_tabla <- datos_barrios %>%
        filter(codi_barri == barrio_elegido()) %>%
        arrange(desc(anyo)) %>%
        select(`Año` = anyo, alquiler, renta_hogar, esfuerzo)
    }
    
    reactable(datos_tabla,
              searchable = is.null(barrio_elegido()),
              striped = TRUE,
              compact = TRUE,
              defaultPageSize = 7,
              columns = list(
                alquiler = colDef(name = "Alquiler", cell = function(x) euros(x)),
                renta_hogar = colDef(name = "Renta hogar", na = "-",
                                     cell = function(x) if (is.na(x)) "-" else euros(x)),
                esfuerzo = colDef(name = "Esfuerzo", na = "-",
                                  cell = function(x) if (is.na(x)) "-" else porcentaje(x, 1))
              ),
              language = reactableLang(searchPlaceholder = "Buscar barrio",
                                       noData = "Sin datos",
                                       pageNext = "Siguiente", pagePrevious = "Anterior",
                                       pageInfo = "{rowStart}-{rowEnd} de {rows}"))
  })
  
  
  
  indice <- datos_ciudad %>%
    select(anyo, Alquiler = alquiler, `Renta del hogar` = renta_hogar) %>%
    pivot_longer(cols = -anyo, names_to = "variable", values_to = "valor") %>%
    group_by(variable) %>%
    mutate(indice = valor / valor[anyo == 2015] * 100) %>%
    ungroup()
  
  output$entradilla_renta <- renderText({
    final <- indice %>% filter(anyo == 2024)
    paste0("Entre 2015 y 2024 el alquiler medio de Barcelona subió un ",
           porcentaje(final$indice[final$variable == "Alquiler"] - 100),
           ", mientras que la renta media de los hogares creció un ",
           porcentaje(final$indice[final$variable == "Renta del hogar"] - 100), ".")
  })
  
  output$grafico_indice <- renderPlotly({
    plot <- indice %>%
      ggplot(aes(x = anyo, y = indice, color = variable, group = variable,
                 text = paste0(variable, ", ", anyo, ": ", numero(indice, 1),
                               " (", euros(valor), ")"))) +
      geom_line() +
      geom_point(size = 1.5) +
      scale_color_manual(values = c("Alquiler" = azul, "Renta del hogar" = naranja)) +
      scale_x_continuous(breaks = seq(2015, 2024, 3)) +
      labs(x = "", y = "2015 = 100", color = "") +
      tema
    
    ggplotly(plot, tooltip = "text") %>%
      layout(legend = list(orientation = "h", y = -0.12))
  })
  
  renta_filtrada <- reactive({
    datos_barrios %>%
      filter(anyo == input$slider_renta, !is.na(esfuerzo))
  })
  
  output$grafico_boxplot <- renderPlotly({
    
    datos_caja <- renta_filtrada() %>%
      mutate(distrito = fct_reorder(distrito, esfuerzo, median))
    
    plot <- datos_caja %>%
      ggplot(aes(x = distrito, y = esfuerzo)) +
      geom_boxplot(fill = "#dde1ff", color = "#3344dd", outlier.shape = NA) +
      geom_point(aes(text = paste0(barrio, ": ", porcentaje(esfuerzo, 1))),
                 color = "#1f2a9c", size = 1.5, alpha = 0.7) +
      coord_flip() +
      labs(x = "", y = "% de la renta del hogar que se va en alquiler") +
      tema
    
    grafico <- ggplotly(plot, tooltip = "text")
    grafico$x$data <- map(grafico$x$data, function(capa) {
      if (identical(capa$type, "box")) {
        capa$marker$opacity <- 0
        capa$hoverinfo <- "skip"
      }
      capa
    })
    grafico
  })
  
  output$grafico_puntos <- renderPlotly({
    
    plot <- renta_filtrada() %>%
      mutate(grupo = case_when(distrito == input$select_distrito ~ distrito,
                               TRUE ~ "Resto de barrios"),
             grupo = factor(grupo, levels = c("Resto de barrios", input$select_distrito))) %>%
      arrange(grupo) %>%
      ggplot(aes(x = renta_hogar, y = alquiler, color = grupo, size = poblacion,
                 text = paste0(barrio, "<br>Renta del hogar: ", euros(renta_hogar),
                               "<br>Alquiler: ", euros(alquiler), "/mes",
                               "<br>Esfuerzo: ", porcentaje(esfuerzo, 1)))) +
      geom_point(alpha = 0.7) +
      scale_color_manual(values = setNames(c(gris, naranja),
                                           c("Resto de barrios", input$select_distrito))) +
      scale_size(range = c(2, 9), guide = "none") +
      scale_x_continuous(labels = numero) +
      scale_y_continuous(labels = numero) +
      labs(x = "Renta neta media por hogar (€ al año)", y = "Alquiler medio (€ al mes)", color = "") +
      tema
    
    ggplotly(plot, tooltip = "text") %>%
      layout(legend = list(orientation = "h", y = -0.15))
  })
  
  
  alquiler_maximo <- reactive({
    input$slider_sueldo * input$slider_personas * input$slider_maximo / 100
  })
  
  barrios_calculadora <- reactive({
    datos_barrios %>%
      filter(anyo == ultimo_completo) %>%
      mutate(
        resultado = case_when(
          alquiler <= alquiler_maximo() ~ "Puedes pagarlo",
          TRUE ~ "Fuera de tu presupuesto"
        ),
        sueldo_necesario = alquiler / (input$slider_maximo / 100) / input$slider_personas
      )
  })
  
  output$infobox_maximo <- shinydashboard::renderInfoBox({
    shinydashboard::infoBox("Alquiler máximo que podéis pagar",
                            paste0(euros(alquiler_maximo()), "/mes"),
                            icon = icon("wallet"), color = "light-blue", fill = TRUE)
  })
  
  output$infobox_barrios <- shinydashboard::renderInfoBox({
    posibles <- sum(barrios_calculadora()$resultado == "Puedes pagarlo")
    total <- nrow(barrios_calculadora())
    shinydashboard::infoBox("Barrios a vuestro alcance",
                            paste0(posibles, " de ", total,
                                   " (", porcentaje(posibles / total * 100), ")"),
                            icon = icon("map-location-dot"),
                            color = ifelse(posibles == 0, "red", "green"))
  })
  
  output$mapa_calculadora <- renderLeaflet({
    
    datos_mapa <- barrios %>%
      left_join(barrios_calculadora() %>%
                  select(codi_barri, alquiler, resultado, sueldo_necesario),
                by = "codi_barri")
    
    pal <- colorFactor(palette = c(azul, "#d9d9d9"),
                       levels = c("Puedes pagarlo", "Fuera de tu presupuesto"),
                       ordered = TRUE)
    
    leaflet(datos_mapa) %>%
      addProviderTiles("Esri.WorldGrayCanvas") %>%
      setView(lng = 2.155, lat = 41.395, zoom = 12) %>%
      addPolygons(
        fillColor = ~pal(resultado),
        fillOpacity = 0.8,
        weight = 1,
        color = "white",
        highlightOptions = highlightOptions(weight = 3, color = naranja, bringToFront = TRUE),
        label = ~paste0(barrio, ": ", euros(alquiler), "/mes"),
        popup = ~paste0("<b>", barrio, "</b><br>", resultado,
                        "<br>Alquiler medio: ", euros(alquiler), "/mes",
                        "<br>Sueldo necesario por persona: ", euros(sueldo_necesario), "/mes")
      ) %>%
      addLegend(pal = pal,
                values = c("Puedes pagarlo", "Fuera de tu presupuesto"),
                opacity = 0.8, title = "", position = "bottomright")
  })
  
  output$grafico_baratos <- renderPlotly({
    
    plot <- barrios_calculadora() %>%
      arrange(alquiler) %>%
      slice(1:15) %>%
      mutate(barrio = fct_reorder(barrio, -alquiler)) %>%
      ggplot(aes(x = barrio, y = alquiler, fill = resultado,
                 text = paste0(barrio, ": ", euros(alquiler), "/mes",
                               "<br>Sueldo necesario por persona: ", euros(sueldo_necesario)))) +
      geom_col(width = 0.7) +
      scale_fill_manual(values = c("Puedes pagarlo" = azul, "Fuera de tu presupuesto" = gris)) +
      scale_y_continuous(labels = numero) +
      coord_flip() +
      labs(x = "", y = "Alquiler medio en 2025 (€ al mes)", fill = "") +
      tema +
      theme(panel.grid.major.y = element_blank())
    
    ggplotly(plot, tooltip = "text") %>%
      layout(legend = list(orientation = "h", y = -0.15))
  })
  
  
  output$grafico_ciudades <- renderPlotly({
    
    plot <- ciudades %>%
      rename(variacion = all_of(input$radio_ciudades)) %>%
      mutate(destacada = case_when(ciudad == "Barcelona" ~ "Barcelona", TRUE ~ "Otras"),
             ciudad = fct_reorder(ciudad, variacion)) %>%
      ggplot(aes(x = ciudad, y = variacion, fill = destacada,
                 text = paste0(ciudad, ": +", porcentaje(variacion, 1)))) +
      geom_col(width = 0.7) +
      scale_fill_manual(values = c("Barcelona" = azul, "Otras" = gris)) +
      coord_flip() +
      labs(x = "", y = "Variación del precio del alquiler (%)") +
      tema +
      theme(legend.position = "none", panel.grid.major.y = element_blank())
    
    ggplotly(plot, tooltip = "text")
  })
}


shinyApp(ui, server)