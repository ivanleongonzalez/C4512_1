library(lubridate)
library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)
library(readxl)
library(plotly)
# library(ggsci)
# library(RColorBrewer)
library(wesanderson)
base <- read_excel("base.xlsx", 
                   col_types = c("numeric", "text","text", "numeric",
                                 "numeric", "numeric", "numeric", 
                                 "numeric", "text"))

base <- base |> 
  janitor::clean_names() |> 
  dplyr::mutate( 
    date = dmy(fecha),
    grupo = factor(grupo),
    peso_agua = peso_botella_con_agua - peso_botella_vacia,
    peso_alimento = peso_final_alimento - peso_inicial_alimento
  )

ui <- page_navbar(
  theme = bs_theme(
    bootswatch = "bootstrap",
    # # fg = "#005da4",
    # primary = "#e6e6e6",
    # success = "#8dc63f",
    # info = "#80a9ba",
    # warning = "#fdb912",
    # font_scale = NULL,
    # # preset = "sandstone",
    # bg = "#FFFFFF",
    `enable-gradients` = TRUE, 
    `enable-shadows` = TRUE,
    "navbar-bg" = "#005da4"
  ),
  title = "Proyecto C4512",
  nav_panel(
    title = "Dashboard",
    layout_sidebar(
      sidebar = sidebar(
        h5("Gráfico"),
        selectInput("grafico", "Seleccione el gráfico un gráfico:", 
                    choices = c("Peso animal" = "peso", 
                                "Consumo agua" = "agua", 
                                "Consumo alimento" = "alimento")),
        # hr(), # Add a horizontal rule
        # h5("Barras de error estándar"),
        # checkboxInput("error", "Barras de error estándar",T),
        hr(), # Add a horizontal rule
        h5("Grupo"),
        checkboxGroupInput("filtro", "Filtrar por grupo",
                           choices = unique(base$grupo), selected = unique(base$grupo)
        ),
        hr(), # Add a horizontal rule
        h5("Fecha"),    
        sliderInput("rango_fechas", "Filtrar por fecha:",
                    min = min(base$date), 
                    max = max(base$date), 
                    value = c(min(base$date), max(base$date)), 
                    timeFormat = "%Y-%m-%d")
      ),
      plotlyOutput("plot")
    ),
  ),
  nav_panel(
    title = "info",
    h2("Proyecto C4512"),
    p("Forma optima de tomar la foto, lo más centrada posible y que se asemeje a un cuadrado."),
    p("Esta app fue creada por el profesor Iván León, de la Escuela de Agronomía y adscrito al Centro de Investigación en Protección de Cultivos (CIPROC), tras una petición de colaboración por parte del PhD. Gabriel Vargas, que forma parte del grupo de investigares a cargo del proyecto C4512."),

    HTML('<table style="width: 100%; border-collapse: collapse;">
         <tr>
           <th style="vertical-align: middle; text-align: center; padding-right: 0px;">
             <img src="img/firma-horizontal-dos-lineas-cmky.png" alt="Universidad de Costa Rica" style="height: 100px; width: auto;">
           </th>
           <th style="vertical-align: middle; text-align: center; padding-right: 0px;">
             <img src="img/EA_01.png" alt="Escuela Agronomía" style="height: 100px; width: auto;">
           </th>
           <th style="vertical-align: middle; text-align: center; padding-left: 0px;">
             <img src="img/ciproc_01.png" alt="Centro Investigación en Protección de Cultivos" style="height: 100px; width: auto;">
           </th>
         </tr>
       </table>')
  )
)
server <- function(input, output, session) {
  subsetted <- reactive({
    req(input$filtro,input$rango_fechas)
    base |> 
      filter(grupo %in% input$filtro) |>
      filter(date >= input$rango_fechas[1] & date <= input$rango_fechas[2] )
    
  })
  
  output$plot <- renderPlotly({
  # output$plot <- renderPlot({
    data <- subsetted() 
    
    if(input$grafico == "peso"){
      
      g <- data |>
        dplyr::group_by(date,grupo) |> 
        dplyr::filter(!is.na(peso_animal)) |> 
        dplyr::summarise(
          sd = sd(peso_animal),
          peso_animal = mean(peso_animal,na.rm=T),
          n = n()) |>
        dplyr::mutate( ee = sd/sqrt(n)) |> 
        ggplot(
          aes(x = date,y = peso_animal, colour = grupo)) +
        geom_errorbar( aes(ymin = peso_animal+ee, ymax = peso_animal-ee,colour = grupo),width = 0.2,linewidth=0.5)+
        geom_point(size=3) +
        geom_line(size=2) +
        scale_x_date(breaks = "2 day",date_labels ="%d %b") +
        theme_classic() + 
        labs( 
          y = "Peso animal (g)",
          x = "Fecha",
          col =  "Grupo") + 
        theme(
          axis.text.x = element_text(angle = 90,vjust = 0.5, hjust=1)) +
        scale_color_manual(values = wes_palette("Zissou1",8,type="continuous"))  
      
      
      
      
    } else if(input$grafico == "agua"){
      
      g <- data |> 
        group_by(date,grupo) |> 
        dplyr::filter(!is.na(peso_agua)) |> 
        summarise(
          sd = sd(peso_agua),
          n = n(),
          peso_agua = mean(peso_agua,na.rm=T)) |> 
        mutate(ee = sd/sqrt(n)) |> 
        ggplot(
          aes(x = date,y = peso_agua, fill = grupo,colour = grupo)) +
        geom_col(position = "dodge",color="black") +
        scale_x_date(breaks = "2 day",date_labels ="%d %b") +
        theme_classic() + 
        labs( 
          y = "Peso agua (g)",
          x = "Fecha",
          fill =  "Grupo") + 
        theme(axis.text.x = element_text(angle = 90,vjust = 0.5, hjust=1)) +
        scale_fill_manual(values = wes_palette("Zissou1",8,type="continuous")) + 
        scale_colour_manual(values = wes_palette("Zissou1",8,type="continuous"))
      
      
      
      
    } else if(input$grafico == "alimento"){
      g <- data |> 
        group_by(date,grupo) |> 
        summarise(peso_alimento = mean(peso_alimento,na.rm=T)) |> 
        dplyr::filter(!is.na(peso_alimento)) |> 
        ggplot(
          aes(x = date,y = peso_alimento, fill = grupo)) +
        geom_col(position = "dodge2",col="black") +
        scale_x_date(breaks = "2 day",date_labels ="%d %b") +
        theme_classic() + 
        labs( 
          y = "Peso alimento (g)",
          x = "Fecha",
          fill =  "Grupo") + 
        theme(axis.text.x = element_text(angle = 90,vjust = 0.5, hjust=1)) +
        scale_fill_manual(values = wes_palette("Zissou1",8,type="continuous"))
      
    }
    
    g |> ggplotly()
  })
}
shinyApp(ui, server)
