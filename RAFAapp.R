
# ============================================================
# VIOLETANOVA BUSINESS INTELLIGENCE
# Aplicación de análisis y visualización de datos
# ============================================================

# 1. INSTALAR PAQUETES (SOLO LA PRIMERA VEZ)
# install.packages(c("shiny", "bslib", "readxl", "dplyr",
#                    "ggplot2", "DT", "openxlsx", "scales"))

# 2. CARGAR LIBRERÍAS
library(shiny)
library(bslib)
library(readxl)
library(dplyr)
library(ggplot2)
library(DT)
library(openxlsx)
library(scales)

# ============================================================
# 3. COLORES DE LA EMPRESA
# ============================================================

morado <- "#76568F"
violeta <- "#9876B5"
lila <- "#C9AFE0"
lavanda <- "#EDE3F7"
fondo <- "#F8F5FC"
texto <- "#51415F"
blanco <- "#FFFFFF"

# ============================================================
# 4. LOGOTIPO INTEGRADO
# ============================================================

logo_violetanova <- function(size = 90) {
  HTML(sprintf(
    '<svg xmlns="http://www.w3.org/2000/svg"
       width="%s" height="%s" viewBox="0 0 100 100"
       role="img" aria-label="Logo VIOLETANOVA">
       <circle cx="50" cy="50" r="47" fill="#EDE3F7"/>
       <circle cx="50" cy="50" r="39" fill="#D5BFE8"
               stroke="#9876B5" stroke-width="2"/>
       <circle cx="50" cy="50" r="32" fill="#F8F5FC"/>
       <path d="M29 29 L49 72 L70 29"
             fill="none" stroke="#76568F"
             stroke-width="8" stroke-linecap="round"
             stroke-linejoin="round"/>
       <path d="M76 14 L79 22 L87 25 L79 28 L76 36
                L73 28 L65 25 L73 22 Z"
             fill="#9876B5"/>
       <circle cx="20" cy="74" r="4" fill="#9876B5"/>
     </svg>',
    size, size
  ))
}

# ============================================================
# 5. INFORMACIÓN DE LA EMPRESA
# ============================================================

mision_inicial <- paste(
  "Brindar soluciones de inteligencia de negocios mediante el",
  "análisis, organización e interpretación de datos, ayudando a",
  "las empresas a transformar su información en conocimientos",
  "útiles para mejorar su toma de decisiones, optimizar sus",
  "procesos y alcanzar sus objetivos de manera eficiente."
)

vision_inicial <- paste(
  "Ser una empresa reconocida por ofrecer soluciones innovadoras",
  "y confiables de inteligencia de negocios, destacando por",
  "nuestra capacidad de convertir datos en oportunidades de",
  "crecimiento y contribuir al desarrollo y éxito de las",
  "organizaciones."
)

valores_iniciales <- paste(
  "Responsabilidad, innovación, confidencialidad, honestidad,",
  "calidad, compromiso y trabajo en equipo."
)

# ============================================================
# 6. BASE DE DATOS DE EJEMPLO
# Se muestra mientras no se cargue un archivo propio.
# ============================================================

set.seed(123)

base_ejemplo <- data.frame(
  Fecha = sample(
    seq(as.Date("2026-01-01"),
        as.Date("2026-06-30"), by = "day"),
    100, replace = TRUE
  ),
  Region = sample(
    c("Norte", "Sur", "Centro", "Este", "Oeste"),
    100, replace = TRUE
  ),
  Producto = sample(
    c("Producto A", "Producto B", "Producto C",
      "Producto D", "Producto E"),
    100, replace = TRUE
  ),
  Vendedor = sample(
    c("Ana", "Carlos", "María", "José", "Laura"),
    100, replace = TRUE
  ),
  Unidades = sample(1:50, 100, replace = TRUE),
  Ventas = round(runif(100, 1000, 15000), 2),
  Costos = round(runif(100, 500, 8000), 2)
)

base_ejemplo$Utilidad <- round(
  base_ejemplo$Ventas - base_ejemplo$Costos, 2
)

# ============================================================
# 7. DISEÑO DE LA APLICACIÓN
# ============================================================

tema <- bs_theme(
  version = 5,
  bootswatch = "minty",
  primary = morado,
  secondary = violeta,
  success = "#8C72A8",
  bg = fondo,
  fg = texto
)

ui <- navbarPage(
  title = div(
    class = "marca-navbar",
    logo_violetanova(42),
    span("VIOLETANOVA BUSINESS INTELLIGENCE")
  ),
  
  id = "navegacion",
  theme = tema,
  collapsible = TRUE,
  
  header = tagList(
    tags$style(HTML("
      body {
        background-color: #F8F5FC;
        color: #51415F;
        font-family: 'Segoe UI', sans-serif;
      }

      .navbar {
        background: linear-gradient(90deg, #76568F, #9876B5);
        box-shadow: 0 3px 12px rgba(70,40,90,0.15);
      }

      .navbar .navbar-brand,
      .navbar .nav-link {
        color: white !important;
        font-weight: 600;
      }

      .marca-navbar {
        display: flex;
        align-items: center;
        gap: 10px;
        color: white;
        font-weight: bold;
        letter-spacing: 1px;
      }

      .portada {
        background: linear-gradient(135deg, #76568F, #B99BD4);
        color: white;
        padding: 55px 25px;
        border-radius: 22px;
        text-align: center;
        margin: 25px 0;
        box-shadow: 0 8px 25px rgba(90,60,110,0.18);
      }

      .portada h1 {
        font-size: 38px;
        font-weight: 800;
        letter-spacing: 2px;
      }

      .portada h3 {
        font-weight: 300;
        letter-spacing: 4px;
      }

      .tarjeta {
        background: white;
        border-radius: 16px;
        padding: 22px;
        margin-bottom: 20px;
        box-shadow: 0 4px 15px rgba(90,60,110,0.08);
        border: 1px solid #EDE3F7;
      }

      .tarjeta h3, .tarjeta h4 {
        color: #76568F;
        font-weight: 700;
      }

      .kpi {
        background: white;
        border-radius: 16px;
        padding: 22px;
        text-align: center;
        min-height: 125px;
        border-bottom: 5px solid #9876B5;
        box-shadow: 0 4px 15px rgba(90,60,110,0.08);
        margin-bottom: 18px;
      }

      .kpi h2 {
        color: #76568F;
        font-size: 30px;
        font-weight: 800;
        margin: 8px 0;
      }

      .kpi p {
        color: #806D8D;
        font-weight: 600;
        margin: 0;
      }

      .grafica {
        background: white;
        border-radius: 16px;
        padding: 15px;
        margin-bottom: 20px;
        box-shadow: 0 4px 15px rgba(90,60,110,0.08);
      }

      .btn-primary {
        background-color: #76568F;
        border-color: #76568F;
      }

      .btn-primary:hover {
        background-color: #604477;
        border-color: #604477;
      }

      .form-control, .selectize-input {
        border-radius: 9px !important;
        border-color: #D5BFE8 !important;
      }

      .sidebar {
        background: white;
        border-radius: 16px;
        padding: 20px;
        box-shadow: 0 4px 15px rgba(90,60,110,0.08);
      }

      .subtitulo {
        color: #76568F;
        font-weight: 700;
        margin-bottom: 18px;
      }

      .texto-suave {
        color: #806D8D;
        line-height: 1.7;
      }

      .pie-pagina {
        text-align: center;
        padding: 25px;
        color: #806D8D;
      }

      table.dataTable thead th {
        background-color: #76568F !important;
        color: white !important;
      }
    "))
  ),
  
  # ==========================================================
  # PESTAÑA 1: INICIO
  # ==========================================================
  
  tabPanel(
    "Inicio",
    
    fluidPage(
      uiOutput("portada"),
      
      fluidRow(
        column(
          4,
          div(
            class = "tarjeta",
            h3("Nuestra misión"),
            textOutput("mision_inicio")
          )
        ),
        column(
          4,
          div(
            class = "tarjeta",
            h3("Nuestra visión"),
            textOutput("vision_inicio")
          )
        ),
        column(
          4,
          div(
            class = "tarjeta",
            h3("Nuestros valores"),
            textOutput("valores_inicio")
          )
        )
      ),
      
      div(
        class = "tarjeta",
        h3("Inteligencia que impulsa decisiones"),
        p(
          class = "texto-suave",
          paste(
            "En VIOLETANOVA BUSINESS INTELLIGENCE transformamos",
            "los datos en información clara y útil para las empresas.",
            "Nuestro objetivo es facilitar el análisis de información",
            "mediante indicadores, gráficas y reportes que permitan",
            "identificar oportunidades y mejorar los resultados."
          )
        )
      ),
      
      div(
        class = "pie-pagina",
        "VIOLETANOVA BUSINESS INTELLIGENCE | 2026"
      )
    )
  ),
  
  # ==========================================================
  # PESTAÑA 2: EMPRESA
  # ==========================================================
  
  tabPanel(
    "Empresa",
    
    fluidPage(
      br(),
      h2(class = "subtitulo", "Configuración de la empresa"),
      p(
        class = "texto-suave",
        "Personaliza la información institucional que aparecerá",
        "en la portada y en el reporte de Excel."
      ),
      
      fluidRow(
        column(
          6,
          div(
            class = "tarjeta",
            textInput(
              "nombre_empresa",
              "Nombre de la empresa",
              value = "VIOLETANOVA BUSINESS INTELLIGENCE"
            ),
            textInput(
              "eslogan",
              "Eslogan",
              value = "Transformamos datos en decisiones inteligentes"
            ),
            textAreaInput(
              "mision",
              "Misión",
              value = mision_inicial,
              rows = 5
            ),
            textAreaInput(
              "vision",
              "Visión",
              value = vision_inicial,
              rows = 5
            ),
            textAreaInput(
              "valores",
              "Valores",
              value = valores_iniciales,
              rows = 4
            )
          )
        ),
        
        column(
          6,
          div(
            class = "tarjeta",
            h3("Vista previa de la empresa"),
            uiOutput("vista_empresa")
          )
        )
      )
    )
  ),
  
  # ==========================================================
  # PESTAÑA 3: DASHBOARD
  # ==========================================================
  
  tabPanel(
    "Dashboard",
    
    fluidPage(
      br(),
      
      h2(
        class = "subtitulo",
        "Panel de inteligencia de negocios"
      ),
      
      p(
        class = "texto-suave",
        "Consulta los indicadores y visualiza el comportamiento",
        "de los datos de tu empresa."
      ),
      
      sidebarLayout(
        sidebarPanel(
          width = 3,
          class = "sidebar",
          
          h4(class = "subtitulo", "Base de datos"),
          
          fileInput(
            "archivo",
            "Cargar archivo Excel o CSV",
            accept = c(".xlsx", ".xls", ".csv")
          ),
          
          textOutput("nombre_archivo"),
          
          tags$hr(),
          
          h4(class = "subtitulo", "Variables para analizar"),
          
          uiOutput("selectores_graficas"),
          
          tags$hr(),
          
          downloadButton(
            "descargar_excel",
            "Descargar reporte Excel",
            class = "btn-primary"
          ),
          
          br(),
          br(),
          
          p(
            class = "texto-suave",
            style = "font-size:12px;",
            "Puedes cargar una nueva base de datos para actualizar",
            "automáticamente los indicadores y las gráficas."
          )
        ),
        
        mainPanel(
          width = 9,
          
          uiOutput("indicadores"),
          
          fluidRow(
            column(
              6,
              div(
                class = "grafica",
                h4("Distribución de variable numérica"),
                plotOutput("graf_hist", height = "300px")
              )
            ),
            
            column(
              6,
              div(
                class = "grafica",
                h4("Frecuencia por categoría"),
                plotOutput("graf_barras", height = "300px")
              )
            )
          ),
          
          fluidRow(
            column(
              6,
              div(
                class = "grafica",
                h4("Relación entre variables"),
                plotOutput("graf_dispersion", height = "300px")
              )
            ),
            
            column(
              6,
              div(
                class = "grafica",
                h4("Datos vacíos por columna"),
                plotOutput("graf_vacios", height = "300px")
              )
            )
          )
        )
      )
    )
  ),
  
  # ==========================================================
  # PESTAÑA 4: BASE DE DATOS
  # ==========================================================
  
  tabPanel(
    "Base de datos",
    
    fluidPage(
      br(),
      h2(class = "subtitulo", "Exploración de datos"),
      
      div(
        class = "tarjeta",
        p(
          class = "texto-suave",
          "Consulta y filtra los registros de la base de datos.",
          "Los filtros de cada columna permiten localizar información."
        ),
        DTOutput("tabla_datos")
      )
    )
  )
)

# ============================================================
# 8. SERVIDOR
# ============================================================

server <- function(input, output, session) {
  
  # Base de datos reactiva
  datos_cargados <- reactiveVal(base_ejemplo)
  
  nombre_archivo <- reactiveVal(
    "Base de datos de ejemplo"
  )
  
  # ----------------------------------------------------------
  # INFORMACIÓN DE LA EMPRESA
  # ----------------------------------------------------------
  
  empresa <- reactive({
    list(
      nombre = if (is.null(input$nombre_empresa) ||
                   input$nombre_empresa == "") {
        "VIOLETANOVA BUSINESS INTELLIGENCE"
      } else {
        input$nombre_empresa
      },
      
      eslogan = if (is.null(input$eslogan) ||
                    input$eslogan == "") {
        "Transformamos datos en decisiones inteligentes"
      } else {
        input$eslogan
      },
      
      mision = if (is.null(input$mision)) {
        mision_inicial
      } else {
        input$mision
      },
      
      vision = if (is.null(input$vision)) {
        vision_inicial
      } else {
        input$vision
      },
      
      valores = if (is.null(input$valores)) {
        valores_iniciales
      } else {
        input$valores
      }
    )
  })
  
  # ----------------------------------------------------------
  # CARGAR ARCHIVO
  # ----------------------------------------------------------
  
  observeEvent(input$archivo, {
    
    req(input$archivo)
    
    extension <- tolower(
      tools::file_ext(input$archivo$name)
    )
    
    tryCatch({
      
      if (extension %in% c("xlsx", "xls")) {
        
        nueva_base <- as.data.frame(
          read_excel(input$archivo$datapath)
        )
        
      } else if (extension == "csv") {
        
        nueva_base <- read.csv(
          input$archivo$datapath,
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
        
      } else {
        
        stop("Formato de archivo no compatible.")
        
      }
      
      if (nrow(nueva_base) == 0 ||
          ncol(nueva_base) == 0) {
        stop("El archivo no contiene datos.")
      }
      
      datos_cargados(nueva_base)
      nombre_archivo(input$archivo$name)
      
      showNotification(
        "La base de datos se cargó correctamente.",
        type = "message",
        duration = 5
      )
      
    }, error = function(e) {
      
      showNotification(
        paste("No se pudo cargar el archivo:", e$message),
        type = "error",
        duration = 8
      )
      
    })
    
  })
  
  # ----------------------------------------------------------
  # BASE ACTUAL
  # ----------------------------------------------------------
  
  datos <- reactive({
    datos_cargados()
  })
  
  # ----------------------------------------------------------
  # PORTADA
  # ----------------------------------------------------------
  
  output$portada <- renderUI({
    
    info <- empresa()
    
    div(
      class = "portada",
      logo_violetanova(115),
      h1(info$nombre),
      h3("BUSINESS INTELLIGENCE"),
      tags$hr(
        style = "width:60%; margin:25px auto; opacity:0.5;"
      ),
      h4(info$eslogan)
    )
    
  })
  
  # ----------------------------------------------------------
  # MISIÓN, VISIÓN Y VALORES EN INICIO
  # ----------------------------------------------------------
  
  output$mision_inicio <- renderText({
    empresa()$mision
  })
  
  output$vision_inicio <- renderText({
    empresa()$vision
  })
  
  output$valores_inicio <- renderText({
    empresa()$valores
  })
  
  # ----------------------------------------------------------
  # VISTA PREVIA DE EMPRESA
  # ----------------------------------------------------------
  
  output$vista_empresa <- renderUI({
    
    info <- empresa()
    
    tagList(
      div(
        style = "text-align:center; padding:15px;",
        logo_violetanova(100),
        h3(info$nombre),
        p(
          style = "color:#9876B5; font-weight:bold;",
          info$eslogan
        )
      ),
      
      tags$hr(),
      
      h4("Misión"),
      p(info$mision),
      
      h4("Visión"),
      p(info$vision),
      
      h4("Valores"),
      p(info$valores)
    )
    
  })
  
  # ----------------------------------------------------------
  # NOMBRE DEL ARCHIVO
  # ----------------------------------------------------------
  
  output$nombre_archivo <- renderText({
    paste("Archivo actual:", nombre_archivo())
  })
  
  # ----------------------------------------------------------
  # IDENTIFICAR VARIABLES NUMÉRICAS Y CATEGÓRICAS
  # ----------------------------------------------------------
  
  variables_numericas <- reactive({
    
    df <- datos()
    
    names(df)[
      vapply(df, is.numeric, logical(1))
    ]
    
  })
  
  variables_categoricas <- reactive({
    
    df <- datos()
    
    nombres <- names(df)[
      vapply(
        df,
        function(x) {
          is.character(x) ||
            is.factor(x) ||
            is.logical(x)
        },
        logical(1)
      )
    ]
    
    nombres
    
  })
  
  # ----------------------------------------------------------
  # SELECTORES DE GRÁFICAS
  # ----------------------------------------------------------
  
  output$selectores_graficas <- renderUI({
    
    numericas <- variables_numericas()
    categoricas <- variables_categoricas()
    
    tagList(
      
      if (length(numericas) > 0) {
        
        selectInput(
          "num_var",
          "Variable numérica:",
          choices = numericas,
          selected = numericas[1]
        )
        
      } else {
        
        p("No hay variables numéricas disponibles.")
        
      },
      
      if (length(categoricas) > 0) {
        
        selectInput(
          "cat_var",
          "Variable categórica:",
          choices = categoricas,
          selected = categoricas[1]
        )
        
      } else {
        
        p("No hay variables categóricas disponibles.")
        
      },
      
      if (length(numericas) > 1) {
        
        selectInput(
          "num_var2",
          "Segunda variable numérica:",
          choices = numericas,
          selected = numericas[2]
        )
        
      } else if (length(numericas) == 1) {
        
        selectInput(
          "num_var2",
          "Segunda variable numérica:",
          choices = numericas,
          selected = numericas[1]
        )
        
      }
      
    )
    
  })
  
  # ----------------------------------------------------------
  # INDICADORES PRINCIPALES
  # ----------------------------------------------------------
  
  output$indicadores <- renderUI({
    
    df <- datos()
    
    total_registros <- nrow(df)
    total_columnas <- ncol(df)
    
    total_vacios <- sum(
      is.na(df)
    )
    
    total_numericas <- sum(
      vapply(df, is.numeric, logical(1))
    )
    
    fluidRow(
      
      column(
        3,
        div(
          class = "kpi",
          p("Total de registros"),
          h2(
            format(total_registros, big.mark = ",")
          )
        )
      ),
      
      column(
        3,
        div(
          class = "kpi",
          p("Total de columnas"),
          h2(total_columnas)
        )
      ),
      
      column(
        3,
        div(
          class = "kpi",
          p("Datos vacíos"),
          h2(
            format(total_vacios, big.mark = ",")
          )
        )
      ),
      
      column(
        3,
        div(
          class = "kpi",
          p("Variables numéricas"),
          h2(total_numericas)
        )
      )
      
    )
    
  })
  
  # ----------------------------------------------------------
  # GRÁFICA 1: HISTOGRAMA
  # ----------------------------------------------------------
  
  output$graf_hist <- renderPlot({
    
    req(input$num_var)
    
    df <- datos()
    
    validate(
      need(
        input$num_var %in% names(df),
        "Selecciona una variable numérica."
      )
    )
    
    valores <- df[[input$num_var]]
    
    validate(
      need(
        is.numeric(valores) &&
          sum(!is.na(valores)) > 0,
        "No hay datos numéricos para mostrar."
      )
    )
    
    ggplot(
      df,
      aes(x = .data[[input$num_var]])
    ) +
      geom_histogram(
        fill = violeta,
        color = blanco,
        bins = 15,
        na.rm = TRUE
      ) +
      labs(
        x = input$num_var,
        y = "Frecuencia"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.background = element_rect(
          fill = blanco,
          color = NA
        ),
        panel.grid.minor = element_blank(),
        axis.title = element_text(color = morado),
        axis.text = element_text(color = texto)
      )
    
  })
  
  # ----------------------------------------------------------
  # GRÁFICA 2: BARRAS POR CATEGORÍA
  # ----------------------------------------------------------
  
  output$graf_barras <- renderPlot({
    
    req(input$cat_var)
    
    df <- datos()
    
    validate(
      need(
        input$cat_var %in% names(df),
        "Selecciona una variable categórica."
      )
    )
    
    df_grafica <- data.frame(
      categoria = as.character(df[[input$cat_var]])
    ) %>%
      filter(
        !is.na(categoria),
        categoria != ""
      ) %>%
      count(categoria, sort = TRUE) %>%
      slice_head(n = 12)
    
    validate(
      need(
        nrow(df_grafica) > 0,
        "No hay categorías disponibles."
      )
    )
    
    ggplot(
      df_grafica,
      aes(
        x = reorder(categoria, n),
        y = n
      )
    ) +
      geom_col(
        fill = violeta,
        width = 0.7
      ) +
      coord_flip() +
      labs(
        x = NULL,
        y = "Cantidad"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        panel.grid.minor = element_blank(),
        axis.title = element_text(color = morado),
        axis.text = element_text(color = texto)
      )
    
  })
  
  # ----------------------------------------------------------
  # GRÁFICA 3: DISPERSIÓN
  # ----------------------------------------------------------
  
  output$graf_dispersion <- renderPlot({
    
    req(input$num_var, input$num_var2)
    
    df <- datos()
    
    validate(
      need(
        input$num_var %in% names(df) &&
          input$num_var2 %in% names(df),
        "Selecciona las variables numéricas."
      )
    )
    
    validate(
      need(
        is.numeric(df[[input$num_var]]) &&
          is.numeric(df[[input$num_var2]]),
        "Las variables seleccionadas deben ser numéricas."
      )
    )
    
    ggplot(
      df,
      aes(
        x = .data[[input$num_var]],
        y = .data[[input$num_var2]]
      )
    ) +
      geom_point(
        color = violeta,
        size = 2.5,
        alpha = 0.7,
        na.rm = TRUE
      ) +
      geom_smooth(
        method = "lm",
        se = FALSE,
        color = morado,
        na.rm = TRUE
      ) +
      labs(
        x = input$num_var,
        y = input$num_var2
      ) +
      theme_minimal(base_size = 12) +
      theme(
        panel.grid.minor = element_blank(),
        axis.title = element_text(color = morado),
        axis.text = element_text(color = texto)
      )
    
  })
  
  # ----------------------------------------------------------
  # GRÁFICA 4: DATOS VACÍOS POR COLUMNA
  # ----------------------------------------------------------
  
  output$graf_vacios <- renderPlot({
    
    df <- datos()
    
    vacios <- data.frame(
      variable = names(df),
      cantidad = vapply(
        df,
        function(x) sum(is.na(x)),
        numeric(1)
      )
    )
    
    vacios <- vacios %>%
      arrange(desc(cantidad))
    
    ggplot(
      vacios,
      aes(
        x = reorder(variable, cantidad),
        y = cantidad
      )
    ) +
      geom_col(
        fill = lila,
        width = 0.7
      ) +
      coord_flip() +
      labs(
        x = NULL,
        y = "Cantidad de datos vacíos"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        panel.grid.minor = element_blank(),
        axis.title = element_text(color = morado),
        axis.text = element_text(color = texto)
      )
    
  })
  
  # ----------------------------------------------------------
  # TABLA DE DATOS CON FILTROS
  # ----------------------------------------------------------
  
  output$tabla_datos <- renderDT({
    
    datatable(
      datos(),
      filter = "top",
      rownames = FALSE,
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        autoWidth = TRUE,
        language = list(
          search = "Buscar:",
          lengthMenu = "Mostrar _MENU_ registros",
          info = "Mostrando _START_ a _END_ de _TOTAL_ registros",
          infoEmpty = "Sin registros disponibles",
          zeroRecords = "No se encontraron resultados",
          paginate = list(
            previous = "Anterior",
            `next` = "Siguiente"
          )
        )
      )
    ) %>%
      formatStyle(
        columns = names(datos()),
        backgroundColor = blanco,
        color = texto
      )
    
  })
  
  # ----------------------------------------------------------
  # DESCARGAR REPORTE EXCEL
  # ----------------------------------------------------------
  
  output$descargar_excel <- downloadHandler(
    
    filename = function() {
      paste0(
        "Reporte_Violetanova_",
        Sys.Date(),
        ".xlsx"
      )
    },
    
    content = function(file) {
      
      df <- datos()
      info <- empresa()
      
      # Hoja de empresa
      hoja_empresa <- data.frame(
        Concepto = c(
          "Nombre de la empresa",
          "Eslogan",
          "Misión",
          "Visión",
          "Valores"
        ),
        Informacion = c(
          info$nombre,
          info$eslogan,
          info$mision,
          info$vision,
          info$valores
        )
      )
      
      # Hoja de indicadores
      hoja_indicadores <- data.frame(
        Indicador = c(
          "Total de registros",
          "Total de columnas",
          "Datos vacíos",
          "Variables numéricas",
          "Archivo utilizado"
        ),
        Resultado = c(
          nrow(df),
          ncol(df),
          sum(is.na(df)),
          sum(vapply(df, is.numeric, logical(1))),
          nombre_archivo()
        )
      )
      
      # Crear libro de Excel
      wb <- createWorkbook()
      
      addWorksheet(wb, "Empresa")
      addWorksheet(wb, "Indicadores")
      addWorksheet(wb, "Base de datos")
      
      writeData(
        wb,
        "Empresa",
        hoja_empresa
      )
      
      writeData(
        wb,
        "Indicadores",
        hoja_indicadores
      )
      
      writeData(
        wb,
        "Base de datos",
        df
      )
      
      # Estilo de encabezados
      estilo <- createStyle(
        fontColour = "#FFFFFF",
        fgFill = morado,
        textDecoration = "bold",
        halign = "center",
        valign = "center",
        border = "Bottom"
      )
      
      for (hoja in c(
        "Empresa",
        "Indicadores",
        "Base de datos"
      )) {
        
        addStyle(
          wb,
          sheet = hoja,
          style = estilo,
          rows = 1,
          cols = 1:ncol(
            if (hoja == "Empresa") {
              hoja_empresa
            } else if (hoja == "Indicadores") {
              hoja_indicadores
            } else {
              df
            }
          ),
          gridExpand = TRUE
        )
        
        setColWidths(
          wb,
          sheet = hoja,
          cols = 1:50,
          widths = "auto"
        )
        
        freezePane(
          wb,
          sheet = hoja,
          firstRow = TRUE
        )
      }
      
      saveWorkbook(
        wb,
        file,
        overwrite = TRUE
      )
      
    }
  )
  
}

# ============================================================
# 9. EJECUTAR APLICACIÓN
# ============================================================

shinyApp(
  ui = ui,
  server = server
)
