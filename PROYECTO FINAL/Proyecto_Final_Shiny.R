library(shiny)
library(bslib)
library(DBI)
library(odbc)
library(dplyr)
library(ggplot2)
library(DT)
library(scales)
library(writexl)
library(zip)
library(grid)

# CONEXIÓN A SQL SERVER 
conectar_bd <- function() {
  dbConnect(
    odbc::odbc(),
    Driver             = "ODBC Driver 17 for SQL Server",
    Server             = "LAPTOP-IO8RKA80\\SQLEXPRESS",
    Database           = "SanLuisito_MatematicaDB",
    Trusted_Connection = "Yes"
  )
}

# FUNCIÓN AUXILIAR PARA GENERAR PDF LIMPIO 
escribir_pdf_tabla <- function(archivo_pdf, titulo, subtitulo_1, subtitulo_2, df_tabla) {
  grDevices::pdf(file = archivo_pdf, width = 8.5, height = 11, paper = "letter")
  on.exit(grDevices::dev.off(), add = TRUE)
  
  grid.newpage()
  
  # Encabezado institucional
  grid.rect(x = 0.5, y = 0.94, width = 0.92, height = 0.08,
            gp = gpar(fill = "#1B4F72", col = NA))
  grid.text(titulo, x = 0.07, y = 0.94, just = "left",
            gp = gpar(col = "white", fontsize = 14, fontface = "bold"))
  
  grid.text(subtitulo_1, x = 0.07, y = 0.87, just = "left",
            gp = gpar(col = "#1B2631", fontsize = 10.5, fontface = "bold"))
  grid.text(subtitulo_2, x = 0.07, y = 0.84, just = "left",
            gp = gpar(col = "#4D5656", fontsize = 10))
  
  # Dibujar tabla paginada si hay muchas filas
  n_filas <- nrow(df_tabla)
  n_cols  <- ncol(df_tabla)
  
  if (n_filas == 0) {
    grid.text("No hay registros para mostrar.", x = 0.07, y = 0.75, just = "left",
              gp = gpar(col = "#C0392B", fontsize = 11))
    return(invisible(NULL))
  }
  
  max_por_pagina <- 28L
  num_paginas <- ceiling(n_filas / max_por_pagina)
  
  for (p in seq_len(num_paginas)) {
    if (p > 1L) {
      grid.newpage()
      grid.text(paste0(titulo, " (Continuación - Pág. ", p, "/", num_paginas, ")"),
                x = 0.07, y = 0.94, just = "left",
                gp = gpar(col = "#1B4F72", fontsize = 12, fontface = "bold"))
    }
    
    idx_ini <- (p - 1L) * max_por_pagina + 1L
    idx_fin <- min(p * max_por_pagina, n_filas)
    sub_df  <- df_tabla[idx_ini:idx_fin, , drop = FALSE]
    
    # Limpiar caracteres no ASCII problemáticos para PDF 
    limpiar_txt <- function(v) {
      iconv(as.character(v), from = "", to = "ASCII//TRANSLIT", sub = "")
    }
    sub_df[] <- lapply(sub_df, limpiar_txt)
    colnames(sub_df) <- limpiar_txt(colnames(sub_df))
    
    y_top <- if (p == 1L) 0.79 else 0.89
    alto_fila <- 0.022
    ancho_total <- 0.86
    x_left <- 0.07
    anchos_col <- rep(ancho_total / n_cols, n_cols)
    
    # Cabecera de tabla
    x_cursor <- x_left
    for (j in seq_len(n_cols)) {
      grid.rect(x = x_cursor, y = y_top, width = anchos_col[j], height = alto_fila,
                just = c("left", "center"), gp = gpar(fill = "#2E86C1", col = "white"))
      grid.text(colnames(sub_df)[j], x = x_cursor + 0.006, y = y_top,
                just = c("left", "center"), gp = gpar(col = "white", fontsize = 8.5, fontface = "bold"))
      x_cursor <- x_cursor + anchos_col[j]
    }
    
    # Filas de datos
    for (i in seq_len(nrow(sub_df))) {
      y_row <- y_top - i * alto_fila
      fondo <- if (i %% 2 == 0) "#F4F6F9" else "white"
      x_cursor <- x_left
      for (j in seq_len(n_cols)) {
        grid.rect(x = x_cursor, y = y_row, width = anchos_col[j], height = alto_fila,
                  just = c("left", "center"), gp = gpar(fill = fondo, col = "#D5DBDB"))
        val_txt <- substr(sub_df[i, j], 1, 34)
        grid.text(val_txt, x = x_cursor + 0.006, y = y_row,
                  just = c("left", "center"), gp = gpar(col = "#1C2833", fontsize = 8))
        x_cursor <- x_cursor + anchos_col[j]
      }
    }
  }
}

# BANCO DE 10 EJERCICIOS VARIADOS
ejercicios_curso <- list(
  "Aritmética" = list(
    list(
      titulo = "Reto 1: Fracciones de una cantidad",
      tema = "Fracciones y Porcentajes",
      teoria = "Para calcular una fracción de un número, multiplica el número por el numerador y divide entre el denominador. Ejemplo: 3/4 de 20 = (3 × 20) / 4 = 15.",
      pregunta = "¿Cuánto es 2/5 de 50?",
      opciones = c("10", "20", "25", "30"),
      correcta = "20",
      explicacion = "2/5 de 50 = (2 × 50) / 5 = 100 / 5 = 20."
    ),
    list(
      titulo = "Reto 2: Operaciones combinadas",
      tema = "Jerarquía de Operaciones",
      teoria = "Primero se resuelven los paréntesis, luego multiplicaciones y divisiones de izquierda a derecha, y al final sumas y restas.",
      pregunta = "¿Cuál es el resultado de 18 + 4 × 3 - 6?",
      opciones = c("60", "24", "16", "28"),
      correcta = "24",
      explicacion = "Primero multiplicas 4 × 3 = 12; luego 18 + 12 - 6 = 24."
    ),
    list(
      titulo = "Reto 3: Porcentaje de un monto",
      tema = "Porcentajes en la vida diaria",
      teoria = "El 25% equivale a 1/4 del total. Para hallar el 25% de un número, puedes dividirlo entre 4 o multiplicarlo por 0.25.",
      pregunta = "En la feria de Ica, un libro cuesta S/ 80 y tiene 25% de descuento. ¿Cuánto es el descuento?",
      opciones = c("S/ 15", "S/ 20", "S/ 25", "S/ 60"),
      correcta = "S/ 20",
      explicacion = "El 25% de 80 es (25 × 80) / 100 = 2000 / 100 = S/ 20."
    ),
    list(
      titulo = "Reto 4: Mínimo Común Múltiplo (MCM)",
      tema = "Divisibilidad y MCM",
      teoria = "El MCM de dos números es el menor múltiplo positivo común a ambos. Múltiplos de 6: 6, 12, 18, 24... Múltiplos de 8: 8, 16, 24...",
      pregunta = "¿Cuál es el mínimo común múltiplo (MCM) de 6 y 8?",
      opciones = c("12", "16", "24", "48"),
      correcta = "24",
      explicacion = "El primer múltiplo que comparten 6 y 8 es el 24."
    )
  ),
  "Álgebra" = list(
    list(
      titulo = "Reto 5: Ecuación lineal sencilla",
      tema = "Ecuaciones de Primer Grado",
      teoria = "Para despejar la incógnita x, aplica la operación inversa a ambos miembros de la igualdad manteniendo el equilibrio.",
      pregunta = "Si 3x - 4 = 11, ¿cuánto vale x?",
      opciones = c("3", "5", "7", "15"),
      correcta = "5",
      explicacion = "Suma 4 a ambos lados: 3x = 15; luego divide entre 3: x = 5."
    ),
    list(
      titulo = "Reto 6: Valor numérico de una expresión",
      tema = "Expresiones Algebraicas",
      teoria = "Sustituye el valor numérico dado en el lugar de la variable y resuelve las operaciones indicadas.",
      pregunta = "¿Qué valor toma la expresión 2x + 7 cuando x = 4?",
      opciones = c("11", "13", "15", "18"),
      correcta = "15",
      explicacion = "Al reemplazar x = 4: 2(4) + 7 = 8 + 7 = 15."
    ),
    list(
      titulo = "Reto 7: Sucesión numérica",
      tema = "Patrones y Secuencias",
      teoria = "Observa cuánto aumenta o disminuye cada término respecto al anterior para descubrir la regla de formación.",
      pregunta = "¿Qué número continúa en la sucesión: 5, 9, 13, 17, ...?",
      opciones = c("19", "20", "21", "22"),
      correcta = "21",
      explicacion = "Cada término aumenta en 4: 17 + 4 = 21."
    )
  ),
  "Geometría" = list(
    list(
      titulo = "Reto 8: Área de un rectángulo",
      tema = "Áreas de Regiones Planas",
      teoria = "El área de un rectángulo se calcula multiplicando la longitud de su base por su altura (A = b × h).",
      pregunta = "¿Cuál es el área de un rectángulo de 8 cm de base y 5 cm de altura?",
      opciones = c("13 cm²", "26 cm²", "40 cm²", "80 cm²"),
      correcta = "40 cm²",
      explicacion = "Área = 8 cm × 5 cm = 40 cm²."
    ),
    list(
      titulo = "Reto 9: Ángulos interiores de un triángulo",
      tema = "Triángulos y Propiedades",
      teoria = "En todo triángulo, la suma de las medidas de sus tres ángulos interiores es siempre igual a 180°.",
      pregunta = "En un triángulo, dos ángulos miden 65° y 55°. ¿Cuánto mide el tercer ángulo?",
      opciones = c("50°", "60°", "70°", "120°"),
      correcta = "60°",
      explicacion = "180° - (65° + 55°) = 180° - 120° = 60°."
    ),
    list(
      titulo = "Reto 10: Perímetro de un cuadrado",
      tema = "Perímetros de Polígonos",
      teoria = "El perímetro es la medida del contorno de una figura. En un cuadrado, los 4 lados son iguales, así que Perímetro = 4 × lado.",
      pregunta = "Un patio cuadrado tiene 9 metros de lado. ¿Cuál es su perímetro?",
      opciones = c("18 m", "27 m", "36 m", "81 m"),
      correcta = "36 m",
      explicacion = "Perímetro = 4 × 9 m = 36 m."
    )
  )
)

# INTERFAZ DE USUARIO (UI)
ui <- page_fluid(
  theme = bs_theme(
    version = 5,
    bootswatch = "zephyr",
    primary = "#1B4F72",
    secondary = "#2E86C1",
    success = "#1E8449",
    warning = "#D68910",
    danger = "#C0392B",
    base_font = font_google("Inter")
  ),
  uiOutput("vista_principal")
)

# LÓGICA DEL SERVIDOR (SERVER)
server <- function(input, output, session) {
  
  sesion <- reactiveValues(
    autenticado = FALSE,
    rol = NULL,
    codigo = NULL,
    nombre = NULL,
    seccion = NULL
  )
  
  recargar <- reactiveVal(0)
  
  datos_notas <- reactive({
    recargar()
    con <- conectar_bd()
    on.exit(dbDisconnect(con))
    dbGetQuery(con, "SELECT * FROM vw_ConsolidadoMatematica")
  })
  
  # PANTALLA DE INICIO DE SESIÓN
  output$vista_principal <- renderUI({
    if (!isTRUE(sesion$autenticado)) {
      return(
        div(
          style = "max-width: 480px; margin: 60px auto;",
          card(
            card_header(
              style = "background-color: #1B4F72; color: white;",
              h4(icon("graduation-cap"), " I.E. San Luisito - Ica | 6.º Grado", class = "mb-0")
            ),
            p("Inicia sesión como ", strong("Estudiante"), " para practicar 10 ejercicios de Aritmética, Álgebra y Geometría, descargar tus notas en PDF y gestionar solicitudes, o como ", strong("Docente"), " para administrar el aula y reportes."),
            radioButtons("login_rol", "Tipo de Usuario:",
                         choices = c("Estudiante" = "estudiante", "Docente" = "docente"),
                         inline = TRUE),
            conditionalPanel(
              condition = "input.login_rol == 'estudiante'",
              textInput("login_codigo", "Código de Estudiante:", placeholder = "Ej: SL26-A01")
            ),
            conditionalPanel(
              condition = "input.login_rol == 'docente'",
              textInput("login_usuario", "Usuario Docente:", value = "docente.sanluisito"),
              passwordInput("login_clave", "Contraseña:", placeholder = "Clave: docente2026")
            ),
            actionButton("btn_login", "Iniciar Sesión", class = "btn-primary w-100 mt-2", icon = icon("sign-in-alt"))
          )
        )
      )
    }
    
    # VISTA ESTUDIANTE 
    if (sesion$rol == "estudiante") {
      return(
        page_navbar(
          title = tags$span(
            icon("user-graduate"),
            strong(paste0(sesion$nombre, " (6.º ", sesion$seccion, ")")),
            tags$small(" | I.E. San Luisito - Ica", style = "opacity: 0.85;")
          ),
          bg = "#1B4F72",
          inverse = TRUE,
          nav_panel(
            title = "Mis Notas y Práctica",
            icon = icon("chart-line"),
            layout_sidebar(
              sidebar = sidebar(
                title = "Mi Resumen y PDF",
                p(strong("Estudiante:"), sesion$nombre),
                p(strong("Código:"), sesion$codigo),
                p(strong("Grado y Sección:"), paste("6.º Primaria -", sesion$seccion)),
                hr(),
                downloadButton("descargar_pdf_alumno", "Descargar Mis Notas (PDF)", class = "btn-danger w-100", icon = icon("file-pdf")),
                hr(),
                p(class = "small text-muted", "Descarga tu boleta en PDF (.pdf) con tus notas de Aritmética, Álgebra y Geometría.")
              ),
              layout_column_wrap(
                width = 1/3,
                value_box(
                  title = "Promedio Personal",
                  value = textOutput("alumno_promedio"),
                  showcase = icon("star"),
                  theme = "primary"
                ),
                value_box(
                  title = "Áreas Evaluadas",
                  value = "3 Áreas",
                  showcase = icon("layer-group"),
                  theme = "info"
                ),
                value_box(
                  title = "Sección",
                  value = paste("6.º", sesion$seccion),
                  showcase = icon("users"),
                  theme = "success"
                )
              ),
              card(
                card_header("Mis Calificaciones - 6.º Grado"),
                DTOutput("tabla_mis_notas")
              )
            )
          ),
          nav_panel(
            title = "Aprender (10 Retos)",
            icon = icon("book-open"),
            layout_sidebar(
              sidebar = sidebar(
                title = "Selecciona un Curso y Reto",
                selectInput("curso_estudio", "Área Matemática:",
                            choices = c("Aritmética", "Álgebra", "Geometría")),
                uiOutput("selector_reto_ui"),
                hr(),
                p(class = "small text-muted", "4 retos de Aritmética, 3 de Álgebra y 3 de Geometría.")
              ),
              card(
                card_header(textOutput("titulo_reto")),
                h5(icon("lightbulb"), " Guía de Aprendizaje"),
                p(textOutput("texto_teoria")),
                hr(),
                h5(icon("pencil-alt"), " Ejercicio Práctico"),
                p(strong(textOutput("texto_pregunta"))),
                uiOutput("ui_opciones_reto"),
                br(),
                actionButton("btn_verificar_reto", "Comprobar Respuesta", class = "btn-success", icon = icon("check")),
                br(), br(),
                uiOutput("resultado_reto")
              )
            )
          ),
          nav_panel(
            title = "Mis solicitudes",
            icon = icon("folder-open"),
            card(
              card_header("Mis Solicitudes de Reforzamiento o Revisión"),
              DTOutput("tabla_mis_solicitudes")
            )
          ),
          nav_panel(
            title = "Nueva solicitud",
            icon = icon("plus-circle"),
            layout_column_wrap(
              width = 1/2,
              card(
                card_header("Enviar Solicitud Académica"),
                selectInput("alu_sol_tipo", "Tipo de Solicitud:",
                            choices = c("Reforzamiento Escolar", "Tutoría Personalizada",
                                        "Revisión de Evaluación", "Taller de Nivelación")),
                selectInput("alu_sol_area", "Área Matemática:",
                            choices = c("Aritmética", "Álgebra", "Geometría")),
                textAreaInput("alu_sol_desc", "¿En qué necesitas ayuda?", rows = 4,
                              placeholder = "Escribe el tema o duda que deseas reforzar..."),
                actionButton("btn_enviar_sol_alumno", "Enviar Solicitud", class = "btn-success w-100", icon = icon("paper-plane"))
              ),
              card(
                card_header("Escala de Logro MINEDU"),
                tags$ul(
                  tags$li(strong("AD (18 - 20):"), " Logro Destacado"),
                  tags$li(strong("A (14 - 17.9):"), " Logro Esperado"),
                  tags$li(strong("B (11 - 13.9):"), " En Proceso"),
                  tags$li(strong("C (0 - 10.9):"), " En Inicio")
                )
              )
            )
          ),
          nav_panel(
            title = "Ayuda",
            icon = icon("question-circle"),
            card(
              card_header("Guía del Estudiante - I.E. San Luisito"),
              p("1. En ", strong("Mis Notas y Práctica"), " revisa tus calificaciones y haz clic en ", strong("Descargar Mis Notas (PDF)"), " para guardar tu boleta en PDF."),
              p("2. En ", strong("Aprender (10 Retos)"), " lee la explicación y marca tu alternativa; la respuesta y explicación aparecerán al pulsar ", strong("Comprobar Respuesta"), "."),
              p("3. Usa ", strong("Nueva solicitud"), " y ", strong("Mis solicitudes"), " para pedir apoyo en un tema y ver su estado.")
            )
          ),
          nav_spacer(),
          nav_item(actionButton("btn_logout", "Cerrar Sesión", class = "btn-outline-light btn-sm", icon = icon("sign-out-alt")))
        )
      )
    }
    
    # VISTA DOCENTE 
    page_navbar(
      title = tags$span(
        icon("chalkboard-teacher"),
        strong("I.E. San Luisito - Ica"),
        tags$small(" | Panel Docente 6.º Grado", style = "opacity: 0.85;")
      ),
      bg = "#1B4F72",
      inverse = TRUE,
      nav_panel(
        title = "Diagnóstico y Resultados",
        icon = icon("chart-line"),
        layout_sidebar(
          sidebar = sidebar(
            title = "Filtros y Descargas",
            selectInput("filtro_seccion", "Grado y Sección (6.º Primaria):",
                        choices = c("Todas las secciones (A, B, C, D)" = "TODAS",
                                    "Sección A" = "A", "Sección B" = "B",
                                    "Sección C" = "C", "Sección D" = "D")),
            selectInput("filtro_area", "Área Evaluada:",
                        choices = c("Todas las áreas" = "TODAS", "Aritmética", "Álgebra", "Geometría")),
            hr(),
            strong("Reportes Oficiales:"),
            br(), br(),
            downloadButton("descargar_pdf_salon", "Descargar Salón (PDF)", class = "btn-danger w-100 mb-2", icon = icon("file-pdf")),
            downloadButton("descargar_zip_todos", "Todos los Salones (ZIP)", class = "btn-primary w-100", icon = icon("file-archive"))
          ),
          layout_column_wrap(
            width = 1/4,
            value_box(title = "Total Estudiantes", value = textOutput("kpi_alumnos"), showcase = icon("users"), theme = "primary"),
            value_box(title = "Promedio General", value = textOutput("kpi_promedio"), showcase = icon("calculator"), theme = "info"),
            value_box(title = "Logro Esperado / Destacado (A-AD)", value = textOutput("kpi_logrados"), showcase = icon("check-circle"), theme = "success"),
            value_box(title = "En Inicio / Riesgo (C)", value = textOutput("kpi_riesgo"), showcase = icon("exclamation-triangle"), theme = "danger")
          ),
          layout_column_wrap(
            width = 1/2,
            card(card_header("Promedio por Competencia"), plotOutput("grafico_areas", height = "300px")),
            card(card_header("Niveles de Logro por Sección"), plotOutput("grafico_logros", height = "300px"))
          ),
          card(card_header("Seguimiento de Calificaciones de Estudiantes"), DTOutput("tabla_notas"))
        )
      ),
      nav_panel(
        title = "Matrícula",
        icon = icon("id-card"),
        layout_column_wrap(
          width = 1/3,
          card(
            card_header("Registrar Nuevo Estudiante"),
            textInput("mat_codigo", "Código de Alumno:", placeholder = "Ej: SL26-A26"),
            textInput("mat_nombre", "Nombres y Apellidos:", placeholder = "Apellidos y Nombres completos"),
            selectInput("mat_seccion", "Sección (6.º Primaria):", choices = c("A", "B", "C", "D")),
            numericInput("mat_arit", "Nota Diagnóstica - Aritmética (0-20):", value = 12, min = 0, max = 20, step = 0.5),
            numericInput("mat_alg", "Nota Diagnóstica - Álgebra (0-20):", value = 11, min = 0, max = 20, step = 0.5),
            numericInput("mat_geom", "Nota Diagnóstica - Geometría (0-20):", value = 12, min = 0, max = 20, step = 0.5),
            actionButton("btn_matricular", "Guardar Matrícula y Notas", class = "btn-primary w-100", icon = icon("save"))
          ),
          card(col_span = 2, card_header("Padrón Oficial de Estudiantes Matriculados"), DTOutput("tabla_matricula"))
        )
      ),
      nav_panel(
        title = "Mis solicitudes",
        icon = icon("folder-open"),
        card(
          card_header("Seguimiento de Solicitudes de Reforzamiento y Revisión Académica"),
          p("Consulta el estado de las intervenciones pedagógicas registradas para los estudiantes de 6.º grado."),
          DTOutput("tabla_solicitudes")
        )
      ),
      nav_panel(
        title = "Nueva solicitud",
        icon = icon("plus-circle"),
        layout_column_wrap(
          width = 1/2,
          card(
            card_header("Registrar Solicitud de Acompañamiento Pedagógico"),
            uiOutput("selector_alumno_sol"),
            selectInput("sol_tipo", "Tipo de Solicitud:",
                        choices = c("Reforzamiento Escolar", "Tutoría Personalizada",
                                    "Revisión de Evaluación", "Taller de Nivelación")),
            selectInput("sol_area", "Área Matemática Prioritaria:",
                        choices = c("Aritmética", "Álgebra", "Geometría")),
            textAreaInput("sol_desc", "Descripción o Sustento Pedagógico:", rows = 4,
                          placeholder = "Detalla las dificultades observadas en el estudiante..."),
            actionButton("btn_enviar_sol", "Enviar Solicitud", class = "btn-success w-100", icon = icon("paper-plane"))
          ),
          card(
            card_header("Criterios de Priorización (Escala MINEDU)"),
            tags$ul(
              tags$li(strong("C - En Inicio (0 a 10.9):"), " Derivación inmediata a Taller de Nivelación y Tutoría."),
              tags$li(strong("B - En Proceso (11 a 13.9):"), " Asignación a Reforzamiento Escolar semanal por competencia."),
              tags$li(strong("A - Logro Esperado (14 a 17.9):"), " Consolidación de competencias para transición a secundaria."),
              tags$li(strong("AD - Logro Destacado (18 a 20):"), " Preparación para olimpiadas matemáticas escolares.")
            )
          )
        )
      ),
      nav_panel(
        title = "Ayuda",
        icon = icon("question-circle"),
        layout_column_wrap(
          width = 1/2,
          card(
            card_header("Guía Rápida del Sistema"),
            h5("1. Diagnóstico y Resultados"),
            p("Filtra por sección (A, B, C, D) o por área evaluada (Aritmética, Álgebra, Geometría) y descarga el reporte en PDF por salón o el paquete ZIP de todos los salones."),
            h5("2. Matrícula"),
            p("Permite incorporar nuevos estudiantes al padrón de 6.º grado registrando simultáneamente su evaluación diagnóstica inicial en las tres ramas matemáticas."),
            h5("3. Mis solicitudes y Nueva solicitud"),
            p("Registra derivaciones a talleres de refuerzo o tutoría desde 'Nueva solicitud' y revisa su seguimiento en 'Mis solicitudes'.")
          ),
          card(
            card_header("Soporte Técnico y Base de Datos"),
            p(strong("Institución Educativa:"), " I.E. San Luisito - Ica, Perú"),
            p(strong("Nivel y Grado:"), " 6.º Grado de Educación Primaria (Secciones A, B, C y D)"),
            p(strong("Motor de Base de Datos:"), " Microsoft SQL Server (SanLuisito_MatematicaDB)"),
            p(strong("Versión del Sistema:"), " v1.7 - Año Académico 2026")
          )
        )
      ),
      nav_spacer(),
      nav_item(actionButton("btn_logout", "Cerrar Sesión", class = "btn-outline-light btn-sm", icon = icon("sign-out-alt")))
    )
  })
  
  # EVENTO LOGIN
  observeEvent(input$btn_login, {
    if (input$login_rol == "docente") {
      if (identical(trimws(input$login_clave), "docente2026")) {
        sesion$autenticado <- TRUE
        sesion$rol <- "docente"
        sesion$nombre <- "Docente 6.º Grado"
      } else {
        showNotification("Contraseña docente incorrecta (usa docente2026).", type = "error")
      }
    } else {
      cod <- toupper(trimws(input$login_codigo))
      req(nzchar(cod))
      con <- conectar_bd()
      on.exit(dbDisconnect(con))
      alu <- dbGetQuery(con, "SELECT CodigoAlumno, NombresApellidos, Seccion FROM Estudiante WHERE CodigoAlumno = ?", params = list(cod))
      if (nrow(alu) == 1) {
        sesion$autenticado <- TRUE
        sesion$rol <- "estudiante"
        sesion$codigo <- alu$CodigoAlumno[1]
        sesion$nombre <- alu$NombresApellidos[1]
        sesion$seccion <- alu$Seccion[1]
      } else {
        showNotification("Código de estudiante no encontrado. Verifica el código (ej. SL26-A01).", type = "error")
      }
    }
  })
  
  observeEvent(input$btn_logout, {
    sesion$autenticado <- FALSE
    sesion$rol <- NULL
    sesion$codigo <- NULL
    sesion$nombre <- NULL
    sesion$seccion <- NULL
  })
  
  # LÓGICA ESTUDIANTE: 10 EJERCICIOS + NOTAS + PDF PERSONAL + SOLICITUDES
  output$selector_reto_ui <- renderUI({
    req(input$curso_estudio)
    lista_area <- ejercicios_curso[[input$curso_estudio]]
    etiquetas <- vapply(lista_area, function(x) x$titulo, character(1))
    opciones <- setNames(seq_along(lista_area), etiquetas)
    selectInput("nro_reto", "Selecciona el Reto:", choices = opciones)
  })
  
  reto_actual <- reactive({
    req(input$curso_estudio, input$nro_reto)
    idx <- as.integer(input$nro_reto)
    lista_area <- ejercicios_curso[[input$curso_estudio]]
    idx <- max(1L, min(idx, length(lista_area)))
    lista_area[[idx]]
  })
  
  observeEvent(list(input$curso_estudio, input$nro_reto, input$resp_alumno), {
    output$resultado_reto <- renderUI(NULL)
  }, ignoreInit = TRUE)
  
  output$titulo_reto <- renderText({
    paste0(input$curso_estudio, " — ", reto_actual()$titulo, " (", reto_actual()$tema, ")")
  })
  
  output$texto_teoria <- renderText({ reto_actual()$teoria })
  output$texto_pregunta <- renderText({ reto_actual()$pregunta })
  
  output$ui_opciones_reto <- renderUI({
    req(reto_actual())
    radioButtons("resp_alumno", "Elige una alternativa:", choices = reto_actual()$opciones, selected = character(0))
  })
  
  observeEvent(input$btn_verificar_reto, {
    req(input$resp_alumno, reto_actual())
    elegida <- trimws(as.character(input$resp_alumno))
    correcta <- trimws(as.character(reto_actual()$correcta))
    es_correcta <- identical(elegida, correcta)
    
    output$resultado_reto <- renderUI({
      if (es_correcta) {
        div(
          class = "alert alert-success",
          icon("check-circle"),
          strong(" ¡Muy bien! Respuesta correcta. "),
          reto_actual()$explicacion
        )
      } else {
        div(
          class = "alert alert-warning",
          icon("info-circle"),
          strong(" ¡Sigue intentando! Respuesta incorrecta. "),
          reto_actual()$explicacion
        )
      }
    })
  })
  
  mis_notas_df <- reactive({
    req(sesion$codigo)
    datos_notas() %>% filter(CodigoAlumno == sesion$codigo)
  })
  
  output$alumno_promedio <- renderText({
    sprintf("%.2f / 20", mean(mis_notas_df()$Nota, na.rm = TRUE))
  })
  
  output$tabla_mis_notas <- renderDT({
    mis_notas_df() %>%
      select(`Área Evaluada` = AreaEvaluada, `Nota` = Nota, `Estado de Logro` = EstadoLogro) %>%
      datatable(options = list(dom = "t"), rownames = FALSE)
  })
  
  output$descargar_pdf_alumno <- downloadHandler(
    filename = function() {
      paste0("Boleta_Notas_", sesion$codigo, "_", Sys.Date(), ".pdf")
    },
    contentType = "application/pdf",
    content = function(file) {
      df_alu <- mis_notas_df() %>%
        select(Area = AreaEvaluada, Nota = Nota, Logro = EstadoLogro)
      
      prom_txt <- sprintf("%.2f / 20", mean(df_alu$Nota, na.rm = TRUE))
      escribir_pdf_tabla(
        archivo_pdf = file,
        titulo = "I.E. SAN LUISITO - ICA | BOLETA DE NOTAS (6.º GRADO)",
        subtitulo_1 = paste0("Estudiante: ", sesion$nombre, "  |  Codigo: ", sesion$codigo, "  |  Seccion: 6.º ", sesion$seccion),
        subtitulo_2 = paste0("Promedio General: ", prom_txt, "  |  Fecha: ", Sys.Date()),
        df_tabla = df_alu
      )
    }
  )
  
  observeEvent(input$btn_enviar_sol_alumno, {
    req(sesion$codigo, input$alu_sol_desc)
    con <- conectar_bd()
    on.exit(dbDisconnect(con))
    dbExecute(con, "INSERT INTO SolicitudAcademica (CodigoAlumno, TipoSolicitud, AreaEnfoque, Descripcion) VALUES (?, ?, ?, ?)",
              params = list(sesion$codigo, input$alu_sol_tipo, input$alu_sol_area, trimws(input$alu_sol_desc)))
    showNotification("Tu solicitud fue enviada correctamente.", type = "message")
    updateTextAreaInput(session, "alu_sol_desc", value = "")
    recargar(recargar() + 1)
  })
  
  output$tabla_mis_solicitudes <- renderDT({
    req(sesion$codigo)
    recargar()
    con <- conectar_bd()
    on.exit(dbDisconnect(con))
    query <- "
      SELECT IdSolicitud AS [ID], TipoSolicitud AS [Tipo], AreaEnfoque AS [Área],
             Descripcion AS [Descripción], EstadoSolicitud AS [Estado], FechaRegistro AS [Fecha]
      FROM SolicitudAcademica
      WHERE CodigoAlumno = ?
      ORDER BY FechaRegistro DESC"
    datatable(dbGetQuery(con, query, params = list(sesion$codigo)), options = list(pageLength = 8), rownames = FALSE)
  })
  
  # LÓGICA DOCENTE
  datos_filtrados <- reactive({
    df <- datos_notas()
    if (!is.null(input$filtro_seccion) && input$filtro_seccion != "TODAS") {
      df <- df %>% filter(Seccion == input$filtro_seccion)
    }
    if (!is.null(input$filtro_area) && input$filtro_area != "TODAS") {
      df <- df %>% filter(AreaEvaluada == input$filtro_area)
    }
    df
  })
  
  output$descargar_pdf_salon <- downloadHandler(
    filename = function() {
      sec <- ifelse(input$filtro_seccion == "TODAS", "Todas_Secciones", paste0("Seccion_", input$filtro_seccion))
      paste0("Reporte_SanLuisito_6to_", sec, "_", Sys.Date(), ".pdf")
    },
    contentType = "application/pdf",
    content = function(file) {
      df_pdf <- datos_filtrados() %>%
        select(Codigo = CodigoAlumno, Estudiante = NombresApellidos, Seccion = GradoSeccion,
               Area = AreaEvaluada, Nota = Nota, Logro = EstadoLogro)
      
      sec_txt  <- ifelse(input$filtro_seccion == "TODAS", "Todas (A, B, C, D)", paste("Seccion", input$filtro_seccion))
      area_txt <- ifelse(input$filtro_area == "TODAS", "Todas las Areas", input$filtro_area)
      prom_txt <- sprintf("%.2f / 20", mean(df_pdf$Nota, na.rm = TRUE))
      
      escribir_pdf_tabla(
        archivo_pdf = file,
        titulo = "I.E. SAN LUISITO - ICA | DIAGNOSTICO MATEMATICO (6.º GRADO)",
        subtitulo_1 = paste0("Seccion: ", sec_txt, "  |  Area: ", area_txt, "  |  Fecha: ", Sys.Date()),
        subtitulo_2 = paste0("Estudiantes: ", length(unique(df_pdf$Codigo)), "  |  Promedio: ", prom_txt),
        df_tabla = df_pdf
      )
    }
  )
  
  output$descargar_zip_todos <- downloadHandler(
    filename = function() {
      paste0("Notas_Todos_Los_Salones_SanLuisito_6to_", Sys.Date(), ".zip")
    },
    contentType = "application/zip",
    content = function(file) {
      withProgress(message = "Empaquetando ZIP de todos los salones...", value = 0.3, {
        df_all <- datos_notas() %>%
          select(`Código` = CodigoAlumno, `Nombres y Apellidos` = NombresApellidos,
                 `Sección` = Seccion, `Grado y Sección` = GradoSeccion,
                 `Área` = NombreArea, `Competencia Evaluada` = AreaEvaluada,
                 `Nota` = Nota, `Estado de Logro` = EstadoLogro)
        zip_dir <- tempfile("zip_salones_")
        dir.create(zip_dir, recursive = TRUE)
        write_xlsx(df_all, path = file.path(zip_dir, "00_Todos_Los_Salones_Juntos.xlsx"))
        for (s in c("A", "B", "C", "D")) {
          write_xlsx(df_all %>% filter(`Sección` == s), path = file.path(zip_dir, paste0("Seccion_", s, ".xlsx")))
        }
        setProgress(0.8)
        zip::zipr(zipfile = file, files = list.files(zip_dir, full.names = TRUE), root = zip_dir)
      })
    }
  )
  
  output$kpi_alumnos <- renderText({ length(unique(datos_filtrados()$CodigoAlumno)) })
  output$kpi_promedio <- renderText({ sprintf("%.2f / 20", mean(datos_filtrados()$Nota, na.rm = TRUE)) })
  output$kpi_logrados <- renderText({ sprintf("%.1f%%", mean(grepl("^AD|^A ", datos_filtrados()$EstadoLogro)) * 100) })
  output$kpi_riesgo <- renderText({ sprintf("%.1f%%", mean(grepl("^C ", datos_filtrados()$EstadoLogro)) * 100) })
  
  output$grafico_areas <- renderPlot({
    df <- datos_filtrados() %>% group_by(AreaEvaluada, Seccion) %>% summarise(Promedio = mean(Nota), .groups = "drop")
    ggplot(df, aes(x = AreaEvaluada, y = Promedio, fill = Seccion)) +
      geom_col(position = "dodge", width = 0.7) +
      geom_hline(yintercept = 11, linetype = "dashed", color = "#C0392B", linewidth = 0.8) +
      scale_fill_brewer(palette = "Blues") +
      ylim(0, 20) +
      labs(x = "Competencia Matemática", y = "Nota Promedio (0-20)", fill = "Sección") +
      theme_minimal(base_size = 13)
  })
  
  output$grafico_logros <- renderPlot({
    df <- datos_filtrados() %>% count(Seccion, EstadoLogro)
    ggplot(df, aes(x = Seccion, y = n, fill = EstadoLogro)) +
      geom_col(position = "fill") +
      scale_y_continuous(labels = scales::percent) +
      scale_fill_manual(values = c(
        "AD - Logro Destacado" = "#1E8449", "A - Logro Esperado" = "#2E86C1",
        "B - En Proceso" = "#F39C12", "C - En Inicio" = "#C0392B"
      )) +
      labs(x = "Sección (6.º Grado)", y = "Porcentaje", fill = "Estado de Logro") +
      theme_minimal(base_size = 13)
  })
  
  output$tabla_notas <- renderDT({
    datos_filtrados() %>%
      select(`Código` = CodigoAlumno, `Nombres y Apellidos` = NombresApellidos,
             `Grado y Sección` = GradoSeccion, `Área Evaluada` = AreaEvaluada,
             `Nota` = Nota, `Estado de Logro` = EstadoLogro) %>%
      datatable(options = list(pageLength = 10), rownames = FALSE)
  })
  
  output$tabla_matricula <- renderDT({
    recargar()
    con <- conectar_bd()
    on.exit(dbDisconnect(con))
    df <- dbGetQuery(con, "SELECT CodigoAlumno AS [Código], NombresApellidos AS [Nombres y Apellidos], Grado, Seccion AS [Sección], FechaMatricula AS [Fecha Matrícula], EstadoMatricula AS [Estado] FROM Estudiante ORDER BY Seccion, CodigoAlumno")
    datatable(df, options = list(pageLength = 12), rownames = FALSE)
  })
  
  observeEvent(input$btn_matricular, {
    req(input$mat_codigo, input$mat_nombre)
    con <- conectar_bd()
    on.exit(dbDisconnect(con))
    tryCatch({
      dbExecute(con, "INSERT INTO Estudiante (CodigoAlumno, NombresApellidos, Grado, Seccion) VALUES (?, ?, '6.º Primaria', ?)",
                params = list(trimws(input$mat_codigo), trimws(input$mat_nombre), input$mat_seccion))
      areas <- c("Aritmética", "Álgebra", "Geometría")
      notas <- c(input$mat_arit, input$mat_alg, input$mat_geom)
      for (i in 1:3) {
        dbExecute(con, "INSERT INTO EvaluacionMatematica (CodigoAlumno, NombreArea, AreaEvaluada, Nota) VALUES (?, 'Matemática', ?, ?)",
                  params = list(trimws(input$mat_codigo), areas[i], notas[i]))
      }
      showNotification("Estudiante matriculado correctamente.", type = "message")
      updateTextInput(session, "mat_codigo", value = "")
      updateTextInput(session, "mat_nombre", value = "")
      recargar(recargar() + 1)
    }, error = function(e) {
      showNotification(paste("Error al registrar:", e$message), type = "error")
    })
  })
  
  output$selector_alumno_sol <- renderUI({
    df <- datos_notas() %>% distinct(CodigoAlumno, NombresApellidos, Seccion)
    opciones <- setNames(df$CodigoAlumno, paste0(df$CodigoAlumno, " - ", df$NombresApellidos, " (6.º ", df$Seccion, ")"))
    selectInput("sol_alumno", "Seleccionar Estudiante:", choices = opciones)
  })
  
  observeEvent(input$btn_enviar_sol, {
    req(input$sol_alumno, input$sol_desc)
    con <- conectar_bd()
    on.exit(dbDisconnect(con))
    dbExecute(con, "INSERT INTO SolicitudAcademica (CodigoAlumno, TipoSolicitud, AreaEnfoque, Descripcion) VALUES (?, ?, ?, ?)",
              params = list(input$sol_alumno, input$sol_tipo, input$sol_area, trimws(input$sol_desc)))
    showNotification("Solicitud registrada.", type = "message")
    updateTextAreaInput(session, "sol_desc", value = "")
    recargar(recargar() + 1)
  })
  
  output$tabla_solicitudes <- renderDT({
    recargar()
    con <- conectar_bd()
    on.exit(dbDisconnect(con))
    query <- "
      SELECT s.IdSolicitud AS [ID], s.CodigoAlumno AS [Código], e.NombresApellidos AS [Estudiante],
             e.Seccion AS [Sección], s.TipoSolicitud AS [Tipo], s.AreaEnfoque AS [Área Enfoque],
             s.Descripcion AS [Descripción], s.EstadoSolicitud AS [Estado], s.FechaRegistro AS [Fecha]
      FROM SolicitudAcademica s
      INNER JOIN Estudiante e ON s.CodigoAlumno = e.CodigoAlumno
      ORDER BY s.FechaRegistro DESC"
    datatable(dbGetQuery(con, query), options = list(pageLength = 10), rownames = FALSE)
  })
}

shinyApp(ui, server)
