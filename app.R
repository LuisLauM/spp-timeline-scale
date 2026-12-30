
# =============================================================================
# ESCALAS DE TIEMPO POR ESPECIE
# Aplicación Shiny
# =============================================================================

library(shiny)
library(shinyWidgets)
library(colourpicker)
library(systemfonts)
library(dplyr)
library(tidyr)
library(ggplot2)
library(ragg)
library(svglite)

options(shiny.useragg = TRUE)


# 1. CONFIGURACIÓN ------------------------------------------------------------

etiquetas <- setNames(
  object = 1:7,
  nm = c(
    "Días", "Semanas", "Meses", "Años",
    "Décadas", "Siglos", "Milenios"
  )
)

fuentes <- c(
  "DejaVu Sans",
  "DejaVu Serif",
  "DejaVu Sans Mono",
  "Lato",
  "Noto Sans",
  "Noto Serif",
  "EB Garamond",
  "Carlito",
  "Caladea"
)


# 2. PALETAS DE COLORES -------------------------------------------------------

hcl <- function(p) {
  force(p)
  function(n) hcl.colors(n, p)
}

cualitativa <- function(p) {
  force(p)

  function(n) {
    cols <- unname(palette.colors(palette = p))

    if (n <= length(cols)) {
      cols[seq_len(n)]
    } else {
      colorRampPalette(cols)(n)
    }
  }
}

paletas <- list(
  "Rainbow (original)" = rainbow,
  "Alphabet" = cualitativa("Alphabet"),
  "Polychrome 36" = cualitativa("Polychrome 36"),
  "Dark 3" = hcl("Dark 3"),
  "Set 3" = hcl("Set 3"),
  "Warm" = hcl("Warm"),
  "Cold" = hcl("Cold"),
  "Viridis" = hcl("Viridis"),
  "Plasma" = hcl("Plasma"),
  "Batlow" = hcl("Batlow")
)


# 3. CONVERSIÓN DE UNIDADES ---------------------------------------------------

txt2num <- function(x) {

  x <- gsub(
    x = x,
    pattern = "[[:blank:]]*",
    replacement = ""
  )

  if (!grepl("^[0-9]+(\\.[0-9]+)?[[:alpha:]]+$", x)) {
    stop(
      sprintf(
        paste(
          "El valor '%s' no es válido.",
          "Utiliza un número y un sufijo, por ejemplo: 6me."
        ),
        x
      )
    )
  }

  val <- gsub(
    x = x,
    pattern = "[[:alpha:]]+$",
    replacement = ""
  ) |>
    as.numeric()

  what <- tolower(x) |>
    gsub(
      pattern = "^[[:digit:]]+\\.*[[:digit:]]*",
      replacement = ""
    )

  whatnum <- switch(
    what,
    "di" = 1,
    "se" = 2,
    "me" = 3,
    "an" = 4,
    "de" = 5,
    "si" = 6,
    "mi" = 7,
    stop(sprintf("No se reconoce el sufijo '%s'.", what))
  )

  whatnummax <- switch(
    what,
    "di" = 7,
    "se" = 4,
    "me" = 12,
    "an" = 10,
    "de" = 10,
    "si" = 10,
    "mi" = 10,
    stop(sprintf("No se reconoce el sufijo '%s'.", what))
  )

  if (val <= 0) {
    stop("El valor debe ser mayor que cero.")
  }

  if (val > whatnummax) {
    stop("El valor indicado excede al límite de su tipo.")
  }

  whatnum + (val - 1) / (whatnummax - 1)
}


# 4. LECTURA DE ESPECIES ------------------------------------------------------

leer_especies <- function(texto) {

  items <- strsplit(
    x = texto,
    split = "[,\n]+"
  ) |>
    unlist() |>
    trimws()

  items <- items[nzchar(items)]

  if (length(items) == 0) {
    stop("Debes introducir al menos una especie.")
  }

  filas <- lapply(items, function(x) {

    partes <- strsplit(
      x,
      "--",
      fixed = TRUE
    )[[1]] |>
      trimws()

    if (length(partes) != 3 || !nzchar(partes[1])) {
      stop(
        sprintf(
          "Formato incorrecto en '%s'. Utiliza Nombre--mínimo--máximo.",
          x
        )
      )
    }

    minimo <- txt2num(partes[2])
    maximo <- txt2num(partes[3])

    if (minimo > maximo) {
      stop(
        sprintf(
          "El mínimo de '%s' es mayor que su máximo.",
          partes[1]
        )
      )
    }

    data.frame(
      name = partes[1],
      min = minimo,
      max = maximo,
      stringsAsFactors = FALSE
    )
  })

  df <- do.call(rbind, filas)

  if (anyDuplicated(df$name)) {
    stop("Hay nombres de especies repetidos.")
  }

  df
}


# 5. GRILLA DE REFERENCIA -----------------------------------------------------

grilla <- list(

  at = c(
    seq(from = 1, to = 2, length.out = 7)[-7],
    seq(from = 2, to = 3, length.out = 4)[-4],
    seq(from = 3, to = 4, length.out = 12)[-12],
    seq(from = 4, to = 5, length.out = 10)[-10],
    seq(from = 5, to = 6, length.out = 10)[-10],
    seq(from = 6, to = 7, length.out = 10)[-10]
  ),

  lab = c(
    1:6,
    1:3,
    1:11,
    1:9,
    1:9,
    1:9
  )
)


# 6. FUNCIÓN DE DIBUJO --------------------------------------------------------

dibujar <- function(
    df,
    xlim,
    colores,
    ancho,
    fuente
) {

  n <- nrow(df)

  par(
    mar = c(4, 8, 1, 1),
    family = fuente
  )

  plot(
    x = 1,
    y = 1,
    type = "n",
    axes = FALSE,
    xlab = NA,
    ylab = NA,
    xlim = xlim,
    ylim = c(0.5, n + 0.5) |> rev()
  )

  abline(
    h = seq_len(n),
    v = grilla$at,
    col = "gray90",
    lty = "dashed",
    lwd = .5
  )

  segments(
    x0 = df$min,
    y0 = seq_len(n),
    x1 = df$max,
    y1 = seq_len(n),
    col = colores,
    lwd = ancho
  )

  axis(
    side = 2,
    at = seq_len(n),
    labels = df$name,
    las = 1
  )

  axis(
    side = 1,
    at = grilla$at,
    labels = grilla$lab,
    cex.axis = 0.75,
    padj = .5, hadj = 1, las = 2
  )

  axis(
    side = 1,
    line = 2,
    at = 2:10,
    labels = NA,
    tcl = -2,
    lwd = 0,
    lwd.ticks = 1,
    col = "gray20",
    lty = "dotted"
  )

  axis(
    side = 1,
    at = seq(from = 1.5, to = 6.5, by = 1),
    labels = names(etiquetas)[-7],
    line = 1,
    tick = FALSE
  )

  box()
}


# 7. INTERFAZ -----------------------------------------------------------------

ui <- fluidPage(

  titlePanel("Escalas de tiempo por especie"),

  tabsetPanel(

    # EDITAR FIGURA -----------------------------------------------------------

    tabPanel(
      "Editar figura",

      sidebarLayout(

        sidebarPanel(
          width = 4,

          h4("Especies"),

          textAreaInput(
            "especies",
            label = NULL,
            rows = 5,
            width = "100%",
            value = paste(
              "Anchoveta--6me--1.5an,",
              "Lobos marinos--3an--1de,",
              "Bonito--8me--10an",
              sep = "\n"
            )
          ),

          helpText(
            "Formato: Nombre--mínimo--máximo.",
            "Sufijos: di, se, me, an, de, si, mi."
          ),

          sliderTextInput(
            inputId = "rango",
            label = "Rango de la escala de tiempo",
            choices = names(etiquetas),
            selected = c("Días", "Décadas"),
            grid = TRUE,
            force_edges = TRUE,
            width = "100%"
          ),

          sliderInput(
            inputId = "grosor",
            label = "Ancho de línea",
            min = 1,
            max = 20,
            value = 3,
            step = 1
          ),

          selectInput(
            "fuente",
            "Familia tipográfica",
            choices = fuentes,
            selected = "DejaVu Sans"
          ),

          uiOutput("aviso_fuente"),

          selectInput(
            "paleta",
            "Paleta de colores",
            choices = c(
              names(paletas),
              "Personalizada"
            ),
            selected = "Rainbow (original)"
          ),

          conditionalPanel(
            condition = "input.paleta == 'Personalizada'",

            tags$hr(),

            h5("Colores por especie"),

            helpText(
              "Selecciona individualmente el color de cada segmento."
            ),

            uiOutput("selectores")
          )
        ),

        mainPanel(
          width = 8,

          h4("Vista previa"),

          plotOutput(
            "grafico",
            height = "600px",
            width = "100%"
          )
        )
      )
    ),


    # GUARDAR FIGURA ----------------------------------------------------------

    tabPanel(
      "Guardar figura",

      sidebarLayout(

        sidebarPanel(
          width = 4,

          h4("Configuración de exportación"),

          textInput(
            "nombre",
            "Nombre del archivo",
            value = "escalas_tiempo"
          ),

          selectInput(
            "formato",
            "Formato de salida",
            choices = c(
              "PNG" = "png",
              "JPEG" = "jpg",
              "SVG" = "svg"
            ),
            selected = "png"
          ),

          tags$hr(),

          numericInput(
            "ancho",
            "Ancho (pulgadas)",
            value = 7,
            min = 1,
            max = 30,
            step = 0.5
          ),

          numericInput(
            "alto",
            "Alto (pulgadas)",
            value = 4.5,
            min = 1,
            max = 30,
            step = 0.5
          ),

          textInput(
            "resolucion",
            "Resolución",
            value = "600 dpi",
            width = "100%"
          ) |>
            tagAppendAttributes(disabled = "disabled"),

          helpText(
            "PNG y JPEG: 600 dpi.",
            "SVG: formato vectorial, independiente de la resolución."
          ),

          downloadButton(
            "descargar",
            "Descargar figura",
            class = "btn-primary btn-lg",
            width = "100%"
          )
        ),

        mainPanel(
          width = 8,

          h4("Vista previa"),

          plotOutput(
            "grafico_exportacion",
            height = "600px",
            width = "100%"
          )
        )
      )
    )
  )
)


# 8. SERVIDOR -----------------------------------------------------------------

server <- function(input, output, session) {

  # Lectura de especies -------------------------------------------------------

  texto <- debounce(
    reactive(input$especies),
    millis = 500
  )

  datos <- reactive({

    res <- tryCatch(
      leer_especies(texto()),
      error = function(e) e
    )

    validate(
      need(
        !inherits(res, "error"),
        if (inherits(res, "error")) {
          conditionMessage(res)
        }
      )
    )

    res
  })


  # Rango temporal ------------------------------------------------------------

  limites <- reactive({

    req(input$rango)

    validate(
      need(
        length(input$rango) == 2,
        "Selecciona dos extremos para la escala temporal."
      )
    )

    x <- match(
      input$rango,
      names(etiquetas)
    )

    validate(
      need(
        all(!is.na(x)),
        "No se pudo interpretar el rango temporal."
      )
    )

    x[2] <- if (x[2] == 7) {
      8
    } else {
      x[2] + 1
    }

    validate(
      need(
        x[1] < x[2],
        "El rango temporal no es válido."
      )
    )

    x
  })


  # Aviso de fuentes ----------------------------------------------------------

  output$aviso_fuente <- renderUI({

    req(input$fuente)

    disponibles <- unique(
      systemfonts::system_fonts()$family
    )

    if (!input$fuente %in% disponibles) {

      helpText(
        style = "color: #b45f06;",

        sprintf(
          "La fuente '%s' no está instalada. Se utilizará una fuente alternativa.",
          input$fuente
        )
      )

    } else {

      NULL
    }
  })


  # Selectores de colores personalizados -------------------------------------

  output$selectores <- renderUI({

    df <- datos()

    nombres <- df$name

    base <- rainbow(length(nombres))

    tagList(

      lapply(seq_along(nombres), function(i) {

        id <- paste0(
          "color_",
          i,
          "_",
          make.names(nombres[i])
        )

        actual <- isolate(input[[id]])

        colourInput(
          inputId = id,
          label = nombres[i],
          value = if (is.null(actual)) {
            base[i]
          } else {
            actual
          },
          allowTransparent = FALSE,
          showColour = "both",
          palette = "limited",
          width = "100%"
        )
      })
    )
  })

  outputOptions(
    output,
    "selectores",
    suspendWhenHidden = FALSE
  )


  # Colores finales -----------------------------------------------------------

  colores <- reactive({

    df <- datos()

    n <- nrow(df)

    req(input$paleta)

    if (input$paleta != "Personalizada") {

      return(
        paletas[[input$paleta]](n)
      )
    }

    base <- rainbow(n)

    vapply(
      seq_len(n),

      function(i) {

        id <- paste0(
          "color_",
          i,
          "_",
          make.names(df$name[i])
        )

        valor <- input[[id]]

        if (is.null(valor)) {
          base[i]
        } else {
          valor
        }
      },

      character(1)
    )
  })


  # Parámetros de la figura ---------------------------------------------------

  parametros <- reactive({

    req(
      input$grosor,
      input$fuente
    )

    list(
      df = datos(),
      xlim = limites(),
      colores = colores(),
      ancho = input$grosor,
      fuente = input$fuente
    )
  })


  # Función para dibujar ------------------------------------------------------

  figura <- function() {

    p <- parametros()

    dibujar(
      df = p$df,
      xlim = p$xlim,
      colores = p$colores,
      ancho = p$ancho,
      fuente = p$fuente
    )
  }


  # Vista previa --------------------------------------------------------------

  output$grafico <- renderPlot({

    figura()

  }, res = 96)


  output$grafico_exportacion <- renderPlot({

    figura()

  }, res = 96)


  # Descargar figura ----------------------------------------------------------

  output$descargar <- downloadHandler(

    filename = function() {

      nombre <- trimws(input$nombre)

      if (is.null(nombre) || !nzchar(nombre)) {
        nombre <- "escalas_tiempo"
      }

      nombre <- gsub(
        "[^[:alnum:]_-]+",
        "_",
        nombre
      )

      formato <- req(input$formato)

      paste0(
        nombre,
        ".",
        formato
      )
    },

    # Tipo de contenido genérico para evitar que el navegador
    # interprete la respuesta como una página HTML.
    contentType = "application/octet-stream",

    content = function(file) {

      # Comprobar dimensiones -----------------------------------------------

      w <- as.numeric(input$ancho)
      h <- as.numeric(input$alto)

      if (
        length(w) != 1 ||
        length(h) != 1 ||
        !is.finite(w) ||
        !is.finite(h) ||
        w <= 0 ||
        h <= 0
      ) {
        stop("Introduce dimensiones válidas para la figura.")
      }

      if (w > 30 || h > 30) {
        stop("Las dimensiones no pueden superar las 30 pulgadas.")
      }

      formato <- req(input$formato)

      # Abrir dispositivo gráfico -------------------------------------------

      switch(

        formato,

        png = ragg::agg_png(
          filename = file,
          width = w,
          height = h,
          units = "in",
          res = 600,
          background = "white"
        ),

        jpg = ragg::agg_jpeg(
          filename = file,
          width = w,
          height = h,
          units = "in",
          res = 600,
          background = "white",
          quality = 100
        ),

        svg = svglite::svglite(
          file = file,
          width = w,
          height = h,
          bg = "white"
        ),

        stop("Formato de archivo no reconocido.")
      )

      dispositivo_abierto <- TRUE

      # Cerrar el dispositivo incluso si ocurre un error al dibujar.
      on.exit({

        if (dispositivo_abierto) {
          grDevices::dev.off()
        }

      }, add = TRUE)

      # Dibujar figura -------------------------------------------------------

      figura()

      # Cerrar explícitamente el dispositivo antes de entregar el archivo.
      grDevices::dev.off()
      dispositivo_abierto <- FALSE

      # Verificar que el archivo se haya generado correctamente.

      if (
        !file.exists(file) ||
        is.na(file.info(file)$size) ||
        file.info(file)$size == 0
      ) {
        stop("No se pudo generar el archivo de imagen.")
      }
    }
  )
}


# 9. EJECUTAR -----------------------------------------------------------------

shinyApp(
  ui = ui,
  server = server
)
