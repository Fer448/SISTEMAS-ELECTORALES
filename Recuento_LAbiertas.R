# ============================================================================
# Dashboard R-Shiny: confección de lista de candidatos en listas abiertas
# Métodos: Dowdall, Borda y Desborda
#
# Uso:  shiny::runApp("app.R")      (o botón "Run App" en RStudio)
# Paquetes: shiny, bslib, readxl, dplyr, tidyr, DT, ggplot2, writexl
# ============================================================================

library(shiny)
library(bslib)
library(readxl)
library(dplyr)
library(tidyr)
library(DT)
library(ggplot2)
library(writexl)

options(shiny.maxRequestSize = 50 * 1024^2)

# ----------------------------------------------------------------------------
# 1. MÉTODOS DE PUNTUACIÓN
#    Cada función recibe, para cada voto individual:
#      pos : posición del candidato en la papeleta (1 = primero, ya sin cabeza)
#      n   : nº de nombres de esa papeleta (sin la cabeza)
#      M   : nº máximo de nombres (sin cabeza) permitido en cualquier papeleta
#    y devuelve los puntos que aporta ese voto.
#
#    >>> Si "Desborda" debe definirse de otra forma, basta con editar su
#    >>> función aquí; el resto del dashboard se adapta solo.
# ----------------------------------------------------------------------------
METODOS <- list(
  Dowdall  = list(
    nombre = "Dowdall",
    desc   = "Puntos = 1/posición (1, 1/2, 1/3, ...). Penaliza con fuerza las posiciones bajas.",
    f      = function(pos, n, M) 1 / pos
  ),
  Borda    = list(
    nombre = "Borda",
    desc   = "Puntos = M - posición + 1, con escala fija: M es el máximo de nombres permitido, vote quien vote.",
    f      = function(pos, n, M) M - pos + 1
  ),
  Desborda = list(
    nombre = "Desborda",
    desc   = "Borda con escala adaptada a cada papeleta: puntos = n - posición + 1, con n = nombres que marcó ese votante.",
    f      = function(pos, n, M) n - pos + 1
  )
)

# ----------------------------------------------------------------------------
# 2. LECTURA Y PREPARACIÓN DE DATOS
# ----------------------------------------------------------------------------
leer_votos <- function(path) {
  hojas <- excel_sheets(path)

  if ("Detalle votos" %in% hojas) {
    det <- read_excel(path, sheet = "Detalle votos")
    # Columnas localizadas por patrón (evita problemas de tildes/codificación)
    col <- function(pat) {
      i <- grep(pat, names(det), ignore.case = TRUE)
      if (!length(i)) stop("En la hoja 'Detalle votos' falta la columna que empieza por '",
                           sub("^\\^", "", pat), "'.")
      i[1]
    }
    i_vot <- col("^Votante"); i_cand <- col("^Candidatura"); i_nom <- col("^Candidato$")
    i_ord <- col("^Orden");   i_cab <- col("^Es cabeza")
    det <- tibble(
      Votante     = det[[i_vot]],
      Candidatura = as.character(det[[i_cand]]),
      Candidato   = as.character(det[[i_nom]]),
      Orden       = as.integer(det[[i_ord]]),
      Cabeza      = toupper(substr(as.character(det[[i_cab]]), 1, 1)) %in% c("S", "T", "1")
    )
  } else if ("Votantes" %in% hojas) {
    # Alternativa: reconstruir desde la hoja ancha 'Votantes'
    v <- read_excel(path, sheet = "Votantes")
    cols <- grep("^Selecci", names(v), value = TRUE)
    if (!length(cols)) stop("No se encuentran las columnas 'Selección 1..20' en la hoja 'Votantes'.")
    det <- v %>%
      select(Votante, all_of(cols)) %>%
      pivot_longer(-Votante, names_to = "sel", values_to = "Candidato") %>%
      filter(!is.na(Candidato)) %>%
      mutate(Orden = as.integer(gsub("\\D", "", sel)),
             Candidatura = paste("CANDIDATURA", sub("^.*?([A-Za-z])\\d+$", "\\1", Candidato)),
             Cabeza = Orden == 1) %>%
      select(Votante, Candidatura, Candidato, Orden, Cabeza)
  } else {
    stop("El libro debe contener la hoja 'Detalle votos' o la hoja 'Votantes'.")
  }

  det %>% filter(!is.na(Candidato)) %>% arrange(Votante, Orden)
}

# Devuelve: cabezas (con sus votos), papeletas sin cabezas, plantilla de candidatos
preparar <- function(det, reindexar = TRUE) {
  plantilla <- det %>% distinct(Candidato, Candidatura)

  cabezas <- det %>%
    filter(Cabeza) %>%
    count(Candidato, name = "Votos_cabeza") %>%
    left_join(plantilla, by = "Candidato") %>%
    arrange(desc(Votos_cabeza), Candidato)

  # Las cabezas se eligen aparte: se retiran del recuento ordinal
  pap <- det %>%
    filter(!Candidato %in% cabezas$Candidato) %>%
    group_by(Votante) %>%
    arrange(Orden, .by_group = TRUE) %>%
    mutate(
      pos = if (reindexar) row_number() else Orden - 1L,
      n   = if (reindexar) n() else max(Orden) - 1L
    ) %>%
    ungroup()

  # Un votante que solo marcó la cabeza no genera filas; M se calcula sobre el resto
  M <- max(pap$n, 1L)

  list(cabezas = cabezas, pap = pap, plantilla = plantilla, M = M)
}

# ----------------------------------------------------------------------------
# 3. CONFECCIÓN DE LA LISTA FINAL
# ----------------------------------------------------------------------------
confeccionar <- function(prep, metodo, tam = 20) {
  f <- METODOS[[metodo]]$f

  ranking <- prep$pap %>%
    mutate(pts = f(pos, n, prep$M)) %>%
    group_by(Candidato) %>%
    summarise(Puntos = sum(pts), Menciones = n(), .groups = "drop") %>%
    right_join(prep$plantilla %>% filter(!Candidato %in% prep$cabezas$Candidato),
               by = "Candidato") %>%
    mutate(Puntos = coalesce(Puntos, 0), Menciones = coalesce(Menciones, 0L)) %>%
    arrange(desc(Puntos), desc(Menciones), Candidato)

  heads <- prep$cabezas %>%
    transmute(Candidato, Candidatura, Puntos = NA_real_,
              Menciones = Votos_cabeza, Tipo = "Cabeza de lista")

  resto <- ranking %>%
    slice_head(n = max(tam - nrow(heads), 0)) %>%
    mutate(Tipo = "Método")

  lista <- bind_rows(heads, resto) %>%
    slice_head(n = tam) %>%
    mutate(Puesto = row_number()) %>%
    select(Puesto, Candidato, Candidatura, Tipo, Puntos, Menciones)

  list(lista = lista, ranking = ranking)
}

composicion <- function(lista, plantilla) {
  todas <- plantilla %>% distinct(Candidatura)
  todas %>%
    left_join(lista %>% group_by(Candidatura) %>%
                summarise(Miembros = n(),
                          Cabezas = sum(Tipo == "Cabeza de lista"),
                          Por_metodo = sum(Tipo == "Método"), .groups = "drop"),
              by = "Candidatura") %>%
    mutate(across(c(Miembros, Cabezas, Por_metodo), ~ coalesce(.x, 0L)),
           Porcentaje = Miembros / sum(Miembros)) %>%
    arrange(Candidatura)
}

# ----------------------------------------------------------------------------
# 4. MÓDULO DE UNA PESTAÑA DE MÉTODO
# ----------------------------------------------------------------------------
metodoUI <- function(id, metodo) {
  ns <- NS(id)
  tagList(
    p(class = "text-muted mt-2", METODOS[[metodo]]$desc),
    uiOutput(ns("cajas")),
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("Lista final"), DTOutput(ns("tabla"))),
      card(card_header("Procedencia de los miembros"),
           plotOutput(ns("grafico"), height = 260),
           DTOutput(ns("comp")))
    ),
    downloadButton(ns("descarga"), "Descargar (Excel)", class = "btn-outline-primary mt-2")
  )
}

metodoServer <- function(id, metodo, prep, tam, colores) {
  moduleServer(id, function(input, output, session) {

    res  <- reactive(confeccionar(prep(), metodo, tam()))
    comp <- reactive(composicion(res()$lista, prep()$plantilla))

    output$cajas <- renderUI({
      cc <- comp()
      do.call(layout_columns, c(
        list(fill = FALSE),
        lapply(seq_len(nrow(cc)), function(i)
          value_box(title = cc$Candidatura[i],
                    value = sprintf("%.1f %%", 100 * cc$Porcentaje[i]),
                    p(sprintf("%d de %d miembros", cc$Miembros[i], sum(cc$Miembros))),
                    theme = "primary"))
      ))
    })

    output$tabla <- renderDT({
      l <- res()$lista %>%
        mutate(Puntos = round(Puntos, 3)) %>%
        rename(`Menciones (o votos como cabeza)` = Menciones)
      datatable(l, rownames = FALSE, selection = "none",
                options = list(pageLength = 25, dom = "t", ordering = FALSE)) %>%
        formatStyle("Candidatura", target = "row",
                    backgroundColor = styleEqual(names(colores()),
                                                 paste0(colores(), "40")))
    })

    output$grafico <- renderPlot({
      cc <- comp()
      ggplot(cc, aes(Candidatura, Porcentaje, fill = Candidatura)) +
        geom_col(width = 0.65, show.legend = FALSE) +
        geom_text(aes(label = sprintf("%.1f %%", 100 * Porcentaje)), vjust = -0.4) +
        scale_fill_manual(values = colores()) +
        scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                           expand = expansion(mult = c(0, .15))) +
        labs(x = NULL, y = "% de la lista final") +
        theme_minimal(base_size = 13)
    })

    output$comp <- renderDT({
      cc <- comp() %>%
        transmute(Candidatura, Miembros, Cabezas, `Por método` = Por_metodo,
                  `%` = round(100 * Porcentaje, 1))
      datatable(cc, rownames = FALSE, selection = "none",
                options = list(dom = "t", ordering = FALSE))
    })

    output$descarga <- downloadHandler(
      filename = function() paste0("lista_", tolower(metodo), ".xlsx"),
      content  = function(file) {
        write_xlsx(list(Lista = res()$lista,
                        Composicion = comp(),
                        Ranking_completo = res()$ranking), file)
      }
    )

    # Se devuelve para la pestaña comparativa
    reactive(list(lista = res()$lista, comp = comp()))
  })
}

# ----------------------------------------------------------------------------
# 5. INTERFAZ
# ----------------------------------------------------------------------------
ui <- page_navbar(
  title = "Listas abiertas · Dowdall, Borda y Desborda",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  sidebar = sidebar(
    width = 320,
    fileInput("archivo", "Fichero de votación (.xlsx)",
              accept = ".xlsx", buttonLabel = "Examinar…",
              placeholder = "Ningún archivo"),
    numericInput("tam", "Tamaño de la lista final", value = 20, min = 1, max = 100),
    checkboxInput("reindex",
                  "Reindexar posiciones al retirar las cabezas", value = TRUE),
    helpText("Las cabezas de lista se eligen aparte: ocupan los primeros puestos ",
             "(ordenadas por sus votos como cabeza) y el resto de la lista se completa ",
             "con el método elegido, sin contar la cabeza en las posiciones."),
    hr(),
    uiOutput("resumen_datos")
  ),
  nav_panel("Dowdall",  metodoUI("dowdall",  "Dowdall")),
  nav_panel("Borda",    metodoUI("borda",    "Borda")),
  nav_panel("Desborda", metodoUI("desborda", "Desborda")),
  nav_panel("Comparativa",
            card(card_header("% de miembros por candidatura y método"),
                 plotOutput("graf_comp", height = 320)),
            layout_columns(
              col_widths = c(6, 6),
              card(card_header("Listas lado a lado"), DTOutput("tabla_comp")),
              card(card_header("Coincidencias entre métodos"), DTOutput("tabla_solap"))
            )),
  nav_panel("Datos",
            card(card_header("Votos individuales y de cabeza"), DTOutput("tabla_datos")))
)

# ----------------------------------------------------------------------------
# 6. SERVIDOR
# ----------------------------------------------------------------------------
server <- function(input, output, session) {

  det <- reactive({
    req(input$archivo)
    tryCatch(leer_votos(input$archivo$datapath),
             error = function(e) {
               showNotification(conditionMessage(e), type = "error", duration = 10)
               req(FALSE)
             })
  })

  prep <- reactive(preparar(det(), isTRUE(input$reindex)))
  tam  <- reactive({ req(input$tam); max(1, as.integer(input$tam)) })

  colores <- reactive({
    l <- sort(unique(det()$Candidatura))
    setNames(c("#2C7FB8", "#D95F0E", "#41AB5D", "#756BB1", "#E7298A", "#666666")[seq_along(l)], l)
  })

  output$resumen_datos <- renderUI({
    req(det())
    d <- det()
    tagList(
      strong("Datos cargados"),
      tags$ul(
        tags$li(n_distinct(d$Votante), " votantes"),
        tags$li(n_distinct(d$Candidato), " candidatos en ", n_distinct(d$Candidatura), " candidaturas"),
        tags$li("Cabezas: ", paste(prep()$cabezas$Candidato, collapse = ", "))
      )
    )
  })

  r_dow <- metodoServer("dowdall",  "Dowdall",  prep, tam, colores)
  r_bor <- metodoServer("borda",    "Borda",    prep, tam, colores)
  r_des <- metodoServer("desborda", "Desborda", prep, tam, colores)

  todos <- reactive(list(Dowdall = r_dow(), Borda = r_bor(), Desborda = r_des()))

  output$graf_comp <- renderPlot({
    d <- bind_rows(lapply(names(todos()), function(m)
      mutate(todos()[[m]]$comp, Metodo = m)))
    ggplot(d, aes(Metodo, Porcentaje, fill = Candidatura)) +
      geom_col(position = position_dodge(width = .8), width = .75) +
      geom_text(aes(label = sprintf("%.1f %%", 100 * Porcentaje)),
                position = position_dodge(width = .8), vjust = -0.4, size = 3.8) +
      scale_fill_manual(values = colores()) +
      scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                         expand = expansion(mult = c(0, .15))) +
      labs(x = NULL, y = "% de la lista final", fill = NULL) +
      theme_minimal(base_size = 13) + theme(legend.position = "top")
  })

  output$tabla_comp <- renderDT({
    t <- todos()
    tab <- tibble(Puesto = seq_len(tam()))
    for (m in names(t)) {
      nm <- t[[m]]$lista$Candidato
      tab[[m]] <- c(nm, rep(NA_character_, tam() - length(nm)))[seq_len(tam())]
    }
    datatable(tab, rownames = FALSE, selection = "none",
              options = list(pageLength = 25, dom = "t", ordering = FALSE))
  })

  output$tabla_solap <- renderDT({
    t <- lapply(todos(), function(x) x$lista$Candidato)
    pares <- combn(names(t), 2, simplify = FALSE)
    tab <- bind_rows(lapply(pares, function(p)
      tibble(Pareja = paste(p, collapse = " vs "),
             `Candidatos comunes` = length(intersect(t[[p[1]]], t[[p[2]]])),
             `Misma posición`     = sum(t[[p[1]]] == t[[p[2]]], na.rm = TRUE))))
    datatable(tab, rownames = FALSE, selection = "none",
              options = list(dom = "t", ordering = FALSE))
  })

  output$tabla_datos <- renderDT({
    p <- prep()
    ind <- det() %>% count(Candidatura, Candidato, name = "Votos individuales") %>%
      left_join(p$cabezas %>% select(Candidato, `Votos como cabeza` = Votos_cabeza),
                by = "Candidato") %>%
      mutate(`Votos como cabeza` = coalesce(`Votos como cabeza`, 0L)) %>%
      arrange(Candidatura, desc(`Votos individuales`))
    datatable(ind, rownames = FALSE, selection = "none",
              options = list(pageLength = 15))
  })
}

shinyApp(ui, server)
