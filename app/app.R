# epibyhand in the browser
#
# A Shiny front end for the epibyhand R package: enter the numbers, choose a
# measure, and see the full worked derivation, typeset. Built to run with
# shinylive, so it needs no R installation and no server.
#
# Source: https://github.com/rajsubediresearch/epibyhand-app
# Package: https://cran.r-project.org/package=epibyhand

library(shiny)
library(bslib)

# In the browser (webR), make sure the epibyhand loaded is a recent release.
# The default webR package repository can lag CRAN by months; R-universe
# builds every CRAN release for WebAssembly within a day.
# (packageVersion() reads the installed DESCRIPTION without loading the
# package, so a newer version can still be installed and attached below.)
if (R.version$os == "emscripten" &&
    (!nzchar(system.file(package = "epibyhand")) ||
     utils::packageVersion("epibyhand") < "0.4.0")) {
  webr::install("epibyhand", repos = "https://cran.r-universe.dev")
}

library(epibyhand)

# ---- helpers ------------------------------------------------------------------

# Markdown with LaTeX -> HTML. commonmark would eat the backslashes inside the
# mathematics (\\ becomes \), so math is lifted out before rendering and put
# back afterwards in the \[ \] and \( \) delimiters MathJax expects.
md_to_html <- function(md) {
  math <- character()
  keep <- function(x, display) {
    math[[length(math) + 1L]] <<- if (display) paste0("\\[", x, "\\]")
                                  else paste0("\\(", x, "\\)")
    paste0("MATHPLACEHOLDER", length(math), "X")
  }
  out <- md
  m <- gregexpr("\\$\\$.*?\\$\\$", out)
  regmatches(out, m) <- lapply(regmatches(out, m), function(v)
    vapply(v, function(s) keep(substr(s, 3L, nchar(s) - 2L), TRUE), ""))
  m <- gregexpr("\\$[^$\n]+\\$", out)
  regmatches(out, m) <- lapply(regmatches(out, m), function(v)
    vapply(v, function(s) keep(substr(s, 2L, nchar(s) - 1L), FALSE), ""))
  html <- commonmark::markdown_html(out, extensions = "table")
  esc <- function(s) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", s, fixed = TRUE), fixed = TRUE), fixed = TRUE)
  for (i in rev(seq_along(math))) {
    html <- gsub(paste0("MATHPLACEHOLDER", i, "X"), esc(math[[i]]), html,
                 fixed = TRUE)
  }
  html
}

# Read "label, n1, n2, ..." lines typed into a text box
read_rows <- function(text, names, what) {
  lines <- trimws(strsplit(text, "\n", fixed = TRUE)[[1L]])
  lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
  validate(need(length(lines) > 0L, paste("Enter at least one row of", what, ".")))
  parts <- lapply(strsplit(lines, ",", fixed = TRUE), trimws)
  bad <- which(lengths(parts) != length(names))
  validate(need(!length(bad), paste0(
    "Row ", bad[1L], " has ", lengths(parts)[bad[1L]], " entries; each row needs ",
    length(names), ": ", paste(names, collapse = ", "), ".")))
  df <- as.data.frame(do.call(rbind, parts), stringsAsFactors = FALSE)
  names(df) <- names
  for (n in names[-1L]) {
    v <- suppressWarnings(as.numeric(df[[n]]))
    validate(need(!anyNA(v), paste0("Column '", n, "' must contain numbers.")))
    df[[n]] <- v
  }
  df
}

# Run an epibyhand call, turning its errors into a message on the page
attempt <- function(expr) {
  tryCatch(expr, error = function(e) {
    validate(need(FALSE, conditionMessage(e)))
  })
}

num <- function(id, label, value, step = 1, min = 0) {
  numericInput(id, label, value = value, min = min, step = step, width = "100%")
}

two_by_two_inputs <- function(prefix, vals, row_names, col_names) {
  tagList(
    tags$table(class = "table table-sm twobytwo",
      tags$thead(tags$tr(tags$th(""), tags$th(col_names[1L]), tags$th(col_names[2L]))),
      tags$tbody(
        tags$tr(tags$th(row_names[1L]),
                tags$td(num(paste0(prefix, "_a"), NULL, vals[1L])),
                tags$td(num(paste0(prefix, "_b"), NULL, vals[2L]))),
        tags$tr(tags$th(row_names[2L]),
                tags$td(num(paste0(prefix, "_c"), NULL, vals[3L])),
                tags$td(num(paste0(prefix, "_d"), NULL, vals[4L])))
      )
    )
  )
}

# ---- the shared output panel (a module) -------------------------------------

result_ui <- function(id) {
  ns <- NS(id)
  # Built in steps, not one nested call: see prerender() below for why.
  answer <- numericInput(ns("guess"), "Your answer", value = NA, width = "100%")
  step <- selectInput(ns("step"), "Compare with", choices = c("Final answer" = ""),
                      width = "100%")
  guess <- layout_columns(col_widths = c(6, 6), answer, step)
  guess <- prerender(guess)
  check <- card(
    card_header("Check your hand calculation"),
    p(class = "small text-muted",
      "Type the number you got. epibyhand finds where it matches the",
      "working above, or where you went wrong."),
    guess,
    verbatimTextOutput(ns("check"))
  )
  check <- prerender(check)
  take <- card(
    card_header("Take it with you"),
    p(class = "small text-muted", "The same calculation in R, and the worked",
      "solution as a document."),
    verbatimTextOutput(ns("code")),
    div(
      downloadButton(ns("tex"), "LaTeX (.tex)", class = "btn-sm"),
      downloadButton(ns("md"), "Markdown (.md)", class = "btn-sm")
    )
  )
  take <- prerender(take)
  cards <- layout_columns(col_widths = c(6, 6), check, take)
  cards <- prerender(cards)
  tagList(uiOutput(ns("derivation")), hr(), cards)
}

result_server <- function(id, deriv, code, settings) {
  moduleServer(id, function(input, output, session) {

    observeEvent(deriv(), {
      d <- deriv()
      syms <- vapply(d$steps, function(s) s$symbol %||% "", "")
      labs <- vapply(d$steps, function(s) s$label, "")
      keep <- which(nzchar(syms) & !is.na(vapply(d$steps, function(s) s$result, 0)))
      choices <- c("Final answer" = "",
                   stats::setNames(as.character(keep),
                                   paste0("Step ", keep, ": ", labs[keep])))
      updateSelectInput(session, "step", choices = choices)
    })

    output$derivation <- renderUI({
      d <- deriv()
      s <- settings()
      if (s$display == "console") {
        txt <- paste(capture.output(print(d, verbose = s$verbose, digits = s$digits)),
                     collapse = "\n")
        tags$pre(class = "console", txt)
      } else {
        withMathJax(HTML(md_to_html(
          to_markdown(d, verbose = s$verbose, digits = s$digits))))
      }
    })

    output$check <- renderText({
      req(!is.na(input$guess))
      d <- deriv()
      step <- if (nzchar(input$step %||% "")) as.integer(input$step) else NULL
      out <- tryCatch(
        capture.output(check_work(d, input$guess, step = step)),
        error = function(e) conditionMessage(e))
      paste(out, collapse = "\n")
    })

    output$code <- renderText(code())

    output$tex <- downloadHandler(
      filename = function() "epibyhand-derivation.tex",
      content = function(file) {
        s <- settings()
        writeLines(to_latex(deriv(), verbose = s$verbose, digits = s$digits,
                            standalone = TRUE), file)
      }
    )
    output$md <- downloadHandler(
      filename = function() "epibyhand-derivation.md",
      content = function(file) {
        s <- settings()
        writeLines(to_markdown(deriv(), verbose = s$verbose, digits = s$digits),
                   file)
      }
    )
  })
}

`%||%` <- function(x, y) if (is.null(x)) y else x

fmt_vec <- function(x) {
  x <- format(x, scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
  if (length(x) == 1L) x else paste0("c(", paste(x, collapse = ", "), ")")
}
fmt_chr <- function(x) {
  x <- paste0('"', x, '"')
  if (length(x) == 1L) x else paste0("c(", paste(x, collapse = ", "), ")")
}

# ---- user interface ----------------------------------------------------------

intro <- p(class = "text-muted small",
  "Every result comes with its full working: each intermediate quantity, the",
  "formula, and the formula with your numbers substituted in. Built on the",
  tags$a(href = "https://cran.r-project.org/package=epibyhand", "epibyhand"),
  "R package.")

# Safari gives R in the browser a much smaller call stack than Chrome does, and
# building or rendering a deeply nested page in one go overflows it: the app
# starts, but its page never arrives (a GitHub 404 appears instead). So the page
# is built in small steps, innermost first, each kept as finished HTML. The
# steps are separate statements on purpose: R evaluates arguments lazily, so
# writing them as one nested call would bring the depth back.
app_theme <- bs_theme(version = 5)
bs_global_set(app_theme)  # so each piece is given this theme's CSS

prerender <- function(x) {
  force(x)
  out <- htmltools::renderTags(x)
  htmltools::attachDependencies(HTML(out$html), out$dependencies)
}

tab <- function(title, inputs, id, note = NULL) {
  inputs <- prerender(inputs)
  data_card <- card(card_header("Data"), inputs, note)
  data_card <- prerender(data_card)
  results <- result_ui(id)
  results <- prerender(results)
  results <- div(results)
  body <- layout_columns(col_widths = c(4, 8), data_card, results)
  body <- prerender(body)
  nav_panel(title, body)
}

side <- prerender(tagList(
  intro,
  radioButtons("verbose", "How much working",
               c("Full working" = 2, "Formulas only" = 1, "Answer only" = 0)),
  radioButtons("display", "Show as",
               c("Typeset" = "typeset", "R console" = "console")),
  selectInput("conf", "Confidence level", c("95%" = 0.95, "90%" = 0.90, "99%" = 0.99)),
  sliderInput("digits", "Digits", min = 2, max = 6, value = 4, step = 1),
  uiOutput("version")
))
page_sidebar_ui <- sidebar(width = 260, side)

# -- 2 x 2 measures
tab_2x2 <- tab("2 × 2 table",
  tagList(
    selectInput("tt_measure", "Measure", c(
      "Risk ratio" = "risk_ratio", "Risk difference" = "risk_difference",
      "Odds ratio" = "odds_ratio",
      "Attributable fraction, exposed" = "af_exposed",
      "Attributable fraction, population" = "af_population")),
    two_by_two_inputs("tt", c(54, 16, 8, 42), c("Exposed", "Unexposed"),
                      c("Case", "Non-case")),
    p(class = "small text-muted",
      "Example: a church picnic. Of 70 who ate the potato salad, 54 fell ill;",
      "of 50 who did not, 8.")
  ), "tt_out")

# -- stratified 2 x 2
tab_strat <- tab("Stratified",
  tagList(
    selectInput("st_measure", "Method", c(
      "Mantel-Haenszel odds ratio" = "mh_odds_ratio",
      "Mantel-Haenszel risk ratio" = "mh_risk_ratio",
      "Breslow-Day homogeneity test" = "homogeneity")),
    textAreaInput("st_rows", "Strata: one per line, as label, a, b, c, d",
                  "Stratum 1, 10, 20, 5, 40\nStratum 2, 30, 15, 20, 25",
                  rows = 6, width = "100%"),
    p(class = "small text-muted",
      "a, b: exposed cases and non-cases. c, d: unexposed cases and non-cases.")
  ), "st_out")

# -- screening
tab_screen <- tab("Screening",
  tagList(
    radioButtons("sc_which", "Predictive value",
                 c("Positive (PPV)" = "positive", "Negative (NPV)" = "negative"),
                 inline = TRUE),
    two_by_two_inputs("sc", c(90, 180, 10, 1720), c("Test +", "Test −"),
                      c("Diseased", "Healthy")),
    numericInput("sc_prev", "Apply to a different prevalence (optional, 0-1)",
                 value = NA, min = 0, max = 1, step = 0.01, width = "100%")
  ), "sc_out")

# -- rates
tab_rates <- tab("Rates",
  tagList(
    selectInput("rt_measure", "Measure", c(
      "Rate ratio" = "rate_ratio", "Rate difference" = "rate_difference",
      "Incidence rate, exposed" = "ir_exposed",
      "Incidence rate, unexposed" = "ir_unexposed",
      "Incidence rate, everyone" = "ir_total")),
    tags$table(class = "table table-sm twobytwo",
      tags$thead(tags$tr(tags$th(""), tags$th("Cases"), tags$th("Person-time"))),
      tags$tbody(
        tags$tr(tags$th("Exposed"), tags$td(num("rt_a", NULL, 41)),
                tags$td(num("rt_pt1", NULL, 28010))),
        tags$tr(tags$th("Unexposed"), tags$td(num("rt_c", NULL, 15)),
                tags$td(num("rt_pt0", NULL, 19017))))),
    textInput("rt_unit", "Person-time unit", "person-years", width = "100%"),
    numericInput("rt_per", "Show rates per (blank = automatic)", value = NA,
                 min = 1, width = "100%")
  ), "rt_out")

# -- stratified rates
tab_strat_rates <- tab("Stratified rates",
  tagList(
    textAreaInput("sr_rows",
      "Strata: one per line, as label, a, PT1, c, PT0",
      paste("35-44, 32, 52407, 2, 18790", "45-54, 104, 43248, 12, 10673",
            "55-64, 206, 28612, 28, 5710", "65-74, 186, 12663, 28, 2585",
            "75-84, 102, 5317, 31, 1462", sep = "\n"),
      rows = 7, width = "100%"),
    p(class = "small text-muted",
      "Example: coronary deaths among British male doctors by age, smokers",
      "against non-smokers (Doll and Hill, 1966).")
  ), "sr_out")

# -- standardization
tab_std <- tab("Standardization",
  tagList(
    radioButtons("sd_method", "Method", c(
      "Direct: one population" = "direct1",
      "Direct: compare two (CMF)" = "direct2",
      "Indirect: SMR" = "smr")),
    conditionalPanel("input.sd_method == 'direct1'",
      textAreaInput("sd_rows1", "Strata: label, cases, person-time, standard population",
        "0-39, 20, 40000, 60000\n40-64, 90, 30000, 30000\n65+, 400, 20000, 10000",
        rows = 5, width = "100%")),
    conditionalPanel("input.sd_method == 'direct2'",
      textAreaInput("sd_rows2",
        "Strata: label, cases 1, person-time 1, cases 2, person-time 2, standard population",
        "0-39, 20, 40000, 45, 60000, 60000\n40-64, 90, 30000, 60, 20000, 30000\n65+, 400, 20000, 100, 5000, 10000",
        rows = 5, width = "100%"),
      textInput("sd_groups", "Names of the two populations", "Town A, Town B",
                width = "100%")),
    conditionalPanel("input.sd_method == 'smr'",
      textAreaInput("sd_rows3", "Strata: label, observed cases, person-time, standard rate",
        "40-49, 5, 12000, 150\n50-59, 15, 8000, 400\n60-69, 20, 3000, 1100",
        rows = 5, width = "100%"),
      numericInput("sd_rate_per", "Standard rates are per", 1e5, min = 1,
                   width = "100%"),
      numericInput("sd_crude", "Standard's crude rate, same units (optional)",
                   value = NA, min = 0, width = "100%")),
    conditionalPanel("input.sd_method != 'smr'",
      numericInput("sd_per", "Show rates per (blank = automatic)", value = NA,
                   min = 1, width = "100%")),
    p(class = "small text-muted",
      "Mid-year population counts can stand in for person-time. You supply",
      "the standard: none is built in.")
  ), "sd_out")

# -- YPLL
tab_ypll <- tab("YPLL",
  tagList(
    textAreaInput("yp_rows",
      "Age groups: label, age at death (midpoint), deaths",
      "<1, 0.5, 4\n1-19, 10, 2\n20-39, 30, 10\n40-59, 50, 25\n60-79, 70, 60\n80+, 85, 90",
      rows = 7, width = "100%"),
    numericInput("yp_limit", "Age limit", 75, min = 1, width = "100%"),
    numericInput("yp_pop", "Population (optional, for the YPLL rate)", 50000,
                 min = 1, width = "100%"),
    p(class = "small text-muted",
      "For individual deaths, give each death its own row with 1 death.")
  ), "yp_out")

ui <- page_navbar(
  title = "epibyhand",
  # The default theme ships precompiled. A Bootswatch theme or custom colours
  # would make Sass compile the stylesheet in the browser at every start-up,
  # which slows the first load.
  theme = app_theme,
  header = tags$head(tags$style(HTML("
    .twobytwo td, .twobytwo th { vertical-align: middle; }
    .twobytwo .form-group { margin-bottom: 0; }
    pre.console { font-size: 0.85rem; white-space: pre; }
    blockquote { border-left: 3px solid #ccc; padding-left: .75rem; color: #555; }
    table { margin-bottom: 1rem; }
    th, td { padding: .2rem .6rem; }
  "))),
  sidebar = page_sidebar_ui,

  tab_2x2, tab_strat, tab_screen, tab_rates,
  tab_strat_rates, tab_std, tab_ypll,

  nav_spacer(),
  nav_item(tags$a("About", href = "https://github.com/rajsubediresearch/epibyhand-app",
                  target = "_blank"))
)

# ---- server --------------------------------------------------------------------

server <- function(input, output, session) {

  settings <- reactive(list(
    verbose = as.integer(input$verbose),
    display = input$display,
    digits = input$digits,
    conf = as.numeric(input$conf)
  ))
  conf <- reactive(as.numeric(input$conf))

  output$version <- renderUI({
    v <- packageVersion("epibyhand")
    p(class = "small text-muted", paste0("epibyhand ", v),
      if (v < "0.4.0") tags$br(),
      if (v < "0.4.0") tags$span(class = "text-danger",
        "The rate, standardization and YPLL tabs need epibyhand 0.4.0."))
  })

  # -- 2 x 2
  tt <- reactive({
    vals <- c(input$tt_a, input$tt_b, input$tt_c, input$tt_d)
    validate(need(!anyNA(vals), "Fill in all four cells."))
    attempt(epi2x2(vals[1], vals[2], vals[3], vals[4]))
  })
  tt_d <- reactive({
    x <- tt()
    attempt(switch(input$tt_measure,
      risk_ratio = risk_ratio(x, conf_level = conf()),
      risk_difference = risk_difference(x, conf_level = conf()),
      odds_ratio = odds_ratio(x, conf_level = conf()),
      af_exposed = attributable_fraction(x, among = "exposed", conf_level = conf()),
      af_population = attributable_fraction(x, among = "population",
                                            conf_level = conf())))
  })
  tt_code <- reactive({
    x <- tt()
    tab <- sprintf("tab <- epi2x2(%s, %s, %s, %s)", fmt_vec(x$a), fmt_vec(x$b),
                   fmt_vec(x$c), fmt_vec(x$d))
    call <- switch(input$tt_measure,
      af_exposed = "attributable_fraction(tab, among = \"exposed\"",
      af_population = "attributable_fraction(tab, among = \"population\"",
      paste0(input$tt_measure, "(tab"))
    paste0("library(epibyhand)\n", tab, "\n", call,
           if (conf() != 0.95) paste0(", conf_level = ", conf()), ")")
  })
  result_server("tt_out", tt_d, tt_code, settings)

  # -- stratified 2 x 2
  st_rows <- reactive(read_rows(input$st_rows, c("label", "a", "b", "c", "d"), "strata"))
  st_d <- reactive({
    df <- st_rows()
    validate(need(nrow(df) >= 2L, "A stratified analysis needs at least two strata."))
    s <- attempt(epi_strata(lapply(seq_len(nrow(df)), function(i)
      unlist(df[i, c("a", "b", "c", "d")])), labels = df$label))
    attempt(switch(input$st_measure,
      mh_odds_ratio = mh_odds_ratio(s, conf_level = conf()),
      mh_risk_ratio = mh_risk_ratio(s, conf_level = conf()),
      homogeneity = homogeneity(s)))
  })
  st_code <- reactive({
    df <- st_rows()
    rows <- vapply(seq_len(nrow(df)), function(i)
      sprintf('  "%s" = %s', df$label[i], fmt_vec(unlist(df[i, 2:5]))), "")
    paste0("library(epibyhand)\ns <- epi_strata(\n", paste(rows, collapse = ",\n"),
           "\n)\n", input$st_measure, "(s",
           if (input$st_measure != "homogeneity" && conf() != 0.95)
             paste0(", conf_level = ", conf()), ")")
  })
  result_server("st_out", st_d, st_code, settings)

  # -- screening
  sc_d <- reactive({
    vals <- c(input$sc_a, input$sc_b, input$sc_c, input$sc_d)
    validate(need(!anyNA(vals), "Fill in all four cells."))
    x <- attempt(epi2x2(vals[1], vals[2], vals[3], vals[4],
                        exposure = c("Test +", "Test -"),
                        outcome = c("Diseased", "Healthy")))
    prev <- if (is.na(input$sc_prev)) NULL else input$sc_prev
    attempt(predictive_value(x, which = input$sc_which, prevalence = prev,
                             conf_level = conf()))
  })
  sc_code <- reactive({
    paste0("library(epibyhand)\n",
           sprintf("tab <- epi2x2(%s, %s, %s, %s,\n",
                   input$sc_a, input$sc_b, input$sc_c, input$sc_d),
           "              exposure = c(\"Test +\", \"Test -\"),\n",
           "              outcome = c(\"Diseased\", \"Healthy\"))\n",
           "predictive_value(tab, which = \"", input$sc_which, "\"",
           if (!is.na(input$sc_prev)) paste0(", prevalence = ", input$sc_prev),
           if (conf() != 0.95) paste0(", conf_level = ", conf()), ")")
  })
  result_server("sc_out", sc_d, sc_code, settings)

  # -- rates
  rt <- reactive({
    vals <- c(input$rt_a, input$rt_pt1, input$rt_c, input$rt_pt0)
    validate(need(!anyNA(vals), "Fill in cases and person-time for both groups."))
    unit <- trimws(input$rt_unit)
    if (!nzchar(unit)) unit <- "person-years"
    attempt(epi_persontime(vals[1], vals[2], vals[3], vals[4], time_unit = unit))
  })
  rt_per <- reactive(if (is.na(input$rt_per)) NULL else input$rt_per)
  rt_d <- reactive({
    x <- rt()
    attempt(switch(input$rt_measure,
      rate_ratio = rate_ratio(x, conf_level = conf(), per = rt_per()),
      rate_difference = rate_difference(x, conf_level = conf(), per = rt_per()),
      ir_exposed = incidence_rate(x, group = "exposed", conf_level = conf(), per = rt_per()),
      ir_unexposed = incidence_rate(x, group = "unexposed", conf_level = conf(), per = rt_per()),
      ir_total = incidence_rate(x, group = "total", conf_level = conf(), per = rt_per())))
  })
  rt_code <- reactive({
    x <- rt()
    head <- sprintf("pt <- epi_persontime(%s, %s, %s, %s%s)", fmt_vec(x$a),
                    fmt_vec(x$pt1), fmt_vec(x$c), fmt_vec(x$pt0),
                    if (x$time_unit != "person-years")
                      paste0(", time_unit = ", fmt_chr(x$time_unit)) else "")
    fun <- switch(input$rt_measure,
      ir_exposed = "incidence_rate(pt, group = \"exposed\"",
      ir_unexposed = "incidence_rate(pt, group = \"unexposed\"",
      ir_total = "incidence_rate(pt, group = \"total\"",
      paste0(input$rt_measure, "(pt"))
    paste0("library(epibyhand)\n", head, "\n", fun,
           if (!is.null(rt_per())) paste0(", per = ", fmt_vec(rt_per())),
           if (conf() != 0.95) paste0(", conf_level = ", conf()), ")")
  })
  result_server("rt_out", rt_d, rt_code, settings)

  # -- stratified rates
  sr_rows <- reactive(read_rows(input$sr_rows, c("label", "a", "PT1", "c", "PT0"),
                                "strata"))
  sr_d <- reactive({
    df <- sr_rows()
    validate(need(nrow(df) >= 2L, "A stratified analysis needs at least two strata."))
    tabs <- lapply(seq_len(nrow(df)), function(i)
      attempt(epi_persontime(df$a[i], df$PT1[i], df$c[i], df$PT0[i])))
    s <- attempt(epi_strata(tabs, labels = df$label))
    attempt(mh_rate_ratio(s, conf_level = conf()))
  })
  sr_code <- reactive({
    df <- sr_rows()
    rows <- vapply(seq_len(nrow(df)), function(i)
      sprintf('  "%s" = epi_persontime(%s, %s, %s, %s)', df$label[i],
              fmt_vec(df$a[i]), fmt_vec(df$PT1[i]), fmt_vec(df$c[i]),
              fmt_vec(df$PT0[i])), "")
    paste0("library(epibyhand)\ns <- epi_strata(\n", paste(rows, collapse = ",\n"),
           "\n)\nmh_rate_ratio(s",
           if (conf() != 0.95) paste0(", conf_level = ", conf()), ")")
  })
  result_server("sr_out", sr_d, sr_code, settings)

  # -- standardization
  sd_per <- reactive(if (is.na(input$sd_per)) NULL else input$sd_per)
  sd_input <- reactive({
    switch(input$sd_method,
      direct1 = read_rows(input$sd_rows1,
                          c("label", "cases", "pt", "standard"), "strata"),
      direct2 = read_rows(input$sd_rows2,
                          c("label", "cases", "pt", "cases2", "pt2", "standard"),
                          "strata"),
      smr = read_rows(input$sd_rows3, c("label", "cases", "pt", "rate"), "strata"))
  })
  sd_groups <- reactive({
    g <- trimws(strsplit(input$sd_groups, ",", fixed = TRUE)[[1L]])
    validate(need(length(g) == 2L && all(nzchar(g)),
                  "Give two population names, separated by a comma."))
    g
  })
  sd_d <- reactive({
    df <- sd_input()
    switch(input$sd_method,
      direct1 = attempt(direct_standardize(df$cases, df$pt, df$standard,
                          labels = df$label, conf_level = conf(), per = sd_per())),
      direct2 = attempt(direct_standardize(df$cases, df$pt, df$standard,
                          cases2 = df$cases2, pt2 = df$pt2, labels = df$label,
                          groups = sd_groups(), conf_level = conf(),
                          per = sd_per())),
      smr = attempt(smr(df$cases, df$pt, df$rate, rate_per = input$sd_rate_per,
                        standard_crude = if (is.na(input$sd_crude)) NULL
                                         else input$sd_crude,
                        labels = df$label, conf_level = conf())))
  })
  sd_code <- reactive({
    df <- sd_input()
    ci <- if (conf() != 0.95) paste0(",\n  conf_level = ", conf()) else ""
    per <- if (!is.null(sd_per())) paste0(", per = ", fmt_vec(sd_per())) else ""
    body <- switch(input$sd_method,
      direct1 = paste0("direct_standardize(\n  cases = ", fmt_vec(df$cases),
        ",\n  pt = ", fmt_vec(df$pt), ",\n  standard = ", fmt_vec(df$standard),
        ",\n  labels = ", fmt_chr(df$label), per, ci, "\n)"),
      direct2 = paste0("direct_standardize(\n  cases = ", fmt_vec(df$cases),
        ",\n  pt = ", fmt_vec(df$pt), ",\n  cases2 = ", fmt_vec(df$cases2),
        ",\n  pt2 = ", fmt_vec(df$pt2), ",\n  standard = ", fmt_vec(df$standard),
        ",\n  labels = ", fmt_chr(df$label), ",\n  groups = ",
        fmt_chr(sd_groups()), per, ci, "\n)"),
      smr = paste0("smr(\n  cases = ", fmt_vec(df$cases), ",\n  pt = ",
        fmt_vec(df$pt), ",\n  standard_rates = ", fmt_vec(df$rate),
        ",\n  rate_per = ", fmt_vec(input$sd_rate_per),
        if (!is.na(input$sd_crude)) paste0(",\n  standard_crude = ",
                                           fmt_vec(input$sd_crude)),
        ",\n  labels = ", fmt_chr(df$label), ci, "\n)"))
    paste0("library(epibyhand)\n", body)
  })
  result_server("sd_out", sd_d, sd_code, settings)

  # -- YPLL
  yp_rows <- reactive(read_rows(input$yp_rows, c("label", "age", "deaths"),
                                "age groups"))
  yp_d <- reactive({
    df <- yp_rows()
    validate(need(!is.na(input$yp_limit), "Give an age limit."))
    attempt(ypll(df$age, deaths = df$deaths, limit = input$yp_limit,
                 population = if (is.na(input$yp_pop)) NULL else input$yp_pop,
                 labels = df$label))
  })
  yp_code <- reactive({
    df <- yp_rows()
    paste0("library(epibyhand)\nypll(\n  ages = ", fmt_vec(df$age),
           ",\n  deaths = ", fmt_vec(df$deaths), ",\n  labels = ",
           fmt_chr(df$label),
           if (input$yp_limit != 75) paste0(",\n  limit = ", fmt_vec(input$yp_limit)),
           if (!is.na(input$yp_pop)) paste0(",\n  population = ", fmt_vec(input$yp_pop)),
           "\n)")
  })
  result_server("yp_out", yp_d, yp_code, settings)
}

shinyApp(ui, server)
