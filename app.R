source("global.R", encoding = "UTF-8")

css <- "
  body { font-size: 18px; }
  .control-label, .radio label, .checkbox label { font-size: 17px; }
  .nav-tabs > li > a, .navbar-nav > li > a { font-size: 18px; font-weight: 600; }
  .dropdown-menu > li > a { font-size: 17px; }
  .form-control, .selectize-input, .selectize-dropdown { font-size: 17px; height: auto; }
  .btn { font-size: 17px; }
  .handsontable td, .handsontable th { font-size: 16px; }
  .handsontable thead th .colHeader { font-size: 14px; }
  .handsontable tbody th { font-size: 15px; }
  .hero-banner { margin: 0 0 18px 0; padding: 20px 30px; border-radius: 10px;
    background: linear-gradient(115deg, #08519C 0%, #5E3C99 100%); color: white;
    box-shadow: 0 3px 10px rgba(0,0,0,0.12); }
  .hero-kicker { font-size: 14px; font-weight: 700; letter-spacing: .08em; text-transform: uppercase; opacity: .9; }
  .hero-title { margin: 0; font-size: 34px; font-weight: 700; color: white; }
  .hero-subtitle { margin-top: 6px; font-size: 18px; opacity: .95; }
  .metric-grid { display: flex; flex-wrap: wrap; gap: 10px; margin: 8px 0 14px 0; }
  .metric-grid .metric-box { flex: 1 1 210px; }
  .metric-box { border: 1px solid #d9d9d9; border-radius: 6px; padding: 10px 12px; background: #fff; }
  .metric-label { font-size: 16px; }
  .metric-value { font-size: 25px; font-weight: 700; }
  .metric-note { font-size: 15px; line-height: 1.4; color: #444; margin-top: 4px; }
  .metric-target { border: 2px solid #D7301F; background: #fff8f6; }
  .metric-target .metric-value { color: #D7301F; }
  .interpret-box { font-size: 18px; line-height: 1.5; overflow-x: auto; }
  .interpret-box h3 { margin-top: 22px; }
  .formule { overflow-x: auto; padding: 4px 0; }
  .sidebar-note { font-size: 15px; color: #555; }
  .notice-box { margin: 10px 0; padding: 10px 14px; border-left: 4px solid #756BB1; background: #faf9fc; font-size: 17px; }
  .alert { font-size: 17px; }
  table.ctab { border-collapse: collapse; margin: 6px 0 18px 0; font-size: 18px; }
  table.ctab th, table.ctab td { padding: 6px 12px; text-align: right; border-bottom: 1px solid #ddd; white-space: nowrap; }
  table.ctab th { background: #f5f5f5; }
  table.ctab th.coin { text-align: left; font-weight: normal; font-style: italic; }
  table.ctab tbody th { text-align: left; }
  table.ctab .marge, table.ctab tr.marge td, table.ctab tr.marge th { background: #eef3f8; font-weight: bold; }
  table.itab { border-collapse: collapse; margin: 6px 0 18px 0; font-size: 18px; }
  table.itab th, table.itab td { padding: 6px 12px; border-bottom: 1px solid #ddd; text-align: left; }
  table.itab td.num { text-align: right; font-weight: bold; white-space: nowrap; }
  table.itab th { background: #f5f5f5; }
  h4.titre-tab { margin-top: 18px; font-weight: 700; }
"

mathjax_cfg <- "MathJax.Hub.Config({ tex2jax: { inlineMath: [['$','$'], ['\\\\(','\\\\)']] },
  'HTML-CSS': { scale: 105 } });"

# Texte inséré dans une formule LaTeX.
tex <- function(s) {
  s <- gsub("\\\\", "", s)
  s <- gsub("([&%$#_{}])", "\\\\\\1", s)
  paste0("\\text{", s, "}")
}

# Fusionne les morceaux de texte adjacents : htmltools insère sinon une
# espace entre chaque enfant, avant les parenthèses et la ponctuation.
fusion <- function(args) {
  out <- list(); buf <- NULL
  nm <- names(args); if (is.null(nm)) nm <- rep("", length(args))
  vider <- function() if (!is.null(buf)) { out[[length(out) + 1]] <<- paste0(buf, collapse = ""); buf <<- NULL }
  attrs <- list()
  for (i in seq_along(args)) {
    a <- args[[i]]
    if (nzchar(nm[i])) { attrs[[nm[i]]] <- a; next }
    if (is.null(a)) next
    if (is.atomic(a) && !inherits(a, "html")) buf <- c(buf, as.character(a))
    else { vider(); out[[length(out) + 1]] <- a }
  }
  vider()
  c(attrs, out)
}
p <- function(...) do.call(tags$p, fusion(list(...)))
li <- function(...) do.call(tags$li, fusion(list(...)))
dv <- function(...) do.call(div, fusion(list(...)))
formule <- function(...) div(class = "formule", paste0("$$", paste(..., sep = " "), "$$"))
# Nombre très grand ou très petit : 1,14 × 10^36.
fsci <- function(x, d = 3) {
  if (!is.finite(x)) return(fmt(x, d))
  if (abs(x) < 1e6 && abs(x) >= 10^-d) return(fmt(x, d))
  e <- floor(log10(abs(x))); m <- x / 10^e
  sup <- chartr("-0123456789", "\u207b\u2070\u00b9\u00b2\u00b3\u2074\u2075\u2076\u2077\u2078\u2079", as.character(e))
  paste0(fmt(m, 2), " × 10", sup)
}
# « = 0,034 » ou « < 0,0001 ».
peq <- function(p, d = 4) if (p < 10^-d) paste0("< ", fmt(10^-d, d)) else paste0("= ", fmt(p, d))
seuil <- 0.05

ui <- fluidPage(
  tags$head(tags$style(HTML(css)),
            tags$script(type = "text/x-mathjax-config", HTML(mathjax_cfg))),
  withMathJax(),

  div(class = "hero-banner avec-manuel",
      div(class = "hero-kicker", "Relations entre variables qualitatives — inférence"),
      h1(class = "hero-title", "Analyse de tableaux de contingence"),
      div(class = "hero-subtitle",
          "Khi-deux, rapport de vraisemblance, test exact de Fisher, rapport de cotes, mesures d'association, facteur de Bayes"),
      # Lien vers le manuel
      tags$head(tags$style(HTML("
  a.lien-manuel { display: inline-block; padding: 8px 20px !important; border: 2px solid #0d6efd !important; border-radius: 8px !important;
    background: #fff !important; color: #0a58ca !important; font-size: 19px; font-weight: 600; line-height: 1.4; white-space: nowrap; text-decoration: none; }
  a.lien-manuel:hover, a.lien-manuel:focus { background: #0d6efd !important; color: #fff !important; }
  @media (max-width: 600px) { a.lien-manuel { padding: 6px 9px !important; font-size: 16px; } }
  .avec-manuel { position: relative; }
  .avec-manuel a.lien-manuel { position: absolute; right: 24px; top: 50%; transform: translateY(-50%); border-color: #fff !important; text-shadow: none; }
  @media (max-width: 900px) { .avec-manuel a.lien-manuel { position: static; transform: none; margin-top: 12px; } }
"))),
      tags$a("📖 Manuel", class = "lien-manuel", target = "_blank", rel = "noopener",
        title = "Ouvrir le manuel : Tableaux de contingence",
        href = "https://dcstats.org/ContingencyTBL/")),

  sidebarLayout(
    sidebarPanel(
      width = 4,
      selectInput("exemple", "Exemple",
                  choices = c("Saisie libre" = "aucun",
                              setNames(names(exemples), vapply(exemples, `[[`, "", "nom"))),
                  selected = "titanic_classe"),
      uiOutput("note_exemple"),
      fluidRow(
        column(6, selectInput("nRows", "Lignes (variable A)", choices = 2:6, selected = 4)),
        column(6, selectInput("nCols", "Colonnes (variable B)", choices = 2:6, selected = 2))
      ),
      fluidRow(
        column(6, textInput("nom_A", "Nom de A", "A"),
               radioButtons("type_A", NULL, c("Nominale", "Ordinale"), inline = TRUE)),
        column(6, textInput("nom_B", "Nom de B", "B"),
               radioButtons("type_B", NULL, c("Nominale", "Ordinale"), inline = TRUE))
      ),
      textInput("cat_A", "Catégories de A (séparées par ;)", ""),
      textInput("cat_B", "Catégories de B (séparées par ;)", ""),
      div(class = "sidebar-note",
          "Inscrivez les effectifs dans le tableau. Une case vide vaut 0. ",
          "Pour une variable ordinale, placez les catégories de la plus basse à la plus élevée."),
      tags$div(style = "margin-top:8px;", rHandsontableOutput("hot")),
      uiOutput("msg_saisie"),
      tags$div(style = "margin-top:10px;",
               actionButton("vider", "Vider le tableau"),
               downloadButton("telecharger", "Télécharger (CSV)")),
      hr(),
      fluidRow(
        column(6, numericInput("digits", "Décimales", value = 3, min = 1, max = 5, step = 1)),
        column(6, numericInput("graine", "Graine aléatoire", value = 2026, min = 1, step = 1))
      ),
      actionButton("nouvelle_graine", "Nouvelle graine")
    ),

    mainPanel(
      width = 8,
      tabsetPanel(
        id = "onglet",
        tabPanel("Introduction", value = "intro", uiOutput("intro")),
        tabPanel("Tableaux", value = "tableaux", uiOutput("tableaux")),
        tabPanel("Graphiques", value = "graph",
          radioButtons("expl", "Variable explicative (en abscisse)",
                       choices = c("A (lignes)" = "A", "B (colonnes)" = "B"), inline = TRUE),
          tabsetPanel(
            id = "sous_graph",
            tabPanel("Barres juxtaposées", plotOutput("g_jux", height = "520px")),
            tabPanel("Barres empilées à 100 %", plotOutput("g_emp", height = "520px")),
            tabPanel("Mosaïque", plotOutput("g_mos", height = "560px"),
                     dv(class = "notice-box",
                         "La largeur de chaque colonne est proportionnelle à l'effectif de la catégorie en abscisse ; ",
                         "la hauteur de chaque rectangle est le pourcentage conditionnel. Rouge : plus d'observations ",
                         "qu'attendu sous l'indépendance ; bleu : moins. Les couleurs suivent les résidus de Pearson."))
          )),
        navbarMenu("Théorie",
          tabPanel("Le khi-deux", value = "th_khi2",
                   uiOutput("th_khi2"), plotOutput("g_khi2", height = "430px"), uiOutput("th_khi2_fin")),
          tabPanel("Mesures d'association", value = "th_assoc", uiOutput("th_assoc"))
        ),
        navbarMenu("Analyse",
          tabPanel("Test du khi-deux", value = "an_khi2", uiOutput("an_khi2")),
          tabPanel("Test exact de Fisher", value = "an_fisher",
                   uiOutput("an_fisher"), plotOutput("g_fisher", height = "420px"), uiOutput("an_fisher_fin")),
          tabPanel("Tableau 2 × 2 : risques et cotes", value = "an_2x2", uiOutput("an_2x2")),
          tabPanel("Facteur de Bayes", value = "an_bayes",
                   selectInput("plan_bf", "Plan d'échantillonnage", choices = plans_bf, width = "520px"),
                   uiOutput("an_bayes"))
        ),
        tabPanel("Simulation", value = "simul",
          fluidRow(
            column(4, radioButtons("mode_sim", "Type de simulation",
                                   c("Sous l'indépendance (marges fixées)" = "H0",
                                     "Rééchantillonnage (bootstrap)" = "boot"))),
            column(4, selectInput("stat_sim", "Statistique", choices = choix_stat(4, 2, FALSE))),
            column(4, numericInput("B_sim", "Nombre de tableaux simulés", value = 10000,
                                   min = 1000, max = 50000, step = 1000))
          ),
          actionButton("lancer", "Lancer la simulation", class = "btn-primary"),
          plotOutput("g_sim", height = "460px"),
          uiOutput("txt_sim"))
      )
    )
  )
)

server <- function(input, output, session) {

  vals <- reactiveValues(tab = exemples$titanic_classe$tab, ver = 0, dims = c(4, 2))
  dec <- reactive({
    d <- suppressWarnings(as.integer(input$digits))
    if (is.na(d)) 3 else max(1, min(5, d))
  })

  # ---- Saisie --------------------------------------------------------------
  observeEvent(input$exemple, {
    if (input$exemple == "aucun") return()
    ex <- exemples[[input$exemple]]
    vals$tab <- ex$tab
    vals$dims <- dim(ex$tab)
    updateSelectInput(session, "nRows", selected = nrow(ex$tab))
    updateSelectInput(session, "nCols", selected = ncol(ex$tab))
    updateTextInput(session, "nom_A", value = ex$nom_A)
    updateTextInput(session, "nom_B", value = ex$nom_B)
    updateTextInput(session, "cat_A", value = paste(ex$cat_A, collapse = "; "))
    updateTextInput(session, "cat_B", value = paste(ex$cat_B, collapse = "; "))
    updateRadioButtons(session, "type_A", selected = ex$type_A)
    updateRadioButtons(session, "type_B", selected = ex$type_B)
    vals$ver <- vals$ver + 1
  })

  observeEvent(list(input$nRows, input$nCols), {
    r <- as.integer(input$nRows); k <- as.integer(input$nCols)
    old <- vals$tab
    if (nrow(old) == r && ncol(old) == k) return()
    nouv <- matrix(NA_real_, r, k)
    rr <- min(r, nrow(old)); kk <- min(k, ncol(old))
    nouv[1:rr, 1:kk] <- old[1:rr, 1:kk]
    vals$tab <- nouv
    vals$dims <- c(r, k)
    vals$ver <- vals$ver + 1
  }, ignoreInit = TRUE)

  observeEvent(input$vider, {
    vals$tab[] <- NA_real_
    updateSelectInput(session, "exemple", selected = "aucun")
    vals$ver <- vals$ver + 1
  })

  observeEvent(input$nouvelle_graine, {
    updateNumericInput(session, "graine", value = sample.int(99999, 1))
  })

  catA <- reactive(noms_cat(input$cat_A, vals$dims[1], "A"))
  catB <- reactive(noms_cat(input$cat_B, vals$dims[2], "B"))
  nomA <- reactive(if (nzchar(trimws(input$nom_A))) trimws(input$nom_A) else "A")
  nomB <- reactive(if (nzchar(trimws(input$nom_B))) trimws(input$nom_B) else "B")

  output$hot <- renderRHandsontable({
    vals$ver
    m <- isolate(vals$tab)
    df <- as.data.frame(m)
    df[] <- lapply(df, as.numeric)
    # Largeurs ajustées au texte : le tableau tient dans la barre latérale.
    larg_l <- max(45, min(105, 8 * max(nchar(catA())) + 14))
    larg_c <- pmax(52, ceiling(8 * nchar(catB()) + 14))   # effectif à 4 chiffres ou nom de colonne
    nlig_tete <- 1
    rhandsontable(df, rowHeaders = catA(), colHeaders = catB(),
                  rowHeaderWidth = larg_l, stretchH = "none",
                  columnHeaderHeight = 26 * nlig_tete + 4,
                  height = 28 * nrow(df) + 26 * nlig_tete + 12) |>
      hot_cols(format = "0", colWidths = larg_c) |>
      hot_context_menu(allowRowEdit = FALSE, allowColEdit = FALSE)
  })

  observeEvent(input$hot, {
    df <- tryCatch(hot_to_r(input$hot), error = function(e) NULL)
    if (is.null(df)) return()
    m <- suppressWarnings(matrix(as.numeric(as.matrix(df)), nrow(df), ncol(df)))
    if (nrow(m) == nrow(vals$tab) && ncol(m) == ncol(vals$tab) &&
        !identical(m, vals$tab)) vals$tab <- m
  })

  verif <- reactive(valider_tableau(vals$tab))
  T <- reactive({
    v <- verif()
    validate(need(v$ok, v$msg))
    t <- v$tab
    dimnames(t) <- list(catA(), catB())
    t
  })
  AK <- reactive(analyse_khi2(T()))
  IN <- reactive(indices_nom(T()))
  ordAB <- reactive(input$type_A == "Ordinale" && input$type_B == "Ordinale")
  nomOrd <- reactive(xor(input$type_A == "Ordinale", input$type_B == "Ordinale"))

  output$msg_saisie <- renderUI({
    v <- verif()
    if (v$ok) return(NULL)
    dv(class = "alert alert-warning", style = "margin-top:8px;", v$msg)
  })

  output$note_exemple <- renderUI({
    if (input$exemple == "aucun") return(NULL)
    ex <- exemples[[input$exemple]]
    v <- verif()
    if (!v$ok || !identical(dim(v$tab), dim(ex$tab)) || any(v$tab != ex$tab))
      return(div(class = "sidebar-note", "Le tableau a été modifié depuis le chargement de l'exemple."))
    div(class = "sidebar-note", ex$note)
  })

  output$telecharger <- downloadHandler(
    filename = function() "tableau_contingence.csv",
    content = function(file) {
      t <- T()
      df <- data.frame(Categorie = rownames(t), as.data.frame.matrix(t), check.names = FALSE)
      names(df)[1] <- paste(nomA(), "\\", nomB())
      write.csv2(df, file, row.names = FALSE, fileEncoding = "UTF-8")
    })

  observe({
    dm <- vals$dims
    ch <- choix_stat(dm[1], dm[2], ordAB())
    sel <- isolate(input$stat_sim)
    updateSelectInput(session, "stat_sim", choices = ch,
                      selected = if (!is.null(sel) && sel %in% ch) sel else ch[1])
  })

  # ---- Introduction ----------------------------------------------------------
  output$intro <- renderUI({
    withMathJax(div(class = "interpret-box",
      h3("À quoi sert cette application ?"),
      p("Un tableau de contingence croise les catégories de deux variables qualitatives. Ses pourcentages conditionnels décrivent la relation ",
        "dans l'échantillon ; cette application répond à la question suivante : ", strong("la relation observée est-elle assez nette pour qu'on la juge réelle dans la population, "),
        "et quelle est son intensité ?"),
      p("La description elle-même (profils, mosaïque, choix d'un indice selon le niveau de mesure) est traitée en détail dans l'application ",
        tags$a(href = "https://shiny.dcstats.org/TabCroises/", target = "_blank", "Tableaux croisés et groupes", .noWS = "after"), ". ",
        "La théorie se trouve dans le manuel ",
        tags$a(href = "https://dcstats.org/ContingencyTBL/", target = "_blank",
               "Tableaux de contingence", .noWS = "after"), "."),
      h3("Le tableau de bord"),
      tags$ul(
        li(strong("Exemple"), " charge un tableau tout prêt, avec le nom et le niveau de mesure des variables. Choisissez « Saisie libre » pour partir d'un tableau vide."),
        li(strong("Lignes"), " et ", strong("Colonnes"), " fixent la taille du tableau (de 2 à 6 catégories par variable)."),
        li("Chaque variable est ", strong("nominale"), " ou ", strong("ordinale", .noWS = "after"), ". Ce choix détermine les mesures d'association proposées."),
        li("Les ", strong("noms des catégories"), " apparaissent dans tous les tableaux et graphiques."),
        li("Les résultats se mettent à jour dès qu'on modifie un effectif. ", strong("Vider le tableau"), " efface tous les effectifs."),
        li(strong("Décimales"), " règle la précision de l'affichage ; la ", strong("graine aléatoire"),
                " permet de retrouver exactement une simulation ou une valeur p Monte Carlo.")
      ),
      h3("Les onglets"),
      tags$ul(
        li(strong("Tableaux"), " : effectifs observés et attendus, pourcentages, résidus, et leurs définitions."),
        li(strong("Graphiques"), " : barres juxtaposées, barres empilées à 100 % et mosaïque colorée par les résidus."),
        li(strong("Théorie"), " : la logique du khi-deux et les mesures d'association adaptées au niveau de mesure des deux variables."),
        li(strong("Analyse"), " : le test du khi-deux et du rapport de vraisemblance, le test exact de Fisher, le risque relatif et le rapport de cotes (2 × 2), le facteur de Bayes."),
        li(strong("Simulation"), " : la distribution d'une statistique quand les variables sont indépendantes, ou sa variabilité d'un échantillon à l'autre.")
      ),
      h3("Un parcours suggéré"),
      tags$ol(
        li("Avec l'exemple « Titanic : classe et survie », lisez les pourcentages en ligne dans ", strong("Tableaux"), " : la survie dépend-elle de la classe ?"),
        li("Dans ", strong("Analyse > Test du khi-deux", .noWS = "after"), ", repérez les cases qui contribuent le plus au khi-deux, puis comparez la conclusion du test et la valeur du V de Cramér."),
        li("Chargez « La dégustation de thé de Fisher » : pourquoi le khi-deux n'est-il pas fiable ici ? Consultez le ", strong("test exact de Fisher", .noWS = "after"), "."),
        li("Dans ", strong("Simulation", .noWS = "after"), ", tirez 10 000 tableaux sous l'indépendance : l'histogramme du khi-deux suit-il la courbe théorique ? Refaites l'essai avec « Petits effectifs attendus »."),
        li("Chargez « Scolarité et participation » et comparez, dans ", strong("Théorie > Mesures d'association", .noWS = "after"), ", le V de Cramér, qui ignore l'ordre, et le gamma, qui en tient compte.")
      )
    ))
  })

  # ---- Tableaux --------------------------------------------------------------
  output$tableaux <- renderUI({
    t <- T(); ak <- AK(); d <- dec(); A <- nomA(); B <- nomB()
    bloc <- function(titre, mode, note = NULL)
      column(6, h4(class = "titre-tab", titre),
             if (!is.null(note)) div(class = "sidebar-note", note),
             tableau_html(t, mode, ak, A, B, d))
    withMathJax(tagList(
      fluidRow(bloc("Effectifs observés", "eff"), bloc("Effectifs attendus sous l'indépendance", "att")),
      fluidRow(bloc("Pourcentages en ligne (profils de B dans chaque catégorie de A)", "lig"),
               bloc("Pourcentages en colonne (profils de A dans chaque catégorie de B)", "col")),
      fluidRow(bloc("Pourcentages du total", "tot"), bloc("Résidus bruts O − E", "brut")),
      fluidRow(bloc("Résidus de Pearson", "pearson", "Rouge : plus qu'attendu ; bleu : moins."),
               bloc("Résidus ajustés (standardisés)", "ajuste", "Au-delà de ±2 environ, l'écart est notable.")),
      div(class = "interpret-box",
        h3("Définitions"),
        p("On note $n_{ij}$ l'effectif de la case située à la ligne $i$ (catégorie $A_i$) et à la colonne $j$ (catégorie $B_j$), ",
          "$n_{i\\cdot}$ le total de la ligne $i$, $n_{\\cdot j}$ le total de la colonne $j$ et $n$ l'effectif total."),
        formule("n_{i\\cdot} = \\sum_{j} n_{ij} \\qquad n_{\\cdot j} = \\sum_{i} n_{ij} \\qquad n = \\sum_i \\sum_j n_{ij}"),
        p(strong("Effectif attendu sous l'indépendance."), " Si les deux variables étaient indépendantes, chaque ligne aurait le même profil que la marge :"),
        formule("E_{ij} = \\frac{n_{i\\cdot}\\, n_{\\cdot j}}{n}"),
        p(strong("Pourcentages."), " En ligne : $n_{ij}/n_{i\\cdot}$ ; en colonne : $n_{ij}/n_{\\cdot j}$ ; du total : $n_{ij}/n$. ",
          "On calcule les pourcentages dans le sens de la variable explicative et on compare les profils."),
        p(strong("Résidus."), " Avec $O_{ij} = n_{ij}$ :"),
        formule("\\text{brut} = O_{ij} - E_{ij} \\qquad \\text{Pearson} = \\frac{O_{ij} - E_{ij}}{\\sqrt{E_{ij}}} \\qquad",
                "\\text{ajusté} = \\frac{O_{ij} - E_{ij}}{\\sqrt{E_{ij}\\left(1 - \\frac{n_{i\\cdot}}{n}\\right)\\left(1 - \\frac{n_{\\cdot j}}{n}\\right)}}"),
        p("Le carré du résidu de Pearson est la contribution de la case au khi-deux. Le résidu ajusté suit approximativement une loi normale centrée réduite ",
          "sous l'indépendance : c'est lui qu'on compare à ±1,96 pour repérer les cases qui s'écartent nettement de l'indépendance."),
        if (nrow(t) == 2 && ncol(t) == 2) tagList(
          p(strong("Notation d'un tableau 2 × 2."), " Les formules du test de Fisher, de la correction de Yates et du rapport de cotes nomment les cases ainsi :"),
          tags$table(class = "ctab",
            tags$thead(tags$tr(tags$th(class = "coin", ""), tags$th(colnames(t)[1]), tags$th(colnames(t)[2]), tags$th(class = "marge", "Total"))),
            tags$tbody(
              tags$tr(tags$th(rownames(t)[1]), tags$td("a"), tags$td("b"), tags$td(class = "marge", "a + b")),
              tags$tr(tags$th(rownames(t)[2]), tags$td("c"), tags$td("d"), tags$td(class = "marge", "c + d")),
              tags$tr(class = "marge", tags$th("Total"), tags$td("a + c"), tags$td("b + d"), tags$td("n")))))
      )
    ))
  })

  # ---- Graphiques ------------------------------------------------------------
  donnees_long <- reactive({
    t <- T()
    df <- as.data.frame(as.table(t), stringsAsFactors = FALSE)
    names(df) <- c("A", "B", "n")
    df$A <- factor(df$A, levels = rownames(t)); df$B <- factor(df$B, levels = colnames(t))
    df
  })
  axes <- reactive({
    if (input$expl == "A") list(x = "A", f = "B", nx = nomA(), nf = nomB())
    else list(x = "B", f = "A", nx = nomB(), nf = nomA())
  })

  output$g_jux <- renderPlot({
    df <- donnees_long(); ax <- axes()
    ggplot(df, aes(x = .data[[ax$x]], y = n, fill = .data[[ax$f]])) +
      geom_col(position = position_dodge(width = 0.85), width = 0.8) +
      geom_text(aes(label = n), position = position_dodge(width = 0.85), vjust = -0.4, size = 5.5) +
      scale_fill_manual(values = pal_cat, name = ax$nf) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
      labs(x = ax$nx, y = "Effectif", title = "Barres juxtaposées : les effectifs",
           subtitle = "Les tailles des groupes influencent l'image ; pour juger la relation, voir les barres à 100 %.") +
      theme_pedago() + theme(legend.position = "top")
  })

  output$g_emp <- renderPlot({
    df <- donnees_long(); ax <- axes()
    tot <- tapply(df$n, df[[ax$x]], sum)
    df$p <- df$n / tot[as.character(df[[ax$x]])]
    df$lab <- ifelse(df$p >= 0.05, paste0(fmt(100 * df$p, 0), " %"), "")
    marge <- tapply(df$n, df[[ax$f]], sum) / sum(df$n)
    ggplot(df, aes(x = .data[[ax$x]], y = p, fill = .data[[ax$f]])) +
      geom_col(position = position_fill(reverse = TRUE), width = 0.75, colour = "white") +
      geom_text(aes(label = lab), position = position_fill(vjust = 0.5, reverse = TRUE), size = 5.5, colour = "white", fontface = "bold") +
      geom_hline(yintercept = cumsum(marge)[-length(marge)], linetype = "dashed", colour = "grey20") +
      scale_fill_manual(values = pal_cat, name = ax$nf) +
      scale_y_continuous(labels = function(v) paste0(fmt(100 * v, 0), " %")) +
      labs(x = ax$nx, y = paste("Pourcentage dans chaque catégorie de", ax$nx),
           title = "Barres empilées à 100 % : les profils",
           subtitle = "Traits pointillés : profil de l'ensemble. Sous l'indépendance, toutes les barres auraient ce profil.") +
      theme_pedago() + theme(legend.position = "top")
  })

  output$g_mos <- renderPlot({
    t <- T(); ak <- AK(); ax <- axes()
    m <- if (ax$x == "A") t else t(t)
    z <- if (ax$x == "A") ak$res_pearson else t(ak$res_pearson)
    n <- sum(m); larg <- rowSums(m) / n
    x1 <- c(0, cumsum(larg)[-length(larg)]); x2 <- cumsum(larg)
    gap <- 0.012
    rect <- do.call(rbind, lapply(seq_len(nrow(m)), function(i) {
      p <- m[i, ] / sum(m[i, ])
      y2 <- 1 - c(0, cumsum(p)[-length(p)]); y1 <- 1 - cumsum(p)
      data.frame(xmin = x1[i] + gap, xmax = x2[i] - gap, ymin = y1, ymax = y2,
                 z = unname(z[i, ]), n = unname(m[i, ]), cat = colnames(m), col = rownames(m)[i], row.names = NULL)
    }))
    lim <- max(4, abs(rect$z))
    ggplot(rect) +
      geom_rect(aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = z), colour = "grey30") +
      geom_text(aes(x = (xmin + xmax) / 2, y = (ymin + ymax) / 2,
                    label = ifelse(ymax - ymin > 0.045 & xmax - xmin > 0.06, n, "")), size = 5.5) +
      scale_fill_gradient2(low = "#4575B4", mid = "white", high = "#D73027", limits = c(-lim, lim),
                           name = "Résidu de\nPearson", labels = function(v) fmt(v, 0)) +
      scale_x_continuous(breaks = (x1 + x2) / 2, labels = rownames(m), expand = c(0.01, 0.01)) +
      scale_y_continuous(breaks = 1 - (cumsum(colSums(m) / n) - colSums(m) / n / 2),
                         labels = colnames(m), expand = c(0.01, 0.01), name = ax$nf) +
      labs(x = ax$nx, title = "Mosaïque : effectifs et écarts à l'indépendance",
           subtitle = "Étiquettes de l'axe vertical placées selon le profil de l'ensemble") +
      theme_pedago() + theme(panel.grid = element_blank())
  })

  # ---- Théorie : le khi-deux -------------------------------------------------
  output$th_khi2 <- renderUI({
    t <- T(); ak <- AK(); d <- dec()
    withMathJax(div(class = "interpret-box",
      p("L'analyse d'un tableau de contingence compare les effectifs ", strong("observés"), " $O_{ij}$ aux effectifs ",
        strong("attendus"), " $E_{ij}$ si les deux variables étaient indépendantes. Les effectifs attendus sont le produit des totaux marginaux, ",
        "divisé par l'effectif total. Pour la case ", rownames(t)[1], " × ", colnames(t)[1], " :"),
      formule("E_{11} = \\frac{n_{1\\cdot}\\, n_{\\cdot 1}}{n} = \\frac{", entj(ak$rs[1]), " \\times ", entj(ak$cs[1]), "}{",
              entj(ak$n), "} = ", fmj(ak$E[1, 1], d)),
      p("Le ", strong("khi-deux de Pearson"), " résume en un nombre l'ensemble des écarts :"),
      formule("\\chi^2 = \\sum_{i=1}^{R} \\sum_{j=1}^{C} \\frac{(O_{ij} - E_{ij})^2}{E_{ij}} \\qquad dl = (R - 1)(C - 1)"),
      p("Le ", strong("rapport de vraisemblance"), " $G^2$ mesure le même écart d'une autre manière ; il est très utilisé pour les tableaux à plus de deux dimensions (modèles log-linéaires) :"),
      formule("G^2 = 2 \\sum_{i=1}^{R} \\sum_{j=1}^{C} O_{ij} \\ln\\!\\left(\\frac{O_{ij}}{E_{ij}}\\right)"),
      p("Sous l'indépendance, et quand les effectifs attendus ne sont pas trop petits, les deux statistiques suivent approximativement une ",
        "loi du khi-deux à $dl$ degrés de liberté. La valeur p est l'aire à droite de la valeur observée. Pour ce tableau, ",
        "$\\chi^2_{", ak$dl, "} = ", fmj(ak$chi2, d), "$ et $p ", if (ak$p < 10^-d) "" else "= ", fmpj(ak$p, d), "$.")
    ))
  })

  output$g_khi2 <- renderPlot({
    ak <- AK(); dl <- ak$dl
    crit <- qchisq(0.95, dl)
    xmax <- max(ak$chi2 * 1.08, qchisq(0.999, dl))
    x <- seq(0, xmax, length.out = 2000)
    y <- dchisq(x, dl)
    y[!is.finite(y)] <- NA
    ymax <- max(y[x > 0.05 * xmax | dl > 2], na.rm = TRUE)
    df <- data.frame(x = x, y = y)
    zone <- df[df$x >= ak$chi2, ]
    ggplot(df, aes(x, y)) +
      geom_area(data = zone, fill = pal$rouge, alpha = 0.35) +
      geom_line(linewidth = 1.1, colour = pal$bleu) +
      geom_vline(xintercept = crit, linetype = "dashed", colour = pal$gris, linewidth = 0.9) +
      geom_vline(xintercept = ak$chi2, colour = pal$rouge, linewidth = 1.2) +
      annotate("label", x = crit, y = ymax * 0.95, label = paste0("valeur critique (5 %)\n", fmt(crit, 2)), size = 5, hjust = -0.05) +
      annotate("label", x = ak$chi2, y = ymax * 0.6, label = paste0("χ² observé\n", fmt(ak$chi2, 2)),
               size = 5, colour = pal$rouge, hjust = if (ak$chi2 > 0.7 * xmax) 1.05 else -0.05) +
      coord_cartesian(xlim = c(0, xmax), ylim = c(0, ymax * 1.05)) +
      labs(x = "χ²", y = "Densité", title = paste0("Loi du khi-deux à ", dl, " degré", if (dl > 1) "s", " de liberté"),
           subtitle = paste0("Aire en rouge : valeur p ", peq(ak$p))) +
      theme_pedago()
  })

  output$th_khi2_fin <- renderUI({
    t <- T()
    if (!(nrow(t) == 2 && ncol(t) == 2)) return(NULL)
    withMathJax(div(class = "interpret-box",
      h3("Le cas du tableau 2 × 2"),
      p("La ", strong("correction de continuité de Yates"), " réduit chaque écart d'une demi-unité pour mieux approcher la loi discrète des effectifs par la loi continue du khi-deux :"),
      formule("\\chi^2_{\\text{Yates}} = \\frac{n\\left(\\lvert ad - bc \\rvert - \\frac{n}{2}\\right)^2}{(a + b)(c + d)(a + c)(b + d)}"),
      p("Elle donne un khi-deux plus petit, souvent trop prudent. Quand les effectifs attendus sont petits, on préfère le ",
        strong("test exact de Fisher", .noWS = "after"), ", qui calcule directement la probabilité de chaque tableau ayant les mêmes marges (onglet Analyse).")
    ))
  })

  # ---- Théorie : mesures d'association ---------------------------------------
  ligne_ind <- function(nom, val, lecture, d) tags$tr(tags$td(HTML(nom)), tags$td(class = "num", fmt(val, d)), tags$td(lecture))

  output$th_assoc <- renderUI({
    t <- T(); ind <- IN(); d <- dec(); A <- nomA(); B <- nomB()
    r <- nrow(t); k <- ncol(t); m <- ind$m; rp <- reperes_V(m)
    deux <- r == 2 && k == 2
    sec_khi <- tagList(
      h3("Mesures fondées sur le khi-deux"),
      p("Le khi-deux dit si la relation est nette, pas si elle est forte : à profils égaux, il double quand l'effectif double. ",
        "Les indices suivants le ramènent à une échelle de 0 à 1, indépendante de $n$."),
      formule("\\phi = \\sqrt{\\frac{\\chi^2}{n}} \\qquad V = \\sqrt{\\frac{\\chi^2}{n\\,(m - 1)}} \\quad (m = \\min(R, C)) \\qquad",
              "T = \\sqrt{\\frac{\\chi^2}{n\\sqrt{(R - 1)(C - 1)}}} \\qquad C = \\sqrt{\\frac{\\chi^2}{\\chi^2 + n}}"),
      tags$table(class = "itab",
        tags$thead(tags$tr(tags$th("Indice"), tags$th("Valeur"), tags$th("Lecture"))),
        tags$tbody(
          if (deux) ligne_ind("φ (avec son signe)", ind$phi_signe, "Corrélation de Pearson entre les deux variables codées 0/1 ; égale à V en valeur absolue.", d),
          ligne_ind("V de Cramér", ind$V, paste0("Association ", lecture_V(ind$V, m), " selon les repères de Cohen. Vaut 1 quand chaque catégorie de la variable qui en a le plus correspond à une seule catégorie de l'autre."), d),
          ligne_ind("T de Tschuprow", ind$T, if (r == k) "Égal à V dans un tableau carré." else "Inférieur à V dans un tableau rectangulaire : il ne peut atteindre 1 que si R = C.", d),
          ligne_ind("C de contingence", ind$C, paste0("Ne peut dépasser ", fmt(ind$Cmax, 3), " pour ce tableau ; C corrigé = C / Cmax = ", fmt(ind$C_corr, d), "."), d)
        )),
      p("Repères de Cohen (1988) pour V, avec $m = ", m, "$ : petit ", fmt(rp[1], 2), ", moyen ", fmt(rp[2], 2), ", grand ", fmt(rp[3], 2),
        ". Ces repères correspondent à $w = 0{,}1$, $0{,}3$ et $0{,}5$ ; ils sont indicatifs et se comparent aux études du domaine.")
    )
    sec_yule <- if (deux) tagList(
      h3("Tableau 2 × 2 : Q et Y de Yule"),
      formule("Q = \\frac{ad - bc}{ad + bc} = \\frac{RC - 1}{RC + 1} \\qquad Y = \\frac{\\sqrt{ad} - \\sqrt{bc}}{\\sqrt{ad} + \\sqrt{bc}}"),
      tags$table(class = "itab", tags$tbody(
        ligne_ind("Q de Yule", ind$Q, "Fonction du rapport de cotes ; vaut ±1 dès qu'une case est vide, même si la relation n'est pas parfaite.", d),
        ligne_ind("Y de Yule (coefficient de colligation)", ind$Y, "Moins extrême que Q ; souvent proche de φ.", d)))
    )
    sec_pre <- tagList(
      h3("Réduction proportionnelle de l'erreur"),
      p("Ces indices répondent à une question de prédiction : de combien diminue l'erreur quand on connaît l'autre variable ? ",
        "Ils sont asymétriques : prédire ", B, " à partir de ", A, " n'est pas prédire ", A, " à partir de ", B, "."),
      formule("\\lambda_{B \\mid A} = \\frac{\\sum_i \\max_j n_{ij} - \\max_j n_{\\cdot j}}{n - \\max_j n_{\\cdot j}} \\qquad",
              "\\tau_{B \\mid A} = \\frac{\\sum_i \\sum_j n_{ij}^2 / n_{i\\cdot} - \\sum_j n_{\\cdot j}^2 / n}{n - \\sum_j n_{\\cdot j}^2 / n}"),
      p("Le lambda de Goodman et Kruskal prédit la catégorie la plus fréquente (le mode) ; le tau de Goodman et Kruskal prédit au hasard selon les proportions. ",
        "Le coefficient d'incertitude $U$ de Theil mesure la part de l'entropie de la variable prédite qu'explique l'autre variable (information mutuelle, en bits)."),
      tags$table(class = "itab",
        tags$thead(tags$tr(tags$th("Indice"), tags$th("Valeur"), tags$th("Lecture"))),
        tags$tbody(
          ligne_ind(paste0("λ (", B, " prédite par ", A, ")"), ind$lambda_BA, "Proportion d'erreurs de prédiction évitées en connaissant A.", d),
          ligne_ind(paste0("λ (", A, " prédite par ", B, ")"), ind$lambda_AB, "Peut valoir 0 même si les variables sont liées : il suffit que le mode soit le même dans toutes les catégories.", d),
          ligne_ind("λ symétrique", ind$lambda_sym, "Moyenne pondérée des deux directions.", d),
          ligne_ind(paste0("τ de Goodman et Kruskal (", B, " | ", A, ")"), ind$tau_BA, "Réduction de l'erreur de prédiction proportionnelle.", d),
          ligne_ind(paste0("τ de Goodman et Kruskal (", A, " | ", B, ")"), ind$tau_AB, "", d),
          ligne_ind("Information mutuelle (bits)", ind$MI, paste0("Entropies : ", A, " ", fmt(ind$HA, d), " bits ; ", B, " ", fmt(ind$HB, d), " bits."), d),
          ligne_ind(paste0("U (", B, " | ", A, ")"), ind$U_BA, "Information mutuelle / entropie de B.", d),
          ligne_ind(paste0("U (", A, " | ", B, ")"), ind$U_AB, "Information mutuelle / entropie de A.", d),
          ligne_ind("Information mutuelle normalisée", ind$MI_norm, "Information mutuelle / √(H(A) H(B)), entre 0 et 1.", d)
        ))
    )
    sec_ord <- if (ordAB()) {
      io <- indices_ord(t)
      div(id = "sec_ord",
        h3("Deux variables ordinales"),
        p("Ces indices tiennent compte de l'ordre des catégories. Ils comparent toutes les paires d'observations : une paire est ",
          strong("concordante"), " ($P$) si l'observation la plus élevée sur A l'est aussi sur B, ", strong("discordante"), " ($Q$) dans le cas contraire. ",
          "Les paires à égalité sur A ($T_A$) ou sur B ($T_B$) ne sont ni l'une ni l'autre. Ici, $P = ", entj(io$P), "$, $Q = ", entj(io$Q),
          "$, $N_0 = n(n-1)/2 = ", entj(io$N0), "$, $T_A = ", entj(io$TA), "$ et $T_B = ", entj(io$TB), "$."),
        formule("\\gamma = \\frac{P - Q}{P + Q} \\qquad \\tau_b = \\frac{P - Q}{\\sqrt{(N_0 - T_A)(N_0 - T_B)}} \\qquad",
                "\\tau_c = \\frac{2m\\,(P - Q)}{n^2 (m - 1)}"),
        formule("d_{B \\mid A} = \\frac{P - Q}{N_0 - T_A} \\qquad d_{A \\mid B} = \\frac{P - Q}{N_0 - T_B}"),
        tags$table(class = "itab",
          tags$thead(tags$tr(tags$th("Indice"), tags$th("Valeur"), tags$th("Lecture"))),
          tags$tbody(
            ligne_ind("γ de Goodman et Kruskal", io$gamma, "Ignore les égalités : le plus élevé en valeur absolue.", d),
            ligne_ind("τ-b de Kendall", io$tau_b, if (r == k) "Indice de référence pour un tableau carré ; peut atteindre ±1." else "Ne peut atteindre ±1 dans un tableau rectangulaire : préférer τ-c.", d),
            ligne_ind("τ-c de Stuart", io$tau_c, "Adapté aux tableaux rectangulaires.", d),
            ligne_ind(paste0("d de Somers (", B, " dépendante)"), io$d_BA, "Version asymétrique : les égalités sur la variable explicative sont exclues.", d),
            ligne_ind(paste0("d de Somers (", A, " dépendante)"), io$d_AB, "", d)
          )),
        p(strong("Test de tendance linéaire."), " Avec les scores 1, 2, 3... pour les catégories, la corrélation de Pearson entre les scores vaut $r = ",
          fmj(io$r_scores, d), "$ ; la statistique $M^2 = (n - 1) r^2 = ", fmj(io$M2, d), "$ suit une loi du khi-deux à 1 degré de liberté sous l'indépendance ",
          "($p ", if (io$p_M2 < 10^-d) "" else "= ", fmpj(io$p_M2, d), "$). Ce test, qui concentre l'information sur une tendance, est plus puissant que le khi-deux ",
          "quand la relation est monotone.")
      )
    }
    sec_nomord <- if (nomOrd()) {
      ordvar <- if (input$type_B == "Ordinale") "B" else "A"
      kw <- kruskal_tab(t, ordvar)
      nO <- if (ordvar == "B") B else A; nN <- if (ordvar == "B") A else B
      div(id = "sec_nomord",
        h3("Une variable nominale et une variable ordinale"),
        p("Les indices ordinaux (gamma, tau) supposent que les deux variables sont ordonnées : un changement de l'ordre des catégories nominales en changerait le signe et la valeur. ",
          "On compare plutôt la position de chaque groupe de ", nN, " sur l'échelle ordinale de ", nO, ", à l'aide des ", strong("rangs moyens"),
          " (test de Kruskal-Wallis, avec correction pour les nombreuses égalités)."),
        tags$table(class = "itab",
          tags$thead(tags$tr(tags$th(paste("Groupe de", nN)), tags$th("Rang moyen"))),
          tags$tbody(lapply(seq_along(kw$groupes), function(g)
            tags$tr(tags$td(kw$groupes[g]), tags$td(class = "num", fmt(kw$Rbar[g], 1)))))),
        formule("H = \\frac{1}{1 - \\frac{\\sum (t^3 - t)}{n^3 - n}}\\left[\\frac{12}{n(n+1)} \\sum_g \\frac{R_g^2}{n_g} - 3(n+1)\\right] = ",
                fmj(kw$H, d), " \\qquad dl = ", kw$dl, " \\qquad p ", if (kw$p < 10^-d) "" else "= ", fmpj(kw$p, d)),
        p("Taille d'effet : $\\varepsilon^2 = H/(n - 1) = ", fmj(kw$eps2, d), "$, la part de la variabilité des rangs liée aux groupes. ",
          "Le V de Cramér reste disponible, mais il ignore l'ordre des catégories de ", nO, ".")
      )
    }
    withMathJax(div(class = "interpret-box",
      p("Variable A (lignes) : ", strong(A), " (", tolower(input$type_A), ") ; variable B (colonnes) : ", strong(B), " (", tolower(input$type_B), ")."),
      sec_khi, sec_yule, sec_pre, sec_ord, sec_nomord
    ))
  })

  # ---- Analyse : khi-deux ----------------------------------------------------
  MC <- reactive({
    ak <- AK()
    if (conditions_khi2(ak$E)$ok) return(NULL)
    p_monte_carlo(T(), 9999, input$graine)
  })

  output$an_khi2 <- renderUI({
    t <- T(); ak <- AK(); d <- dec(); co <- conditions_khi2(ak$E); ind <- IN()
    ncell <- length(t)
    alerte <- if (co$min_E < 1) {
      dv(class = "alert alert-danger", paste0("Au moins un effectif attendu est inférieur à 1 (minimum : ", fmt(co$min_E, 2),
          "). L'approximation par la loi du khi-deux n'est pas fiable : utilisez la valeur p Monte Carlo ou le test exact, ou regroupez des catégories."))
    } else if (co$prop > 0.20) {
      dv(class = "alert alert-warning", paste0(co$n_petits, " case", if (co$n_petits > 1) "s sur " else " sur ", co$n_cases,
          " (", fmt(100 * co$prop, 0), " %) ont un effectif attendu inférieur à 5. L'approximation du khi-deux peut être imprécise."))
    } else {
      dv(class = "alert alert-success", "Conditions usuelles respectées : aucun effectif attendu inférieur à 1 et au plus 20 % inférieurs à 5.")
    }
    mc <- MC()
    bloc_mc <- if (!is.null(mc)) dv(class = "notice-box",
      strong("Valeur p Monte Carlo. "), "On a tiré ", ent(mc$B), " tableaux aléatoires ayant les mêmes totaux de lignes et de colonnes (indépendance) ; ",
      "la proportion de khi-deux au moins égaux à celui de l'échantillon donne $p = ", fmpj(mc$p, d), "$ (graine ", input$graine,
      "). C'est cette valeur qu'il faut retenir ici.")
    terme1 <- sprintf("\\frac{(%s - %s)^2}{%s}", as.vector(t), fmj(as.vector(ak$E), 2), fmj(as.vector(ak$E), 2))
    developpe <- if (ncell <= 4) paste0(" = ", paste(terme1, collapse = " + ")) else paste0(" = ", terme1[1], " + \\cdots")
    terme2 <- ifelse(as.vector(t) > 0, sprintf("%s \\ln\\frac{%s}{%s}", as.vector(t), as.vector(t), fmj(as.vector(ak$E), 2)), "0")
    developpe2 <- if (ncell <= 4) paste0(" = 2\\left[", paste(terme2, collapse = " + "), "\\right]") else paste0(" = 2\\left[", terme2[1], " + \\cdots\\right]")
    decision <- function(p) if (p <= seuil) "on rejette l'hypothèse d'indépendance au seuil de 5 %" else "on ne peut pas rejeter l'hypothèse d'indépendance au seuil de 5 %"
    p_retenue <- if (!is.null(mc)) mc$p else ak$p
    top <- order(ak$contrib, decreasing = TRUE)[1:min(2, ncell)]
    idx <- arrayInd(top, dim(t))
    cases <- paste0(rownames(t)[idx[, 1]], " × ", colnames(t)[idx[, 2]], " (", pct(ak$contrib[top] / ak$chi2, 0), " du χ², ",
                    ifelse(ak$res_pearson[top] > 0, "plus", "moins"), " qu'attendu)")
    withMathJax(div(class = "interpret-box",
      h3("Hypothèses"),
      p("$H_0$ : les deux variables sont indépendantes dans la population (les profils sont identiques)."),
      p("$H_1$ : les deux variables sont associées (au moins un profil diffère)."),
      h3("Conditions d'application"), alerte, bloc_mc,
      h3("Khi-deux de Pearson"),
      formule("\\chi^2", developpe, " = ", fmj(ak$chi2, d)),
      formule("dl = (", ak$r, " - 1)(", ak$k, " - 1) = ", ak$dl, " \\qquad p ", if (ak$p < 10^-d) "" else "= ", fmpj(ak$p, d)),
      if (ncell > 4) p("Le premier terme correspond à la case ", rownames(t)[1], " × ", colnames(t)[1], " ; les ", ncell, " termes figurent dans le tableau des contributions ci-dessous."),
      h4(class = "titre-tab", "Contributions des cases au khi-deux, (O − E)²/E"),
      tableau_html(t, "contrib", ak, nomA(), nomB(), d),
      p("Les cases qui pèsent le plus : ", paste(cases, collapse = " ; "), "."),
      h3("Rapport de vraisemblance G²"),
      formule("G^2", developpe2, " = ", fmj(ak$G2, d), " \\qquad dl = ", ak$dl, " \\qquad p ", if (ak$p_G2 < 10^-d) "" else "= ", fmpj(ak$p_G2, d)),
      p("Quand les effectifs sont suffisants, $G^2$ et $\\chi^2$ sont proches ; un écart important signale de petits effectifs."),
      if (!is.null(ak$yates)) tagList(
        h3("Correction de Yates (tableau 2 × 2)"),
        formule("\\chi^2_{\\text{Yates}} = \\frac{", entj(ak$n), "\\left(\\lvert ", t[1, 1], " \\times ", t[2, 2], " - ", t[1, 2], " \\times ", t[2, 1],
                " \\rvert - \\frac{", entj(ak$n), "}{2}\\right)^2}{", ak$rs[1], " \\times ", ak$rs[2], " \\times ", ak$cs[1], " \\times ", ak$cs[2], "} = ",
                fmj(ak$yates, d), " \\qquad p ", if (ak$p_yates < 10^-d) "" else "= ", fmpj(ak$p_yates, d)),
        if (ak$yates_plafond) p("Ici $\\lvert ad - bc \\rvert < n/2$ : la correction est plafonnée et le khi-deux corrigé vaut 0.")),
      h3("Conclusion"),
      p("Avec $p ", if (p_retenue < 10^-d) "" else "= ", fmpj(p_retenue, d), "$", if (!is.null(mc)) " (Monte Carlo)", ", ", decision(p_retenue), ". ",
        "L'intensité de la relation est une autre question : le V de Cramér vaut ", strong(fmt(ind$V, d), .noWS = "after"), ", une association ",
        lecture_V(ind$V, ind$m), " selon les repères de Cohen. Avec un grand échantillon, une association faible peut être très significative ; ",
        "avec un petit échantillon, une association forte peut ne pas l'être.")
    ))
  })

  # ---- Analyse : Fisher ------------------------------------------------------
  output$an_fisher <- renderUI({
    t <- T(); ak <- AK(); d <- dec()
    if (nrow(t) == 2 && ncol(t) == 2) {
      f <- fisher_2x2(t)
      a <- t[1, 1]; b <- t[1, 2]; c <- t[2, 1]; dd <- t[2, 2]; n <- sum(t)
      withMathJax(div(class = "interpret-box",
        p("Le test exact de Fisher ne fait appel à aucune approximation. Il considère les totaux de lignes et de colonnes comme fixés : ",
          "une fois la case $a$ connue, les trois autres en découlent. Sous l'indépendance, $a$ suit une loi ", strong("hypergéométrique"), " :"),
        formule("P(a) = \\frac{\\binom{a + b}{a}\\binom{c + d}{c}}{\\binom{n}{a + c}} = \\frac{(a + b)!\\,(c + d)!\\,(a + c)!\\,(b + d)!}{a!\\,b!\\,c!\\,d!\\,n!}"),
        p("Pour le tableau observé ($a = ", a, "$, $b = ", b, "$, $c = ", c, "$, $d = ", dd, "$) :"),
        formule("P(", a, ") = \\frac{\\binom{", a + b, "}{", a, "}\\binom{", c + dd, "}{", c, "}}{\\binom{", n, "}{", a + c, "}} = ", fmj(f$p_obs, max(d, 4))),
        p("Les valeurs possibles de $a$ vont de ", min(f$vals), " à ", max(f$vals), ". La ", strong("valeur p bilatérale"),
          " additionne les probabilités de tous les tableaux aussi probables ou moins probables que le tableau observé (barres rouges et orangées ci-dessous).")
      ))
    } else {
      fr <- fisher_rc(t, input$graine)
      withMathJax(div(class = "interpret-box",
        p("Pour un tableau plus grand que 2 × 2, le test exact de ", strong("Fisher-Freeman-Halton"), " généralise le test de Fisher : ",
          "il additionne les probabilités, sous l'indépendance et avec les mêmes marges, de tous les tableaux aussi probables ou moins probables que le tableau observé."),
        div(class = "metric-grid",
          carte(if (fr$exact) "Valeur p exacte" else "Valeur p simulée", fmp(fr$p, d), cible = TRUE,
                note = if (fr$exact) "Calcul exact sur tous les tableaux possibles." else paste0("Le calcul exact est trop lourd : estimation sur ", ent(fr$B), " tableaux simulés.")),
          carte("Valeur p du khi-deux (approximation)", fmp(ak$p, d))),
        p(if (abs(fr$p - ak$p) > 0.02) "Les deux valeurs p diffèrent sensiblement : avec de petits effectifs, c'est la valeur exacte qu'il faut retenir."
          else "Les deux valeurs p sont proches : l'approximation du khi-deux est satisfaisante pour ce tableau.")
      ))
    }
  })

  output$g_fisher <- renderPlot({
    t <- T()
    req(nrow(t) == 2 && ncol(t) == 2)
    f <- fisher_2x2(t)
    df <- data.frame(a = f$vals, p = f$prob, groupe = ifelse(f$extreme, "aussi ou moins probable", "plus probable"))
    df$groupe[df$a == f$a] <- "tableau observé"
    if (nrow(df) > 60) df <- df[df$p > max(df$p) * 1e-4 | df$a == f$a, ]
    ggplot(df, aes(a, p, fill = groupe)) +
      geom_col(width = 0.8) +
      scale_fill_manual(values = c("aussi ou moins probable" = "#F4A582", "plus probable" = pal$clair, "tableau observé" = pal$rouge), name = NULL) +
      labs(x = "Valeur de a (case en haut à gauche)", y = "Probabilité sous l'indépendance",
           title = "Loi hypergéométrique de a, marges fixées",
           subtitle = paste0("Valeur p bilatérale (somme des barres rouges et orangées) ", peq(f$p))) +
      theme_pedago() + theme(legend.position = "top")
  })

  output$an_fisher_fin <- renderUI({
    t <- T(); ak <- AK(); d <- dec()
    if (!(nrow(t) == 2 && ncol(t) == 2)) return(NULL)
    f <- fisher_2x2(t)
    withMathJax(div(class = "interpret-box",
      div(class = "metric-grid",
        carte("Fisher, bilatéral", fmp(f$p, d), cible = TRUE),
        carte(paste0("Fisher, unilatéral (a petit)"), fmp(f$p_gauche, d), note = "P(a ≤ valeur observée)"),
        carte(paste0("Fisher, unilatéral (a grand)"), fmp(f$p_droite, d), note = "P(a ≥ valeur observée)"),
        carte("Khi-deux sans correction", fmp(ak$p, d)),
        carte("Khi-deux de Yates", fmp(ak$p_yates, d))),
      p(if (f$p <= seuil) "Au seuil de 5 %, les données apportent des éléments contre l'hypothèse d'indépendance."
        else "Au seuil de 5 %, les données ne permettent pas de rejeter l'hypothèse d'indépendance.",
        " Le khi-deux sans correction donne souvent une valeur p plus petite que celle du test exact, et la correction de Yates une valeur plus grande.")
    ))
  })

  # ---- Analyse : 2 × 2 -------------------------------------------------------
  output$an_2x2 <- renderUI({
    t <- T(); d <- dec()
    if (!(nrow(t) == 2 && ncol(t) == 2))
      return(dv(class = "alert alert-info", "Cet onglet concerne les tableaux 2 × 2 (deux lignes et deux colonnes)."))
    m <- mesures_2x2(t)
    A1 <- rownames(t)[1]; A2 <- rownames(t)[2]; B1 <- colnames(t)[1]; B2 <- colnames(t)[2]
    a <- m$u[1, 1]; b <- m$u[1, 2]; c <- m$u[2, 1]; dd <- m$u[2, 2]
    fx <- function(v) if (m$corrige) fmj(v, 1) else entj(v)
    fois <- function(x, plus, moins) if (x >= 1) paste0(fmt(x, 2), " fois ", plus) else paste0(fmt(1 / x, 2), " fois ", moins)
    withMathJax(div(class = "interpret-box",
      if (m$corrige) dv(class = "alert alert-warning",
        "Une case est vide : le rapport de cotes et le risque relatif ne sont pas définis. Les calculs ci-dessous ajoutent 0,5 à chaque case ",
        "(correction de Haldane-Anscombe) ; ils sont à lire avec prudence."),
      p("On s'intéresse à la catégorie ", strong(B1), " de ", nomB(), " et on compare les deux catégories de ", nomA(), "."),
      h3("Proportions conditionnelles"),
      formule("p_1 = P(", tex(B1), " \\mid ", tex(A1), ") = \\frac{a}{a + b} = \\frac{", fx(a), "}{", fx(a + b), "} = ", fmj(m$p1, d)),
      formule("p_2 = P(", tex(B1), " \\mid ", tex(A2), ") = \\frac{c}{c + d} = \\frac{", fx(c), "}{", fx(c + dd), "} = ", fmj(m$p2, d)),
      p("Différence des proportions : $p_1 - p_2 = ", fmj(m$diff, d), "$, intervalle de confiance à 95 % : [",
        fmt(m$diff - m$z * m$se_diff, d), " ; ", fmt(m$diff + m$z * m$se_diff, d), "]",
        if (abs(m$diff) + m$z * m$se_diff > 1) " ; une borne sort de l'intervalle [−1 ; 1] : l'approximation normale est grossière avec si peu d'observations" else "", "."),
      h3("Risque relatif"),
      formule("RR = \\frac{p_1}{p_2} = \\frac{", fmj(m$p1, d), "}{", fmj(m$p2, d), "} = ", fmj(m$RR, d), " \\qquad IC_{95\\%} = [", fmj(m$RR_ic[1], d), " \\,;\\, ", fmj(m$RR_ic[2], d), "]"),
      p("La proportion de ", B1, " est ", fois(m$RR, "plus élevée", "plus faible"), " chez ", A1, " que chez ", A2, ". ",
        "L'intervalle est calculé sur l'échelle logarithmique, avec $s_{\\ln RR} = \\sqrt{\\frac{b}{a(a+b)} + \\frac{d}{c(c+d)}} = ", fmj(m$se_lRR, d), "$. ",
        "Attention : le risque relatif dépend de la catégorie choisie ; celui de ", B2, " n'est pas l'inverse de celui de ", B1, "."),
      h3("Cotes et rapport de cotes"),
      p("La ", strong("cote"), " de ", B1, " est le rapport entre les effectifs de ", B1, " et de ", B2, " dans une catégorie de ", nomA(), "."),
      formule("\\text{cote}_1 = \\frac{a}{b} = \\frac{", fx(a), "}{", fx(b), "} = ", fmj(m$cote1, d), " \\qquad \\text{cote}_2 = \\frac{c}{d} = \\frac{", fx(c), "}{", fx(dd), "} = ", fmj(m$cote2, d)),
      formule("RC = \\frac{\\text{cote}_1}{\\text{cote}_2} = \\frac{ad}{bc} = \\frac{", fx(a), " \\times ", fx(dd), "}{", fx(b), " \\times ", fx(c), "} = ", fmj(m$OR, d)),
      p("La cote de ", B1, " est ", fois(m$OR, "plus élevée", "plus faible"), " chez ", A1, " que chez ", A2, ". Contrairement au risque relatif, le rapport de cotes ",
        "est symétrique : il est le même si on échange le rôle des lignes et des colonnes, et celui de ", B2, " est l'inverse de celui de ", B1, "."),
      h3("Intervalle de confiance du rapport de cotes"),
      p("La loi d'échantillonnage du rapport de cotes est très asymétrique ; celle de son logarithme est approximativement normale, ",
        "centrée sur le logarithme du rapport de cotes de la population, avec l'erreur type de Woolf :"),
      formule("s_{\\ln RC} = \\sqrt{\\frac{1}{a} + \\frac{1}{b} + \\frac{1}{c} + \\frac{1}{d}} = ", fmj(m$se_lOR, d)),
      formule("\\ln RC \\pm 1{,}96\\, s_{\\ln RC} = ", fmj(m$lOR, d), " \\pm 1{,}96 \\times ", fmj(m$se_lOR, d), " \\;\\Rightarrow\\; [", fmj(m$lOR_ic[1], d), " \\,;\\, ", fmj(m$lOR_ic[2], d), "]"),
      formule("IC_{95\\%}(RC) = [e^{", fmj(m$lOR_ic[1], d), "} \\,;\\, e^{", fmj(m$lOR_ic[2], d), "}] = [", fmj(m$OR_ic[1], d), " \\,;\\, ", fmj(m$OR_ic[2], d), "]"),
      p(if (m$OR_ic[1] > 1 || m$OR_ic[2] < 1) "L'intervalle ne contient pas 1 : l'indépendance (RC = 1) n'est pas plausible au seuil de 5 %."
        else "L'intervalle contient 1 : l'indépendance (RC = 1) reste plausible au seuil de 5 %."),
      dv(class = "notice-box",
        strong("Estimation exacte. "), "Le test de Fisher fournit aussi une estimation du rapport de cotes (maximum de vraisemblance conditionnel) : ",
        fmt(m$OR_cond, d), ", avec un intervalle exact [", fmt(m$OR_cond_ic[1], d), " ; ", fmt(m$OR_cond_ic[2], d),
        "]. Avec de petits effectifs, c'est cet intervalle qu'on préfère.")
    ))
  })

  # ---- Analyse : facteur de Bayes ---------------------------------------------
  output$an_bayes <- renderUI({
    t <- T(); d <- dec()
    bf <- facteur_bayes(t, input$plan_bf)
    validate(need(!is.null(bf), "Le facteur de Bayes n'a pas pu être calculé pour ce tableau."))
    desc_plan <- switch(input$plan_bf,
      jointMulti = "Seul l'effectif total est fixé d'avance : on interroge n personnes et on classe chacune selon les deux variables (enquête).",
      lignes = paste0("Les totaux des lignes sont fixés d'avance : on a choisi le nombre de personnes de chaque catégorie de ", nomA(), " (plan expérimental ou stratifié)."),
      colonnes = paste0("Les totaux des colonnes sont fixés d'avance : on a choisi le nombre de personnes de chaque catégorie de ", nomB(), " (par exemple, une étude cas-témoins)."),
      poisson = "Aucun total n'est fixé : on compte les observations pendant une période donnée.")
    withMathJax(div(class = "interpret-box",
      p("Le facteur de Bayes compare la vraisemblance des données sous deux hypothèses : $H_1$ (association) et $H_0$ (indépendance). ",
        "$BF_{10} = 3$ signifie que les données sont trois fois plus probables sous $H_1$ que sous $H_0$. Contrairement à la valeur p, ",
        "il peut aussi apporter des éléments ", em("en faveur"), " de l'indépendance."),
      div(class = "metric-grid",
        carte("BF₁₀ (association contre indépendance)", fsci(bf$bf, d), cible = TRUE),
        carte("BF₀₁ = 1 / BF₁₀", fsci(1 / bf$bf, d)),
        carte("log BF₁₀", fmt(bf$logbf, 2))),
      p("Les données apportent ", strong(lecture_bf(bf$bf)), " (échelle de Jeffreys adaptée par Lee et Wagenmakers : 1 à 3 anecdotique, 3 à 10 modérée, ",
        "10 à 30 forte, 30 à 100 très forte, plus de 100 extrême)."),
      h3("Le plan d'échantillonnage"),
      p(desc_plan, " Le facteur de Bayes dépend de ce plan, parce que ce qui est fixé d'avance n'apporte pas d'information sur l'association. ",
        "Le calcul utilise les lois a priori de Dirichlet de Gunel et Dickey (1974), avec un paramètre de concentration de 1 (package BayesFactor)."),
      p("La valeur p et le facteur de Bayes répondent à des questions différentes : la première dit à quel point les données seraient surprenantes sous l'indépendance, ",
        "le second compare deux hypothèses. Avec de très grands échantillons, une association minime peut donner une valeur p minuscule, alors que le facteur de Bayes reste plus mesuré.")
    ))
  })

  # ---- Simulation ------------------------------------------------------------
  sim <- reactiveVal(NULL)
  observeEvent(input$lancer, {
    t <- T()
    B <- suppressWarnings(as.integer(input$B_sim))
    if (is.na(B)) B <- 10000
    B <- max(1000, min(50000, B))
    v <- withProgress(message = "Simulation en cours...",
                      simuler_stat(t, input$stat_sim, B, input$mode_sim, input$graine))
    if (length(v) < 2) {
      showNotification("La statistique choisie ne peut pas être calculée sur les tableaux simulés.", type = "error")
      sim(NULL); return()
    }
    sim(list(v = v, B = B, stat = input$stat_sim, mode = input$mode_sim, tab = t, graine = input$graine,
             obs = stat_tab(t, input$stat_sim)))
  })
  sim_valide <- reactive({
    s <- sim()
    if (is.null(s)) return(NULL)
    t <- T()
    if (!identical(dim(s$tab), dim(t)) || any(s$tab != t) || s$stat != input$stat_sim || s$mode != input$mode_sim) return(NULL)
    s
  })
  signe <- function(stat) stat %in% c("phi", "Q", "gamma", "tau_b")

  output$g_sim <- renderPlot({
    s <- sim_valide()
    validate(need(!is.null(s), "Choisissez le type de simulation et la statistique, puis cliquez sur « Lancer la simulation »."))
    lab <- names(choix_stat(nrow(s$tab), ncol(s$tab), TRUE))[match(s$stat, choix_stat(nrow(s$tab), ncol(s$tab), TRUE))]
    v <- s$v; df <- data.frame(v = v)
    nb <- max(20, min(80, nclass.FD(v)))
    g <- ggplot(df, aes(v)) + theme_pedago()
    if (s$mode == "H0") {
      ext <- if (signe(s$stat)) abs(v) >= abs(s$obs) - 1e-9 else v >= s$obs - 1e-9
      g <- g + geom_histogram(aes(y = after_stat(density)), bins = nb, fill = pal$clair, colour = "white") +
        geom_vline(xintercept = s$obs, colour = pal$rouge, linewidth = 1.3)
      if (signe(s$stat)) g <- g + geom_vline(xintercept = -s$obs, colour = pal$rouge, linewidth = 1, linetype = "dashed")
      if (s$stat %in% c("chi2", "G2")) {
        dl <- (nrow(s$tab) - 1) * (ncol(s$tab) - 1)
        xs <- seq(max(0.01, min(v)), max(v, s$obs), length.out = 500)
        g <- g + geom_line(data = data.frame(v = xs, y = dchisq(xs, dl)), aes(v, y), colour = pal$bleu, linewidth = 1.2)
      }
      p_emp <- (1 + sum(ext)) / (length(v) + 1)
      g + labs(x = lab, y = "Densité", title = paste0("Distribution sous l'indépendance : ", lab),
               subtitle = paste0(ent(length(v)), " tableaux aux mêmes marges ; trait rouge : valeur observée (", fmt(s$obs, 3),
                                 ")\nProportion au moins aussi extrême : p ", peq(p_emp)))
    } else {
      ic <- quantile(v, c(0.025, 0.975))
      g + geom_histogram(aes(y = after_stat(density)), bins = nb, fill = "#9ECAE1", colour = "white") +
        geom_vline(xintercept = ic, colour = pal$violet, linewidth = 1.1, linetype = "dashed") +
        geom_vline(xintercept = s$obs, colour = pal$rouge, linewidth = 1.3) +
        labs(x = lab, y = "Densité", title = paste0("Variabilité d'un échantillon à l'autre : ", lab),
             subtitle = paste0(ent(length(v)), " rééchantillons ; rouge : valeur observée\nPointillés : intervalle percentile à 95 % [",
                               fmt(ic[1], 3), " ; ", fmt(ic[2], 3), "]"))
    }
  })

  output$txt_sim <- renderUI({
    s <- sim_valide()
    if (is.null(s)) return(NULL)
    d <- dec(); v <- s$v
    lab <- names(choix_stat(nrow(s$tab), ncol(s$tab), TRUE))[match(s$stat, choix_stat(nrow(s$tab), ncol(s$tab), TRUE))]
    dl <- (nrow(s$tab) - 1) * (ncol(s$tab) - 1)
    exclus <- s$B - length(v)
    note_exclus <- if (exclus > 0) p(em(paste0(exclus, " tableau(x) simulé(s) pour lesquels la statistique n'est pas définie ont été écartés.")))
    if (s$mode == "H0") {
      ext <- if (signe(s$stat)) abs(v) >= abs(s$obs) - 1e-9 else v >= s$obs - 1e-9
      p_emp <- (1 + sum(ext)) / (length(v) + 1)
      withMathJax(div(class = "interpret-box",
        h3("Lecture"),
        p("Chaque tableau simulé a les mêmes totaux de lignes et de colonnes que le tableau observé, mais ses effectifs sont répartis au hasard : ",
          "les deux variables y sont indépendantes. L'histogramme montre donc les valeurs de ", lab, " que le seul hasard produit (graine ", s$graine, ")."),
        p("Moyenne des valeurs simulées : ", strong(fmt(mean(v), d)), " ; écart type : ", strong(fmt(sd(v), d), .noWS = "after"), "."),
        if (s$stat == "chi2") p("Sous l'indépendance, la moyenne du khi-deux vaut à peu près ses degrés de liberté (", dl, "). ",
                                "La courbe bleue est la loi du khi-deux à ", dl, " dl : si l'histogramme s'en écarte, l'approximation asymptotique est imprécise, ",
                                "ce qui arrive avec de petits effectifs attendus."),
        if (s$stat == "G2") p("La courbe bleue est la loi du khi-deux à ", dl, " dl. Avec de petits effectifs, $G^2$ s'en écarte souvent davantage que le khi-deux de Pearson."),
        p("La proportion de tableaux simulés dont la statistique est ", if (signe(s$stat)) "au moins aussi éloignée de 0 (dans un sens ou dans l'autre)" else "au moins aussi grande",
          " que la valeur observée (", fmt(s$obs, d), ") est une ", strong("valeur p de permutation"), " : ", strong(fmp(p_emp, d), .noWS = "after"), ". ",
          if (p_emp <= seuil) "Le tableau observé est peu compatible avec l'indépendance." else "Le tableau observé est compatible avec l'indépendance."),
        note_exclus))
    } else {
      ic <- quantile(v, c(0.025, 0.975))
      withMathJax(div(class = "interpret-box",
        h3("Lecture"),
        p("Chaque rééchantillon tire ", ent(sum(s$tab)), " observations avec remise dans le tableau observé : les marges varient, et la relation observée est ",
          "conservée en moyenne. L'histogramme montre comment ", lab, " varierait d'un échantillon à l'autre (graine ", s$graine, ")."),
        p("Moyenne : ", strong(fmt(mean(v), d)), " ; écart type (erreur type bootstrap) : ", strong(fmt(sd(v), d)),
          " ; intervalle percentile à 95 % : [", fmt(ic[1], d), " ; ", fmt(ic[2], d), "]."),
        if (s$stat == "chi2") p("La moyenne des khi-deux rééchantillonnés dépasse le khi-deux observé (", fmt(s$obs, d), ") d'environ ",
                                "le nombre de degrés de liberté (", dl, ") : chaque rééchantillon ajoute sa propre fluctuation à l'écart observé. ",
                                "Le khi-deux dépend de n ; pour décrire l'intensité, mieux vaut rééchantillonner le V de Cramér."),
        if (s$stat %in% c("V", "lambda", "MI")) p("Cet indice ne peut pas être négatif : quand l'association est faible, sa distribution est tassée contre 0 et sa moyenne surestime ",
                                                  "l'association réelle. L'intervalle percentile doit alors être lu avec prudence."),
        p("Un intervalle qui exclut nettement la valeur de l'indépendance ",
          if (s$stat %in% c("phi", "Q", "gamma", "tau_b")) "(0) " else "",
          "indique une association stable d'un échantillon à l'autre. Pour un test d'indépendance, utilisez plutôt la simulation sous l'indépendance."),
        note_exclus))
    }
  })
}

shinyApp(ui = ui, server = server)
