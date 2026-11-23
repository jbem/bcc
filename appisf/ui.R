ui <- page_sidebar(
  title = "Solidité financière des banques",
  theme = bs_theme(version = 5),
 
  sidebar = sidebar(
    width = 320,
    dateRangeInput("periode", "Période", start = '2016-01-01', end = '2019-01-01', 
                  min = '2016-01-01', max = '2019-01-01', language = "fr",format = "yyyy-mm"),
    selectInput("freq","Fréquqnce d'analyse",choices=c("Mensuelle"="periode","Annuelle"="annee"),selected="periode"),
    radioButtons("niveau", "Niveau d'analyse",
                 choices = c("Banque" = "banque", "Pays" = "pays",
                             "Catégorie" = "categorie",
                             "Zone CEMAC" = "zone"),
                 selected = "pays"),
    selectInput("pays", "Pays (vide = tous)", choices = PAYS, multiple = TRUE),
    selectInput("categorie", "Catégorie (vide = toutes)",choices = CATEGORIES, multiple = TRUE),
    selectizeInput("banques", "Banques (vide = toutes)",choices = BANQUES, multiple = TRUE)
  ),
 
  navset_card_tab(
    # ---------------------------------------------------------------- Onglet 1
    nav_panel(
      "Indicateurs",
      layout_columns(
        fill = FALSE,
        col_widths = c(12, 12),
        card(fill = FALSE,
          card_header("Tableau des indicateurs"),
          uiOutput("choix_date_tab"),
          DTOutput("tableau"),hr(),
          downloadButton("telecharger", "Télécharger (CSV)")
        ),
        card(fill = FALSE,
          card_header("Graphique"),
          layout_columns(
            col_widths = c(6, 6),
            selectInput("indic", "Indicateur", choices = tabisf$nom),
            radioButtons("type_graph", "Type de graphique",
                         choices = c("Évolution" = "evol",
                                     "Comparaison à la date du tableau" = "comp"),
                         inline = TRUE)
          ),
          plotOutput("graphique", height = "420px")
        )
      )
    ),
 
    # ---------------------------------------------------------------- Onglet 2
    nav_panel(fillable=FALSE,
      "Analyse multivariée",
      layout_columns(fill=FALSE,
        col_widths = c(3, 3, 6),
        radioButtons("methode", "Méthode",
             choices = c("ACP (une date)" = "acp",
                         "ATP (plusieurs années)" = "atp",
                         "STATIS (plusieurs années)" = "statis")),
        selectInput("niveau_mv", "Individus",
                    choices = c("Banques" = "banque", "Pays" = "pays",
                                "Catégories" = "categorie"),
                    selected = "banque"),
        checkboxGroupInput("ind_mv", "Indicateurs inclus",choices = tabisf$nom,selected = tabisf$nom)
      ),
      conditionalPanel(fill=FALSE,
        "input.methode == 'acp'",
        uiOutput("choix_date_acp"),
        layout_columns(
          col_widths = c(6, 6),
          card(card_header("Individus (axes 1-2)"), plotOutput("acp_ind")),
          card(card_header("Cercle des corrélations"), plotOutput("acp_var")),
          card(fill=FALSE,card_header("Valeurs propres (éboulis)"), plotOutput("acp_eig",fill=FALSE))
        )
      ),
      conditionalPanel(fill=FALSE,
        "input.methode == 'atp'",
        layout_columns(
          fill = FALSE, col_widths = c(6, 6),
          card(fill = FALSE, card_header("Compromis : individus"),  graphique("atp_comp")),
          card(fill = FALSE, card_header("Compromis : indicateurs"), graphique("atp_var"))
        ),
        card(fill = FALSE, card_header("Trajectoires des individus par année"),graphique("atp_traj", "460px")),
        layout_columns(
          fill = FALSE, col_widths = c(4, 4, 4),
          card(fill = FALSE, card_header("Poids des années"),      graphique("atp_poids", "300px")),
          card(fill = FALSE, card_header("Similarité entre années (RV)"), graphique("atp_rv", "300px")),
          card(fill = FALSE, card_header("Valeurs propres"),       graphique("atp_eig", "300px"))
        )
      ),
      conditionalPanel(fill=FALSE,
        "input.methode == 'statis'",
        layout_columns(
          col_widths = c(6, 6),
          card(card_header("Compromis : individus (axes 1-2)"),
               plotOutput("st_comp")),
          card(card_header("Poids des années dans le compromis"),
               plotOutput("st_poids")),
          card(card_header("Matrice RV entre années (similarité des structures)"),
              plotOutput("st_rv", height = "380px"))
        )
      )
    )
  )
)