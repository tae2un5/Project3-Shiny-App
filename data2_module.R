# =============================================================================
# Data 2 - Movie subtitles (text)  (Shiny module)
# Team: FiveGuys | R Shiny version of the Data 2 tab
# Styled to match the "Data Burger" app UI (white cards, #E5E7EB borders,
# Data2 accent = pickle green #48945C, brand red / yellow / brown for charts).
#
# Used from app.R:
#   source("data2_module.R")
#   UI    : data2_ui("data2")          (inside the Data2 analysis card)
#   Server: data2_server("data2")
#
# Needs the folder data2/ next to app.R (made by subs_pipeline.py):
#   subs_embed.csv, subs_meta.csv, subs_genre_terms.csv, subs_summary.json
#   eda_funnel.csv, eda_coverage_year.csv, eda_coverage_pop.csv,
#   eda_coverage_genre.csv, eda_overlap.csv, eda_genre_neighbors.csv
#   cmp_summary.csv, cmp_diff.csv, cmp_by_pop.csv, cmp_sensitivity.csv, cmp_examples.csv, cmp_info.json
# Packages: shiny, data.table, ggplot2 (jsonlite and scales come with them)
#
# The raw subtitles are NOT needed. Everything shown here was computed beforehand;
# the app only reads the small result files.
# =============================================================================

library(shiny)
library(data.table)
library(ggplot2)

# ---- constants (colours follow the app UI) ----------------------------------
# with = Data2 green, hi = Five Guys red, nb = yellow, grey = border grey
d2_col <- list(with = "#48945C", hi = "#CC2027", grey = "#D1D5DB", nb = "#F9C63D")

d2_src_order <- c("random", "popularity", "genre", "tag", "tag_raw", "subtitle")
d2_src_label <- c(random = "Random movies", popularity = "Most-liked movies", genre = "Genre",
                  tag = "Tags (reduced)", tag_raw = "Tags (full)", subtitle = "Dialogue")
d2_src_color <- c(random = "#D1D5DB", popularity = "#9CA3AF", genre = "#CC2027",
                  tag = "#F9C63D", tag_raw = "#70483C", subtitle = "#48945C")

# colours for the genre map (brand colours first)
d2_genre_pal <- c("#CC2027", "#F9C63D", "#48945C", "#70483C", "#E8865A", "#8FBF9F")

# ---- small helpers ----------------------------------------------------------
d2_n   <- function(x) format(round(x), big.mark = ",", trim = TRUE, scientific = FALSE)
d2_pct <- function(x, k = 1) ifelse(is.na(x), "-", sprintf(paste0("%.", k, "f%%"), 100 * x))

d2_theme <- function() {
  theme_minimal(base_size = 13) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(color = "#EEF0F3"),
          plot.title = element_text(face = "bold", size = 13, color = "#202124"),
          plot.subtitle = element_text(color = "#777777", size = 10),
          axis.text = element_text(color = "#4B5563"),
          axis.title = element_text(color = "#4B5563"),
          legend.position = "bottom")
}

d2_card <- function(label, value, sub = NULL) {
  div(class = "d2-card",
      div(class = "d2-card-label", label),
      div(class = "d2-card-value", value),
      if (!is.null(sub)) div(class = "d2-card-sub", sub))
}
d2_cards <- function(...) div(class = "d2-cards", ...)

d2_note <- function(...) {
  paras <- Filter(Negate(is.null), list(...))
  div(class = "d2-note", lapply(paras, function(p) shiny::tags$p(p)))
}

d2_css <- "
/* ---- Data 2 tab: matches the Data Burger UI ---- */
.d2-root{color:#202124}
.d2-root h4{font-size:17px;font-weight:700;margin:26px 0 12px 0;color:#202124}
.d2-cards{display:flex;gap:12px;flex-wrap:wrap;margin-bottom:16px}
.d2-card{flex:1;min-width:150px;background:#F7F8FA;border:1px solid #E5E7EB;border-radius:10px;padding:12px 16px}
.d2-card-label{font-size:12px;color:#777777;letter-spacing:.3px}
.d2-card-value{font-size:26px;font-weight:800;color:#48945C;line-height:1.25}
.d2-card-sub{font-size:12px;color:#888888}
.d2-note{background:#F3F8F4;border-left:4px solid #48945C;padding:12px 16px;border-radius:6px;margin-top:12px;font-size:14px;line-height:1.6}
.d2-note p{margin:0 0 6px 0}
.d2-foot{font-size:12px;color:#888888;margin-top:8px;line-height:1.5}

/* inner tabs */
.d2-root .nav-tabs{border-bottom:1px solid #E5E7EB;margin-bottom:6px}
.d2-root .nav-tabs>li>a,.d2-root .nav-tabs .nav-link{
  color:#777777;font-weight:600;border:0;border-bottom:3px solid transparent;
  border-radius:0;background:transparent;margin-right:6px}
.d2-root .nav-tabs>li>a:hover,.d2-root .nav-tabs .nav-link:hover{
  color:#48945C;background:transparent;border-bottom-color:#C9DFCF}
.d2-root .nav-tabs>li.active>a,.d2-root .nav-tabs>li.active>a:hover,
.d2-root .nav-tabs>li.active>a:focus,.d2-root .nav-tabs .nav-link.active{
  color:#202124;background:transparent;border:0;border-bottom:3px solid #48945C}

/* sidebars, inputs */
.d2-root .well{background:#F7F8FA;border:1px solid #E5E7EB;border-radius:10px;box-shadow:none}
.d2-root input[type=radio],.d2-root input[type=checkbox]{accent-color:#48945C}
.d2-root .irs--shiny .irs-bar,.d2-root .irs--shiny .irs-handle>i:first-child{background:#48945C;border-color:#48945C}
.d2-root .irs--shiny .irs-handle{border-color:#48945C}
.d2-root .irs--shiny .irs-single,.d2-root .irs--shiny .irs-from,.d2-root .irs--shiny .irs-to{background:#48945C}
.d2-root .irs-bar,.d2-root .irs-bar-edge{background:#48945C;border-color:#48945C}
.d2-root .irs-single,.d2-root .irs-from,.d2-root .irs-to{background:#48945C}
.d2-root .selectize-input.focus{border-color:#48945C;box-shadow:0 0 0 2px rgba(72,148,92,.2)}
.d2-root .selectize-dropdown .active{background:#E9F3EC;color:#202124}

/* tables */
.d2-root table{font-size:13px}
.d2-root table th{background:#F7F8FA;color:#4B5563;font-weight:700;border-bottom:1px solid #E5E7EB !important}
.d2-root table td{border-top:1px solid #EEF0F3 !important}
"

d2_parse_terms <- function(s) {
  if (is.na(s) || !nzchar(s)) return(data.frame(term = character(0), score = numeric(0)))
  parts <- strsplit(strsplit(s, ";", fixed = TRUE)[[1]], "|", fixed = TRUE)
  parts <- parts[vapply(parts, length, 1L) == 2L]
  data.frame(term = vapply(parts, `[`, "", 1), score = as.numeric(vapply(parts, `[`, "", 2)),
             stringsAsFactors = FALSE)
}

# ---- data loading (cached, loaded once per R process) -----------------------
.d2_env <- new.env(parent = emptyenv())

data2_load_data <- function(data_dir = "data2") {
  key <- normalizePath(data_dir, mustWork = FALSE)
  if (!is.null(.d2_env[[key]])) return(.d2_env[[key]])

  need <- c("subs_embed.csv", "subs_meta.csv", "subs_genre_terms.csv", "subs_summary.json")
  miss <- need[!file.exists(file.path(data_dir, need))]
  if (length(miss) > 0) return(list(missing = miss))

  rd <- function(f) as.data.frame(fread(file.path(data_dir, f), na.strings = "", encoding = "UTF-8"))

  emb  <- rd("subs_embed.csv")
  ids  <- as.integer(emb$movieId)
  Z    <- as.matrix(emb[, -1, drop = FALSE])
  meta <- rd("subs_meta.csv")
  meta <- meta[match(ids, meta$movieId), , drop = FALSE]          # same row order as Z
  meta$title  <- ifelse(is.na(meta$title), paste0("movieId ", meta$movieId), as.character(meta$title))
  meta$genres <- ifelse(is.na(meta$genres), "(no genres listed)", as.character(meta$genres))
  gsets <- lapply(strsplit(meta$genres, "|", fixed = TRUE),
                  function(g) setdiff(g, c("", "(no genres listed)")))

  eda_files <- c(funnel = "eda_funnel.csv", year = "eda_coverage_year.csv", pop = "eda_coverage_pop.csv",
                 genre = "eda_coverage_genre.csv", overlap = "eda_overlap.csv",
                 neighbors = "eda_genre_neighbors.csv")
  eda <- list()
  for (nm in names(eda_files)) {
    if (file.exists(file.path(data_dir, eda_files[[nm]]))) eda[[nm]] <- rd(eda_files[[nm]])
  }

  cmp_files <- c(summary = "cmp_summary.csv", diff = "cmp_diff.csv", by_pop = "cmp_by_pop.csv",
                 sens = "cmp_sensitivity.csv", examples = "cmp_examples.csv")
  cmp <- list()
  for (nm in names(cmp_files)) {
    if (file.exists(file.path(data_dir, cmp_files[[nm]]))) cmp[[nm]] <- rd(cmp_files[[nm]])
  }
  if (file.exists(file.path(data_dir, "cmp_info.json"))) {
    cmp$info <- jsonlite::fromJSON(file.path(data_dir, "cmp_info.json"))
  }

  d <- list(
    missing = NULL, ids = ids, Z = Z,
    Zn = Z / pmax(sqrt(rowSums(Z^2)), 1e-9),                      # rows scaled to length 1 (cosine)
    meta = meta, gsets = gsets, ord = order(tolower(meta$title)),
    genre_terms = rd("subs_genre_terms.csv"), eda = eda, cmp = cmp,
    summary = jsonlite::fromJSON(file.path(data_dir, "subs_summary.json"))
  )
  .d2_env[[key]] <- d
  d
}

# ---- coverage notes (text under the coverage charts) ------------------------
d2_cov_notes <- function(eda, total, with_subs) {
  notes <- sprintf("Subtitles were found for %s of %s MovieLens movies (%s).",
                   d2_n(with_subs), d2_n(total), d2_pct(with_subs / total))
  yr <- eda$year
  pre <- yr[yr$year <= 2018, , drop = FALSE]; post <- yr[yr$year > 2018, , drop = FALSE]
  if (nrow(pre) > 0 && nrow(post) > 0 && sum(post$n_movies) > 0) {
    notes <- c(notes, sprintf(
      "Movies released up to 2018: %s have subtitles; released after 2018: %s (the subtitle collection is the 2018 version).",
      d2_pct(sum(pre$n_subs) / sum(pre$n_movies)), d2_pct(sum(post$n_subs) / sum(post$n_movies))))
  }
  if (!is.null(eda$pop) && nrow(eda$pop) > 1) {
    p <- eda$pop; hi <- p[which.max(p$share), ]; lo <- p[which.min(p$share), ]
    notes <- c(notes, sprintf(
      "Coverage is highest for movies with %s ratings (%.0f%%) and lowest for %s ratings (%.0f%%), so the analysed movies lean towards popular titles.",
      hi$pop, 100 * hi$share, lo$pop, 100 * lo$share))
  }
  if (!is.null(eda$genre)) {
    g <- eda$genre[eda$genre$n_movies >= 100, , drop = FALSE]
    if (nrow(g) > 1) {
      hi <- g[which.max(g$share), ]; lo <- g[which.min(g$share), ]
      notes <- c(notes, sprintf("By genre, coverage ranges from %.0f%% (%s) to %.0f%% (%s).",
                                100 * lo$share, lo$genre, 100 * hi$share, hi$genre))
    }
  }
  ov <- setNames(eda$overlap$n, eda$overlap$group)
  if ("Genre + tag + subtitles" %in% names(ov)) {
    notes <- c(notes, sprintf(
      "%s movies have a genre label, tags and subtitles, so these are the movies on which genre, tag and dialogue information can be compared fairly.",
      d2_n(ov[["Genre + tag + subtitles"]])))
  }
  notes
}

cmp_example_choices <- function(d) {
  ex <- d$cmp$examples
  if (is.null(ex) || nrow(ex) == 0) return(character(0))
  u <- ex[!duplicated(ex$query_movieId), , drop = FALSE]
  u <- u[order(u$query_title), , drop = FALSE]
  setNames(as.character(u$query_movieId), u$query_title)
}

# =============================================================================
# UI
# =============================================================================
data2_ui <- function(id, data_dir = "data2") {
  ns <- NS(id)
  d  <- data2_load_data(data_dir)
  if (!is.null(d$missing)) {
    return(tagList(
      shiny::tags$style(HTML(d2_css)),
      div(class = "d2-root",
        d2_note(paste0("Data 2 results not found in the folder '", data_dir, "': ",
                       paste(d$missing, collapse = ", "),
                       ". Copy the data2/ folder (made by subs_pipeline.py) next to app.R."))
      )
    ))
  }
  genres <- sort(unique(d$genre_terms$genre))

  tagList(
    shiny::tags$style(HTML(d2_css)),
    div(class = "d2-root",
      div(class = "d2-foot",
          "Data: English movie subtitles (OpenSubtitles, OPUS v2018), linked to MovieLens through the IMDb id. ",
          "Each movie's dialogue is turned into a TF-IDF word vector and reduced with SVD."),
      br(),
      uiOutput(ns("top_cards")),
      tabsetPanel(
        # ---------------------------------------------------------- Coverage
        tabPanel("Coverage: who has subtitles?", br(),
          uiOutput(ns("cov_cards")),
          fluidRow(
            column(6, plotOutput(ns("cov_funnel"), height = 400)),
            column(6, plotOutput(ns("cov_pop"), height = 400))
          ),
          plotOutput(ns("cov_year"), height = 400),
          plotOutput(ns("cov_genre"), height = 560),
          h4("Which movies can be compared?"),
          tableOutput(ns("cov_table")),
          uiOutput(ns("cov_text"))
        ),
        # ------------------------------------------------ What the dialogue says
        tabPanel("What the dialogue says", br(),
          fluidRow(
            column(6, plotOutput(ns("len_hist"), height = 420)),
            column(6, plotOutput(ns("genre_map"), height = 420))
          ),
          plotOutput(ns("genre_nb"), height = 560),
          uiOutput(ns("nb_text")),
          h4("Words that stand out in each genre"),
          sidebarLayout(
            sidebarPanel(width = 3,
              selectInput(ns("g_genre"), "Genre", choices = genres,
                          selected = if ("Drama" %in% genres) "Drama" else genres[1]),
              sliderInput(ns("g_n"), "Number of words", min = 5, max = 20, value = 15, step = 1),
              div(class = "d2-foot", "Score = average TF-IDF in this genre minus the average over all movies, so words common to every movie are not shown.")
            ),
            mainPanel(width = 9,
              plotOutput(ns("g_plot"), height = 430),
              tableOutput(ns("g_table")),
              div(class = "d2-foot", "Character names and other movie-specific words can show up here. They are a known limit of word-count methods.")
            )
          )
        ),
        # ------------------------------------------- Genre vs tags vs dialogue
        tabPanel("Genre vs tags vs dialogue", br(),
          uiOutput(ns("cmp_head")),
          sidebarLayout(
            sidebarPanel(width = 3,
              radioButtons(ns("cmp_scope"), "Which candidate movies?",
                           choices = c("All movies" = "all", "Only movies sharing a genre" = "within_genre")),
              radioButtons(ns("cmp_k"), "K (movies picked per query)", choices = c(5, 10, 20), selected = 10, inline = TRUE),
              radioButtons(ns("cmp_metric"), "Measure",
                           choices = c("Overlap with the reference list" = "overlap",
                                       "Average similarity of the picked movies" = "colike_sim")),
              div(class = "d2-foot", "Overlap = share of the K picked movies that are also in the K-movie reference list. 'Only movies sharing a genre' asks which information separates movies within the same genre.")
            ),
            mainPanel(width = 9,
              plotOutput(ns("cmp_main"), height = 440),
              plotOutput(ns("cmp_diff"), height = 300),
              uiOutput(ns("cmp_text"))
            )
          ),
          h4("Does it depend on how popular the movie is?"),
          plotOutput(ns("cmp_pop"), height = 420),
          h4("Do the settings change the answer?"),
          tableOutput(ns("cmp_sens")),
          div(class = "d2-foot", "'main' = top 25% of each user's ratings and users who like many movies count less. Other rows change one setting at a time. If the order of the columns stays the same, the answer does not depend on the setting."),
          h4("Look at some examples"),
          selectInput(ns("cmp_ex"), "Query movie", choices = cmp_example_choices(d)),
          tableOutput(ns("cmp_ex_table")),
          div(class = "d2-foot", "A check mark means the movie is also in the reference list."),
          uiOutput(ns("cmp_limits"))
        ),
        # ------------------------------------------------------ Movie explorer
        tabPanel("Movie explorer", br(),
          sidebarLayout(
            sidebarPanel(width = 3,
              selectizeInput(ns("movie"), "Movie (type to search)", choices = NULL),
              sliderInput(ns("k"), "Number of neighbours", min = 3, max = 15, value = 5, step = 1),
              div(class = "d2-foot", "Neighbours = movies whose dialogue vectors point in the most similar direction (cosine similarity).")
            ),
            mainPanel(width = 9,
              uiOutput(ns("movie_head")),
              fluidRow(
                column(6, plotOutput(ns("movie_terms"), height = 430)),
                column(6, plotOutput(ns("movie_map"), height = 430))
              ),
              h4("Movies with the most similar dialogue"),
              tableOutput(ns("movie_table")),
              uiOutput(ns("movie_text"))
            )
          )
        )
      )
    )
  )
}

# =============================================================================
# Server
# =============================================================================
data2_server <- function(id, data_dir = "data2") {
  moduleServer(id, function(input, output, session) {

    d <- data2_load_data(data_dir)
    if (!is.null(d$missing)) return(invisible(NULL))
    eda  <- d$eda
    meta <- d$meta
    ov   <- if (!is.null(eda$overlap)) setNames(eda$overlap$n, eda$overlap$group) else NULL

    # ---------------------------------------------------------- top cards
    output$top_cards <- renderUI({
      sm <- d$summary
      hd <- if (!is.null(sm$high_dimensional)) isTRUE(sm$high_dimensional) else sm$n_terms > sm$n_movies
      d2_cards(
        d2_card("Movies analysed", d2_n(sm$n_movies)),
        d2_card("Variables (words)", d2_n(sm$n_terms),
                if (hd) paste0("more than the ", d2_n(sm$n_movies), " movies: p > n") else "fewer than the movies: p < n"),
        d2_card("SVD components", as.character(sm$svd_components),
                sprintf("%.1f%% of variance", 100 * sm$svd_explained_variance)),
        if (!is.null(sm$genre_jaccard_text_neighbors))
          d2_card("Genre overlap of text neighbours", sprintf("%.2f", sm$genre_jaccard_text_neighbors),
                  sprintf("random pairs: %.2f", sm$genre_jaccard_random_pairs))
      )
    })

    # =========================================================== Coverage
    have_cov <- !is.null(eda$overlap) && !is.null(eda$year)
    cov_msg  <- "Coverage tables not found. Run the eda step of subs_pipeline.py and copy the eda_*.csv files into data2/."

    output$cov_cards <- renderUI({
      validate(need(have_cov, cov_msg))
      total <- ov[["All MovieLens movies"]]; ws <- ov[["With subtitles"]]
      d2_cards(
        d2_card("MovieLens movies", d2_n(total)),
        d2_card("With subtitles (analysed)", d2_n(ws), paste0(d2_pct(ws / total), " of all")),
        if ("Tag + subtitles" %in% names(ov) && "With tags" %in% names(ov))
          d2_card("Tagged movies that have subtitles", d2_n(ov[["Tag + subtitles"]]),
                  paste0(d2_pct(ov[["Tag + subtitles"]] / ov[["With tags"]]), " of tagged")),
        if ("Genre + tag + subtitles" %in% names(ov))
          d2_card("Genre + tag + subtitles", d2_n(ov[["Genre + tag + subtitles"]]), "movies in the comparison")
      )
    })

    output$cov_funnel <- renderPlot({
      validate(need(!is.null(eda$funnel), "Funnel table not found."))
      f <- eda$funnel
      f$step <- factor(f$step, levels = rev(f$step))
      ggplot(f, aes(step, n)) +
        geom_col(fill = d2_col$with) +
        geom_text(aes(label = d2_n(n)), hjust = -0.05, size = 3.4) +
        coord_flip() +
        scale_y_continuous(expand = expansion(mult = c(0, 0.25))) +
        labs(title = "From the zip file to the analysed movies",
             subtitle = "Each step keeps only part of the data", x = NULL, y = "Number") +
        d2_theme()
    })

    output$cov_pop <- renderPlot({
      validate(need(!is.null(eda$pop), "Popularity coverage needs ratings.csv: run the eda step with --ratings."))
      p <- eda$pop
      p$pop <- factor(as.character(p$pop), levels = as.character(p$pop))
      ggplot(p, aes(pop, share * 100)) +
        geom_col(fill = d2_col$with) +
        geom_text(aes(label = sprintf("%.0f%%\nn=%s", share * 100, d2_n(n_movies))), vjust = -0.2, size = 3.3) +
        scale_y_continuous(limits = c(0, 115)) +
        labs(title = "Coverage by popularity",
             subtitle = "More-rated movies are more likely to have subtitles",
             x = "Number of ratings of the movie", y = "% of movies with subtitles") +
        d2_theme()
    })

    output$cov_year <- renderPlot({
      validate(need(!is.null(eda$year), cov_msg))
      yr <- eda$year[eda$year$n_movies >= 20, , drop = FALSE]
      validate(need(nrow(yr) > 0, "Not enough movies per year."))
      mx <- max(yr$n_movies)
      ggplot(yr, aes(year)) +
        geom_col(aes(y = n_movies), fill = d2_col$grey) +
        geom_line(aes(y = share * mx), color = d2_col$hi, linewidth = 0.9) +
        geom_point(aes(y = share * mx), color = d2_col$hi, size = 1.4) +
        scale_y_continuous(name = "Movies per release year",
                           sec.axis = sec_axis(~ . / mx * 100, name = "% with subtitles (red line)")) +
        labs(title = "Coverage by release year",
             subtitle = "Release year from the movie title; years with 20+ movies", x = "Release year") +
        d2_theme()
    })

    output$cov_genre <- renderPlot({
      validate(need(!is.null(eda$genre) && !is.null(ov), "Genre coverage table not found."))
      g <- eda$genre
      g$genre <- factor(g$genre, levels = g$genre[order(g$share)])
      ggplot(g, aes(genre, share * 100)) +
        geom_col(fill = d2_col$with) +
        geom_text(aes(label = sprintf("%.0f%%  (n=%s)", share * 100, d2_n(n_movies))), hjust = -0.05, size = 3.2) +
        geom_hline(yintercept = 100 * ov[["With subtitles"]] / ov[["All MovieLens movies"]],
                   linetype = "dashed", color = "grey30") +
        coord_flip() +
        scale_y_continuous(limits = c(0, 125)) +
        labs(title = "Coverage by genre",
             subtitle = "Dashed line = all movies; a movie counts in each of its genres",
             x = NULL, y = "% of the genre's movies with subtitles") +
        d2_theme()
    })

    output$cov_table <- renderTable({
      validate(need(!is.null(eda$overlap), cov_msg))
      data.frame(Group = eda$overlap$group, Movies = d2_n(eda$overlap$n),
                 `Share of all MovieLens movies` = d2_pct(eda$overlap$n / ov[["All MovieLens movies"]]),
                 check.names = FALSE)
    })

    output$cov_text <- renderUI({
      validate(need(have_cov, ""))
      nt <- d2_cov_notes(eda, ov[["All MovieLens movies"]], ov[["With subtitles"]])
      d2_note(paste0("What the numbers say. ", nt[1]),
              if (length(nt) > 1) paste(nt[-1], collapse = " "))
    })

    # ============================================== What the dialogue says
    output$len_hist <- renderPlot({
      med <- median(meta$n_words)
      ggplot(meta, aes(n_words)) +
        geom_histogram(bins = 40, fill = d2_col$with, color = "white") +
        geom_vline(xintercept = med, linetype = "dashed", color = d2_col$hi) +
        scale_x_log10(labels = scales::comma) +
        labs(title = "How long is a movie's dialogue?",
             subtitle = paste0("Median ", d2_n(med), " words (dashed line); shortest movies were removed (500+ words)"),
             x = "Words of dialogue per movie (log scale)", y = "Number of movies") +
        d2_theme()
    })

    genre_map_df <- local({
      main <- vapply(strsplit(meta$genres, "|", fixed = TRUE), `[`, "", 1)
      top  <- names(sort(table(main), decreasing = TRUE))
      top  <- top[seq_len(min(6, length(top)))]
      set.seed(0)
      smp  <- sample(nrow(d$Z), min(8000, nrow(d$Z)))
      list(df = data.frame(x = d$Z[smp, 1], y = d$Z[smp, 2],
                           cat = factor(ifelse(main[smp] %in% top, main[smp], "Other"), levels = c(top, "Other"))),
           top = top)
    })

    output$genre_map <- renderPlot({
      top <- genre_map_df$top
      pal <- c(setNames(rep_len(d2_genre_pal, length(top)), top), Other = d2_col$grey)
      ggplot(genre_map_df$df, aes(x, y, color = cat)) +
        geom_point(size = 0.7, alpha = 0.6) +
        scale_color_manual(values = pal, name = NULL) +
        guides(color = guide_legend(override.aes = list(size = 3, alpha = 1))) +
        labs(title = "Do genres separate in dialogue space?",
             subtitle = "First two SVD components; colour = first listed genre",
             x = "Component 1", y = "Component 2") +
        d2_theme()
    })

    output$genre_nb <- renderPlot({
      validate(need(!is.null(eda$neighbors) && nrow(eda$neighbors) > 0,
                    "Genre-neighbour table not found. Run the eda step of subs_pipeline.py."))
      nb <- eda$neighbors[order(eda$neighbors$lift), ]
      long <- rbind(
        data.frame(genre = nb$genre, kind = "Any random movie", pct = nb$baseline * 100),
        data.frame(genre = nb$genre, kind = "5 most similar movies by dialogue", pct = nb$same_genre_rate * 100))
      long$genre <- factor(long$genre, levels = nb$genre)
      ggplot(long, aes(genre, pct, fill = kind)) +
        geom_col(position = position_dodge(width = 0.8), width = 0.75) +
        coord_flip() +
        scale_fill_manual(values = c("Any random movie" = d2_col$grey,
                                     "5 most similar movies by dialogue" = d2_col$with), name = NULL) +
        labs(title = "Does dialogue recover a movie's genre?",
             subtitle = "For movies of a genre: share of their dialogue neighbours with the same genre",
             x = NULL, y = "% that also have the genre") +
        d2_theme()
    })

    output$nb_text <- renderUI({
      validate(need(!is.null(eda$neighbors) && nrow(eda$neighbors) > 0, ""))
      nb <- eda$neighbors[order(eda$neighbors$lift), ]
      best <- nb[nrow(nb), ]; worst <- nb[1, ]
      d2_note(sprintf(paste0("Dialogue neighbours share the genre %.1f times as often as random movies for %s ",
                             "(the clearest genre), but only %.1f times for %s. This shows what dialogue tells about ",
                             "genre; it does not show what viewers like."),
                      best$lift, best$genre, worst$lift, worst$genre))
    })

    gx <- reactive({
      x <- d$genre_terms[d$genre_terms$genre == input$g_genre, , drop = FALSE]
      x <- x[order(x$rank), , drop = FALSE]
      head(x, input$g_n)
    })

    output$g_plot <- renderPlot({
      x <- gx()
      validate(need(nrow(x) > 0, "No words for this genre."))
      x$term <- factor(x$term, levels = rev(x$term))
      ggplot(x, aes(term, diff_vs_all)) +
        geom_col(fill = d2_col$hi) +
        geom_text(aes(label = sprintf("%.3f", diff_vs_all)), hjust = -0.05, size = 3.3) +
        coord_flip() +
        scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
        labs(title = paste0("Words that stand out in ", input$g_genre),
             subtitle = paste0("Based on ", d2_n(x$n_movies[1]), " movies"),
             x = NULL, y = "Higher than the all-movie average") +
        d2_theme()
    })

    output$g_table <- renderTable({
      x <- gx()
      validate(need(nrow(x) > 0, ""))
      data.frame(Rank = x$rank, Word = x$term,
                 `Average TF-IDF in genre` = sprintf("%.3f", x$mean_tfidf),
                 `Difference vs all movies` = sprintf("%+.3f", x$diff_vs_all),
                 check.names = FALSE)
    })

    # =========================================== Genre vs tags vs dialogue
    cmp <- d$cmp
    have_cmp <- !is.null(cmp$summary) && !is.null(cmp$info)
    cmp_msg <- "Comparison results not found. Run the compare step of subs_pipeline.py and copy the cmp_*.csv / cmp_info.json files into data2/."

    output$cmp_head <- renderUI({
      validate(need(have_cmp, cmp_msg))
      info <- cmp$info
      like_txt <- if (identical(info$like, "top25")) "the top 25% of that user's own ratings" else "rated 4.0 or higher"
      tagList(
        p(strong("Question. "), "Viewers who like a movie also like certain other movies. Which kind of information finds those movies better: the genre, the tags viewers wrote, or the dialogue?"),
        div(class = "d2-foot", sprintf(paste0("Method: for each of %s query movies, the reference list is the movies that the same viewers liked ",
                                              "(a movie is 'liked' if it is in %s; movie-to-movie cosine similarity of likes, users who like many movies count less). ",
                                              "Each kind of information then picks its own K most similar movies. We measure how many of them are in the reference list."),
                                       d2_n(info$n_query_selected), like_txt)),
        br(),
        d2_cards(
          d2_card("Movies compared", d2_n(info$n_population), "genre + tags + dialogue + ratings"),
          d2_card("Query movies", d2_n(info$n_valid_all), paste0("of ", d2_n(info$n_query_selected), " selected")),
          d2_card("Viewers", d2_n(info$n_users), paste0(info$min_user_ratings, "+ ratings each")),
          d2_card("Dimensions", paste0("tags ", info$tag_dims, ", dialogue ", info$subtitle_dims), "genre: about 20 yes/no")
        )
      )
    })

    cmp_sel <- reactive({
      k <- as.integer(input$cmp_k)
      sm <- cmp$summary
      sm <- sm[sm$scope == input$cmp_scope & sm$metric == input$cmp_metric & sm$K == k, , drop = FALSE]
      sm <- sm[match(intersect(d2_src_order, sm$source), sm$source), , drop = FALSE]
      list(sm = sm, k = k)
    })

    cmp_diff_df <- reactive({
      df <- cmp$diff
      df[df$scope == input$cmp_scope & df$metric == input$cmp_metric & df$K == as.integer(input$cmp_k), , drop = FALSE]
    })

    output$cmp_main <- renderPlot({
      validate(need(have_cmp, cmp_msg))
      s <- cmp_sel(); sm <- s$sm
      validate(need(nrow(sm) > 0, "Not enough query movies for this choice."))
      sm$label <- factor(unname(d2_src_label[sm$source]), levels = unname(d2_src_label[sm$source]))
      ylab <- if (input$cmp_metric == "overlap") "Overlap with the reference list" else "Average similarity of the picked movies"
      ggplot(sm, aes(label, mean, fill = source)) +
        geom_col() +
        geom_errorbar(aes(ymin = ci_low, ymax = ci_high), width = 0.25) +
        geom_text(aes(label = sprintf("%.3f", mean), y = ci_high), vjust = -0.5, size = 3.4) +
        scale_fill_manual(values = d2_src_color, guide = "none") +
        scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
        labs(title = "Which information is closest to what viewers like together?",
             subtitle = sprintf("K = %d; bars = average over %s query movies, lines = 95%% interval", s$k, d2_n(sm$n_query[1])),
             x = NULL, y = ylab) +
        d2_theme()
    })

    output$cmp_diff <- renderPlot({
      validate(need(have_cmp && !is.null(cmp$diff), cmp_msg))
      df <- cmp_diff_df()
      validate(need(nrow(df) > 0, ""))
      df$comparison <- factor(df$comparison, levels = rev(df$comparison))
      ggplot(df, aes(y = comparison)) +
        geom_vline(xintercept = 0, linetype = "dashed", color = "grey30") +
        geom_segment(aes(x = ci_low, xend = ci_high, yend = comparison), linewidth = 0.9, color = d2_col$with) +
        geom_point(aes(x = mean_diff), size = 3, color = d2_col$with) +
        labs(title = "Differences between the kinds of information",
             subtitle = "Same query movies compared pair by pair; if the line crosses 0 the difference is not clear",
             x = "Difference (first minus second)", y = NULL) +
        d2_theme()
    })

    output$cmp_text <- renderUI({
      validate(need(have_cmp && !is.null(cmp$diff), ""))
      df <- cmp_diff_df()
      validate(need(nrow(df) > 0, ""))
      notes <- vapply(seq_len(nrow(df)), function(i) {
        r <- df[i, ]
        if (r$ci_low > 0) {
          sprintf("%s: %+.3f; the first is closer to the reference list (interval %+.3f to %+.3f).", r$comparison, r$mean_diff, r$ci_low, r$ci_high)
        } else if (r$ci_high < 0) {
          sprintf("%s: %+.3f; the second is closer to the reference list (interval %+.3f to %+.3f).", r$comparison, r$mean_diff, r$ci_low, r$ci_high)
        } else {
          sprintf("%s: %+.3f; no clear difference (interval %+.3f to %+.3f).", r$comparison, r$mean_diff, r$ci_low, r$ci_high)
        }
      }, "")
      d2_note(paste0("What the numbers say. ", notes[1]),
              if (length(notes) > 1) paste(notes[-1], collapse = " "),
              "This compares how well each kind of information matches what viewers like together; it is a description, not a prediction model, and not a causal effect.")
    })

    output$cmp_pop <- renderPlot({
      bp <- cmp$by_pop
      validate(need(!is.null(bp) && nrow(bp) > 0, cmp_msg))
      bands <- intersect(c("<500", "500-1,999", "2,000+"), unique(bp$pop_band))
      bp <- bp[bp$source %in% d2_src_order, , drop = FALSE]
      bp$source <- factor(bp$source, levels = d2_src_order)
      bp$pop_band <- factor(bp$pop_band, levels = bands)
      ggplot(bp, aes(pop_band, mean, fill = source)) +
        geom_col(position = position_dodge(width = 0.85), width = 0.8) +
        geom_errorbar(aes(ymin = ci_low, ymax = ci_high), position = position_dodge(width = 0.85), width = 0.25) +
        scale_fill_manual(values = d2_src_color, labels = d2_src_label, name = NULL) +
        labs(title = "Overlap by popularity of the query movie", subtitle = "All candidate movies",
             x = "Number of ratings of the query movie",
             y = paste0("Overlap with the reference list (K = ", bp$K[1], ")")) +
        d2_theme()
    })

    output$cmp_sens <- renderTable({
      sens <- cmp$sens
      validate(need(!is.null(sens) && nrow(sens) > 0, cmp_msg))
      t <- sens[sens$scope == "all" & sens$K == 10, , drop = FALSE]
      settings <- unique(t$setting)
      srcs <- intersect(d2_src_order, unique(t$source))
      tab <- data.frame(Setting = settings, stringsAsFactors = FALSE)
      for (s in srcs) {
        tab[[unname(d2_src_label[s])]] <- vapply(settings, function(setting) {
          v <- t$mean[t$setting == setting & t$source == s]
          if (length(v) > 0) sprintf("%.3f", v[1]) else "-"
        }, "")
      }
      names(tab)[1] <- "Setting (overlap, K = 10)"
      tab
    })

    output$cmp_ex_table <- renderTable({
      ex <- cmp$examples
      validate(need(!is.null(ex) && length(input$cmp_ex) == 1 && nzchar(input$cmp_ex), ""))
      e <- ex[ex$query_movieId == as.integer(input$cmp_ex), , drop = FALSE]
      ranks <- sort(unique(e$rank))
      col_for <- function(src) {
        x <- e[e$source == src, , drop = FALSE]
        x <- x[match(ranks, x$rank), , drop = FALSE]
        t <- ifelse(is.na(x$title), "", x$title)
        if (src != "reference") t <- paste0(t, ifelse(!is.na(as.logical(x$in_reference)) & as.logical(x$in_reference), " ✔", ""))
        t
      }
      data.frame(Rank = ranks,
                 `Liked by the same viewers` = col_for("reference"),
                 Genre = col_for("genre"), Tags = col_for("tag"), Dialogue = col_for("subtitle"),
                 check.names = FALSE)
    })

    output$cmp_limits <- renderUI({
      validate(need(have_cmp, ""))
      d2_note(paste0("Limits. Only movies that have subtitles, tags, a genre and enough ratings are compared (mostly popular, older movies). ",
                     "Tags were written by the same group of viewers who rated, so tags and likes may agree partly for that reason. ",
                     "Dialogue neighbours can include sequels because character names repeat."))
    })

    # ====================================================== Movie explorer
    default_id <- if (296L %in% d$ids) "296" else as.character(d$ids[d$ord][1])
    updateSelectizeInput(session, "movie",
                         choices = setNames(as.character(d$ids[d$ord]), meta$title[d$ord]),
                         selected = default_id, server = TRUE)

    bg_idx <- local({ set.seed(0); sample(nrow(d$Z), min(4000, nrow(d$Z))) })

    sel <- reactive({
      req(input$movie)
      r <- match(as.integer(input$movie), d$ids)
      validate(need(!is.na(r), "Pick a movie."))
      k <- min(input$k, length(d$ids) - 1)
      sims <- drop(d$Zn %*% d$Zn[r, ])
      sims[r] <- -Inf
      top <- order(sims, decreasing = TRUE)[seq_len(k)]
      list(row = r, top = top, sims = sims[top],
           shared = vapply(top, function(i) length(intersect(d$gsets[[r]], d$gsets[[i]])) > 0, TRUE))
    })

    output$movie_head <- renderUI({
      s <- sel(); r <- s$row
      tagList(
        h4(meta$title[r], style = "margin-top:0"),
        p(paste0("Genres: ", gsub("|", ", ", meta$genres[r], fixed = TRUE), "  |  ",
                 d2_n(meta$n_words[r]), " words of dialogue analysed"))
      )
    })

    output$movie_terms <- renderPlot({
      s <- sel()
      tt <- d2_parse_terms(meta$top_terms[s$row])
      validate(need(nrow(tt) > 0, "No characteristic words stored for this movie."))
      tt$term <- factor(tt$term, levels = rev(tt$term))
      ggplot(tt, aes(term, score)) +
        geom_col(fill = d2_col$with) +
        geom_text(aes(label = sprintf("%.3f", score)), hjust = -0.05, size = 3.3) +
        coord_flip() +
        scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
        labs(title = "Most characteristic words", subtitle = "Highest TF-IDF in this movie's dialogue",
             x = NULL, y = "TF-IDF") +
        d2_theme()
    })

    output$movie_map <- renderPlot({
      s <- sel()
      ggplot() +
        geom_point(data = data.frame(x = d$Z[bg_idx, 1], y = d$Z[bg_idx, 2]), aes(x, y),
                   color = d2_col$grey, alpha = 0.5, size = 0.8) +
        geom_point(data = data.frame(x = d$Z[s$top, 1], y = d$Z[s$top, 2]), aes(x, y),
                   color = d2_col$nb, size = 3) +
        geom_point(data = data.frame(x = d$Z[s$row, 1], y = d$Z[s$row, 2]), aes(x, y),
                   color = d2_col$hi, shape = 8, size = 5, stroke = 1.2) +
        labs(title = "Where the movie sits",
             subtitle = "Red star = selected, yellow = neighbours; first two SVD components",
             x = "Component 1", y = "Component 2") +
        d2_theme()
    })

    output$movie_table <- renderTable({
      s <- sel()
      data.frame(Movie = meta$title[s$top],
                 Genres = gsub("|", ", ", meta$genres[s$top], fixed = TRUE),
                 Similarity = sprintf("%.3f", s$sims),
                 `Shares a genre` = ifelse(s$shared, "yes", "no"),
                 check.names = FALSE)
    })

    output$movie_text <- renderUI({
      s <- sel()
      d2_note(sprintf(paste0("%d of the %d nearest movies share at least one genre with \"%s\". ",
                             "This only describes similarity of words; it is not a statement about what viewers like."),
                      sum(s$shared), length(s$top), meta$title[s$row]))
    })
  })
}
