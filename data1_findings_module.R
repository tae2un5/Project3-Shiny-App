# =============================================================================
# Data 1 — Findings A, B, C  (Shiny module)
# Team: FiveGuys | Project 2: R Shiny | MovieLens 32M
#
# How to use in the team app (see app.R for a stand-alone example):
#   source("data1_module.R")
#   UI    : tabPanel("Data 1", findings_ui("data1"))
#   Server: findings_server("data1")
#
# Required files (relative to the app folder):
#   data/shiny_finding_a.rds, data/shiny_finding_b.rds,
#   data/shiny_movie_ratings.rds, data/shiny_movie_tags.rds,
#   data/shiny_tag_options.rds
# Packages: shiny, data.table, ggplot2
#
# All input/output IDs are namespaced by the module id, so they cannot clash
# with other tabs. Only descriptive statistics are used (filter, sort, count,
# mean, median, rate, group summary).
# =============================================================================

library(shiny)
library(data.table)
library(ggplot2)

# ---- constants --------------------------------------------------------------
fd_col <- list(with = "#CC2027", hi = "#70483C", grey = "#D1D5DB")

# Tag availability (from the STEP 2-11 analysis, fixed numbers)
fd_tag_avail <- list(total = 87585L, tagged = 51323L, untagged = 36262L)

fd_stat_choices <- c(
  "Mean"           = "mean_rating",
  "Median"         = "median_rating",
  "Q1 (25th pct)"  = "Q1",
  "Q3 (75th pct)"  = "Q3",
  "IQR"            = "IQR",
  "Movie count"    = "movie_count"
)

# ---- small helpers ----------------------------------------------------------
fd_n   <- function(x) format(x, big.mark = ",", trim = TRUE, scientific = FALSE)
fd_f   <- function(x, k = 3) ifelse(is.na(x), "-", sprintf(paste0("%.", k, "f"), x))
fd_sgn <- function(x, k = 3) ifelse(is.na(x), "-", sprintf(paste0("%+.", k, "f"), x))
fd_pct <- function(x, k = 2) ifelse(is.na(x), "-", sprintf(paste0("%.", k, "f%%"), 100 * x))

fd_theme <- function() {
  theme_minimal(base_size = 13) +
    theme(panel.grid.minor = element_blank(),
          plot.title = element_text(face = "bold", size = 13),
          plot.subtitle = element_text(color = "grey35", size = 10),
          legend.position = "bottom")
}

fd_card <- function(label, value, sub = NULL) {
  div(class = "fd-card",
      div(class = "fd-card-label", label),
      div(class = "fd-card-value", value),
      if (!is.null(sub)) div(class = "fd-card-sub", sub))
}
fd_cards <- function(...) div(class = "fd-cards", ...)

fd_story <- function(question, why, nxt) {
  div(class = "fd-story",
      div(class = "fd-story-box", div(class = "fd-story-h", "Question"), shiny::tags$p(question)),
      div(class = "fd-story-box", div(class = "fd-story-h", "Why it matters"), shiny::tags$p(why)),
      div(class = "fd-story-box", div(class = "fd-story-h", "Next analysis"), shiny::tags$p(nxt)))
}

fd_css <- "
.fd-story{display:flex;gap:12px;margin:12px 0 18px;flex-wrap:wrap}
.fd-story-box{flex:1;min-width:240px;background:#FAFAFA;border-left:4px solid #CC2027;padding:10px 14px;border-radius:4px}
.fd-story-h{font-weight:700;font-size:11px;letter-spacing:.06em;text-transform:uppercase;color:#CC2027;margin-bottom:4px}
.fd-story-box p{margin:0;font-size:14px}
.fd-cards{display:flex;gap:12px;flex-wrap:wrap;margin-bottom:14px}
.fd-card{flex:1;min-width:150px;background:#fff;border:1px solid #E5E7EB;border-radius:6px;padding:10px 14px}
.fd-card-label{font-size:12px;color:#6b7580}
.fd-card-value{font-size:24px;font-weight:700;color:#1f2d3a;line-height:1.2}
.fd-card-sub{font-size:12px;color:#6b7580}
.fd-note{background:#FFFBEB;border-left:4px solid #F9C63D;padding:10px 14px;border-radius:4px;margin-top:10px;font-size:14px}
.fd-note p{margin:0 0 6px 0}
.fd-foot{font-size:12px;color:#6b7580;margin-top:8px}
"

# ---- data loading (cached, loaded once per R process) -----------------------
.fd_env <- new.env(parent = emptyenv())

fd_load_data <- function(data_dir = "data1") {
  if (!is.null(.fd_env$data) && identical(.fd_env$dir, data_dir)) return(.fd_env$data)

  rd   <- function(f) readRDS(file.path(data_dir, f))
  have <- function(f) file.exists(file.path(data_dir, f))

  fa <- rd("shiny_finding_a.rds")
  fb <- rd("shiny_finding_b.rds")

  # Finding C data: *_min20 files (movies with 20+ ratings) when all three exist,
  # otherwise the original files (movies with 100+ ratings).
  use20 <- have("shiny_movie_ratings_min20.rds") && have("shiny_movie_tags_min20.rds") &&
    have("shiny_tag_options_min20.rds")
  sfx <- if (use20) "_min20" else ""

  ratings <- copy(rd(paste0("shiny_movie_ratings", sfx, ".rds")))
  ratings <- ratings[genre != "(no genres listed)"]
  c_base  <- min(ratings$rating_count)

  mtags <- copy(rd(paste0("shiny_movie_tags", sfx, ".rds")))
  movie_unique <- mtags[, .(unique_tags = .N), by = .(movieId, genre)]
  setkey(mtags, genre, tag)

  topt <- copy(rd(paste0("shiny_tag_options", sfx, ".rds")))
  setkey(topt, genre)

  # Finding A movie-level: all rated movies when shiny_genre_ratings.rds exists
  if (have("shiny_genre_ratings.rds")) {
    a_ratings <- copy(rd("shiny_genre_ratings.rds"))
    a_ratings <- a_ratings[genre != "(no genres listed)"]
  } else {
    a_ratings <- ratings
  }
  a_base <- min(a_ratings$rating_count)

  a_choices <- c(1, 5, 10, 20, 50, 100, 200, 500, 1000)
  a_choices <- a_choices[a_choices >= a_base]
  c_choices <- c(20, 50, 100, 200, 500, 1000, 2000)
  c_choices <- c_choices[c_choices >= c_base]

  gts <- copy(fb$genre_tag_stats)
  setkey(gts, genre)

  mtop <- copy(fb$movie_top_tags)
  setkey(mtop, movieId)
  titles <- unique(mtop[, .(movieId, title)])

  ratings_df <- as.data.frame(merge(ratings, titles, by = "movieId", all.x = TRUE))
  ratings_df$title[is.na(ratings_df$title)] <- paste("movieId", ratings_df$movieId[is.na(ratings_df$title)])

  uc <- fa$user_comparison
  tg_users <- if (is.null(fa$top_genre_users)) NULL else as.data.frame(fa$top_genre_users)
  mts <- if (is.null(fb$movie_tag_summary)) NULL else as.data.frame(fb$movie_tag_summary)

  out <- list(
    ratings = ratings, ratings_df = ratings_df, a_ratings = a_ratings,
    a_base = a_base, a_choices = a_choices,
    a_default = if (20 %in% a_choices) 20 else a_choices[1],
    c_base = c_base, c_choices = c_choices,
    c_default = if (100 %in% c_choices) 100 else c_choices[1],
    mtags = mtags, movie_unique = as.data.frame(movie_unique),
    topt = topt, gts = gts, mtop = mtop,
    uc = uc, has_tg = "top_genre" %in% names(uc),
    top_genre_users = tg_users, mts = mts
  )
  .fd_env$data <- out
  .fd_env$dir  <- data_dir
  out
}

# =============================================================================
# UI
# =============================================================================
findings_ui <- function(id, data_dir = "data1") {
  ns <- NS(id)
  d  <- fd_load_data(data_dir)

  genres_r <- sort(unique(d$ratings$genre))
  genres_a <- sort(unique(d$a_ratings$genre))
  u_tg_choices <- c("All", if (!is.null(d$top_genre_users)) sort(d$top_genre_users$top_genre))
  a_note <- if (d$a_base <= 1) {
    "One movie = one value (its average rating). All MovieLens movies with at least one rating are included before the minimum is applied."
  } else {
    paste0("One movie = one value (its average rating). The saved data only has tagged movies with ",
           fd_n(d$a_base), "+ ratings, so the minimum cannot go lower.")
  }
  c_note <- paste0("Compared groups: movies where the tag was recorded vs. movies that have other tags but not this one (movies with no tags at all are excluded). One movie = one value (its average rating).",
                   if (d$c_base > 20) paste0(" The saved data starts at ", fd_n(d$c_base), " ratings per movie.") else "")
  genres_b <- sort(unique(d$gts$genre))
  genres_c <- sort(unique(d$topt$genre))

  tagList(
    shiny::tags$style(HTML(fd_css)),
    tabsetPanel(
      # ------------------------------------------------------------ Finding A
      tabPanel("Finding A",
        br(),
        h3("Finding A. Genre vs. Viewer Preference"),
        fd_story(
          "Does knowing a viewer's preferred genre sufficiently explain their movie preferences?",
          "Genres shift overall ratings, but movies inside the same genre are still rated very differently, and a user's favourite genre does not guarantee they like every movie in it.",
          "Explore what genre labels cannot capture about a movie -> Finding B (audience tags)."),
        tabsetPanel(
          tabPanel("Movie-level", br(),
            sidebarLayout(
              sidebarPanel(width = 3,
                selectInput(ns("a_genre"), "Genre (highlighted)", choices = genres_a,
                            selected = if ("Drama" %in% genres_a) "Drama" else genres_a[1]),
                selectInput(ns("a_min"), "Minimum ratings per movie",
                            choices = as.character(d$a_choices), selected = as.character(d$a_default)),
                selectInput(ns("a_stat"), "Statistic to compare", choices = fd_stat_choices,
                            selected = "median_rating"),
                div(class = "fd-foot", a_note)
              ),
              mainPanel(width = 9,
                uiOutput(ns("a_cards")),
                fluidRow(
                  column(6, plotOutput(ns("a_box"), height = 540)),
                  column(6, plotOutput(ns("a_bar"), height = 540))
                ),
                uiOutput(ns("a_text"))
              )
            )
          ),
          tabPanel("User-level", br(),
            sidebarLayout(
              sidebarPanel(width = 3,
                sliderInput(ns("u_min"), "Minimum test movies per group (Top Genre and Other Genres, each)",
                            min = 1, max = 20, value = 1, step = 1),
                selectInput(ns("u_tg"), "Top Genre filter (users whose Top Genre is ...)", choices = u_tg_choices),
                radioButtons(ns("u_tg_metric"), "Metric for the Top Genre chart (B-2)",
                             choices = c("Share of users who rated Top Genre higher" = "pos",
                                         "Mean difference (Top - Other)" = "mean")),
                div(class = "fd-foot",
                    "Fixed analysis settings: users with 50+ ratings; 70:30 train/test split per user; Top Genre = highest mean-centered rating among genres with 10+ train movies; compared on the held-out test ratings.")
              ),
              mainPanel(width = 9,
                uiOutput(ns("u_cards")),
                fluidRow(
                  column(7, plotOutput(ns("u_hist"), height = 400)),
                  column(5, plotOutput(ns("u_rates"), height = 400))
                ),
                fluidRow(
                  column(6, plotOutput(ns("u_tg_n"), height = 480)),
                  column(6, plotOutput(ns("u_tg_metric_plot"), height = 480))
                ),
                h4("Sensitivity to the minimum test movies per group"),
                tableOutput(ns("u_sens")),
                uiOutput(ns("u_text"))
              )
            )
          )
        )
      ),

      # ------------------------------------------------------------ Finding B
      tabPanel("Finding B",
        br(),
        h3("Finding B. Beyond Genres: Audience Tags"),
        fd_story(
          "How do audience-generated tags describe different characteristics of movies within the same genre?",
          "Genres are broad categories. Tags capture mood, narrative, themes and viewer reactions, so movies of one genre can look very different through tags.",
          "Check whether these tag differences also relate to movie ratings -> Finding C (tags and ratings)."),
        fd_cards(
          fd_card("Movies in MovieLens 32M", fd_n(fd_tag_avail$total)),
          fd_card("Movies with tag records", fd_n(fd_tag_avail$tagged),
                  fd_pct(fd_tag_avail$tagged / fd_tag_avail$total)),
          fd_card("Movies without tag records", fd_n(fd_tag_avail$untagged),
                  fd_pct(fd_tag_avail$untagged / fd_tag_avail$total))
        ),
        tabsetPanel(
          tabPanel("B-1. Top tags of a genre", br(),
            sidebarLayout(
              sidebarPanel(width = 3,
                selectInput(ns("b1_genre"), "Genre", choices = genres_b,
                            selected = if ("Drama" %in% genres_b) "Drama" else genres_b[1]),
                sliderInput(ns("b1_n"), "Top N tags", min = 5, max = 30, value = 10, step = 1),
                radioButtons(ns("b1_metric"), "Rank tags by",
                             choices = c("Tag applications (times used)" = "tag_count",
                                         "Number of movies with the tag" = "movie_count"))
              ),
              mainPanel(width = 9,
                plotOutput(ns("b1_plot"), height = 560),
                uiOutput(ns("b1_text")),
                tableOutput(ns("b1_table"))
              )
            )
          ),
          tabPanel("B-2. Compare two movies", br(),
            sidebarLayout(
              sidebarPanel(width = 3,
                selectInput(ns("b2_genre"), "Genre", choices = genres_r,
                            selected = if ("Drama" %in% genres_r) "Drama" else genres_r[1]),
                selectizeInput(ns("b2_a"), "Movie A", choices = NULL),
                selectizeInput(ns("b2_b"), "Movie B", choices = NULL),
                sliderInput(ns("b2_n"), "Top N tags (max 10 stored)", min = 1, max = 10, value = 10, step = 1),
                div(class = "fd-foot", "Movies are listed by number of ratings (most rated first); type to search by title.")
              ),
              mainPanel(width = 9,
                uiOutput(ns("b2_cards")),
                fluidRow(
                  column(6, plotOutput(ns("b2_plot_a"), height = 430)),
                  column(6, plotOutput(ns("b2_plot_b"), height = 430))
                ),
                uiOutput(ns("b2_text"))
              )
            )
          ),
          tabPanel("B-3. Tag usage vs. coverage", br(),
            sidebarLayout(
              sidebarPanel(width = 3,
                selectInput(ns("b3_genre"), "Genre", choices = genres_b,
                            selected = if ("Drama" %in% genres_b) "Drama" else genres_b[1]),
                selectizeInput(ns("b3_tag"), "Tag (type to search)", choices = NULL),
                div(class = "fd-foot",
                    "Tag applications = how many times the tag was used. Movies = how many different movies it appears in. Tags also include actor, director and source names.")
              ),
              mainPanel(width = 9,
                uiOutput(ns("b3_cards")),
                plotOutput(ns("b3_plot"), height = 480),
                uiOutput(ns("b3_text"))
              )
            )
          )
        )
      ),

      # ------------------------------------------------------------ Finding C
      tabPanel("Finding C",
        br(),
        h3("Finding C. Tags and Ratings"),
        fd_story(
          "Within the same genre, how do movie rating distributions differ between movies with and without a selected audience tag?",
          "If tagged movies are rated differently inside the same genre, tags may carry information beyond the genre label. But tagged movies also have far more ratings, so the raw gap can be misleading.",
          "Check whether the tag-rating relationship survives after accounting for popularity and user rating habits; ultimately compare genre-based and tag-based explanatory power."),
        sidebarLayout(
          sidebarPanel(width = 3,
            selectInput(ns("c_genre"), "Genre", choices = genres_c,
                        selected = if ("Drama" %in% genres_c) "Drama" else genres_c[1]),
            selectizeInput(ns("c_tag"), "Tag (recorded on 30+ movies in this genre)", choices = NULL),
            selectInput(ns("c_min"), "Minimum ratings per movie",
                        choices = as.character(d$c_choices), selected = as.character(d$c_default)),
            div(class = "fd-foot", c_note)
          ),
          mainPanel(width = 9,
            uiOutput(ns("c_cards")),
            fluidRow(
              column(6, plotOutput(ns("c_box"), height = 420)),
              column(6, plotOutput(ns("c_strat"), height = 420))
            ),
            h4("Group summary"),
            tableOutput(ns("c_table")),
            h4("Comparison within rating-count bands"),
            tableOutput(ns("c_strat_table")),
            uiOutput(ns("c_text"))
          )
        )
      )
    )
  )
}

# =============================================================================
# Server
# =============================================================================
findings_server <- function(id, data_dir = "data1") {
  moduleServer(id, function(input, output, session) {

    d <- fd_load_data(data_dir)

    # =========================================================== Finding A
    # ---- movie-level
    a_stats <- reactive({
      mn <- as.numeric(input$a_min)
      as.data.frame(
        d$a_ratings[rating_count >= mn,
                  .(movie_count   = .N,
                    mean_rating   = mean(rating_mean),
                    median_rating = median(rating_mean),
                    Q1  = quantile(rating_mean, 0.25, names = FALSE),
                    Q3  = quantile(rating_mean, 0.75, names = FALSE),
                    IQR = IQR(rating_mean)),
                  by = genre]
      )
    })

    output$a_cards <- renderUI({
      st <- a_stats(); sg <- input$a_genre
      row <- st[st$genre == sg, , drop = FALSE]
      validate(need(nrow(row) > 0, "No movies in this genre at the selected minimum rating count."))
      fd_cards(
        fd_card("Movies", fd_n(row$movie_count), paste0(sg, ", ", input$a_min, "+ ratings each")),
        fd_card("Mean of movie ratings", fd_f(row$mean_rating)),
        fd_card("Median", fd_f(row$median_rating)),
        fd_card("IQR (middle 50% spread)", fd_f(row$IQR))
      )
    })

    output$a_box <- renderPlot({
      st <- a_stats(); mn <- as.numeric(input$a_min); stat <- input$a_stat
      validate(need(nrow(st) > 0, "No movies at this minimum rating count."))
      dt  <- d$a_ratings[rating_count >= mn]
      ord <- st$genre[order(st[[stat]])]
      df  <- data.frame(genre = factor(dt$genre, levels = ord), rating_mean = dt$rating_mean)
      df$sel <- df$genre == input$a_genre
      lab <- names(fd_stat_choices)[match(stat, fd_stat_choices)]
      ggplot(df, aes(genre, rating_mean, fill = sel)) +
        geom_boxplot(outlier.size = 0.5, outlier.alpha = 0.3) +
        coord_flip() +
        scale_fill_manual(values = c(`TRUE` = fd_col$hi, `FALSE` = fd_col$grey), guide = "none") +
        labs(title = "A-1. Movie average ratings by genre",
             subtitle = paste0("Genres ordered by: ", lab, " | selected genre highlighted"),
             x = NULL, y = "Movie average rating") +
        fd_theme()
    })

    output$a_bar <- renderPlot({
      st <- a_stats(); stat <- input$a_stat
      validate(need(nrow(st) > 0, "No movies at this minimum rating count."))
      lab <- names(fd_stat_choices)[match(stat, fd_stat_choices)]
      df <- data.frame(genre = st$genre, value = st[[stat]], n = st$movie_count)
      df$genre <- factor(df$genre, levels = df$genre[order(df$value)])
      df$sel   <- df$genre == input$a_genre
      df$label <- if (stat == "movie_count") fd_n(df$value) else
        sprintf("%.3f  (n=%s)", df$value, fd_n(df$n))
      ggplot(df, aes(genre, value, fill = sel)) +
        geom_col() +
        geom_text(aes(label = label), hjust = -0.05, size = 3.2) +
        coord_flip() +
        scale_y_continuous(expand = expansion(mult = c(0, 0.4))) +
        scale_fill_manual(values = c(`TRUE` = fd_col$hi, `FALSE` = fd_col$grey), guide = "none") +
        labs(title = paste0("A-2. ", lab, " by genre"),
             subtitle = "Sorted; n = number of movies", x = NULL, y = lab) +
        fd_theme()
    })

    output$a_text <- renderUI({
      st <- a_stats(); stat <- input$a_stat; sg <- input$a_genre
      validate(need(nrow(st) > 1, ""))
      lab <- names(fd_stat_choices)[match(stat, fd_stat_choices)]
      fmt <- function(x) if (stat == "movie_count") fd_n(x) else sprintf("%.3f", x)
      hi <- st[which.max(st[[stat]]), ]
      lo <- st[which.min(st[[stat]]), ]
      row <- st[st$genre == sg, , drop = FALSE]
      msg1 <- sprintf("Among movies with at least %s ratings, the genre with the highest %s is %s (%s) and the lowest is %s (%s).",
                      fd_n(as.numeric(input$a_min)), tolower(lab), hi$genre, fmt(hi[[stat]]), lo$genre, fmt(lo[[stat]]))
      msg2 <- if (stat != "movie_count") {
        sprintf("The gap between the top and bottom genre is %.3f rating points, while the typical within-genre IQR is %.2f. Movies inside one genre are rated about as differently from each other as genres differ on average.",
                hi[[stat]] - lo[[stat]], median(st$IQR))
      } else {
        sprintf("Genres differ a lot in size; the typical within-genre IQR of movie ratings is %.2f rating points.", median(st$IQR))
      }
      msg3 <- if (nrow(row) > 0) sprintf("Selected genre (%s): %s movies, median %.3f, IQR %.3f.",
                                          sg, fd_n(row$movie_count), row$median_rating, row$IQR) else NULL
      div(class = "fd-note",
          shiny::tags$p(shiny::tags$b("What the numbers say. "), msg1),
          shiny::tags$p(msg2),
          if (!is.null(msg3)) shiny::tags$p(msg3))
    })

    # ---- user-level
    u_subset <- function(k) {
      x  <- d$uc[top_count >= k & other_count >= k]
      tg <- input$u_tg
      if (!is.null(tg) && tg != "All" && d$has_tg) x <- x[top_genre == tg]
      x
    }
    u_data <- reactive({ u_subset(input$u_min) })

    u_summary <- function(x) {
      df <- x$difference
      list(n = nrow(x), mean = mean(df), median = median(df),
           q1 = unname(quantile(df, 0.25)), q3 = unname(quantile(df, 0.75)),
           pos = mean(df > 0), neg = mean(df < 0), zero = mean(df == 0))
    }

    output$u_cards <- renderUI({
      x <- u_data(); validate(need(nrow(x) > 0, "No users meet this condition."))
      s <- u_summary(x)
      fd_cards(
        fd_card("Comparable users", fd_n(s$n), paste0("min ", input$u_min, " test movie(s) per group")),
        fd_card("Mean difference (Top - Other)", fd_sgn(s$mean), "rating points per user"),
        fd_card("Median difference", fd_sgn(s$median)),
        fd_card("Users rating Top Genre higher", fd_pct(s$pos))
      )
    })

    output$u_hist <- renderPlot({
      x <- u_data(); validate(need(nrow(x) > 0, "No users meet this condition."))
      s <- u_summary(x)
      df <- data.frame(difference = x$difference)
      ggplot(df, aes(difference)) +
        geom_histogram(binwidth = 0.1, boundary = 0, fill = fd_col$with, color = "white") +
        geom_vline(xintercept = 0, linetype = "dashed", color = "grey30") +
        geom_vline(xintercept = s$mean, color = fd_col$hi, linewidth = 0.8) +
        geom_vline(xintercept = s$median, color = "#F9C63D", linewidth = 0.8, linetype = "dotdash") +
        labs(title = "Top Genre minus Other Genres (test ratings, per user)",
             subtitle = sprintf("Red = mean (%+.3f), orange = median (%+.3f), dashed = 0 | Q1 %+.3f, Q3 %+.3f",
                                s$mean, s$median, s$q1, s$q3),
             x = "Mean rating of Top Genre movies - mean rating of Other movies",
             y = "Number of users") +
        fd_theme()
    })

    output$u_rates <- renderPlot({
      x <- u_data(); validate(need(nrow(x) > 0, "No users meet this condition."))
      s <- u_summary(x)
      df <- data.frame(
        group = factor(c("Top Genre higher", "Other Genres higher", "Equal"),
                       levels = c("Top Genre higher", "Other Genres higher", "Equal")),
        rate = c(s$pos, s$neg, s$zero))
      ggplot(df, aes(group, rate, fill = group)) +
        geom_col(width = 0.65) +
        geom_text(aes(label = fd_pct(rate)), vjust = -0.4, size = 4) +
        scale_y_continuous(labels = function(v) paste0(round(100 * v), "%"),
                           expand = expansion(mult = c(0, 0.15))) +
        scale_fill_manual(values = c(fd_col$with, fd_col$hi, fd_col$grey), guide = "none") +
        labs(title = "Share of users by direction of difference", x = NULL, y = "Share of users") +
        fd_theme()
    })

    output$u_tg_n <- renderPlot({
      tu <- d$top_genre_users
      validate(need(!is.null(tu), "Top Genre data not found in shiny_finding_a.rds (run rebuild_and_save.R)."))
      df <- tu[order(tu$user_count), , drop = FALSE]
      df$top_genre <- factor(df$top_genre, levels = df$top_genre)
      df$sel <- df$top_genre == input$u_tg
      ggplot(df, aes(top_genre, user_count, fill = sel)) +
        geom_col() +
        geom_text(aes(label = paste0(fd_n(user_count), "  (", fd_pct(share, 1), ")")), hjust = -0.05, size = 3.2) +
        coord_flip() +
        scale_y_continuous(expand = expansion(mult = c(0, 0.35))) +
        scale_fill_manual(values = c(`TRUE` = fd_col$hi, `FALSE` = fd_col$with), guide = "none") +
        labs(title = "B-1. Users by Top Genre",
             subtitle = "Top Genre selected in the training ratings (all users with 50+ ratings)",
             x = NULL, y = "Number of users") +
        fd_theme()
    })

    output$u_tg_metric_plot <- renderPlot({
      validate(need(d$has_tg, "Top Genre data not found in shiny_finding_a.rds (run rebuild_and_save.R)."))
      k <- input$u_min
      x <- d$uc[top_count >= k & other_count >= k & !is.na(top_genre)]
      df <- as.data.frame(x[, .(users = .N, pos_rate = mean(difference > 0),
                                mean_diff = mean(difference)), by = top_genre])
      validate(need(nrow(df) > 0, "No users meet this condition."))
      met <- input$u_tg_metric
      df$value <- if (met == "pos") df$pos_rate else df$mean_diff
      df <- df[order(df$value), , drop = FALSE]
      df$top_genre <- factor(df$top_genre, levels = df$top_genre)
      df$sel <- df$top_genre == input$u_tg
      df$label <- paste0(if (met == "pos") fd_pct(df$value) else fd_sgn(df$value),
                         "  (n=", fd_n(df$users), ")")
      p <- ggplot(df, aes(top_genre, value, fill = sel)) +
        geom_col() +
        geom_text(aes(label = label, hjust = ifelse(value >= 0, -0.05, 1.05)), size = 3.2) +
        coord_flip() +
        scale_fill_manual(values = c(`TRUE` = fd_col$hi, `FALSE` = fd_col$with), guide = "none") +
        labs(title = if (met == "pos") "B-2. Share of users who rated Top Genre higher (test)"
                     else "B-2. Mean difference, Top - Other (test)",
             subtitle = paste0("By the user's Top Genre | users with ", k, "+ test movies in each group"),
             x = NULL, y = if (met == "pos") "Share of users" else "Mean rating difference") +
        fd_theme()
      if (met == "pos") {
        p + scale_y_continuous(labels = function(v) paste0(round(100 * v), "%"),
                               expand = expansion(mult = c(0, 0.35)))
      } else {
        p + scale_y_continuous(expand = expansion(mult = c(0.1, 0.35)))
      }
    })

    output$u_sens <- renderTable({
      ks <- sort(unique(c(1, 3, 5, input$u_min)))
      rows <- lapply(ks, function(k) {
        x <- u_subset(k)
        if (nrow(x) == 0) return(NULL)
        data.frame(`Min test movies per group` = as.character(k),
                   `Users` = fd_n(nrow(x)),
                   `Mean difference` = fd_sgn(mean(x$difference), 4),
                   `Top Genre higher` = fd_pct(mean(x$difference > 0)),
                   check.names = FALSE)
      })
      do.call(rbind, rows)
    }, striped = TRUE, hover = TRUE)

    output$u_text <- renderUI({
      x <- u_data(); validate(need(nrow(x) > 0, ""))
      s <- u_summary(x)
      div(class = "fd-note",
          shiny::tags$p(shiny::tags$b("What the numbers say. "),
                 sprintf("Among %s comparable users, the genre each user rated relatively highest in the training ratings was rated %s points higher on average in their held-out test ratings than their other genres, and %s of users rated their Top Genre higher.",
                         fd_n(s$n), sprintf("%.3f", s$mean), fd_pct(s$pos))),
          shiny::tags$p(sprintf("The pattern is similar when stricter minimum counts are required (see the table), but users differ a lot: %s of users show the opposite direction. This is a descriptive comparison of observed ratings, not a causal effect or a prediction-model result.", fd_pct(s$neg))))
    })

    # =========================================================== Finding B
    # ---- B-1
    b1_top <- reactive({
      req(input$b1_genre)
      x <- as.data.frame(d$gts[.(input$b1_genre)])
      x <- x[!is.na(x$tag), , drop = FALSE]
      met <- input$b1_metric
      other <- if (met == "tag_count") "movie_count" else "tag_count"
      x <- x[order(-x[[met]], -x[[other]]), , drop = FALSE]
      list(all = x, top = head(x, input$b1_n))
    })

    output$b1_plot <- renderPlot({
      r <- b1_top(); top <- r$top
      validate(need(nrow(top) > 0, "No tag data for this genre."))
      lev <- rev(top$tag)
      long <- rbind(
        data.frame(tag = top$tag, metric = "Tag applications (times used)", value = top$tag_count),
        data.frame(tag = top$tag, metric = "Movies with the tag", value = top$movie_count))
      long$tag <- factor(long$tag, levels = lev)
      long$metric <- factor(long$metric, levels = c("Tag applications (times used)", "Movies with the tag"))
      ggplot(long, aes(tag, value, fill = metric)) +
        geom_col(show.legend = FALSE) +
        geom_text(aes(label = fd_n(value)), hjust = -0.1, size = 3.2) +
        coord_flip() +
        facet_wrap(~metric, scales = "free_x") +
        scale_y_continuous(expand = expansion(mult = c(0, 0.25))) +
        scale_fill_manual(values = c(fd_col$with, fd_col$hi)) +
        labs(title = paste0("B-1. Top ", nrow(top), " tags in ", input$b1_genre),
             subtitle = paste0("Ordered by: ",
                               if (input$b1_metric == "tag_count") "tag applications" else "number of movies"),
             x = NULL, y = NULL) +
        fd_theme()
    })

    output$b1_text <- renderUI({
      r <- b1_top(); x <- r$all; n <- input$b1_n
      validate(need(nrow(x) > 0, ""))
      top_a <- head(x$tag[order(-x$tag_count)], n)
      top_m <- head(x$tag[order(-x$movie_count)], n)
      ov <- length(intersect(top_a, top_m))
      t1 <- x[which.max(x$tag_count), ]
      t2 <- x[which.max(x$movie_count), ]
      div(class = "fd-note",
          shiny::tags$p(shiny::tags$b("What the numbers say. "),
                 sprintf("Most used tag in %s: \"%s\" (%s applications in %s movies). Tag appearing in the most movies: \"%s\" (%s movies, %s applications).",
                         input$b1_genre, t1$tag, fd_n(t1$tag_count), fd_n(t1$movie_count),
                         t2$tag, fd_n(t2$movie_count), fd_n(t2$tag_count))),
          shiny::tags$p(sprintf("Only %d of the top %d tags by applications are also in the top %d by number of movies: a tag that is used a lot is not necessarily spread across many movies.",
                         ov, n, n)))
    })

    output$b1_table <- renderTable({
      top <- b1_top()$top
      validate(need(nrow(top) > 0, ""))
      data.frame(Rank = seq_len(nrow(top)),
                 Tag = top$tag,
                 `Tag applications` = fd_n(top$tag_count),
                 `Movies with the tag` = fd_n(top$movie_count),
                 `Applications per tagged movie` = sprintf("%.2f", top$applications_per_movie),
                 check.names = FALSE)
    }, striped = TRUE, hover = TRUE)

    # ---- B-2
    movie_choices <- function(g) {
      x <- d$ratings_df[d$ratings_df$genre == g, , drop = FALSE]
      x <- x[order(-x$rating_count), , drop = FALSE]
      setNames(as.character(x$movieId),
               sprintf("%s  [%s ratings]", x$title, fd_n(x$rating_count)))
    }

    observeEvent(input$b2_genre, {
      ch <- movie_choices(input$b2_genre)
      sel_a <- if ("296" %in% ch) "296" else if (length(ch) >= 1) unname(ch[1]) else NULL
      sel_b <- if ("79132" %in% ch) "79132" else if (length(ch) >= 2) unname(ch[2]) else sel_a
      updateSelectizeInput(session, "b2_a", choices = ch, selected = sel_a, server = TRUE)
      updateSelectizeInput(session, "b2_b", choices = ch, selected = sel_b, server = TRUE)
    })

    movie_info <- function(mid, g) {
      tt <- as.data.frame(d$mtop[.(mid)])
      tt <- tt[!is.na(tt$tag), , drop = FALSE]
      tt <- tt[order(-tt$tag_count), , drop = FALSE]
      rdf <- d$ratings_df
      r <- rdf[rdf$movieId == mid & rdf$genre == g, , drop = FALSE]
      u <- d$movie_unique
      uq <- u$unique_tags[u$movieId == mid & u$genre == g]
      tot <- NA_real_
      if (!is.null(d$mts)) {
        j <- match(mid, d$mts$movieId)
        if (!is.na(j)) tot <- d$mts$total_tags[j]
      }
      list(mid = mid,
           title = if (nrow(r) > 0) r$title[1] else paste("movieId", mid),
           tags = tt,
           total_tags = tot,
           unique_tags = if (length(uq) > 0) uq[1] else NA_integer_,
           rating_count = if (nrow(r) > 0) r$rating_count[1] else NA_integer_,
           rating_mean = if (nrow(r) > 0) r$rating_mean[1] else NA_real_)
    }

    b2_bar <- function(info, n, color) {
      tt <- head(info$tags, n)
      validate(need(nrow(tt) > 0, "No tag data for this movie."))
      tt$tag <- factor(tt$tag, levels = rev(tt$tag))
      ggplot(tt, aes(tag, tag_count)) +
        geom_col(fill = color) +
        geom_text(aes(label = fd_n(tag_count)), hjust = -0.1, size = 3.3) +
        coord_flip() +
        scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
        labs(title = info$title, subtitle = paste0("Top ", nrow(tt), " tags"),
             x = NULL, y = "Tag applications") +
        fd_theme()
    }

    b2_a_info <- reactive({ req(input$b2_a, input$b2_genre); movie_info(as.integer(input$b2_a), input$b2_genre) })
    b2_b_info <- reactive({ req(input$b2_b, input$b2_genre); movie_info(as.integer(input$b2_b), input$b2_genre) })

    output$b2_plot_a <- renderPlot({ b2_bar(b2_a_info(), input$b2_n, fd_col$with) })
    output$b2_plot_b <- renderPlot({ b2_bar(b2_b_info(), input$b2_n, fd_col$hi) })

    output$b2_cards <- renderUI({
      a <- b2_a_info(); b <- b2_b_info()
      mk <- function(info, lab) {
        tot <- info$total_tags
        topn <- sum(head(info$tags$tag_count, input$b2_n))
        fd_card(paste0(lab, ": ", info$title),
                paste0(ifelse(is.na(tot), "-", fd_n(tot)), " tag applications"),
                sprintf("%s unique tags | %s ratings, mean rating %s | top-%d tags = %s of all applications",
                        ifelse(is.na(info$unique_tags), "-", fd_n(info$unique_tags)),
                        ifelse(is.na(info$rating_count), "-", fd_n(info$rating_count)),
                        fd_f(info$rating_mean, 2), min(input$b2_n, nrow(info$tags)),
                        if (is.na(tot)) "-" else fd_pct(topn / tot, 1)))
      }
      fd_cards(mk(a, "A"), mk(b, "B"))
    })

    output$b2_text <- renderUI({
      a <- b2_a_info(); b <- b2_b_info(); n <- input$b2_n
      ta <- head(a$tags$tag, n); tb <- head(b$tags$tag, n)
      shared <- intersect(ta, tb)
      msg <- if (identical(a$mid, b$mid)) {
        "Movie A and Movie B are the same movie. Pick two different movies to compare."
      } else if (length(shared) == 0) {
        sprintf("The two movies share none of their top %d tags, although both are %s movies.", n, input$b2_genre)
      } else {
        sprintf("Shared top-%d tags: %s. All other top tags differ, although both are %s movies.",
                n, paste(shared, collapse = ", "), input$b2_genre)
      }
      div(class = "fd-note",
          shiny::tags$p(shiny::tags$b("What the numbers say. "), msg),
          shiny::tags$p("Unique tags counts different tag spellings (e.g. \"tarantino\" and \"quentin tarantino\" count separately), so a larger number does not mean proportionally more distinct characteristics. Two movies are only an illustration, not a statement about the whole genre."))
    })

    # ---- B-3
    b3_stats <- reactive({
      req(input$b3_genre)
      x <- as.data.frame(d$gts[.(input$b3_genre)])
      x[!is.na(x$tag), , drop = FALSE]
    })

    observeEvent(input$b3_genre, {
      x <- b3_stats()
      x <- x[order(-x$tag_count), , drop = FALSE]
      ch <- setNames(x$tag, sprintf("%s  [%s uses | %s movies]", x$tag, fd_n(x$tag_count), fd_n(x$movie_count)))
      sel <- if ("twist ending" %in% x$tag) "twist ending" else x$tag[1]
      updateSelectizeInput(session, "b3_tag", choices = ch, selected = sel, server = TRUE)
    })

    output$b3_cards <- renderUI({
      req(input$b3_tag)
      x <- b3_stats(); row <- x[x$tag == input$b3_tag, , drop = FALSE]
      validate(need(nrow(row) > 0, ""))
      rank_a <- sum(x$tag_count > row$tag_count) + 1
      rank_m <- sum(x$movie_count > row$movie_count) + 1
      fd_cards(
        fd_card("Tag applications", fd_n(row$tag_count), paste0("rank #", fd_n(rank_a), " of ", fd_n(nrow(x)), " tags in ", input$b3_genre)),
        fd_card("Movies with the tag", fd_n(row$movie_count), paste0("rank #", fd_n(rank_m))),
        fd_card("Applications per tagged movie", sprintf("%.2f", row$applications_per_movie), "tag applications / movies")
      )
    })

    output$b3_plot <- renderPlot({
      req(input$b3_tag)
      x <- b3_stats()
      top <- head(x[order(-x$tag_count), , drop = FALSE], 150)
      selrow <- x[x$tag == input$b3_tag, , drop = FALSE]
      validate(need(nrow(selrow) > 0, ""))
      top <- top[top$tag != input$b3_tag, , drop = FALSE]
      ggplot() +
        geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey50") +
        geom_point(data = top, aes(movie_count, tag_count), color = fd_col$grey, size = 2, alpha = 0.8) +
        geom_point(data = selrow, aes(movie_count, tag_count), color = fd_col$hi, size = 4.5) +
        geom_text(data = selrow, aes(movie_count, tag_count, label = tag),
                  color = fd_col$hi, vjust = -1, fontface = "bold") +
        scale_x_log10(labels = scales::comma) +
        scale_y_log10(labels = scales::comma) +
        labs(title = paste0("B-3. Tag applications vs. number of movies (", input$b3_genre, ")"),
             subtitle = "Grey = 150 most used tags | dashed line = 1 application per movie | log scales",
             x = "Number of movies with the tag", y = "Tag applications") +
        fd_theme()
    })

    output$b3_text <- renderUI({
      req(input$b3_tag)
      x <- b3_stats(); row <- x[x$tag == input$b3_tag, , drop = FALSE]
      validate(need(nrow(row) > 0, ""))
      med <- median(x$applications_per_movie)
      div(class = "fd-note",
          shiny::tags$p(shiny::tags$b("What the numbers say. "),
                 sprintf("In %s, \"%s\" was applied %s times across %s movies, i.e. %.2f applications per tagged movie (median over all %s tags of this genre: %.2f).",
                         input$b3_genre, row$tag, fd_n(row$tag_count), fd_n(row$movie_count),
                         row$applications_per_movie, fd_n(nrow(x)), med)),
          shiny::tags$p("A high value means the tag is repeated many times on the movies that carry it (often a few heavily tagged films), not that it describes most movies of the genre."))
    })

    # =========================================================== Finding C
    observeEvent(input$c_genre, {
      g <- input$c_genre
      opts <- as.data.frame(d$topt[.(g)])
      opts <- opts[!is.na(opts$tag), , drop = FALSE]
      opts <- opts[order(-opts$tagged_movie_count), , drop = FALSE]
      ch <- setNames(opts$tag, sprintf("%s  [%s movies]", opts$tag, fd_n(opts$tagged_movie_count)))
      sel <- if ("thought-provoking" %in% opts$tag) "thought-provoking" else opts$tag[1]
      updateSelectizeInput(session, "c_tag", choices = ch, selected = sel, server = TRUE)
    })

    c_res <- reactive({
      req(input$c_genre, input$c_tag)
      g <- input$c_genre; tg <- input$c_tag; mn <- as.numeric(input$c_min)

      rt  <- d$ratings[genre == g & rating_count >= mn]
      ids <- d$mtags[.(g, tg), movieId, nomatch = 0L]
      rt[, has_tag := movieId %in% ids]
      rt[, band := cut(rating_count, breaks = c(20, 100, 500, 2000, Inf),
                       labels = c("20-99", "100-499", "500-1,999", "2,000+"), right = FALSE)]
      df <- as.data.frame(rt)

      one <- function(flag) {
        s <- df[df$has_tag == flag, , drop = FALSE]
        if (nrow(s) == 0) return(list(n = 0L, mean = NA_real_, median = NA_real_, q1 = NA_real_,
                                      q3 = NA_real_, iqr = NA_real_, cnt = NA_real_))
        list(n = nrow(s), mean = mean(s$rating_mean), median = median(s$rating_mean),
             q1 = unname(quantile(s$rating_mean, 0.25)), q3 = unname(quantile(s$rating_mean, 0.75)),
             iqr = IQR(s$rating_mean), cnt = median(s$rating_count))
      }
      w <- one(TRUE); wo <- one(FALSE)

      strat <- do.call(rbind, lapply(levels(df$band), function(b) {
        s  <- df[!is.na(df$band) & df$band == b, , drop = FALSE]
        sw <- s[s$has_tag, , drop = FALSE]; so <- s[!s$has_tag, , drop = FALSE]
        data.frame(band = b, n_with = nrow(sw), n_without = nrow(so),
                   mean_with = if (nrow(sw) > 0) mean(sw$rating_mean) else NA_real_,
                   mean_without = if (nrow(so) > 0) mean(so$rating_mean) else NA_real_,
                   stringsAsFactors = FALSE)
      }))
      strat$gap   <- strat$mean_with - strat$mean_without
      strat$total <- strat$n_with + strat$n_without
      strat <- strat[strat$total > 0, , drop = FALSE]
      ok <- !is.na(strat$gap)
      wdiff <- if (any(ok)) weighted.mean(strat$gap[ok], strat$total[ok]) else NA_real_

      list(df = df, w = w, wo = wo, strat = strat, wdiff = wdiff,
           mean_diff = w$mean - wo$mean, median_diff = w$median - wo$median,
           genre = g, tag = tg, min = mn)
    })

    output$c_cards <- renderUI({
      r <- c_res()
      fd_cards(
        fd_card("Movies with the tag", fd_n(r$w$n), paste0("\"", r$tag, "\" recorded")),
        fd_card("Movies without the tag", fd_n(r$wo$n), "other tags recorded, this one not"),
        fd_card("Mean difference (with - without)", fd_sgn(r$mean_diff), "simple comparison"),
        fd_card("Weighted difference by rating-count band", fd_sgn(r$wdiff), "similar rating volume")
      )
    })

    output$c_box <- renderPlot({
      r <- c_res(); df <- r$df
      validate(need(nrow(df) > 0, "No movies for this genre and minimum rating count."))
      lab_w  <- sprintf("Tag recorded\n(n = %s)", fd_n(r$w$n))
      lab_wo <- sprintf("Tag not recorded\n(n = %s)", fd_n(r$wo$n))
      df$group <- factor(ifelse(df$has_tag, lab_w, lab_wo), levels = c(lab_w, lab_wo))
      ggplot(df, aes(group, rating_mean, fill = group)) +
        geom_boxplot(outlier.alpha = 0.3, outlier.size = 0.6, width = 0.55) +
        stat_summary(fun = mean, geom = "point", shape = 23, size = 3.5, fill = "white") +
        scale_fill_manual(values = setNames(c(fd_col$with, fd_col$grey), c(lab_w, lab_wo)), guide = "none") +
        labs(title = paste0("C-1. Movie average ratings: \"", r$tag, "\" in ", r$genre),
             subtitle = paste0("Movies with ", fd_n(r$min), "+ ratings | white diamond = group mean"),
             x = NULL, y = "Movie average rating") +
        fd_theme()
    })

    output$c_strat <- renderPlot({
      r <- c_res(); s <- r$strat
      s <- s[!is.na(s$gap), , drop = FALSE]
      validate(need(nrow(s) > 0, "Both groups are needed in at least one rating-count band."))
      s$band  <- factor(s$band, levels = c("20-99", "100-499", "500-1,999", "2,000+"))
      s$small <- ifelse(s$n_with < 10, "Fewer than 10 tagged movies", "10+ tagged movies")
      s$label <- sprintf("%s\n(%s tagged / %s not)", sprintf("%+.3f", s$gap), fd_n(s$n_with), fd_n(s$n_without))
      ggplot(s, aes(band, gap, fill = small)) +
        geom_col(width = 0.6) +
        geom_hline(yintercept = 0, color = "grey30") +
        geom_text(aes(label = label, vjust = ifelse(gap >= 0, -0.2, 1.1)), size = 3.3) +
        scale_y_continuous(expand = expansion(mult = c(0.2, 0.25))) +
        scale_fill_manual(values = c("Fewer than 10 tagged movies" = fd_col$grey, "10+ tagged movies" = fd_col$with),
                          name = NULL) +
        labs(title = "C-2. Difference within rating-count bands",
             subtitle = "Mean rating (tag recorded) - mean rating (tag not recorded)",
             x = "Ratings per movie", y = "Difference in mean movie rating") +
        fd_theme()
    })

    output$c_table <- renderTable({
      r <- c_res()
      validate(need(r$w$n + r$wo$n > 0, "No movies for this genre and minimum rating count."))
      f <- function(x) fd_f(x, 3)
      data.frame(
        Statistic = c("Number of movies", "Mean rating", "Median rating", "Q1", "Q3", "IQR",
                      "Median ratings per movie"),
        `Tag recorded` = c(fd_n(r$w$n), f(r$w$mean), f(r$w$median), f(r$w$q1), f(r$w$q3), f(r$w$iqr),
                           ifelse(is.na(r$w$cnt), "-", fd_n(round(r$w$cnt)))),
        `Tag not recorded` = c(fd_n(r$wo$n), f(r$wo$mean), f(r$wo$median), f(r$wo$q1), f(r$wo$q3), f(r$wo$iqr),
                               ifelse(is.na(r$wo$cnt), "-", fd_n(round(r$wo$cnt)))),
        `Difference (with - without)` = c("", fd_sgn(r$mean_diff), fd_sgn(r$median_diff), "", "", "", ""),
        check.names = FALSE)
    }, striped = TRUE, hover = TRUE)

    output$c_strat_table <- renderTable({
      s <- c_res()$strat
      validate(need(nrow(s) > 0, ""))
      data.frame(`Ratings per movie` = s$band,
                 `Movies (tag recorded)` = fd_n(s$n_with),
                 `Movies (not recorded)` = fd_n(s$n_without),
                 `Mean (recorded)` = fd_f(s$mean_with),
                 `Mean (not recorded)` = fd_f(s$mean_without),
                 `Difference` = fd_sgn(s$gap),
                 check.names = FALSE)
    }, striped = TRUE, hover = TRUE)

    output$c_text <- renderUI({
      r <- c_res()
      validate(need(r$w$n > 0 && r$wo$n > 0, "At least one movie is needed in each group (try a lower minimum rating count or another tag)."))
      dir <- if (r$mean_diff > 0) "higher" else if (r$mean_diff < 0) "lower" else "the same"
      small <- r$w$n < 10
      div(class = "fd-note",
          shiny::tags$p(shiny::tags$b("What the numbers say. "),
                 sprintf("Among %s movies with %s+ ratings, movies with the tag \"%s\" (n = %s) have a %s average rating than movies without it (n = %s): mean difference %s, median difference %s.",
                         r$genre, fd_n(r$min), r$tag, fd_n(r$w$n), dir, fd_n(r$wo$n),
                         fd_sgn(r$mean_diff), fd_sgn(r$median_diff))),
          shiny::tags$p(sprintf("Comparing only movies with similar numbers of ratings (bands weighted by band size), the difference is %s.", fd_sgn(r$wdiff))),
          if (small) shiny::tags$p(shiny::tags$b("Caution: "), "very few movies carry this tag, so the numbers are unstable."),
          shiny::tags$p("This is a descriptive association, not a causal effect. \"Not recorded\" means nobody recorded the tag, not that the movie lacks that feature. Tagged movies tend to have many more ratings, so the raw gap shrinks when rating volume is taken into account."))
    })

  })
}
