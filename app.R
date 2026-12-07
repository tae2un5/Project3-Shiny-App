
library(shiny)
source("pca_module.R")       # PCA tab (shoe photos, PCA, validation)
source("data1_module.R")   # Data1 tab (full analysis + Findings A/B/C)
source("ai_module.R")      # AI tab (ethics, AI vs. us, reflection, contribution)
source("data2_module.R")   # Data2 tab (teammate's module, restyled)

# ==========================================
# 1. Tab Information
# ==========================================

tab_info <- data.frame(
  id = c("pca", "data1", "data2", "ai"),
  
  name = c("PCA", "Data1", "Data2", "AI"),
  
  ingredient = c(
    "cheese", "tomato", "pickle", "patty"
  ),
  
  title = c(
    "Principal Component Analysis",
    "Beyond Genres: Full Analysis",
    "Subtitles & Dialogue",
    "AI Use & Contributions"
  ),
  
  description = c(
    "Search 2,000 shoe photos by their PCA scores, and test which principal components actually separate boots, sandals, shoes and slippers.",
    "Do audience tags predict a viewer's taste better than genres? Explore the data, then see a per-user prediction test on 1,000 viewers.",
    "What do movie subtitles say about a film? Compare dialogue with genres and tags, and find look-alike movies.",
    "Ethics statement, what AI did vs. what we did on each tab, team reflections and contributions."
  ),
  
  color = c(
    "#F9C63D",
    "#CC2027",
    "#48945C",
    "#70483C"
  ),
  
  stringsAsFactors = FALSE
)


# ==========================================
# 2. Burger Navigation Function
# ==========================================

burger_menu <- function(compact = FALSE,
                        selected = NULL) {
  
  div(
    class = if (compact) {
      "burger burger-small"
    } else {
      "burger burger-large"
    },
    
    # Top bun
    
    shiny::tags$img(
      src = "images_trimmed/bun_top.png",
      class = "burger-layer bun"
    ),
    
    # Four ingredients
    
    lapply(seq_len(nrow(tab_info)), function(i) {
      
      info <- tab_info[i, ]
      
      selected_class <- if (
        !is.null(selected) &&
        selected == info$id
      ) {
        " selected"
      } else {
        ""
      }
      
      shiny::tags$button(
        type = "button",
        
        class = paste0(
          "ingredient ",
          info$ingredient,
          selected_class
        ),
        
        `data-tab` = info$id,
        `aria-label` = info$name,
        
        shiny::tags$img(
          src = paste0(
            "images_trimmed/",
            info$ingredient,
            ".png"
          ),
          class = "burger-layer"
        ),
        
        span(
          class = "tab-label",
          info$name
        )
      )
    }),
    
    # Bottom bun
    
    shiny::tags$img(
      src = "images_trimmed/bun_bottom.png",
      class = "burger-layer bun bottom-bun"
    )
  )
}


# ==========================================
# 3. Preview Card Function
# ==========================================

# ---- hover preview content (matches each tab) --------------------------------
pv_bar <- function(label, value, pct, color) {
  div(class = "pv-row",
      span(class = "pv-label", label),
      div(class = "pv-track", div(class = "pv-fill",
          style = paste0("width:", pct, "%;background:", color, ";"))),
      span(class = "pv-val", value))
}
pv_chips <- function(...) div(class = "pv-chips", lapply(c(...), function(x) span(x)))

preview_body <- function(id) {
  if (id == "data1") {
    div(class = "preview-image pv-body",
      div(class = "pv-head", "Test RMSE (lower is better)"),
      pv_bar("Baseline", "0.906", 100, "#9CA3AF"),
      pv_bar("Genre",    "0.893", 98.6, "#F9C63D"),
      pv_bar("Tag",      "0.840", 92.8, "#CC2027"),
      pv_bar("Genre+Tag","0.837", 92.5, "#70483C"),
      div(class = "pv-note", "Tags cut error 5.9% vs genre (1,000 users)"),
      pv_chips("Overview", "Genres & Tags", "Tag Features", "Experiment", "Selection", "Results"))
  } else if (id == "pca") {
    p <- pca_preview()
    div(class = "preview-image pv-body",
      div(class = "pv-head", sprintf("Test accuracy on %d unseen photos", p$n_test)),
      pv_bar("Original", sprintf("%.1f%%", 100 * p$orig), 100 * p$orig, "#9CA3AF"),
      pv_bar("Best", sprintf("%.1f%%", 100 * p$best), 100 * p$best, "#F9C63D"),
      div(class = "pv-note", sprintf("%s photos, 4 categories", format(p$n_photos, big.mark = ","))),
      pv_chips("Overview", "PC importance", "Validation"))
  } else if (id == "data2") {
    div(class = "preview-image pv-body",
      div(class = "pv-head", "Look-alike overlap @10, by method"),
      pv_bar("Random",   "0.1%", 1, "#9CA3AF"),
      pv_bar("Genre",    "1.9%", 17, "#F9C63D"),
      pv_bar("Subtitle", "6.2%", 54, "#48945C"),
      pv_bar("Tag",      "8.2%", 71, "#CC2027"),
      div(class = "pv-note", "34,290 movies with subtitle text"),
      pv_chips("Coverage", "Dialogue", "Title check", "Genre vs Tags", "Movie Explorer"))
  } else if (id == "ai") {
    div(class = "preview-image pv-body",
      div(class = "pv-head", "What this tab contains"),
      lapply(c("Ethics statement signed by all 5 members",
               "What AI did vs. what we did, per tab",
               "A reflection from each member",
               "Each member's contribution"), function(x)
        div(class = "pv-row", span(class = "pv-label", style = "width:14px;", "\u2022"), span(x))),
      div(class = "pv-note", "Kim Seoyun, Kim Tae Eun, Lee Eunseo, Yang Yoonyeong, Keng Kit Wayne Wee"),
      pv_chips("Ethics", "AI vs. Us", "Reflection", "Contribution"))
  } else {
    div(class = "preview-image", "Analysis Preview")
  }
}

preview_card <- function(i) {
  
  info <- tab_info[i, ]
  
  div(
    id = paste0("preview-", info$id),
    class = "preview-card",
    
    style = paste0(
      "--accent:", info$color, ";"
    ),
    
    div(
      class = "preview-number",
      paste0(
        sprintf("%02d", i),
        " / 04 — ",
        info$name
      )
    ),
    
    h2(info$title),
    
    p(
      class = "preview-description",
      info$description
    ),
    
    preview_body(info$id),
    
    div(
      class = "preview-footer",
      "Click the ingredient to explore →"
    )
  )
}


# ==========================================
# 4. Analysis Page Function
# ==========================================

analysis_page <- function(i) {
  
  info <- tab_info[i, ]
  
  tabPanel(
    title = info$name,
    value = info$id,
    
    div(
      class = "analysis-layout",
      
      # Left sidebar
      
      div(
        class = "analysis-sidebar",
        
        div(
          class = "sidebar-caption",
          "THE DATA BURGER"
        ),
        
        burger_menu(
          compact = TRUE,
          selected = info$id
        ),
        
        div(
          class = "sidebar-caption",
          "Pick a layer. Explore the data."
        )
      ),
      
      # Right content
      
      div(
        class = "analysis-main",
        
        div(
          class = "section-number",
          
          style = paste0(
            "color:", info$color, ";"
          ),
          
          paste0(
            sprintf("%02d", i),
            " / 04 — ",
            info$name
          )
        ),
        
        h1(info$title),
        
        p(
          class = "analysis-description",
          info$description
        ),
        
        div(
          class = "analysis-card",
          
          style = paste0(
            "border-top: 4px solid ",
            info$color, ";"
          ),
          
          if (info$id == "pca") {

            # PCA: shoe-photo PCA module
            pca_ui("pca")

          } else if (info$id == "data1") {

            # Data1: full analysis module
            data1_ui("data1")

          } else if (info$id == "ai") {

            ai_ui("ai")

          } else if (info$id == "data2") {

            # Data2: teammate's analysis module
            data2_ui("data2")

          } else {

            tagList(
              h3(
                paste(info$name, "Content Area")
              ),

              div(
                class = "content-placeholder",
                "Analysis UI will be inserted here."
              )
            )
          }
        )
      )
    )
  )
}


# ==========================================
# 5. UI
# ==========================================

ui <- fluidPage(
  
  shiny::tags$head(
    
    shiny::tags$style(HTML("

      /* ==================================
         Global Style
         ================================== */

      body {
        background: #FFFFFF;
        margin: 0;
        font-family: Arial, sans-serif;
        color: #202124;
      }

      .container-fluid {
        padding: 0;
      }


      /* ==================================
         Header
         ================================== */

      .app-header {
        display: flex;
        align-items: center;
        justify-content: space-between;

        padding: 18px 35px;
        background: #FFFFFF;

        border-bottom: 1px solid #E5E7EB;
      }

      .brand {
  font-size: 32px;
  font-weight: 900;
  color: #CC2027;
  letter-spacing: -1px;
}

/* 로고 이미지 설정 */
.brand-logo {
  width: 220px;
  height: auto;
  display: block;
}

.home-button {
  background: #FFFFFF;
        border: 1px solid #E5E7EB;
        border-radius: 8px;

        padding: 10px 18px;
        font-weight: 600;
      }

      .home-button:hover {
        color: #CC2027;
        border-color: #CC2027;
      }


      /* ==================================
         Landing Page
         ================================== */

      .burger-stage {
        position: relative;
        width: 100%;
        min-height: 850px;
        display: flow-root;
      }

      .burger {
        width: 280px;

        display: flex;
        flex-direction: column;
        align-items: center;

        position: relative;
      }

      .burger-large {
        margin: 80px auto;
      }

      .burger-layer {
        display: block;
        width: 100%;
        height: auto;
      }

      .bun {
        position: relative;
        z-index: 10;
        pointer-events: none;
      }

      .bottom-bun {
        margin-top: -22px;
        z-index: 0;
      }


      /* ==================================
         Ingredients
         ================================== */

      .ingredient {
        position: relative;
        width: 100%;
        margin-top: -22px;

        cursor: pointer;

        background: transparent;
        border: 0;
        padding: 0;

        transition: transform 0.4s ease;
      }

      .cheese {
        z-index: 4;
        --shift-x: 110px;
        --shift-y: -12px;
      }

      .tomato {
        z-index: 3;
        --shift-x: 140px;
        --shift-y: 0px;
      }

      .pickle {
        z-index: 2;
        --shift-x: 150px;
        --shift-y: 12px;
      }

      .patty {
        z-index: 1;
        --shift-x: 120px;
        --shift-y: 24px;
      }

      .burger-large:hover .ingredient,
      .burger-large:focus-within .ingredient {
        transform: translate(
          var(--shift-x),
          var(--shift-y)
        );
      }

      .burger-large .ingredient:hover,
      .burger-large .ingredient:focus-visible {
        transform: translate(
          calc(var(--shift-x) + 20px),
          var(--shift-y)
        ) scale(1.04);

        z-index: 11;
      }


      /* ==================================
         Tab Label
         ================================== */

      .tab-label {
        position: absolute;
        left: 100%;
        top: 50%;

        transform: translateY(-50%);
        margin-left: 20px;

        font-size: 20px;
        font-weight: 700;
        color: #202124;

        white-space: nowrap;
        opacity: 0;
        pointer-events: none;

        transition: opacity 0.3s ease;
      }

      .burger-large:hover .tab-label,
      .burger-large:focus-within .tab-label {
        opacity: 1;
      }


      /* ==================================
         Preview Panel
         ================================== */

      .preview-panel {
        position: absolute;
        top: 100px;
        left: calc(50% + 390px);
        width: 320px;

        pointer-events: none;
      }

      .preview-card {
        display: none;

        background: #FFFFFF;
        border: 1px solid #E5E7EB;
        border-top: 5px solid var(--accent);
        border-radius: 16px;

        padding: 24px;

        box-shadow:
          0 8px 30px rgba(0,0,0,0.07);
      }

      .preview-card.active {
        display: block;
        animation: preview-in 0.3s ease both;
      }

      @keyframes preview-in {

        from {
          opacity: 0;
          transform: translateX(-15px);
        }

        to {
          opacity: 1;
          transform: translateX(0);
        }
      }

      .preview-number {
        color: #888888;
        font-size: 12px;
        font-weight: 700;
        letter-spacing: 1.2px;
      }

      .preview-card h2 {
        font-size: 25px;
        font-weight: 700;
        margin-top: 16px;
        margin-bottom: 12px;
      }

      .preview-description {
        color: #777777;
        font-size: 14px;
        line-height: 1.6;
      }

      .preview-image {
        height: 180px;
        margin-top: 20px;

        display: flex;
        align-items: center;
        justify-content: center;

        background: #F7F8FA;
        border: 1px dashed #D1D5DB;
        border-radius: 10px;

        color: #999999;
        font-size: 13px;
      }

      .pv-body { flex-direction: column; align-items: stretch !important; justify-content: flex-start !important; height: auto !important; padding: 14px; color: #1F2937 !important; gap: 6px; }
      .pv-head { font-size: 12px; font-weight: 700; color: #6B7280; margin-bottom: 4px; }
      .pv-row { display: flex; align-items: center; gap: 8px; font-size: 12px; }
      .pv-label { width: 64px; color: #4B5563; }
      .pv-track { flex: 1; height: 10px; background: #E5E7EB; border-radius: 6px; overflow: hidden; }
      .pv-fill { height: 100%; border-radius: 6px; }
      .pv-val { width: 44px; text-align: right; font-weight: 700; }
      .pv-note { margin-top: 6px; font-size: 12px; font-weight: 600; color: var(--accent); }
      .pv-chips { display: flex; flex-wrap: wrap; gap: 4px; margin-top: 6px; }
      .pv-chips span { font-size: 10.5px; background: #fff; border: 1px solid #E5E7EB; border-radius: 10px; padding: 2px 8px; color: #4B5563; }

      .preview-footer {
        margin-top: 20px;
        padding-top: 16px;

        border-top: 1px solid #E5E7EB;

        font-size: 13px;
        font-weight: 600;
      }


      /* ==================================
         Analysis Page Layout
         ================================== */

      .analysis-layout {
        display: flex;
        min-height: calc(100vh - 85px);
        background: #F7F8FA;
      }

      .analysis-sidebar {
        width: 240px;
        flex-shrink: 0;

        padding: 35px 20px;
        background: #FFFFFF;

        border-right: 1px solid #E5E7EB;
      }

      .sidebar-caption {
        font-size: 11px;
        color: #888888;
        text-align: center;
        letter-spacing: 1px;
      }


      /* ==================================
         Small Burger
         ================================== */

      .burger-small {
        width: 135px;
        margin: 30px 0;
      }

      .burger-small .ingredient {
        margin-top: -10px;
      }

      .burger-small .bottom-bun {
        margin-top: -10px;
      }

      .burger-small .tab-label {
        opacity: 1;
        font-size: 12px;
        margin-left: 8px;
      }

      .burger-small .ingredient:hover,
      .burger-small .ingredient:focus-visible {
        transform: translateX(10px);
        z-index: 11;
      }

      .burger-small .ingredient.selected {
        transform: translateX(10px);
      }

      .burger-small
      .ingredient:not(.selected) {
        opacity: 0.65;
      }

      .burger-small
      .ingredient:not(.selected):hover {
        opacity: 1;
      }


      /* ==================================
         Analysis Content
         ================================== */

      .analysis-main {
        flex: 1;
        min-width: 0;
        padding: 40px;
      }

      .section-number {
        font-size: 13px;
        font-weight: 700;
        letter-spacing: 1px;
      }

      .analysis-main h1 {
        font-size: 34px;
        font-weight: 800;
      }

      .analysis-description {
        color: #777777;
        font-size: 15px;
      }

      .analysis-card {
        background: #FFFFFF;
        border: 1px solid #E5E7EB;
        border-radius: 12px;

        padding: 25px;
        margin-top: 30px;
      }

      .content-placeholder {
        display: flex;
        align-items: center;
        justify-content: center;

        min-height: 350px;

        border: 1px dashed #D1D5DB;
        background: #F7F8FA;
        border-radius: 10px;

        color: #999999;
      }


      /* ==================================
         Responsive Layout
         ================================== */

      @media (max-width: 1500px) {

        .burger-large {
          margin-left:
            max(30px, calc(35% - 140px));

          margin-right: 0;
        }

        .preview-panel {
          left: calc(35% + 390px);
          width:
            min(320px, calc(65% - 405px));
        }
      }

      @media (max-width: 1100px) {

        .preview-panel {
          position: relative;
          top: auto;
          left: auto;

          width: min(320px, 90%);
          margin: 20px auto;
        }

        .analysis-sidebar {
          width: 205px;
          padding: 25px 12px;
        }

        .analysis-main {
          padding: 25px;
        }
      }

      @media (max-width: 650px) {

        .analysis-layout {
          flex-direction: column;
        }

        .analysis-sidebar {
          width: 100%;
        }

        .burger-small {
          margin: 20px auto;
        }

        .burger-large {
          width: 160px;
          margin: 40px 20px;
        }

        .burger-large .ingredient {
          --shift-x: 45px;
          --shift-y: 0px;
          margin-top: -10px;
        }

        .burger-large .bottom-bun {
          margin-top: -10px;
        }

        .burger-large .tab-label {
          font-size: 14px;
          margin-left: 8px;
        }
      }

    ")),
    
    # ========================================
    # JavaScript
    # ========================================
    
    shiny::tags$script(HTML("

      document.addEventListener(
        'DOMContentLoaded',
        function() {

          const ingredients =
            document.querySelectorAll(
              '.ingredient'
            );

          const cards =
            document.querySelectorAll(
              '.preview-card'
            );

          function hidePreviews() {

            cards.forEach(function(card) {
              card.classList.remove('active');
            });

          }

          ingredients.forEach(function(item) {

            const tab =
              item.getAttribute('data-tab');

            // Landing page preview

            if (
              item.closest('.burger-large')
            ) {

              function showPreview() {

                hidePreviews();

                const preview =
                  document.getElementById(
                    'preview-' + tab
                  );

                if (preview) {
                  preview.classList.add('active');
                }

              }

              item.addEventListener(
                'mouseenter',
                showPreview
              );

              item.addEventListener(
                'focus',
                showPreview
              );

            }

            // Click navigation

            item.addEventListener(
              'click',
              function() {

                hidePreviews();

                Shiny.setInputValue(
                  'burger_click',
                  tab,
                  {priority: 'event'}
                );

                item.blur();

              }
            );

          });

          document
            .querySelector('.burger-large')
            .addEventListener(
              'mouseleave',
              hidePreviews
            );

        }
      );

    "))
  ),
  
  
  # ==========================================
  # Header
  # ==========================================
  
  div(
    class = "app-header",
    
    div(
      class = "brand",
      
      shiny::tags$img(
        src = "five_guys_logo.png",
        class = "brand-logo",
        alt = "Five Guys"
      )
    ),
    actionButton(
      inputId = "home_button",
      label = "Home",
      class = "home-button"
    )
  ),
  
  
  # ==========================================
  # Main Navigation
  # ==========================================
  
  tabsetPanel(
    id = "main_tabs",
    type = "hidden",
    selected = "home",
    
    # Home Page
    
    tabPanel(
      title = "Home",
      value = "home",
      
      div(
        class = "burger-stage",
        
        burger_menu(compact = FALSE),
        
        div(
          class = "preview-panel",
          
          lapply(
            seq_len(nrow(tab_info)),
            preview_card
          )
        )
      )
    ),
    
    # Four Analysis Pages
    
    analysis_page(1),
    analysis_page(2),
    analysis_page(3),
    analysis_page(4)
  )
)


# ==========================================
# 6. Server
# ==========================================

server <- function(input, output, session) {

  # Data2 tab server logic
  pca_server("pca")
  ai_server("ai")
  data1_server("data1")
  data2_server("data2")
  
  # Ingredient click
  
  observeEvent(input$burger_click, {
    
    req(
      input$burger_click %in% tab_info$id
    )
    
    updateTabsetPanel(
      session = session,
      inputId = "main_tabs",
      selected = input$burger_click
    )
    
  })
  
  
  # Return to Home
  
  observeEvent(input$home_button, {
    
    updateTabsetPanel(
      session = session,
      inputId = "main_tabs",
      selected = "home"
    )
    
  })
}


# ==========================================
# 7. Run App
# ==========================================

shinyApp(ui, server)
