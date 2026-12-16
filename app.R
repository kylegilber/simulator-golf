library(shiny)
library(dplyr)
library(data.table)
library(stringr)
library(ggplot2)
library(showtext)
library(sysfonts)
library(bslib)
library(tidyr)
library(ggiraph)

font_add(
  family = "Yuyu",
  regular = "www/fonts/Yuyu-Regular.ttf"
)

font_add(
  family = "Yuyu Short",
  regular = "www/fonts/YuyuShort-Regular.ttf"
)

is_autoputt <- function(x) {
  str_detect(x, regex("autoputt", ignore_case = TRUE))
}

is_scramble <- function(x) {
  str_detect(x, regex("scramble|shamble", ignore_case = TRUE))
}

distinctions <- c(
  "Timestamp",
  "Starting Distance To Pin (yd)",
  "Starting Distance To Pin (m)"
)

hcp_button <- function(id, label, value) {
  actionButton(
    class = "card-btn",
    inputId = id,
    div(
      class = "card-row",
      p(label, class = "card-text"),
      div(
        class = "text-box",
        p(value, class = "card-num")
      )
    )
  )
}

get_hcp_rounds <- function(rounds) {
  data <- rounds %>% 
    slice_head(n = 20)
  
  n_best <- min(8, max(4, floor(0.4 * nrow(data))))
  
  data %>% 
    slice_min(
      Differential,
      n = n_best,
      with_ties = FALSE
    ) %>% 
    arrange(desc(`Registration Data`))
}

calculate_hcp <- function(rounds) {
  round(mean(rounds$Differential), 1)
}

get_hcp_info <- function(rounds) {
  hcp_rounds <- get_hcp_rounds(rounds)
  
  list(
    rounds = hcp_rounds,
    hcp = calculate_hcp(hcp_rounds)
  )
}

format_table <- function(df) {
  df %>% 
    mutate(
      across(
        where(is.numeric) & !all_of(c("ROUND", "SCORE")),
        ~ ifelse(is.na(.), "", ifelse(. > 0, paste0("+", .), as.character(.)))
      ),
      across(
        everything(),
        ~ replace(.x, is.na(.x), "")
      )
    )
}

make_table <- function(df, format = TRUE) {
  if (format) {
    df <- format_table(df)
  }
  
  tags$table(
    class = "rounds-table table-text",
    tags$thead(
      tags$tr(
        lapply(names(df), tags$th)
      )
    ),
    
    tags$tbody(
      lapply(seq_len(nrow(df)), function(i) {
        tags$tr(
          lapply(df[i, ], function(x) {
            tags$td(as.character(x))
          })
        )
      })
    )
  )
}

lie_map <- c(
  concrete = "Concrete",
  deeprough = "Deep",
  fairway = "Fairway",
  green = "Green",
  pinestraw = "Pine",
  rough = "Rough",
  sand = "Sand",
  semirough = "Semi",
  tee = "Tee"
)

round_data <- fread("tournament_scorecard_data.csv")
shot_data <- fread("shot_data.csv") %>% 
  mutate(
    `Starting Lie` = lie_map[`Starting Lie`],
    Date = format(as.POSIXct(Timestamp), "%m/%d/%Y")
  )

round_data <- shot_data %>%
  filter(Hole == 1, `Finishing Lie` == "holeCup") %>% 
  group_by(Tournament) %>% 
  arrange(Timestamp) %>% 
  mutate(
    Round = row_number()
  ) %>% 
  ungroup() %>% 
  select("Date", "Tournament", "Round") %>% 
  left_join(round_data, by = c("Tournament", "Round")) %>% 
  arrange(desc(`Registration Data`)) %>% 
  mutate(Tournament = str_remove(Tournament, "\\[.*"))

history <- round_data %>%
  arrange(desc(Date), desc(Round)) %>% 
  select(
    EVENT = "Tournament",
    TOUR = "Tour",
    DATE = "Date",
    ROUND = "Round",
    SCORE = "Score (Gross)",
    GROSS = "To Par (Gross)",
    NET = "To Par (Net)"
  )

autoputt <- all(
  is_autoputt(round_data$Tour[!is.na(round_data$Tour)])
)

colors <- if (autoputt) {
  list(
    primary = "#0D0C0D",
    secondary = "#1B1A1A",
    tertiary = "#383838",
    highlight = "#2B2A2A",
    accent = "#246ED0",
    accent_dark = "#123564"
  )
} else {
  list(
    primary = "#0D0C0D",
    secondary = "#1B1A1A",
    tertiary = "#383838",
    highlight = "#2B2A2A",
    accent = "#D03F25",
    accent_dark = "#641E12"
  )
}

if (autoputt) {
  
  round_data <- round_data %>% 
    mutate(
      Tour = str_remove(Tour, " AutoPutt.*")
    )
  
} else {
  
  autoputt_rounds <- round_data %>% 
    drop_na() %>% 
    filter(
      Tee != "Par3",
      is_autoputt(Tour))
  aputt <- get_hcp_info(autoputt_rounds)
  
  putts <- shot_data %>% 
    filter(
      `Starting Lie` == "Green",
      `Carry (yd)` == 0,
      Gimme == 0,
      !is_autoputt(Tournament),
      !(`Total Distance (yd)` < 1.66 & `Finishing Lie` == "holeCup"),
      !(is_scramble(Tournament) & `Starting Distance To Pin (yd)` == 0)
    ) %>% 
    arrange(Timestamp) %>% 
    distinct(across(-Timestamp), .keep_all = TRUE) %>% 
    distinct(across(-distinctions), .keep_all = TRUE) %>% 
    arrange(desc(Timestamp)) %>% 
    mutate(
      `Starting Distance To Pin (yd)` = if_else(
        !near(
          `Starting Distance To Pin (yd)`,
          `Total Distance (yd)`,
          tol = 0.1),
        `Total Distance (yd)`,
        `Starting Distance To Pin (yd)`
      )
    )
  
  putt_map <- putts %>% 
    mutate(
      Bucket = cut(
        `Starting Distance To Pin (yd)` * 3,
        breaks = c(5, 10, 15, 20, Inf),
        labels = c("5-10", "10-15", "15-20", "20+")
      )
    ) %>% 
    group_by(Bucket) %>% 
    summarise(
      Count = n(),
      `Made#` = sum(`Finishing Lie` == "holeCup"),
      `Missed#` = Count - `Made#`,
      Made = `Made#` / Count,
      Missed = 1 - Made,
      .groups = "drop"
    ) %>% 
    filter(!is.na(Bucket)) %>% 
    pivot_longer(
      c(Made, Missed),
      names_to = "Result",
      values_to = "%"
    )
  
  center <- tibble(
    Bucket = "0-5",
    Count = 150,
    Result = "Center",
    `%` = 1
  )
  
  putt_map <- bind_rows(center, putt_map) %>% 
    mutate(
      Bucket = factor(
        Bucket,
        levels = c(
          "0-5", "5-10", "10-15", "15-20", "20+"
        )
      ),
      Result = factor(
        Result,
        levels = c("Made", "Missed", "Center")
      )
    )
  
  buckets <- putt_map %>% 
    distinct(Bucket, Count) %>% 
    arrange(Bucket) %>% 
    mutate(
      xmax = cumsum(Count),
      xmin = lag(xmax, default = 0)
    )
  
  putt_plot <- putt_map %>% 
    left_join(buckets, by = c("Bucket", "Count")) %>% 
    group_by(Bucket) %>% 
    mutate(
      ymax = cumsum(`%`),
      ymin = lag(ymax, default = 0),
      tooltip = paste0(
        "Range: ", Bucket, " ft",
        "<br>Putts: ", Count,
        "<br>", scales::percent(`%`, accuracy = 1),
        " ", Result
      )
    ) %>% 
    ungroup()
  
  putt_plot$tooltip[putt_plot$Result == "Center"] <- NA
}

par3 <- get_hcp_info(
  round_data %>% filter(Tee == "Par3")
)

combo_rounds <- round_data %>% 
  drop_na() %>% 
  filter(
    Tee != "Par3",
    !is_autoputt(Tournament),
    !is_scramble(Tournament))

combo <- get_hcp_info(combo_rounds)


rm(lie_map, calculate_hcp, get_hcp_rounds, combo_rounds, get_hcp_info)

holeouts <- shot_data %>% 
  filter(
    `Starting Lie` != "Green",
    `Finishing Lie` == "holeCup",
    near(`Starting Distance To Pin (yd)`, `Total Distance (yd)`, tol = 0.1),
    !near(`Carry (yd)`, 0),
    !near(Spin, 0),
    !near(`Roll (yd)`, `Total Distance (yd)`)
  )

n_holeouts <- nrow(holeouts)

make_grid <- function(n) {
  side <- ceiling(sqrt(n))
  
  cell_size <- case_when(
    n <= 4  ~ "5.6rem",
    n <= 9  ~ "3.8rem",
    n <= 16 ~ "2.8rem",
    n <= 25 ~ "2.2rem",
    n <= 36 ~ "1.8rem",
    n <= 49 ~ "1.5rem",
    n <= 64 ~ "1.25rem",
    n <= 81 ~ "1.1rem",
    n <= 100 ~ "0.98rem",
    n <= 121 ~ "0.88rem",
    n <= 144 ~ "0.78rem",
    n <= 169 ~ "0.7rem",
    n <= 196 ~ "0.62rem",
    n <= 225 ~ "0.58rem",
    n <= 256 ~ "0.54rem",
    n <= 289 ~ "0.49rem",
    TRUE ~ "0.25rem"
  )
  
  cells <- lapply(seq_len(side^2), function(i) {
    div(
      class = if (i <= n) "grid-cell grid-filled" else "grid-cell grid-empty",
      style = paste0(
        "width:", cell_size, ";",
        "height:", cell_size, ";"
      )
    )
  })
  
  div(
    class = "waffle-grid",
    style = paste0("grid-template-columns: repeat(", side, ", 1fr);"),
    cells
  )
}

theme_yuyu <- function() {
  theme(
    plot.background = element_rect(fill = "transparent", color = NA),
    panel.background = element_rect(fill = "transparent", color = NA),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line = element_line(
      color = colors$tertiary,
      linewidth = 1
    ),
    axis.ticks.y = element_line(
      color = colors$tertiary,
      linewidth = 1
    ),
    axis.ticks.x = element_line(
      color = colors$tertiary,
      linewidth = 1
    ),
    axis.text = element_text(
      family = "Yuyu",
      color = "#FFFFFF",
      size = 30
    ),
    plot.margin = margin(0, 0, 0, 0)
  )
}

handicap_card <- function() {
  div(
    class = "card",
    h2("Handicap", class = "card-subheader"),
    
    hcp_button("cmb_hcp_btn", "COMBO", combo$hcp),
    hcp_button("pr3_hcp_btn", "PAR 3", par3$hcp),
    
    if (!autoputt) {
      hcp_button("autoptt_hcp_btn", "AUTOPUTT", aputt$hcp)
    } else {
      div(class = "card-btn-placeholder")
    }
  )
}

handicap_rounds_card <- function(rounds, hcp_type) {
  div(
    class = "table-card",
    h2(class = "card-header", paste(hcp_type, "Rounds Used")),
    make_table(rounds)
  )
}

history_card <- function(rounds) {
  div(
    class = "table-card",
    div(class = "card-title-row",
      h2("Round History", class = "card-header"),
      actionButton(
        class = "card-corner-btn",
        inputId = "expand_history",
        NULL,
        icon = icon("expand")
      )
    ),
    make_table(rounds)
  )
}

holeout_card <- function() {
  div(
    class = "card",
    div(
      class = "card-title-row",
      h4(
        class = "level-text",
        sprintf(
          "LONG: %.0f YD",
          max(holeouts$`Starting Distance To Pin (yd)`)
        )
      ),
      actionButton(
        class = "card-corner-btn",
        inputId = "expand_holes",
        NULL,
        icon = icon("ellipsis")
      )
    ),
    div(class = "waffle-container", make_grid(n_holeouts)),
    div(
      class = "grid-container",
      h3(
        class = "grid-title",
        paste(n_holeouts, ifelse(n_holeouts == 1, "HOLEOUT", "HOLEOUTS"))
      )
    )
  )
}

holeout_holes_card <- function(holes) {
  div(
    class = "table-card",
    h2(class = "card-header", "Holeouts"),
    make_table(holes, format = FALSE)
  )
}

hexbin_card <- function() {
  div(
    class = "card",
    plotOutput(
      "hexbin_plot",
      height = "100%",
      width = "100%"
    )
  )
}

putt_card <- function() {
  div(
    class = "grid-card",
    div(
      class = "card-title-row",
      h4(
        class = "level-text",
        sprintf(
          "LONG: %.0f FT",
          max(
            putts$`Total Distance (yd)`[putts$`Finishing Lie` == "holeCup"] * 3
          )
        )
      ),
      actionButton(
        class = "card-corner-btn",
        inputId = "expand_putts",
        NULL,
        icon = icon("ellipsis")
      )
    ),
    div(
      class = "putt-plot-wrapper",
      girafeOutput(
        "putt_radial",
        height = "100%",
        width = "100%"
      )
    ),
    div(
      class = "title-container",
      h3(
        class = "grid-title",
        paste(sum(putt_plot$`Made#`, na.rm = TRUE) / 2, "PUTTS MADE")
      )
    )
  )
}

long_putts_card <- function(shots) {
  div(
    class = "table-card",
    h2(class = "card-header", "Long Putts"),
    make_table(shots, format = FALSE)
  )
}

ui <- page_fluid(
  
  tags$head(
    
    tags$link(
      rel = "stylesheet",
      type = "text/css",
      href = "styles.css"
    ),
    
    tags$style(HTML(
      glue::glue("
        :root {{
          --primary: {colors$primary};
          --secondary: {colors$secondary};
          --tertiary: {colors$tertiary};
          --highlight: {colors$highlight};
          --accent: {colors$accent};
        }}"
      ),
      
      "html {
        overflow-y: scroll;
        scrollbar-gutter: stable;
      }
      
      body {
        background-color: var(--primary) !important;
        letter-spacing: 0.1rem !important;
      }
      
      .page-break {
        margin: 1.5rem;
      }
      
      .anti-page-break {
        margin: -1rem;
      }
      
      .card {
        width: 100%;
        aspect-ratio: 1 / 1;
        align-self: flex-start;
        transition: all 0.3s ease;
        background-color: var(--secondary);
        border: none !important;
        border-radius: 10px;
        padding: 1rem;
        color: white;
        margin-bottom: 1rem;
      }
      
      .table-card {
        width: 100%;
        height: auto;
        align-items: start;
        transition: all 0.3s ease;
        background-color: var(--secondary);
        border: none !important;
        border-radius: 10px;
        padding: 1rem;
        color: white;
      }
      
      .grid-card {
        display: flex;
        flex-direction: column;
        width: 100%;
        aspect-ratio: 1 / 1;
        transition: all 0.3s ease;
        background-color: var(--secondary);
        border: none !important;
        border-radius: 10px;
        padding: 1rem;
        color: white;
        margin-bottom: 1rem;
      }
      
      .card-header {
        font-family: 'Yuyu Short', sans-serif;
        font-size: 3.4rem;
        margin-left: 1rem;
        border-bottom: none !important;
      }
      
      .card-subheader {
        font-family: 'Yuyu Short', sans-serif;
        font-size: 3.4rem;
        border-bottom: none !important;
        margin-left: 1rem;
        margin-top: -0.5rem;
      }
      
      .card-text {
        font-family: 'Yuyu Short', sans-serif;
        font-size: 2.4rem;
        margin: 0;
        padding-left: 0.5rem;
      }
      
      .card-num {
        font-family: 'Yuyu Short', sans-serif;
        font-size: 2.2rem;
        margin: 0;
      }
      
      .putt-plot-wrapper {
        transform: scale(0.85);
        transform-origin: center center;
        margin-top: -2rem;
        margin-bottom: -2rem;
      }
      
      .table-text {
        font-family: 'Yuyu Short', sans-serif;
        font-size: 2rem;
        margin: 0;
      }
      
      .grid-title {
        font-family: 'Yuyu Short', sans-serif;
        font-size: 3.1rem;
        margin: 1rem;
      }
      
      .card-title {
        font-family: 'Yuyu Short', sans-serif;
        font-size: 3.1rem;
      }
      
      .level-text {
        font-family: 'Yuyu Short', sans-serif;
        font-size: 2.2rem;
        margin: 0;
        padding: 0.5rem;
      }
      
      .card-btn {
        width: 100%;
        background-color: var(--highlight);
        border: none;
        border-radius: 8px;
        color: white;
        text-align: left;
        padding: 0.8rem 1rem;
        margin-bottom: 1rem;
      }
      
      .card-btn:last-child {
        margin-bottom: 0rem;
      }
      
      .card-btn:hover,
      .card-btn:focus {
        background-color: var(--tertiary);
        transition: background-color 0.2s ease;
        border: inherit;
        color: inherit;
      }
      
      .card-btn:active {
        background-color: var(--accent) !important;
        outline: none !important;
      }
      
      .card-btn-placeholder {
        height: 4.5rem;
        margin-bottom: 1rem;
      }
      
      .card-corner-btn,
      .card-corner-btn:focus {
        background: transparent;
        border: none;
        color: white;
        font-size: 2rem;
        padding: 0.5rem;
      }
      
      .card-corner-btn:hover {
        background-color: var(--accent);
      }
      
      .card-row {
        display: flex;
        justify-content: space-between;
        align-items: center;
        width: 100%;
      }
      
      .card-title-row {
        display: flex;
        justify-content: space-between;
        align-items: flex-start;
      }
      
      .text-box {
        display: flex;
        min-width: 6rem;
        border-radius: 8px;
        background-color: var(--tertiary);
        color: white;
        font-size: 1rem;
        padding: 0.25rem 0rem;
        align-items: center;
        justify-content: center;
      }
      
      rect.ggiraph-svg-bg {
        fill: transparent !important;
        stroke: transparent !important;
      }
      
      .ggiraph-toolbar {
        display: none !important;
      }
      
      .rounds-table {
        width: 100%;
        text-transform: uppercase;
      }
      
      .rounds-table th,
      .rounds-table td {
        padding: 10px;
      }
      
      .rounds-table th {
        text-align: left;
      }
      
      .rounds-table tbody tr:nth-child(even) td {
        background-color: var(--highlight);
      }
      
      .rounds-table tbody tr:hover td {
        background-color: var(--accent);
      }
      
      .rounds-table tbody td:first-child {
        border-radius: 8px 0 0 8px;
      }
      
      .rounds-table tbody td:last-child {
        border-radius: 0 8px 8px 0;
      }
      
      .waffle-grid {
        display: grid;
        grid-template-columns: repeat(5, 1fr);
        gap: 4px;
        width: fit-content;
        transform: scaleY(-1);
      }
      
      .grid-cell {
        border-radius: 4px;
        transform: scaleY(-1);
      }
      
      .grid-filled {
        background-color: var(--accent);
      }
      
      .grid-empty {
        background-color: var(--highlight);
      }
      
      .title-container {
        display: flex;
        justify-content: center;
        margin-top: -0.5rem;
        margin-bottom: -2rem;
      }
      
      .waffle-container {
        flex-grow: 1;
        display: grid;
        place-items: center;
      }
      
      .grid-container {
        display: flex;
        justify-content: center;
      }")
    )
  ),
  
  div(class = "page-break"),
  
  layout_columns(
    col_widths = c(3, 3, 3, 3),
    handicap_card(),
    holeout_card(),
    hexbin_card(),
    if (!autoputt) {
      putt_card()
    }
  ),
  
  div(class = "anti-page-break"),
  
  uiOutput("detail_card"),
  
  div(class = "page-break")
)

server <- function(input, output, session) {
  
  selected_hcp_type <- reactiveVal(NULL)
  
  active_event <- reactiveVal("History")
  
  toggle_event <- function(event, hcp_type = NULL) {
    
    if (identical(active_event(), event) && 
        identical(selected_hcp_type(), hcp_type)) {
      
      active_event("History")
      selected_hcp_type(NULL)
      
    } else {
      
      active_event(event)
      selected_hcp_type(hcp_type)
    }
  }
  
  get_selected_hcp_rounds <- reactive({
    req(selected_hcp_type())
    
    switch(
      selected_hcp_type(),
      "Combo" = combo$rounds,
      "Par3" = par3$rounds,
      "Autoputt" = aputt$rounds
    )
  })
  
  observeEvent(input$expand_holes, {
    toggle_event("Holeouts")
  })
  
  observeEvent(input$expand_putts, {
    toggle_event("Putts")
  })
  
  observeEvent(input$cmb_hcp_btn, {
    toggle_event("Handicap", "Combo")
  })
  
  observeEvent(input$pr3_hcp_btn, {
    toggle_event("Handicap", "Par3")
  })
  
  observeEvent(input$autoptt_hcp_btn, {
    toggle_event("Handicap", "Autoputt")
  })
  
  observeEvent(input$expand_history, {
    toggle_event("Full_History")
  })
  
  output$detail_card <- renderUI({
    req(active_event())
    
    switch(
      active_event(),
      
      "History" = {
        rounds <- history %>% 
          slice_head(n = 4)
        history_card(rounds)
      },
      
      "Full_History" = {
        history_card(history)
      },
      
      "Handicap" = {
        rounds <- get_selected_hcp_rounds() %>% 
          select(
            EVENT = "Tournament",
            DATE = "Date",
            ROUND = "Round",
            SCORE = "Score (Gross)",
            GROSS = "To Par (Gross)",
            `HCP DIFF` = "Differential"
          )
        
        handicap_rounds_card(rounds, selected_hcp_type())
      },
      
      "Putts" = {
        made <- putts %>% 
          filter(`Finishing Lie` == "holeCup") %>% 
          select(
            EVENT = "Tournament",
            DATE = "Date",
            COURSE = "Course",
            HOLE = "Hole",
            `DIST (FT)` = "Total Distance (yd)"
          ) %>% 
          mutate(
            `DIST (FT)` = round(`DIST (FT)` * 3, 1)
          ) %>% 
          arrange(desc(`DIST (FT)`)) %>% 
          slice_head(n = 10)
        
        long_putts_card(made)
      },
      
      "Holeouts" = {
        holes <- holeouts %>% 
          select(
            EVENT = "Tournament",
            DATE = "Date",
            COURSE = "Course",
            HOLE = "Hole",
            `DIST (YD)` = "Starting Distance To Pin (yd)",
            `CARRY (YD)` = "Carry (yd)",
            `ROLL (YD)` = "Roll (yd)"
          ) %>% 
          mutate(
            across(
              c(`DIST (YD)`, `CARRY (YD)`, `ROLL (YD)`),
              ~ round(.x, 1)
            )
          )
        holeout_holes_card(holes)
      }
    )
  })
  
  
  output$hexbin_plot <- renderPlot(bg = "transparent", {
    req(
      session$clientData$output_hexbin_plot_width,
      session$clientData$output_hexbin_plot_height
    )
    
    plot_data <- shot_data %>% 
      mutate(
        Distance = round(`Total Distance (yd)`),
        Ballspeed = round(`Ballspeed (mph)`)
      )
    
    cutoff <- quantile(plot_data$Distance, 0.99, na.rm = TRUE)
    
    plot_data <- plot_data %>% 
      filter(
        Distance < cutoff,
        `Starting Lie` != "Green"
      )
    
    ggplot(plot_data, aes(x = Distance, y = Ballspeed)) +
      geom_hex(bins = 14, show.legend = FALSE, na.rm = TRUE) + 
      scale_fill_gradient(
        low = colors$accent_dark,
        high = colors$accent,
        trans = "sqrt"
      ) +
      labs(x = NULL, y = NULL) + 
      annotate(
        "text",
        x = 5,
        y = quantile(range(plot_data$Ballspeed, na.rm = TRUE), 0.75),
        label = "BALLSPEED (MPH)",
        angle = 90,
        color = "white",
        family = "Yuyu",
        size = 18
      ) +
      annotate(
        "text",
        x = mean(range(plot_data$Distance, na.rm = TRUE)),
        y = 5,
        label = "DISTANCE (YD)",
        color = "white",
        family = "Yuyu",
        size = 18
      ) +
      theme_minimal() +
      theme_yuyu()
  })
  
  output$handicap_plot <- renderPlot(
    bg = "transparent", {
      
    rounds <- get_selected_hcp_rounds() %>% 
      mutate(Date = as.Date(Date, format = "%m/%d/%Y"))
    
    ggplot(rounds, aes(x = Date, y = HCP)) + 
      geom_step(linewidth = 1.5, color = colors$accent) + 
      geom_point(size = 2, color = colors$tertiary) + 
      scale_y_reverse(
        breaks = seq(
          floor(min(rounds$HCP, na.rm = TRUE)),
          ceiling(max(rounds$HCP, na.rm = TRUE)),
          by = 1
        )
      ) + 
      ylab("HANDICAP") +
      xlab("DATE") +
      theme_minimal() +
      theme_yuyu()
  })
  
  output$putt_radial <- renderGirafe({
    
    p <- ggplot(putt_plot) + 
      geom_rect_interactive(
        aes(
          xmin = xmin,
          xmax = xmax,
          ymin = ymin,
          ymax = ymax,
          fill = Result,
          tooltip = tooltip,
          data_id = interaction(Bucket, Result)
        ),
        color = colors$secondary,
        linewidth = 1.5
      ) +
      coord_polar(theta = "y") +
      scale_fill_manual(
        values = c(
          "Made" = colors$accent,
          "Missed" = colors$accent_dark,
          "Center" = NA
        ),
        na.value = "transparent"
      ) +
      theme_void() + 
      theme(
        legend.position = "none",
        plot.background = element_rect(fill = NA, color = NA),
        panel.background = element_rect(fill = NA, color = NA),
        plot.margin = margin(t = -20, r = 0, b = -20, l = 0)
      )
    
    girafe(
      ggobj = p,
      options = list(
        opts_hover(
          css = "opacity: 0.75;"
        ),
        opts_tooltip(
          css = paste0(
            "background: ", colors$primary, ";",
            "color: white;",
            "border-radius: 8px;",
            "padding: 8px;"
          )
        )
      )
    )
  })
}

showtext_opts(dpi = 96)
showtext_auto()

shinyApp(ui = ui, server = server)