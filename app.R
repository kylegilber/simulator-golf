#### PACKAGES ####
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

#### FONTS ####

font_add(
  family = "Yuyu",
  regular = "www/fonts/Yuyu-Regular.ttf"
)

font_add(
  family = "Yuyu Short",
  regular = "www/fonts/YuyuShort-Regular.ttf"
)

#### FUNCTIONS ####

is_autoputt <- function(x) {
  str_detect(x, regex("autoputt", ignore_case = TRUE))
}

is_scramble <- function(x) {
  str_detect(x, regex("scramble|shamble", ignore_case = TRUE))
}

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
    slice_head(n = 20) %>% 
    select(
      EVENT = "Tournament",
      DATE = "Date",
      ROUND = "Round",
      SCORE = "Score (Gross)",
      GROSS = "To Par (Gross)",
      `HCP DIFF` = "Differential"
    )
  
  n_best <- min(8, max(4, floor(0.4 * nrow(data))))
  
  data %>% 
    slice_min(
      `HCP DIFF`,
      n = n_best,
      with_ties = FALSE
    ) %>% 
    arrange(desc(DATE))
}

calculate_hcp <- function(rounds) {
  round(mean(rounds$`HCP DIFF`), 1)
}

get_hcp_info <- function(rounds) {
  hcp_rounds <- get_hcp_rounds(rounds)
  
  list(
    rounds = hcp_rounds,
    hcp = calculate_hcp(hcp_rounds)
  )
}

get_handicap <- function(rounds) {
  rounds <- rounds %>% 
    slice_head(n = 20) %>% 
    select(
      EVENT = "Tournament",
      DATE = "Date",
      ROUND = "Round",
      SCORE = "Score (Gross)",
      GROSS = "To Par (Gross)",
      `HCP DIFF` = "Differential"
    )
  
  n_best <- min(8, max(4, floor(0.4 * nrow(rounds))))
  
  hcp_rounds <- rounds %>% 
    slice_min(
      `HCP DIFF`,
      n = n_best,
      with_ties = FALSE
    ) %>% 
    arrange(desc(DATE))
  
  list(
    rounds = hcp_rounds,
    hcp = if (nrow(hcp_rounds)) {
      round(mean(hcp_rounds$`HCP DIFF`), 1)
    } else {
      NA_real_
    }
  )
}

format_table <- function(df) {
  df %>% 
    mutate(
      EVENT = str_remove(EVENT, "\\[.*"),
      across(
        where(~ inherits(.x, "Date")),
        ~ format(.x, "%m/%d/%Y")
      ),
      across(
        where(is.numeric) & -any_of(c("ROUND", "SCORE")),
        ~ if_else(
          .x > 0, 
          paste0("+", .x),
          as.character(.x)
        )
      ),
      across(
        everything(),
        ~ replace_na(as.character(.x), "")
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

make_grid <- function(n) {
  side <- max(1, ceiling(sqrt(n)))
  cell_size <- paste0(pmax(0.66, 10 / side), "rem")
  
  cells <- lapply(seq_len(side^2), function(i) {
    div(
      class = paste(
        "grid-cell",
        ifelse(i <= n, "grid-filled", "grid-empty")
      )
    )
  })
  
  div(
    class = "waffle-grid",
    style = paste0(
      "grid-template-columns: repeat(", side, ", 1fr);",
      "--cell-size:", cell_size, ";"
    ),
    cells
  )
}

#### CONSTANTS ####

lie_map <- c(
  concrete = "Concrete",
  deeprough = "Deep",
  fairway = "Fairway",
  green = "Green",
  holeCup = "Hole",
  pinestraw = "Pine",
  rough = "Rough",
  sand = "Sand",
  semirough = "Semi",
  tee = "Tee",
  Rough = "Rough"
)

#### DATA IMPORT ####

shot_data <- fread("shot_data.csv")
round_data <- fread("tournament_scorecard_data.csv")

#### DATA PROCESSING ####

shot_data <- shot_data %>% 
  arrange(Tournament, Timestamp) %>% 
  group_by(Tournament) %>% 
  mutate(
    Date = as.Date(Timestamp),
    `Starting Lie` = lie_map[`Starting Lie`],
    `Finishing Lie` = lie_map[`Finishing Lie`],
    Round = cumsum(Hole == 1 & lag(Hole, default = 0) != 1)
  ) %>% 
  group_by(Tournament, Hole, Round) %>% 
  mutate(
    Stroke = row_number()
  ) %>% 
  ungroup()

round_data <- shot_data %>%
  filter(Hole == 1, `Finishing Lie` == "Hole") %>% 
  distinct(Tournament, Round, .keep_all = TRUE) %>% 
  select("Date", "Tournament", "Round") %>% 
  left_join(round_data, by = c("Tournament", "Round")) %>% 
  arrange(desc(Date), desc(Round))

hole_data <- round_data %>% 
  select(
    "Tournament",
    "Round",
    "HCP",
    matches("^Hole \\d+ (Par|Index|Gross|Net)$")
  ) %>% 
  pivot_longer(
    cols = starts_with("Hole "),
    names_to = c("Hole", ".value"),
    names_pattern = "Hole (\\d+) (Par|Index|Gross|Net)",
    names_transform = list(Hole = as.integer)
  ) %>% 
  drop_na()

shot_data <- shot_data %>% 
  left_join(
    hole_data,
    by = c("Tournament", "Round", "Hole"),
    relationship = "many-to-one"
  ) %>%
  filter(
    is.na(Gross) | Stroke <= Gross
  ) %>% 
  mutate(
    Score = Gross - Par,
    Result = case_when(
      is.na(Score) ~ NA,
      Score == -3 & Par == 5 ~ "Albatross",
      Score == -3 ~ "Ace",
      Score == -2 & Par == 3 ~ "Ace",
      Score == -2 ~ "Eagle",
      Score == -1 ~ "Birdie",
      Score == 0 ~ "Par",
      Score == 1 ~ "Bogey",
      Score == 2 ~ "Double",
      TRUE ~ "Triple+"
    )
  )

round_history <- round_data %>%
  select(
    EVENT = "Tournament",
    TOUR = "Tour",
    DATE = "Date",
    ROUND = "Round",
    SCORE = "Score (Gross)",
    GROSS = "To Par (Gross)",
    NET = "To Par (Net)"
  )

hexbin_data <- shot_data %>% 
  select(
    DISTANCE = "Total Distance (yd)",
    BALLSPEED = "Ballspeed (mph)",
    LIE = "Starting Lie"
  ) %>% 
  filter(
    DISTANCE < quantile(DISTANCE, 0.99, na.rm = TRUE),
    LIE != "Green"
  )

holeouts <- shot_data %>% 
  filter(
    `Starting Lie` != "Green",
    `Finishing Lie` == "Hole",
    near(`Starting Distance To Pin (yd)`, `Total Distance (yd)`, tol = 0.1),
    !near(`Carry (yd)`, 0),
    !near(Spin, 0),
    !near(`Roll (yd)`, `Total Distance (yd)`)
  ) %>% 
  transmute(
    EVENT = `Tournament`,
    DATE = `Date`,
    COURSE = `Course`,
    HOLE = `Hole`,
    `DIST (YD)` = round(`Starting Distance To Pin (yd)`, 1),
    `CARRY (YD)` = round(`Carry (yd)`, 1),
    `ROLL (YD)` = round(`Roll (yd)`, 1)
  )

n_holeouts <- nrow(holeouts)

long_holeout <- if (n_holeouts) {
  max(holeouts$`DIST (YD)`)
} else {
  0
}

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
      !(`Total Distance (yd)` < 1.66 & `Finishing Lie` == "Hole"),
      !(is_scramble(Tournament) & `Starting Distance To Pin (yd)` == 0)
    ) %>% 
    arrange(Timestamp) %>% 
    distinct(
      across(-c(
        Timestamp,
        `Starting Distance To Pin (yd)`,
        `Starting Distance To Pin (m)`
        )
      ),
      .keep_all = TRUE
    ) %>% 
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
  
  putts_made <- putts %>% 
    filter(`Finishing Lie` == "Hole") %>% 
    transmute(
      EVENT = `Tournament`,
      DATE = `Date`,
      COURSE = `Course`,
      HOLE = `Hole`,
      `DIST (FT)` = round(`Total Distance (yd)` * 3, 0)
    ) %>% 
    arrange(desc(`DIST (FT)`))
  
  n_putts_made <- nrow(putts_made)
  
  long_putt <- if (n_putts_made) {
    max(putts_made$`DIST (FT)`, na.rm = TRUE)
  } else {
    0
  }
  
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
      `Made#` = sum(`Finishing Lie` == "Hole"),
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
  
  putt_data <- putt_map %>% 
    arrange(Bucket, Result) %>% 
    mutate(
      xmax = cumsum(if_else(!duplicated(Bucket), Count, 0)),
      xmin = xmax - Count
    ) %>% 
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
  
  putt_data$tooltip[putt_data$Result == "Center"] <- NA
}

par3 <- get_hcp_info(
  round_data %>% filter(Tee == "Par3")
)

combo <- get_hcp_info(
  round_data %>% 
  drop_na() %>% 
  filter(
    Tee != "Par3",
    !is_autoputt(Tournament),
    !is_scramble(Tournament)
  )
)

#### CARDS ####

handicap_card <- function() {
  div(class = "card",
    h2(class = "card-subheader", "Handicap"),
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
    div(
      class = "card-title-row",
      h2(class = "card-header", paste(hcp_type, "Rounds Used"))
    ),
    make_table(rounds)
  )
}

history_card <- function(rounds, n = Inf) {
  div(class = "table-card",
    div(class = "card-title-row",
      h2("Round History", class = "card-header"),
      actionButton(class = "card-corner-btn",
        inputId = "expand_history",
        NULL,
        icon = icon("expand")
      )
    ),
    make_table(head(rounds, n))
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
          long_holeout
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
    div(
      class = "card-title-row",
      h2(class = "card-header", "Holeouts")
    ),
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
        sprintf("LONG: %.0f FT", long_putt)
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
        paste(n_putts_made, "PUTTS MADE")
      )
    )
  )
}

long_putts_card <- function(shots) {
  div(
    class = "table-card",
    div(
      class = "card-title-row",
      h2(class = "card-header", "Long Putts")
    ),
    make_table(shots, format = FALSE)
  )
}

navigation_rail <- function() {
  div(
    id = "navigation-rail",
    class = "navigation-rail",
    actionButton(
      inputId = "toggle_navigation",
      label = "",
      icon = icon("bars", class = "fa-fw"),
      class = "nav-toggle"
    ),
    div(
      class = "nav-items",
      actionButton(
        inputId = "nav_achievements",
        label = span("Achievements", class = "nav-label"),
        icon = icon("trophy", class = "fa-fw"),
        class = "nav-item"
      ),
      actionButton(
        inputId = "nav_home",
        label = span("Home", class = "nav-label"),
        icon = icon("house", class = "fa-fw"),
        class = "nav-item active"
      ),
      actionButton(
        inputId = "nav_stats",
        label = span("Stats", class = "nav-label"),
        icon = icon("chart-simple", class = "fa-fw"),
        class = "nav-item"
      )
    )
  )
}

#### UI ####

ui <- page_fluid(
  
  tags$head(
    
    tags$link(
      rel = "stylesheet",
      type = "text/css",
      href = "styles.css"
    ),
    
    tags$script(HTML("
      document.addEventListener('DOMContentLoaded', function() {
        
        const rail = document.getElementById('navigation-rail');
        const toggle = document.getElementById('toggle_navigation');
        const menuIcon = toggle.querySelector('i');
        
        toggle.addEventListener('click', function() {
          const expanded = rail.classList.toggle('expanded');
        
          if (expanded) {
            menuIcon.classList.replace('fa-bars', 'fa-bars-staggered');
          } else {
            menuIcon.classList.replace('fa-bars-staggered', 'fa-bars');
          }
        });
        
        const navItems = document.querySelectorAll('.nav-item');
        navItems.forEach(function(item) {
          
          item.addEventListener('click', function() {
            
            navItems.forEach(function(button) {
              button.classList.remove('active');
            });
            
            this.classList.add('active');
          });
        });
      });
    ")),
    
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
        margin-bottom: 1rem;
      }
      
      .card-text {
        font-family: 'Yuyu Short', sans-serif;
        font-size: 2.4rem;
        margin: 0 !important;
        padding-left: 0.5rem;
      }
      
      .card-num {
        font-family: 'Yuyu Short', sans-serif;
        font-size: 2.2rem;
        margin: 0 !important;
      }
      
      .putt-plot-wrapper {
        transform: scale(0.9);
        transform-origin: center center;
        margin-top: -2.5rem;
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
        padding: 0.5rem 1rem;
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
        height: 4rem;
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
        margin-top: -0.5rem;
      }
      
      .text-box {
        display: flex;
        min-width: 5rem;
        border-radius: 8px;
        background-color: var(--tertiary);
        color: white;
        padding: 0.25rem 0;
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
        width: var(--cell-size);
        height: var(--cell-size);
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
      }
      
      
      .navigation-rail {
        display: flex;
        flex-direction: column;
        width: 4rem;
        min-width: 4rem;
        height: 85vh;
        background-color: var(--primary);
        padding: 1rem 0;
        overflow: hidden;
        transition:
          width 0.3s ease,
          min-width 0.3s ease;
      }
      
      .navigation-rail.expanded {
        width: 14rem;
        min-width: 14rem;
      }
      
      .nav-item,
      .nav-toggle {
        display: flex;
        align-items: center;
        justify-content: flex-start;
        
        width: 100%;
        min-width: 0;
        height: 3rem;
        
        padding: 0 1rem;
        box-sizing: border-box;
        margin-bottom: 1rem;
        
        border: none;
        border-radius: 16px;
        background: transparent;
        color: white;
      }
      
      .nav-item:hover,
      .nav-toggle:hover {
        background-color: var(--tertiary);
        color: white;
      }
      
      .nav-item.active {
        background-color: var(--accent);
        color: white;
      }
      
      .nav-item i,
      .nav-toggle i {
        position: static;
        transform: none;
        
        width: 2rem;
        min-width: 2rem;
        
        font-size: 1.6rem;
        text-align: center;
        margin: 0 !important;
        flex-shrink: 0;
      }
      
      .nav-toggle {
        flex-shrink: 0;
      }
      
      .nav-items {
        display: flex;
        flex-direction: column;
        justify-content: center;
        align-items: center;
        flex: 1;
      }
      
      .nav-label {
        display: none;
      }
      
      .navigation-rail.expanded .nav-label {
        display: inline;
        margin-left: 0.75rem;
        font-family: 'Yuyu', sans-serif;
        font-size: 2.1rem;
        white-space: nowrap;
      }
      
      .app-layout {
        display: flex;
        width: 100%;
        align-items: stretch;
      }
      
      .app-content {
        flex: 1;
        min-width: 0;
        padding: 0 1rem;
      }"
      )
    )
  ),
  
  div(class = "app-layout",
    
    navigation_rail(),
    
    div(class = "app-content",
      
      div(class = "page-break"),
      tabsetPanel(
        id = "active_page",
        type = "hidden",
        selected = "home",
        
        tabPanelBody(
          value = "home",
          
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
          uiOutput("detail_card")
        ),
        
        tabPanelBody(
          value = "achievements",
          
          # !!! Prevent duplicate input$ ids caused by calling the same card twice
          # holeout_card()
        ),
        tabPanelBody(
          value = "stats",
          
          h2("Statistics")
        )
      )
    )
  )
)

#### SERVER ####

server <- function(input, output, session) {
  
  #### OBSERVERS ####
  
  selected_hcp_type <- reactiveVal(NULL)
  
  active_event <- reactiveVal("Recent")
  
  toggle_event <- function(event, hcp_type = NULL) {
    
    if (identical(active_event(), event) && 
        identical(selected_hcp_type(), hcp_type)) {
      
      active_event("Recent")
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
  
  observeEvent(input$nav_home, {
    updateTabsetPanel(
      session,
      inputId = "active_page",
      selected = "home"
    )
  })
  
  observeEvent(input$nav_achievements, {
    updateTabsetPanel(
      session,
      inputId = "active_page",
      selected = "achievements"
    )
  })
  
  observeEvent(input$nav_stats, {
    updateTabsetPanel(
      session,
      inputId = "active_page",
      selected = "stats"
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
    toggle_event("Lifetime")
  })
  
  #### HOME DETAIL TABLE ####
  
  output$detail_card <- renderUI({
    req(active_event())
    
    switch(
      active_event(),
      
      "Recent" = {
        history_card(round_history, 4)
      },
      
      "Lifetime" = {
        history_card(round_history)
      },
      
      "Handicap" = handicap_rounds_card(
        get_selected_hcp_rounds(),
        selected_hcp_type()
      ),
      
      "Putts" = long_putts_card(slice_head(putts_made,n = 10)),
      
      "Holeouts" = holeout_holes_card(holeouts)
    )
  })
  
  #### HEXBIN ####
  
  output$hexbin_plot <- renderPlot(bg = "transparent", {
    req(
      session$clientData$output_hexbin_plot_width,
      session$clientData$output_hexbin_plot_height
    )
    
    ggplot(hexbin_data, aes(x = DISTANCE, y = BALLSPEED)) +
      geom_hex(bins = 14, show.legend = FALSE, na.rm = TRUE) + 
      scale_fill_gradient(
        low = colors$accent_dark,
        high = colors$accent,
        trans = "sqrt"
      ) +
      scale_y_continuous(
        breaks = function(limits) {
          seq(
            ceiling(limits[1] / 25) * 25,
            floor(limits[2] / 25) * 25,
            by = 25
          )
        }
      ) +
      scale_x_continuous(
        breaks = function(limits) {
          seq(
            ceiling(limits[1] / 50) * 50,
            floor(limits[2] / 50) * 50,
            by = 50
          )
        }
      ) +
      labs(x = NULL, y = NULL) + 
      annotate(
        "text",
        x = 5,
        y = quantile(range(hexbin_data$BALLSPEED, na.rm = TRUE), 0.75),
        label = "BALLSPEED (MPH)",
        angle = 90,
        color = "white",
        family = "Yuyu",
        size = 18
      ) +
      annotate(
        "text",
        x = mean(range(hexbin_data$DISTANCE, na.rm = TRUE)),
        y = 5,
        label = "DISTANCE (YD)",
        color = "white",
        family = "Yuyu",
        size = 18
      ) +
      theme_minimal() +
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
          color = colors$tertiary,
          size = 30
        ),
        plot.margin = margin(0, 0, 0, 0)
      )
  })
  
  #### RADIAL HEAT MAP ####
  
  output$putt_radial <- renderGirafe({
    
    p <- ggplot(putt_data) + 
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