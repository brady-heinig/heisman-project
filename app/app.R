# Heisman Watch
# Reads app/data Parquet files exported by heisman_app_data.qmd.
# Run from the project root with: shiny::runApp("app")

library(shiny)
library(bslib)
library(dplyr)
library(arrow)
library(reactable)
library(plotly)
library(htmltools)

read_optional_parquet <- function(file, missing_message = NULL) {
  if (file.exists(file)) return(read_parquet(file))
  if (!is.null(missing_message)) message(missing_message)
  NULL
}

vote_share_columns <- list(
  "Stats only" = c("GAM" = "pred_share_gam_stats",
                   "XGBoost ranker" = "pred_share_xgb_rank_stats",
                   "Bayesian softmax" = "pred_share_bayes_stats",
                   "GAM + XGBoost" = "pred_share_ensemble_stats"),
  "Stats + odds" = c("GAM" = "pred_share_gam_odds",
                     "XGBoost ranker" = "pred_share_xgb_rank_odds",
                     "Bayesian softmax" = "pred_share_bayes_odds",
                     "GAM + XGBoost" = "pred_share_ensemble_odds")
)
forecast_columns <- unlist(vote_share_columns, use.names = FALSE)

# Older exports may lack colors, z-scores, or forecasts.
games <- read_parquet("data/app_games.parquet")
for (column in setdiff(c("team_color", "team_alt_color"), names(games))) {
  games[[column]] <- rep(NA_character_, nrow(games))
}
numeric_columns <- c(forecast_columns, "scrimmage_yds_pos_z", "total_td_pos_z")
for (column in setdiff(numeric_columns, names(games))) {
  games[[column]] <- rep(NA_real_, nrow(games))
}

weekly_vote_shares <- read_optional_parquet("data/app_vote_shares.parquet")
if (!is.null(weekly_vote_shares)) {
  for (column in setdiff(forecast_columns, names(weekly_vote_shares))) {
    weekly_vote_shares[[column]] <- rep(NA_real_, nrow(weekly_vote_shares))
  }
}

team_sched <- read_optional_parquet(
  "data/app_team_games.parquet",
  "Team schedule missing. Render heisman_app_data.qmd to load team records."
)
if (!is.null(team_sched) && !all(c("games", "wins", "losses", "ties") %in% names(team_sched))) {
  message("Render heisman_app_data.qmd to add team records to the schedule.")
  team_sched <- mutate(team_sched, games = 1L, wins = NA_integer_,
                       losses = NA_integer_, ties = NA_integer_)
}

seasons <- sort(unique(games$season), decreasing = TRUE)
season_weeks <- games |> group_by(season) |> summarise(min_wk = min(week), max_wk = max(week))

# Palette
col <- list(
  paper  = "#F3F5F7",
  ink    = "#16213A",
  bronze = "#9C6A30",
  turf   = "#2F6B50",
  slate  = "#7A8699",
  rule   = "#D9DEE5"
)
player_pal <- c("#9C6A30", "#16213A", "#2F6B50", "#B23A48", "#4F6D8F",
                "#C9A227", "#6B4E71", "#7A8699")
pos_pal <- c(QB = "#16213A", RB = "#2F6B50", WR = "#9C6A30", TE = "#4F6D8F", DEF = "#B23A48")

# Helpers
fmt <- function(x, d = 0) formatC(coalesce(as.numeric(x), 0), format = "f", digits = d, big.mark = ",")

fmt_z <- function(v) ifelse(is.finite(v), sprintf("%+.1f", v), "–")

fmt_odds <- function(x) ifelse(is.na(x), "", ifelse(x > 0, paste0("+", x), as.character(x)))

`%||%` <- function(a, b) if (is.null(a)) b else a

ordinal <- function(x) {
  suffix <- ifelse(x %% 100 %in% 11:13, "th", c("th", "st", "nd", "rd", rep("th", 6))[(x %% 10) + 1])
  ifelse(is.na(x), "", ifelse(x == 1, "Won", paste0(x, suffix)))
}

# CFBD athlete ids match ESPN's, so headshots come straight from ESPN's image server
headshot_url <- function(athlete_id) {
  sprintf("https://a.espncdn.com/i/headshots/college-football/players/full/%s.png", athlete_id)
}

# Radar axes by position: label = season-to-date positional z-score column
radar_axes <- list(
  QB = c("Pass yds" = "passing_yds_pos_z", "Pass TD" = "passing_td_pos_z",
         "Rush yds" = "rushing_yds_pos_z", "Rush TD" = "rushing_td_pos_z",
         "Scrimmage yds" = "scrimmage_yds_pos_z", "Total TD" = "total_td_pos_z"),
  RB = c("Rush yds" = "rushing_yds_pos_z", "Rush TD" = "rushing_td_pos_z",
         "Rec yds" = "receiving_yds_pos_z", "Rec TD" = "receiving_td_pos_z",
         "Scrimmage yds" = "scrimmage_yds_pos_z", "Total TD" = "total_td_pos_z"),
  WR = c("Rec yds" = "receiving_yds_pos_z", "Rec TD" = "receiving_td_pos_z",
         "Rush yds" = "rushing_yds_pos_z", "Scrimmage yds" = "scrimmage_yds_pos_z",
         "Total TD" = "total_td_pos_z")
)
radar_axes$TE <- radar_axes$WR

radar_chart <- function(row) {
  axes <- radar_axes[[row$pos_group]]
  if (is.null(axes)) return(NULL)
  axes <- axes[axes %in% names(row)]          # skip any column the data doesn't have yet
  if (length(axes) < 3) return(NULL)
  vals <- vapply(axes, \(c) as.numeric(row[[c]]), numeric(1))
  if (all(is.na(vals))) return(NULL)
  theta <- names(axes)
  hover <- fmt_z(vals)
  lower <- min(-2, floor(min(vals, na.rm = TRUE)))
  upper <- max(2, ceiling(max(vals, na.rm = TRUE)))
  ticks <- pretty(c(lower, upper))
  r <- vals - lower

  plot_ly(
    type = "scatterpolar", mode = "lines+markers",
    r = c(r, r[1]), theta = c(theta, theta[1]),
    text = c(hover, hover[1]), hovertemplate = "%{theta}: %{text}<extra></extra>",
    fill = "toself", fillcolor = "rgba(201,162,39,0.28)",
    line = list(color = "#C9A227", width = 2), marker = list(color = "#C9A227", size = 5),
    width = 230, height = 220
  ) |>
    layout(
      polar = list(
        bgcolor = "rgba(0,0,0,0)",
        radialaxis = list(range = c(0, upper - lower), tickvals = ticks - lower,
                          ticktext = fmt_z(ticks),
                          tickfont = list(size = 9, color = col$slate),
                          gridcolor = col$rule, linecolor = col$rule, angle = 90),
        angularaxis = list(tickfont = list(size = 10, color = col$ink),
                           gridcolor = col$rule, linecolor = col$rule)
      ),
      showlegend = FALSE,
      paper_bgcolor = "rgba(0,0,0,0)",
      font = list(family = "Source Sans 3, sans-serif"),
      margin = list(l = 38, r = 38, t = 18, b = 18)
    ) |>
    config(displayModeBar = FALSE)
}

# Move headshots and labels with the animated projection bars.
race_js <- r"---(
function(el, x, data) {
  var old = el.querySelector('.race-overlay');
  if (old) old.remove();
  el.style.position = 'relative';
  var overlay = document.createElement('div');
  overlay.className = 'race-overlay';
  overlay.style.cssText = 'position:absolute;inset:0;pointer-events:none;overflow:hidden;';
  el.appendChild(overlay);

  var dur = data.dur, ease = 'cubic-bezier(.65,0,.35,1)';
  var moving = 'left ' + dur + 'ms ' + ease + ',top ' + dur + 'ms ' + ease + ',opacity ' + (dur / 2) + 'ms';
  var nodes = {}, current = data.first;

  function geom() {
    var xa = el._fullLayout.xaxis, ya = el._fullLayout.yaxis;
    var row = Math.abs(ya.l2p(2) - ya.l2p(1));
    return {
      px: function(v) { return xa._offset + xa.l2p(v); },
      py: function(v) { return ya._offset + ya.l2p(v); },
      size: Math.max(18, Math.min(row * 0.85, 60)),
      barH: row * 0.7,   // bar thickness (bargap = 0.3)
      bottom: ya._offset + ya._length + 10
    };
  }

  function make(r) {
    var n = document.createElement('div');
    n.style.cssText = 'position:absolute;display:flex;align-items:center;gap:8px;white-space:nowrap;opacity:0;';
    var img = document.createElement('img');
    img.src = r.src; img.alt = '';
    img.style.cssText = 'border-radius:4px;object-fit:cover;object-position:center top;' +
                        'background:#EEF1F4;border:1px solid #D9DEE5;flex:none;';
    img.onerror = function() {
      img.onerror = null;
      if (r.logo) { img.src = r.logo; img.style.objectFit = 'contain'; img.style.padding = '3px'; }
      else { img.style.visibility = 'hidden'; }
    };
    var lab = document.createElement('span');
    lab.style.cssText = 'font:600 13px "Source Sans 3",sans-serif;color:#16213A;';
    var nm = document.createElement('span');
    var pc = document.createElement('span');
    pc.style.cssText = 'font-weight:700;margin-left:8px;color:#000000;';
    lab.appendChild(nm); lab.appendChild(pc);
    n.appendChild(img); n.appendChild(lab);
    n._img = img; n._lab = lab; n._name = nm; n._pct = pc;
    overlay.appendChild(n);

    // Team logo that sits in the middle of the bar (only shown if the bar is wide enough)
    var lg = document.createElement('div');
    lg.style.cssText = 'position:absolute;opacity:0;display:flex;align-items:center;justify-content:center;';
    if (r.logo) {
      var li = document.createElement('img');
      li.src = r.logo; li.alt = '';
      li.style.cssText = 'width:100%;height:100%;object-fit:contain;' +
        'filter:drop-shadow(0 0 1px #FFFFFF) drop-shadow(0 0 1px #FFFFFF) drop-shadow(0 0 1px #FFFFFF);';
      li.onerror = function() { lg.style.display = 'none'; };
      lg.appendChild(li);
    } else {
      lg.style.display = 'none';
    }
    overlay.appendChild(lg);
    n._logo = lg;
    return n;
  }

  function show(week, animate) {
    var rows = data.byWeek[week] || [], g = geom(), seen = {};
    rows.forEach(function(r) {
      seen[r.id] = true;
      var n = nodes[r.id], isNew = !n;
      if (isNew) n = nodes[r.id] = make(r);
      n._img.style.width = n._img.style.height = g.size + 'px';
      n._name.textContent = r.name;
      n._pct.textContent = r.pct;
      var left = g.px(r.x) + 6, top = g.py(r.y) - g.size / 2;
      if (isNew || !animate) {
        n.style.transition = 'none';
        n.style.left = left + 'px';
        n.style.top = (isNew && animate ? g.bottom : top) + 'px';
        void n.offsetWidth;            // commit the start position before transitioning
      }
      n.style.transition = animate ? moving : 'none';
      n.style.left = left + 'px';
      n.style.top = top + 'px';
      n.style.opacity = 1;

      // Logo centered in the bar; fades out when the bar is too narrow to hold it
      var lg = n._logo, ls = Math.round(Math.min(g.size * 0.6, g.barH - 10));
      var barW = g.px(r.x) - g.px(0);
      var lLeft = g.px(r.x / 2) - ls / 2, lTop = g.py(r.y) - ls / 2;
      lg.style.width = lg.style.height = ls + 'px';
      if (isNew || !animate) {
        lg.style.transition = 'none';
        lg.style.left = lLeft + 'px';
        lg.style.top = (isNew && animate ? g.bottom : lTop) + 'px';
        void lg.offsetWidth;
      }
      lg.style.transition = animate ? moving : 'none';
      lg.style.left = lLeft + 'px';
      lg.style.top = lTop + 'px';
      lg.style.opacity = (ls >= 10 && barW >= ls + 16) ? 1 : 0;
    });
    Object.keys(nodes).forEach(function(id) {
      if (seen[id]) return;
      var n = nodes[id];
      delete nodes[id];
      [n, n._logo].forEach(function(e) {
        e.style.transition = animate ? moving : 'none';
        e.style.top = g.bottom + 'px';
        e.style.opacity = 0;
      });
      setTimeout(function() { n.remove(); n._logo.remove(); }, animate ? dur : 0);
    });
    current = week;
  }

  show(current, false);
  el.on('plotly_animatingframe', function(ev) {
    if (ev && ev.name != null) show(String(ev.name), true);
  });
  if (el._raceResize) window.removeEventListener('resize', el._raceResize);
  el._raceResize = function() { setTimeout(function() { show(current, false); }, 150); };
  window.addEventListener('resize', el._raceResize);
}
)---"

# Team color for a bar: primary color, or the alternate if the primary is missing or
# too light to see on a white card, or the position color as a last resort
as_hex <- function(x) {
  x <- sub("^#", "", trimws(x))
  ifelse(!is.na(x) & grepl("^[0-9A-Fa-f]{6}$", x), paste0("#", x), NA_character_)
}
hex_lightness <- function(hex) {
  h <- sub("^#", "", hex)
  rgb <- sapply(c(1, 3, 5), \(i) strtoi(substr(h, i, i + 1), 16L) / 255)
  rgb <- matrix(rgb, ncol = 3)
  ifelse(is.na(hex), NA_real_, drop(rgb %*% c(0.2126, 0.7152, 0.0722)))
}
team_bar_color <- function(primary, alt, fallback) {
  p <- as_hex(primary)
  a <- as_hex(alt)
  usable <- \(h) !is.na(h) & coalesce(hex_lightness(h), 1) < 0.85
  case_when(usable(p) ~ p, usable(a) ~ a, TRUE ~ fallback)
}

# Race-decided chart: hovering a season's line brings it to full opacity
decided_js <- r"---(
function(el, x, data) {
  var cols = data.colors;   // trace name -> {solid, faded, always}
  function style(active) {
    var idx = [], c = [], w = [];
    el.data.forEach(function(t, i) {
      var k = cols[t.name];
      if (!k) return;
      var on = (i === active) || k.always;
      idx.push(i);
      c.push(on ? k.solid : k.faded);
      w.push(on ? 3.5 : 2);
    });
    if (idx.length) Plotly.restyle(el, { 'line.color': c, 'line.width': w }, idx);
  }
  el.on('plotly_hover', function(ev) {
    var c = ev.points[0].curveNumber;
    if (cols[el.data[c].name]) style(c);
  });
  el.on('plotly_unhover', function() { style(-1); });
}
)---"

fade_color <- function(hex, alpha = 0.3) {
  rgb <- grDevices::col2rgb(hex)
  sprintf("rgba(%d,%d,%d,%.2f)", rgb[1], rgb[2], rgb[3], alpha)
}

opp_label <- function(opponent, rank) ifelse(is.na(rank), opponent, paste0("#", rank, " ", opponent))

stat_line <- function(d) {
  qb <- sprintf("%s/%s, %s yds, %s TD, %s INT; %s rush yds, %s rush TD",
                fmt(d$passing_completions), fmt(d$passing_attempts), fmt(d$passing_yds),
                fmt(d$passing_td), fmt(d$passing_int), fmt(d$rushing_yds), fmt(d$rushing_td))
  rb <- sprintf("%s car, %s yds, %s TD; %s rec, %s yds, %s TD",
                fmt(d$rushing_car), fmt(d$rushing_yds), fmt(d$rushing_td),
                fmt(d$receiving_rec), fmt(d$receiving_yds), fmt(d$receiving_td))
  wr <- sprintf("%s rec, %s yds, %s TD; %s rush yds",
                fmt(d$receiving_rec), fmt(d$receiving_yds), fmt(d$receiving_td), fmt(d$rushing_yds))
  df <- sprintf("%s tkl, %s TFL, %s sacks, %s INT",
                fmt(d$defensive_tot), fmt(d$defensive_tfl, 1), fmt(d$defensive_sacks, 1),
                fmt(d$interceptions_int))
  case_when(
    d$pos_group == "QB"               ~ qb,
    d$pos_group == "RB"               ~ rb,
    d$pos_group %in% c("WR", "TE")    ~ wr,
    TRUE                              ~ df
  )
}

bar_cell <- function(value, max_value = 1, color = col$bronze, label = NULL) {
  if (is.na(value)) return(span(class = "muted", "–"))
  width <- if (max_value > 0) 100 * value / max_value else 0
  div(class = "bar",
      div(class = "bar-track",
          div(class = "bar-fill", style = sprintf("width:%.0f%%;background:%s", width, color))),
      span(class = "bar-num", label %||% sprintf("%.0f", 100 * value)))
}

plot_style <- function(p, y_title = NULL, y_format = NULL) {
  p |>
    layout(
      paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
      font = list(family = "Source Sans 3, sans-serif", color = col$ink, size = 13),
      xaxis = list(gridcolor = col$rule, zeroline = FALSE),
      yaxis = list(gridcolor = col$rule, zeroline = FALSE, title = y_title, tickformat = y_format),
      legend = list(orientation = "h", y = -0.2),
      margin = list(l = 50, r = 20, t = 10, b = 40)
    ) |>
    config(displayModeBar = FALSE)
}

# Theme
theme <- bs_theme(
  version = 5,
  bg = col$paper, fg = col$ink, primary = "#C9A227", secondary = col$slate, success = col$turf,
  base_font = font_google("Source Sans 3"),
  heading_font = font_google("Barlow Condensed", wght = c(500, 700)),
  font_scale = 0.95,
  # make every Bootstrap "active" control use the gold, including checkboxes and radios
  "component-active-bg" = "#C9A227",
  "form-check-input-checked-bg-color" = "#C9A227",
  "form-check-input-checked-border-color" = "#C9A227",
  "form-check-input-focus-border" = "#C9A227",
  "input-focus-border-color" = "#C9A227"
)

css <- sprintf("
  .card { border: 1px solid %s; box-shadow: none; background: #FFFFFF; }
  .card-header { background: transparent; border-bottom: 1px solid %s;
                 font-family: 'Barlow Condensed', sans-serif; font-weight: 500;
                 font-size: 1.75rem; font-weight: 600; letter-spacing: .01em; }
  .masthead { display: flex; align-items: center; justify-content: space-between;
              gap: 1.25rem; flex-wrap: wrap; background: #000000; color: #FFFFFF;
              padding: .9rem 1.25rem; border-radius: 6px;
              border-bottom: 3px solid %s; margin-bottom: 1rem; }
  .masthead h1 { font-family: 'Barlow Condensed', sans-serif; font-weight: 700; color: #C9A227;
                 font-size: clamp(2.4rem, 5vw, 3.6rem); line-height: .95; margin: 0; }
  .masthead-title { display: flex; align-items: center; gap: .75rem; }
  .masthead-logo { height: clamp(2.8rem, 6vw, 4.2rem); width: auto; object-fit: contain; }
  .masthead .when { font-family: 'Barlow Condensed', sans-serif; font-weight: 600;
                    font-size: clamp(1.6rem, 3vw, 2.2rem); color: %s; margin-left: auto; }
  .bar { display: flex; align-items: center; gap: .4rem; }
  .bar-track { flex: 1; height: 8px; background: #EEF1F4; border-radius: 2px; min-width: 40px; }
  .bar-fill { height: 100%%; border-radius: 2px; }
  .bar-num { font-variant-numeric: tabular-nums; min-width: 2.2em; text-align: right; }
  .muted { color: %s; }
  .tag { font-size: .8rem; padding: 1px 6px; border-radius: 3px; white-space: nowrap; }
  .tag-big { background: #E9DCCB; color: %s; }
  .player-cell { display: flex; align-items: center; gap: .6rem; }
  .team-logo { width: 28px; height: 28px; object-fit: contain; flex: none; }
  .opp-cell { display: flex; align-items: center; gap: .45rem; }
  .opp-logo { width: 20px; height: 20px; object-fit: contain; flex: none; }
  .log-wrap { display: flex; gap: 16px; align-items: flex-start; padding: 12px 16px 16px; }
  .log-side { width: 230px; flex: none; display: flex; flex-direction: column;
              align-items: center; gap: 4px; margin-top: 36px; }
  .headshot { width: 132px; height: 132px; flex: none; overflow: hidden; border-radius: 4px;
              background: #EEF1F4; border: 3px solid #C9A227; box-sizing: border-box; }
  .headshot img { width: 100%%; height: 100%%; object-fit: cover; object-position: center top; }
  .headshot img.fallback { object-fit: contain; padding: 18px; }
  .log-table { flex: 1; min-width: 0; }
  @media (max-width: 700px) { .log-wrap { flex-direction: column; } .log-side { margin-top: 0; } }
  .board-table > .rt-table > .rt-tbody { padding-top: 6px; }
  .sidebar .accordion { --bs-accordion-active-color: #C9A227; }
  .sidebar .accordion-button:not(.collapsed) { color: #C9A227; }
  .sidebar .irs--shiny .irs-bar { background: #C9A227; border-color: #C9A227; }
  .sidebar .irs--shiny .irs-single, .sidebar .irs--shiny .irs-from,
  .sidebar .irs--shiny .irs-to { background: #C9A227; }
  /* Shiny's checkboxes and radios don't always carry the .form-check-input class,
     so target the inputs directly */
  .sidebar input[type=checkbox], .sidebar input[type=radio] { accent-color: #C9A227; }
  .sidebar input[type=checkbox]:checked, .sidebar input[type=radio]:checked,
  .sidebar .form-check-input:checked { background-color: #C9A227 !important;
                                       border-color: #C9A227 !important; }
  .sidebar input[type=checkbox]:focus, .sidebar input[type=radio]:focus,
  .sidebar .form-check-input:focus { border-color: #C9A227 !important;
                                     box-shadow: 0 0 0 .2rem rgba(201,162,39,.3) !important; }
  .sidebar .selectize-input.focus, .sidebar .form-select:focus, .sidebar .form-control:focus {
    border-color: #C9A227 !important; box-shadow: 0 0 0 .2rem rgba(201,162,39,.3) !important; }
  .selectize-dropdown .active { background-color: rgba(201,162,39,.18) !important; color: inherit !important; }
  .sidebar .irs--shiny .irs-handle, .sidebar .irs--shiny .irs-handle:hover,
  .sidebar .irs--shiny .irs-handle.state_hover { background-color: #C9A227 !important;
                                                 border-color: #C9A227 !important; }
  .player-name { font-weight: 600; }
  .player-meta { font-size: .8rem; color: %s; }
",
col$rule, col$rule, "#C9A227", "#FFFFFF", col$slate, col$ink, col$slate)

# UI
ui <- page_sidebar(
  theme = theme,
  title = NULL,
  fillable = FALSE,
  tags$head(tags$style(HTML(css))),
  sidebar = sidebar(
    width = 260,
    selectInput("season", "Season", choices = seasons, selected = seasons[1]),
    sliderInput("week", "Through week", min = 1, max = 15, value = 15, step = 1, ticks = FALSE),
    checkboxGroupInput("pos", "Positions", choices = names(pos_pal),
                       selected = c("QB", "RB", "WR", "TE"), inline = TRUE),
    sliderInput("top_n", "Players on the board", min = 10, max = 50, value = 25, step = 5,
                ticks = FALSE),
    radioButtons("sort_by", "Sort the board by",
                 choices = c("Projected vote share" = "model", "Market odds" = "market"),
                 selected = "model"),
    selectInput("vote_model", "Vote-share model", choices = vote_share_columns,
                selected = "pred_share_ensemble_stats"),
    checkboxInput("reveal", "Show final vote", value = FALSE)
  ),

  uiOutput("masthead"),

  card(
    card_header("Heisman Leaderboard (Model-Based Projections)"),
    reactableOutput("board")
  ),

  layout_columns(
    col_widths = c(6, 6),
    card(
      card_header("Rank Changes for the Stats-Only Top 10"),
      plotlyOutput("rank_gaps", height = "420px")
    ),
    card(
      card_header("When the Heisman Race was Decided"),
      plotlyOutput("decided", height = "360px")
    )
  ),

  card(
    card_header("Week by Week Heisman Race"),
    plotlyOutput("animated", height = "570px")
  )
)

# Server
server <- function(input, output, session) {

  observeEvent(input$season, {
    wk <- season_weeks |> filter(season == input$season)
    updateSliderInput(session, "week", min = wk$min_wk, max = wk$max_wk, value = wk$max_wk)
  })

  season_games <- reactive({
    req(input$season, input$pos)
    games |> filter(season == input$season, pos_group %in% input$pos)
  })

  # Load both input variants so the charts can use the same weekly forecast rows.
  season_forecast_rows <- reactive({
    req(input$season)

    # Keep one game row per player-week for team, position, and display details.
    player_weeks <- games |>
      filter(season == input$season) |>
      arrange(desc(games_played), game_id) |>
      distinct(week, athlete_id, .keep_all = TRUE)

    # Older exports store forecasts directly on the game rows.
    forecasts <- if (is.null(weekly_vote_shares)) {
      player_weeks
    } else {
      filter(weekly_vote_shares, season == input$season)
    }

    forecasts |>
      select(week, athlete_id, all_of(forecast_columns)) |>
      filter(if_any(all_of(forecast_columns), is.finite)) |>
      # Use the latest game details for bye weeks and other missed games.
      inner_join(
        select(player_weeks, played_week = week, athlete_id, athlete_name,
               team, pos_group, team_color, team_alt_color, team_logo),
        by = join_by(athlete_id, closest(week >= played_week)),
        relationship = "many-to-one"
      )
  })

  # The leaderboard and race display the exact model chosen in the picker.
  selected_forecast <- reactive({
    column <- input$vote_model %||% "pred_share_ensemble_stats"
    req(column %in% forecast_columns)
    column
  })

  season_forecasts <- reactive({
    column <- selected_forecast()
    season_forecast_rows() |>
      mutate(share = .data[[column]]) |>
      filter(is.finite(share))
  })

  # Each player's latest row at or before the selected week
  board <- reactive({
    req(input$week)
    played <- season_games() |> filter(week <= input$week)

    # Season-to-date big-game counts through the selected week
    big_counts <- played |>
      group_by(athlete_id) |>
      summarise(
        big_top25      = sum(coalesce(big_game_top25, FALSE)),
        big_top10      = sum(coalesce(big_game_top10, FALSE)),
        big_wins_top25 = sum(coalesce(big_game_top25, FALSE) & coalesce(win, FALSE)),
        .groups = "drop"
      )

    latest <- played |>
      group_by(athlete_id) |>
      arrange(desc(week), desc(games_played), game_id, .by_group = TRUE) |>
      slice_head(n = 1) |>
      ungroup()

    # Use all completed games through the selected week for the team record.
    sort_by_market <- identical(input$sort_by, "market")
    latest$record <- rep("—", nrow(latest))
    if (!is.null(team_sched)) {
      team_status <- team_sched |>
        filter(season == input$season, week <= input$week) |>
        summarise(
          team_games = sum(games),
          across(c(wins, losses, ties), sum),
          .by = team
        ) |>
        mutate(team_record = case_when(
          is.na(wins) ~ NA_character_,
          ties > 0 ~ paste(wins, losses, ties, sep = "-"),
          TRUE ~ paste(wins, losses, sep = "-")
        )) |>
        select(team, team_games, team_record)

      latest <- latest |>
        left_join(team_status, by = "team", relationship = "many-to-one") |>
        mutate(record = coalesce(team_record, record))

      # Apply the participation filter only when sorting by market odds.
      if (sort_by_market) {
        latest <- filter(latest, is.na(team_games) | games_played >= 0.5 * team_games)
      }
    }

    # Match the selected week's vote shares to each player's latest game.
    selected_shares <- season_forecasts() |>
      filter(week == input$week) |>
      select(athlete_id, vote_share = share)
    latest <- latest |>
      left_join(selected_shares, by = "athlete_id", relationship = "one-to-one") |>
      left_join(big_counts, by = "athlete_id")

    ranked <- if (sort_by_market) {
      latest |> arrange(desc(odds_novig_f), desc(vote_share), athlete_name)
    } else {
      validate(need(any(!is.na(latest$vote_share)),
                    "No vote-share projections for this week and position selection. Render heisman_watch.qmd to refresh forecasts, or select Market odds."))
      latest |> filter(!is.na(vote_share)) |> arrange(desc(vote_share), athlete_name)
    }
    ranked |> slice_head(n = input$top_n)
  })

  # Masthead
  output$masthead <- renderUI({
    div(class = "masthead",
        div(class = "masthead-title",
            # Logo file goes in app/www/heisman_logo.png; hidden if the file isn't there
            tags$img(src = "heisman_logo.png", class = "masthead-logo", alt = "",
                     onerror = "this.style.display='none'"),
            h1("Heisman Forecast")),
        span(class = "when", sprintf("%s: Week %s", input$season, input$week)))
  })

  # 1. Leaderboard
  output$board <- renderReactable({
    b <- board()
    validate(need(nrow(b) > 0, "No players match these filters. Add a position or pick an earlier week."))

    tbl <- b |>
      transmute(
        athlete_id, player = athlete_name, team, logo = team_logo, pos = pos_group,
        record,
        ap_rank = team_ap_rank,
        pass_yds = std_passing_yds, pass_td = std_passing_td, int = std_passing_int,
        rush_yds = std_rushing_yds, rush_td = std_rushing_td,
        rec_yds = std_receiving_yds, rec_td = std_receiving_td,
        total_td = std_total_td,
        yds_z = scrimmage_yds_pos_z, td_z = total_td_pos_z,
        big_top25, big_top10, big_wins_top25,
        vote_share,
        odds = odds_american, market = odds_implied_prob_novig,
        final = heisman_rank
      )

    max_market <- suppressWarnings(max(tbl$market, na.rm = TRUE))
    if (!is.finite(max_market)) max_market <- 0

    log_data <- season_games() |>
      filter(athlete_id %in% tbl$athlete_id, week <= input$week) |>
      arrange(week) |>
      mutate(
        opp = paste0(if_else(home_away == "away", "at ", "vs "), opp_label(opponent, opp_ap_rank)),
        opp_logo = opp_logo,
        result = paste0(if_else(coalesce(win, FALSE), "W ", "L "), team_points, "-", opp_points),
        line = stat_line(pick(everything())),
        tag = case_when(
          big_game_top25 ~ "Big game vs. Top 25",
          big_game       ~ "Big game",
          TRUE           ~ ""
        )
      ) |>
      select(athlete_id, week, opp, opp_logo, result, line, game_score_pct, tag, tv)

    num_col <- function(name, width = 62, digits = 0) {
      colDef(name = name, width = width, align = "right",
             cell = function(v) fmt(v, digits), style = list(fontVariantNumeric = "tabular-nums"))
    }
    z_col <- function(name, width = 64) {
      colDef(name = name, width = width, align = "right", cell = fmt_z,
             style = list(fontVariantNumeric = "tabular-nums"))
    }

    reactable(
      tbl,
      class = "board-table",
      highlight = TRUE,
      compact = TRUE,
      defaultPageSize = 15,
      # Current board order: #1 outlined in gold, #2-#4 (the other finalists) in silver
      rowStyle = function(index) {
        if (index == 1) {
          list(boxShadow = "inset 0 0 0 2px #C9A227", background = "rgba(201,162,39,0.07)")
        } else if (index <= 4) {
          list(boxShadow = "inset 0 0 0 2px #A8ADB5", background = "rgba(168,173,181,0.07)")
        }
      },
      columnGroups = list(
        colGroup("Passing", c("pass_yds", "pass_td", "int")),
        colGroup("Rushing", c("rush_yds", "rush_td")),
        colGroup("Receiving", c("rec_yds", "rec_td")),
        colGroup("Position z-score", c("yds_z", "td_z")),
        colGroup("Big games", c("big_top25", "big_top10", "big_wins_top25")),
        colGroup("Market", c("odds", "market"))
      ),
      columns = list(
        athlete_id = colDef(show = FALSE),
        player = colDef(
          name = "Player", minWidth = 190,
          cell = function(value, index) {
            logo <- tbl$logo[index]
            div(class = "player-cell",
                if (!is.na(logo)) img(src = logo, class = "team-logo", alt = "",
                                      loading = "lazy"),
                div(div(class = "player-name", value),
                    div(class = "player-meta", paste(tbl$team[index], tbl$pos[index]))))
          }
        ),
        team = colDef(show = FALSE),
        logo = colDef(show = FALSE),
        pos = colDef(show = FALSE),
        vote_share = colDef(
          name = "Projected vote share", minWidth = 115, align = "right",
          style = list(fontVariantNumeric = "tabular-nums", fontWeight = 600),
          cell = function(v) if (is.na(v)) "–" else sprintf("%.1f%%", 100 * v)
        ),
        record = colDef(name = "Team record", width = 88, align = "center"),
        ap_rank = colDef(name = "AP", width = 52, align = "center",
                         cell = function(v) if (is.na(v)) span(class = "muted", "–") else paste0("#", v)),
        pass_yds = num_col("Yds", 70), pass_td = num_col("TD", 48), int = num_col("INT", 48),
        rush_yds = num_col("Yds", 64), rush_td = num_col("TD", 48),
        rec_yds = num_col("Yds", 64), rec_td = num_col("TD", 48),
        total_td = num_col("Total TD", 70),
        yds_z = z_col("Yards"), td_z = z_col("TD"),
        big_top25 = colDef(name = "vs. Top 25", width = 78, align = "center"),
        big_top10 = colDef(name = "vs. Top 10", width = 78, align = "center"),
        big_wins_top25 = colDef(name = "Wins vs. Top 25", width = 92, align = "center"),
        odds = colDef(name = "Odds", width = 72, align = "right", cell = function(v) fmt_odds(v)),
        market = colDef(name = "Probability", minWidth = 120,
                        cell = function(v) bar_cell(v, max_market, col$bronze,
                                                    if (is.na(v)) NULL else sprintf("%.1f%%", 100 * v))),
        final = colDef(name = "Final vote", width = 84, align = "center", show = input$reveal,
                       cell = function(v) ordinal(v))
      ),
      details = function(index) {
        gl <- log_data |> filter(athlete_id == tbl$athlete_id[index]) |> select(-athlete_id)
        logo <- tbl$logo[index]
        # If ESPN has no headshot, swap in the team logo; if there's no logo either, hide the image
        on_error <- if (is.na(logo)) "this.style.display='none'" else
          sprintf("this.onerror=null;this.classList.add('fallback');this.src='%s'", logo)
        radar <- radar_chart(b[index, ])
        div(class = "log-wrap",
            div(class = "log-side",
                div(class = "headshot",
                    tags$img(src = headshot_url(tbl$athlete_id[index]), alt = tbl$player[index],
                             loading = "lazy", onerror = on_error)),
                if (!is.null(radar)) radar),
            div(class = "log-table", reactable(
              gl, compact = TRUE, pagination = FALSE,
              columns = list(
                week = colDef(name = "Wk", width = 48),
                opp = colDef(name = "Opponent", minWidth = 180, cell = function(value, i) {
                  logo <- gl$opp_logo[i]
                  div(class = "opp-cell",
                      if (!is.na(logo)) img(src = logo, class = "opp-logo", alt = "",
                                            loading = "lazy"),
                      span(value))
                }),
                opp_logo = colDef(show = FALSE),
                result = colDef(name = "Result", width = 80),
                line = colDef(name = "Line", minWidth = 280),
                game_score_pct = colDef(name = "Game score", width = 90, align = "right",
                                        cell = fmt_z,
                                        style = list(fontVariantNumeric = "tabular-nums")),
                tag = colDef(name = "", minWidth = 150, cell = function(v) {
                  if (v == "") return("")
                  span(class = "tag tag-big", v)
                }),
                tv = colDef(name = "TV", width = 90)
              )
            )))
      },
      theme = reactableTheme(
        color = col$ink,
        backgroundColor = "transparent",
        borderColor = col$rule,
        highlightColor = "#EEF1F4",
        cellPadding = "7px 8px",
        headerStyle = list(fontFamily = "'Barlow Condensed', sans-serif", fontWeight = 500,
                           fontSize = "0.95rem", borderBottomColor = col$ink),
        groupHeaderStyle = list(fontFamily = "'Barlow Condensed', sans-serif", fontWeight = 500,
                                color = col$slate)
      )
    )
  })

  # Compare the stats-only and stats-plus-odds ranks for the selected family.
  output$rank_gaps <- renderPlotly({
    req(input$week, input$pos)
    family <- names(vote_share_columns[[1]])[
      match(sub("_odds$", "_stats", selected_forecast()), vote_share_columns[[1]])
    ]
    stats_column <- vote_share_columns[["Stats only"]][[family]]
    odds_column <- vote_share_columns[["Stats + odds"]][[family]]

    # Pick the stats-only top ten before applying the display position filter.
    top_players <- season_forecast_rows() |>
      filter(week == input$week) |>
      mutate(
        stats_rank = min_rank(desc(.data[[stats_column]])),
        odds_rank = min_rank(desc(.data[[odds_column]])),
        gap = stats_rank - odds_rank
      ) |>
      filter(!is.na(stats_rank)) |>
      arrange(stats_rank, athlete_id) |>
      slice_head(n = 10) |>
      filter(pos_group %in% input$pos, !is.na(gap)) |>
      mutate(
        row = row_number(),
        label = paste(athlete_name, team, sep = " · "),
        bar_color = team_bar_color(team_color, team_alt_color, col$ink),
        hover = sprintf(
          "<b>%s</b> · %s<br>Stats only: #%s<br>Stats + odds: #%s<br>%s",
          athlete_name, team, stats_rank, odds_rank,
          case_when(
            gap == 0 ~ "Same rank in both variants",
            gap > 0 ~ sprintf("Ranked %s places lower with stats only", gap),
            TRUE ~ sprintf("Ranked %s places higher with stats only", -gap)
          )
        )
      )

    validate(need(nrow(top_players) > 0, "No stats-only top-ten players with paired forecasts for this selection."))

    # Place the headshot and team logo beside each player's row label.
    row_images <- function(sources, x) {
      available <- which(!is.na(sources) & nzchar(sources))
      lapply(available, \(i) {
        list(source = sources[i], xref = "paper", x = x,
             yref = "y", y = top_players$row[i], xanchor = "center", yanchor = "middle",
             sizex = 0.075, sizey = 0.8, sizing = "contain", layer = "above")
      })
    }
    labels <- lapply(top_players$row, \(i) {
      list(text = htmltools::htmlEscape(top_players$label[i]), xref = "paper", x = -0.17,
           yref = "y", y = i, xanchor = "right", showarrow = FALSE,
           font = list(size = 11))
    })

    p <- plot_ly(top_players, x = ~gap, y = ~row, type = "bar", orientation = "h",
                 marker = list(color = ~bar_color), hovertext = ~hover,
                 hoverinfo = "text", showlegend = FALSE)

    # A dot at zero keeps unchanged ranks visible and hoverable.
    unchanged <- filter(top_players, gap == 0)
    if (nrow(unchanged) > 0) {
      p <- add_markers(p, data = unchanged, x = ~gap, y = ~row, inherit = FALSE,
                       marker = list(color = ~bar_color, size = 7),
                       hovertext = ~hover, hoverinfo = "text", showlegend = FALSE)
    }

    # Show whole rank changes and keep zero visible for one-sided comparisons.
    ticks <- pretty(range(c(-1, 1, top_players$gap)), n = 4)
    ticks <- sort(unique(c(0, ticks[ticks == trunc(ticks)])))
    limits <- range(c(ticks, top_players$gap))
    padding <- 0.04 * diff(limits)

    p |>
      plot_style() |>
      layout(
        title = list(text = paste(family, "· Week", input$week), x = 0, font = list(size = 13)),
        xaxis = list(
          title = "Places gained or lost with odds",
          range = limits + c(-padding, padding),
          tickvals = ticks,
          ticktext = ifelse(ticks == 0, "0", sprintf("%+d", as.integer(ticks))),
          zeroline = TRUE, zerolinecolor = col$slate
        ),
        yaxis = list(title = "", showticklabels = FALSE, showgrid = FALSE,
                     range = c(nrow(top_players) + 0.5, 0.5), fixedrange = TRUE),
        images = c(row_images(headshot_url(top_players$athlete_id), -0.12),
                   row_images(top_players$team_logo, -0.04)),
        annotations = labels,
        margin = list(l = 220, r = 18, t = 36, b = 52)
      )
  })

  # 3. When the race was decided
  output$decided <- renderPlotly({
    winners <- games |>
      filter(heisman_rank == 1, odds_listed) |>
      # hide the selected season's winner unless the final vote is revealed
      filter(isTRUE(input$reveal) | season != input$season, week <= 16) |>
      mutate(line_color = team_bar_color(team_color, team_alt_color, col$slate)) |>
      arrange(season, week)
    validate(need(nrow(winners) > 0, "No past winners with odds to show."))

    took_over <- winners |>
      group_by(season) |>
      mutate(for_good = rev(cumall(rev(coalesce(odds_board_rank == 1, FALSE))))) |>
      filter(for_good) |>
      slice_min(week, n = 1, with_ties = FALSE) |>
      ungroup()

    winners <- winners |>
      mutate(hover = sprintf("<b>%s %s</b> (%s)<br>Week %s: %.0f%%%s",
                             season, athlete_name, team, week, 100 * odds_implied_prob_novig,
                             if_else(odds_board_rank == 1, ", favorite", "")))
    highlight <- filter(winners, season == input$season)

    # One line per season in the winner's team color, faded until hovered
    line_colors <- list()
    p <- plot_ly()
    for (yr in setdiff(unique(winners$season), input$season)) {
      d <- filter(winners, season == yr)
      solid <- first(d$line_color)
      line_colors[[as.character(yr)]] <- list(solid = solid, faded = fade_color(solid), always = FALSE)
      p <- add_lines(p, data = d, x = ~week, y = ~odds_implied_prob_novig,
                     name = as.character(yr), text = ~hover, hoverinfo = "text",
                     showlegend = FALSE,
                     line = list(color = fade_color(solid), width = 2))
    }
    # On average, the week the winner became the favorite and stayed there
    avg_took <- if (nrow(took_over) > 0) mean(took_over$week) else NA_real_
    if (nrow(highlight) > 0) {
      solid <- first(highlight$line_color)
      line_colors[[as.character(input$season)]] <- list(solid = solid, faded = solid, always = TRUE)
      p <- add_lines(p, data = highlight, x = ~week, y = ~odds_implied_prob_novig,
                     name = as.character(input$season), text = ~hover, hoverinfo = "text",
                     showlegend = FALSE,
                     line = list(color = solid, width = 3.5))
    }
    p |>
      add_markers(data = took_over, x = ~week, y = ~odds_implied_prob_novig,
                  text = ~sprintf("<b>%s %s</b><br>Favorite for good from week %s",
                                  season, athlete_name, week),
                  hoverinfo = "text", showlegend = FALSE,
                  marker = list(size = 9,
                                color = team_bar_color(took_over$team_color,
                                                       took_over$team_alt_color, col$ink),
                                line = list(color = "#FFFFFF", width = 1))) |>
      plot_style(y_title = "Winner's Market Probability", y_format = ".0%") |>
      layout(
        xaxis = list(title = "Week", dtick = 1, range = c(0.5, 16.5)),
        hovermode = "closest", hoverdistance = 30,
        yaxis = list(range = c(0, 1)),
        shapes = if (is.na(avg_took)) list() else list(list(
          type = "line", x0 = avg_took, x1 = avg_took, y0 = 0, y1 = 1, yref = "paper",
          line = list(color = col$ink, width = 2, dash = "dash")
        )),
        annotations = if (is.na(avg_took)) list() else list(list(
          x = avg_took, y = 1, yref = "paper", xanchor = "right", yanchor = "top",
          xshift = -6, showarrow = FALSE,
          text = "Average",
          font = list(size = 12, color = col$ink)
        ))
      ) |>
      htmlwidgets::onRender(decided_js, data = list(colors = line_colors))
  })

  # Week-by-week race using projected vote shares
  output$animated <- renderPlotly({
    req(input$week, input$pos)
    # Give each forecast week its own top ten and use player IDs across frames.
    race <- season_forecasts() |>
      filter(pos_group %in% input$pos, isTRUE(input$reveal) | week <= input$week) |>
      arrange(week, desc(share), athlete_id) |>
      slice_head(n = 10, by = week) |>
      mutate(rank = row_number(), .by = week) |>
      rename(frame_week = week) |>
      mutate(
        bar_color = team_bar_color(team_color, team_alt_color, unname(pos_pal[pos_group])),
        hover = sprintf("<b>%s</b> (%s, %s)<br>Week %s: %.1f%% projected vote share",
                        athlete_name, team, pos_group, frame_week, 100 * share)
      )

    validate(need(nrow(race) > 0, "No model forecasts for these weeks and positions."))

    # Send bar-end positions to the animation so headshots and labels follow each player.
    by_week <- lapply(split(race, race$frame_week), \(d) {
      lapply(seq_len(nrow(d)), \(i) list(
        id    = d$athlete_id[i],
        src   = headshot_url(d$athlete_id[i]),
        logo  = coalesce(d$team_logo[i], ""),
        x     = d$share[i],
        y     = d$rank[i],
        name  = d$athlete_name[i],
        pct   = sprintf("%.1f%%", 100 * d$share[i])
      ))
    })

    dur <- 700
    x_max <- max(race$share) * 1.55   # room past the leader's bar for face and name

    p <- plot_ly(race, x = ~share, y = ~rank, frame = ~frame_week, ids = ~athlete_id,
            type = "bar", orientation = "h",
            marker = list(color = ~bar_color, line = list(width = 0)),
            hovertext = ~hover, hoverinfo = "text", textposition = "none") |>
      plot_style() |>
      layout(
        xaxis = list(title = "Projected Vote Share", tickformat = ".0%",
                     range = c(0, x_max)),
        yaxis = list(range = c(10.6, 0.4), showticklabels = FALSE, showgrid = FALSE,
                     title = ""),
        bargap = 0.3, showlegend = FALSE,
        margin = list(l = 20, r = 20, t = 10, b = 130)
      ) |>
      animation_opts(frame = dur + 500, transition = dur, redraw = FALSE, easing = "cubic-in-out") |>
      # Play button sits to the left of the slider, not on top of the week labels
      animation_slider(currentvalue = list(prefix = "", font = list(color = col$ink)),
                       x = 0.11, len = 0.89, xanchor = "left", y = 0, yanchor = "top",
                       pad = list(t = 55, b = 10)) |>
      animation_button(x = 0, xanchor = "left", y = 0, yanchor = "top",
                       pad = list(t = 85, r = 10))

    # Label each frame with its forecast week.
    p <- plotly_build(p)
    if (length(p$x$layout$sliders) > 0) {
      p$x$layout$sliders[[1]]$steps <- lapply(p$x$layout$sliders[[1]]$steps, \(st) {
        st$label <- paste("Week", st$label)
        st
      })
    }

    p |>
      htmlwidgets::onRender(race_js, data = list(byWeek = by_week, dur = dur,
                                                 first = as.character(min(race$frame_week))))
  })
}

shinyApp(ui, server)
