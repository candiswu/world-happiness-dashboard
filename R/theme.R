# Colors, page theme and a shared plot style.

pal <- list(
  ink    = "#1F2A30",
  teal   = "#2F5D62",
  accent = "#C2653A",
  muted  = "#7D878B",
  grid   = "#E8E5DE",
  bg     = "#FAF8F4",
  band   = "#D9E4E2"
)

app_theme <- bs_theme(
  version = 5,
  bg = pal$bg, fg = pal$ink, primary = pal$teal, secondary = pal$muted,
  base_font = font_collection("-apple-system", "BlinkMacSystemFont",
                              "Segoe UI", "Helvetica Neue", "Arial",
                              "sans-serif"),
  heading_font = font_collection("Georgia", "Times New Roman", "serif"),
  font_scale = 0.95,
  "border-radius" = "4px"
) |>
  bs_add_rules("
    .navbar { border-bottom: 1px solid #E8E5DE; background: #FAF8F4 !important; }
    .navbar-brand { font-family: Georgia, serif; font-size: 1.25rem; }
    .card { border: 1px solid #E8E5DE; box-shadow: none; }
    .card-header { background: transparent; border-bottom: 1px solid #E8E5DE;
                   font-weight: 600; }
    .bslib-sidebar-layout > .sidebar { background: #F3F0EA; }
    .lede { color: #4A555A; }
    .note { color: #7D878B; font-size: 0.85rem; }
    .stat { font-family: Georgia, serif; font-size: 1.6rem; color: #2F5D62; }
    .credit { color: #7D878B; font-size: 0.8rem; }
    table.dataTable { font-size: 0.88rem; }
  ")

gdp_ticks <- c(1000, 3000, 10000, 30000, 100000)

style_plot <- function(p) {
  p |>
    layout(
      font = list(family = "-apple-system, Helvetica Neue, Arial, sans-serif",
                  color = pal$ink, size = 12),
      paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
      xaxis = list(gridcolor = pal$grid, zeroline = FALSE),
      yaxis = list(gridcolor = pal$grid, zeroline = FALSE),
      margin = list(l = 60, r = 20, t = 20, b = 50),
      hoverlabel = list(bgcolor = "white", bordercolor = pal$grid,
                        font = list(color = pal$ink)),
      showlegend = FALSE
    ) |>
    config(displayModeBar = FALSE)
}

dollars <- function(x) paste0("$", formatC(round(x, -2), format = "d", big.mark = ","))
