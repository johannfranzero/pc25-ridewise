# =============================================================================
# RideWise dashboard | reusable UI pieces (auto-loaded by Shiny from R/)
# =============================================================================

# Page header: "01 · Executive overview" + title + subtitle + optional badge
rw_page_head <- function(num, title, subtitle, badge = NULL, badge_class = "") {
  div(class = "rw-page-head",
      div(div(class = "rw-eyebrow", paste(num, "·", title)),
          h1(class = "rw-page-title", title),
          p(class = "rw-page-sub", subtitle)),
      if (!is.null(badge)) span(class = paste("rw-badge", badge_class), badge))
}

# White card with optional title/subtitle and a right-aligned header element
rw_card <- function(..., title = NULL, subtitle = NULL, right = NULL, class = "") {
  div(class = paste("rw-card", class),
      if (!is.null(title) || !is.null(right))
        div(class = "rw-card-head",
            div(if (!is.null(title)) h3(class = "rw-card-title", title),
                if (!is.null(subtitle)) p(class = "rw-card-sub", subtitle)),
            right),
      ...)
}

rw_kpi <- function(label, value, sub = NULL, small = FALSE) {
  rw_card(div(class = "rw-kpi-label", label),
          div(class = paste("rw-kpi-value", if (small) "small"), value),
          if (!is.null(sub)) div(class = "rw-kpi-sub", sub))
}

rw_grid <- function(..., cols = "4") div(class = paste0("rw-grid rw-grid-", cols), ...)

rw_note <- function(..., colour = "blue") div(class = paste("rw-note", colour), ...)

rw_stat <- function(value, label) div(class = "rw-stat", div(class = "v", value), div(class = "l", label))

rw_hyp <- function(h0, h1) {
  div(class = "rw-hyp",
      span(class = "k", HTML("H₀")), span(h0),
      span(class = "k", HTML("H₁")), span(h1))
}

# Simple HTML table from a data frame. `highlight` = logical vector of rows to mark.
rw_table <- function(df, highlight = NULL, digits = 3) {
  fmt_cell <- function(x) {
    if (is.numeric(x)) {
      ifelse(is.na(x), "", ifelse(abs(x) >= 1000, scales::comma(x, accuracy = 1),
                                 format(round(x, digits), nsmall = 0, trim = TRUE, scientific = FALSE)))
    } else ifelse(is.na(x), "", as.character(x))
  }
  rows <- lapply(seq_len(nrow(df)), function(i) {
    tags$tr(class = if (!is.null(highlight) && isTRUE(highlight[i])) "best",
            lapply(df[i, , drop = FALSE], function(v) tags$td(fmt_cell(v[[1]]))))
  })
  div(class = "rw-table-wrap",
      tags$table(class = "rw-table",
                 tags$thead(tags$tr(lapply(names(df), tags$th))),
                 tags$tbody(rows)))
}

# "p < 0.001" / "p = 0.110" from a p_display value ("< 0.001" / "0.110")
p_lab <- function(pd) ifelse(grepl("<", pd), paste("p", pd), paste("p =", pd))

# Link that switches page (handled in www/app.js)
page_link <- function(label, page) tags$a(class = "rw-link", `data-page` = page, href = "#", label)

nav_item <- function(num, label, page, active = FALSE) {
  tags$a(class = paste("rw-nav-link", if (active) "active"), href = "#", `data-page` = page,
         span(class = "rw-nav-num", num), span(label))
}
