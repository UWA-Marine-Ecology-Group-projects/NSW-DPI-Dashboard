# log10(x + 1) axis, for abundances that include zeros
log1p10_trans <- scales::trans_new(
  name = "log10p1",
  transform = function(x) log10(x + 1),
  inverse   = function(x) 10^x - 1
)

# Loading spinner in the DPIRD navy
with_spinner <- function(x) {
  withSpinner(x, color = dpird_cols[["navy"]], type = 6)
}

# Card header with a button to minimise the card to its header bar
# (www/dpird.js does the minimising). For a card that starts minimised, give
# the card class = "card-collapsed" and use collapsed = TRUE here. Shiny
# doesn't draw outputs in a minimised card until it is opened.
collapsible_header <- function(..., collapsed = FALSE) {
  card_header(
    class = "collapsible-header",
    div(class = "collapsible-title", ...),
    tags$button(
      type = "button",
      class = "card-collapse-btn",
      title = "Minimise or expand",
      `aria-label` = "Minimise or expand",
      `aria-expanded` = if (collapsed) "false" else "true",
      bsicons::bs_icon("chevron-up")
    )
  )
}
