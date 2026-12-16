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
