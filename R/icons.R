# Value box icons in the DPIRD style: navy line drawings ----

# Image icon from www/ (navy BRUV and diver drawings)
dpird_icon_img <- function(src, alt) {
  tags$img(src = src, alt = alt, class = "dpird-icon-img")
}

# BRUV or Dive icon for the "Deployments" / "Transects" value box
method_icon <- function(dive = FALSE) {
  if (isTRUE(dive)) {
    dpird_icon_img("icon_dive_navy.png", "Diver")
  } else {
    dpird_icon_img("icon_bruv_navy.png", "Stereo-BRUV")
  }
}

# Value box icon in a light teal circle
vb_icon <- function(x) {
  div(class = "vb-icon", x)
}

# Solid fish (as in the original app)
fish_icon <- function() {
  fontawesome::fa("fish", fill = "currentColor")
}

# Species observed
species_icon <- function() {
  fontawesome::fa("fish-fins", fill = "currentColor")
}
