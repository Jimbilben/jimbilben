#' Set colors
#'
#' Set a range of colors as objects in the environment
#'
#' @param print Logical, whether or not to print the names of the colors that have been set
#' @export

set_colors <- function(print = TRUE) {

  rp_blue <<- "#327291"
  rp_yellow <<- "#f2b831"
  light_yellow <<- "#efd394"
  light_blue <<- "#98cbe4"


  dark_blue <<- "#184f6a"
  mid_blue <<- "#5594b2"
  pale_blue <<- "#c9e7f7"

  old_mid_blue <<- "#4686a4"

  dust_pink <<- "#ffb1a6"
  light_dust_pink <<- "#ffcfc8"
  dark_dust_pink <<- "#de8579"

  dark_yellow <<- "#de9f10"

  fire_red <<- "#ea5b21"
  light_fire_red <<- "#ee703d"
  dark_fire_red <<- "#b9441e"

  light_teal <<- "#ccf9ee"
  teal <<- "#90dac8"
  dark_teal <<- "#3d8f7b"

  pink <<- "#ffc1c1"
  sky_blue <<- "#afe1ff"
  army_green <<- "#7aa277"
  golden_brown <<- "#8a6d2a"
  maroon <<- "#ba4b4b"

  republican_red <<- "#E81B23"
  democrat_blue <<- "#00AEF3"

  conservative_blue <<- "#0087dc"
  labour_red <<- "#d50000"
  libdem_yellow <<- "#FDBB30"
  reform_blue <<- "#23BBD1"

  rp_aw <<- "#4BB9E5"
  rp_ghd <<- "#EDB84C"
  rp_wit <<- "#2E8AAF"
  rp_surveys <<- "#09C3C6"
  rp_aici <<- "#37547C"
  rp_sp <<- "#EA9292"
  rp_gcr <<- "#839CA6"
  rp_ai <<- "#2EAF93"

  rp_navy <<- "#0C435D"
  rp_glacier <<- "#7DADC4"
  rp_teal <<- "#4BE2E5"
  rp_vivid_aqua <<- "#01C0C3"
  rp_pale_aqua <<- "#C5DADA"
  rp_light_gray <<- "#F1F3F3"
  rp_extra_light_gray <<- "#F4F7F7"
  rp_white <<- "#FFFFFF"

  if(print == TRUE) {
    print("rp_blue, mid_blue, old_mid_blue, light_blue, pale_blue, dark_blue")
    print("rp_yellow, dark_yellow, light_yellow")
    print("dust_pink, light_dust_pink, dark_dust_pink")
    print("fire_red, light_fire_red, dark_fire_red")
    print("light_teal, teal, dark_teal")
    print("pink, sky_blue, army_green, golden_brown, maroon")
    print("republican_red, democrat_blue")
    print("conservative_blue, labour_red, libdem_yellow, reform_blue")
    print("rp_aw, rp_ghd, rp_wit, rp_surveys, rp_aici, rp_sp, rp_gcr, rp_ai")
    print("rp_navy, rp_glacier, rp_teal, rp_vivid_aqua, rp_pale_aqua, rp_light_gray, rp_extra_light_gray, rp_white")
  }

}
