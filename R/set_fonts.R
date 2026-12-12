#' Set fonts
#'
#' Registers fonts that can be referred to as Brand (for most text) and Brand Mono (for captions). Run before using things like theme_jrp

set_fonts <- function() {

  fonts_path <- path.expand("~/Library/Fonts")

  systemfonts::register_font(
    name       = "Brand",
    plain      = file.path(fonts_path, "Aspekta-400.ttf"),
    bold       = file.path(fonts_path, "Aspekta-700.ttf"),
    italic     = file.path(fonts_path, "Inter-Italic.ttf"),
    bolditalic = file.path(fonts_path, "Inter-BoldItalic.ttf")
  )

  systemfonts::register_font(
    name       = "Brand Mono",
    plain      = file.path(fonts_path, "RobotoMono-Regular.ttf"),
    bold       = file.path(fonts_path, "RobotoMono-Bold.ttf"),
    italic     = file.path(fonts_path, "RobotoMono-Italic.ttf"),
    bolditalic = file.path(fonts_path, "RobotoMono-BoldItalic.ttf")
  )

}
