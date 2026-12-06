# Shared plot palette definitions. Keep the original warm palette as default.
lab_plot_palettes <- function() list(
  warm=c("#E5AA95","#E9CA91","#C1B3D4","#B4C8AD","#E8B7C3","#B7C5D2","#D6B29B","#C7AFCA"),
  sky=c("#6BAED6","#9ECAE1","#3182BD","#74C5C2","#536FA3","#B9DCEB","#8C9BC5","#3F8792"),
  sage=c("#86A789","#D7BA83","#789EAA","#C4A4AE","#B7C99C","#9A88B5","#D6A28C","#78928B"),
  pastel=c("#AEC6E8","#F2B9B7","#A8D8C1","#F2D49C","#CABBE5","#D5B9D2","#B7DCE4","#D9D9D9"),
  okabe_ito=c("#0072B2","#E69F00","#009E73","#CC79A7","#56B4E9","#D55E00","#F0E442","#000000"),
  gray=c("#555555","#B0B0B0","#777777","#D0D0D0","#333333","#999999","#E4E4E4","#696969")
)
lab_palette_choices <- function() c("Warm pastel (기존)"="warm","Navy & Sky"="sky","Sage & Earth"="sage","Soft pastel"="pastel","Okabe–Ito (색각 배려)"="okabe_ito","Grayscale"="gray")
lab_palette_mix <- function(col, target, weight) {
  x<-grDevices::col2rgb(col); y<-grDevices::col2rgb(target)[,1L]
  z<-x*(1-weight)+y*weight
  grDevices::rgb(z[1,],z[2,],z[3,],maxColorValue=255)
}
lab_palette_text <- function(col) {
  v<-grDevices::col2rgb(col)/255
  v<-ifelse(v<=.04045,v/12.92,((v+.055)/1.055)^2.4)
  l<-as.numeric(c(.2126,.7152,.0722)%*%v)
  ifelse(l>.179,"#000000","#FFFFFF")
}
lab_palette_colors <- function(palette="warm",n=8L,lines=FALSE) {
  p<-lab_plot_palettes(); palette<-match.arg(palette,names(p))
  z<-p[[palette]]; n<-as.integer(n)
  if(n<1L)return(character())
  if(n>length(z))z<-grDevices::colorRampPalette(z)(n) else z<-z[seq_len(n)]
  if(lines)z<-lab_palette_mix(z,"#000000",.32)
  z
}
lab_palette_spec <- function(palette="warm") {
  palette<-match.arg(palette,names(lab_plot_palettes()))
  fills<-lab_palette_colors(palette)
  ink<-if(palette=="warm")"#477EA5" else lab_palette_mix(fills[1L],"#000000",.28)
  dark<-if(palette=="warm")"#31475E" else lab_palette_mix(fills[1L],"#000000",.48)
  list(fill=fills[1L],ink=ink,dark=dark,light=if(palette=="warm")"#DCEEF9" else lab_palette_mix(fills[1L],"#FFFFFF",.76),heat=if(palette=="warm")"#6BAED6" else lab_palette_mix(fills[1L],"#FFFFFF",.48))
}
lab_palette_input <- function(id) shiny::selectInput(id,"그래프 팔레트",choices=lab_palette_choices(),selected="warm",width="100%")
lab_palette_preview <- function(palette) {
  z<-lab_palette_colors(palette)
  shiny::div(class="lab-palette-preview",`aria-label`=paste("Palette",palette),lapply(z,function(col)shiny::tags$span(style=paste0("background-color:",col),title=col)))
}
