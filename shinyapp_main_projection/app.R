library(shiny)
base<-Sys.getenv("CMAQ_PROJECTION_APP_BASE","https://erg-modelling.shinyapps.io/")
base<-paste0(sub("/$","",base),"/")
link<-function(name,title,desc) {
  column(4,div(class="projection-card",h3(title),p(desc),
    tags$a(class="btn btn-primary",href=paste0(base,name,"/"),target="_blank",rel="noopener noreferrer","Open dashboard")))
}
ui<-fluidPage(tags$head(tags$style(HTML("body{background:#f3f7f9;color:#193b4c}.container-fluid{max-width:1200px}.hero{background:#123e55;color:white;padding:36px 28px;margin:24px 0;border-radius:8px}.projection-card{background:white;border:1px solid #d9e4e9;border-radius:8px;padding:24px;margin-bottom:18px;min-height:220px}.projection-card h3{margin-top:0;font-size:22px}.projection-card p{min-height:66px}.btn-primary{background:#176982;border-color:#176982}"))),
  div(class="hero",h1("CMAQ projection dashboard"),p("DEFRA | 2025 baseline and 2030, 2035, 2040 projections")),
  fluidRow(link("cmaq_maps_projection","CMAQ concentration and ISAM","Compare UK10 and UK2 concentrations, source contributions, and changes from 2025."),
    link("emep_emissions_projection","EMEP emissions","Compare GNFR sector and country emissions across projection years."),
    link("naei_emission_maps_projection","NAEI emissions","Compare UK area and point sources, SNAP sectors, and projection factors.")),
  p("Projection datasets appear after preparation and deployment. A missing map is not a zero concentration."))
shinyApp(ui,function(input,output,session){})
