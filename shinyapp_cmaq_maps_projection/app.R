source("app_helpers.R",local=TRUE)
idx <- read_data("index.csv")
yr <- read_data("years.csv")
quality <- read_data("quality.csv")
if(!nrow(idx)) stop("Run prepare.sh cmaq and restart this app.")
# Empty sector strings read as NA; never treat a missing map as zero.
idx$sector[is.na(idx$sector)] <- ""
ys <- sort(unique(yr$year))
baseline <- min(ys)
future <- setdiff(ys,baseline)
types <- setNames(c("TOTAL","SA","DIFF_ABS","DIFF_PCT"),
                  c("Total concentration","ISAM contribution",paste0("Change from ",baseline," (absolute)"),paste0("Change from ",baseline," (%)")))
ui <- navbarPage("CMAQ | Projection maps",id="nav",header=app_theme,
  tabPanel("Year comparison",sidebarLayout(
    sidebarPanel(width=3,selectInput("domain","Model domain",named_choices(c("uk10","uk2"),c("UK10 (10 km)","UK2 (2 km)"))),
      selectInput("kind","Map type",types),selectInput("pollutant","Pollutant",character()),
      conditionalPanel("input.kind == 'SA'",selectInput("sector","ISAM sector",character())),
      checkboxGroupInput("years","Show years",ys,selected=ys),
      provider_control(),selectInput("palette","Concentration palette",c("Pollutant default"="default","YlOrRd","YlGnBu","Blues","Reds","Greens","Purples")),
      scale_controls(),helpText("Shared bins use all prepared years in the selection. Red = increase; blue = decrease."),
      helpText("Click any map to query the same coordinates in every year.")),
    mainPanel(width=9,uiOutput("selection"),uiOutput("map_grid"),
      h4("Same-location comparison"),fluidRow(column(4,numericInput("lon","Longitude",-0.1276,step=.01)),
        column(4,numericInput("lat","Latitude",51.5072,step=.01))),
      DTOutput("point_table"),conditionalPanel("input.kind == 'SA'",h4("ISAM contributions at this location"),DTOutput("sector_values"))))),
  tabPanel("Native grid",sidebarLayout(
    sidebarPanel(helpText("Native model CRS and original pixel values, using the selection and colour scale from Year comparison."),
      helpText("Change domain, pollutant or years in Year comparison.")),
    mainPanel(plotOutput("native_maps",height="950px")))),
  tabPanel("Statistics",fluidRow(column(8,plotOutput("mean_plot",height="360px")),column(4,uiOutput("stats_note"))),
    downloadButton("stats_dl","Download selected statistics"),DTOutput("stats_table")),
  tabPanel("Data availability",h4("Prepared layers"),DTOutput("availability"),h4("Preparation messages"),DTOutput("quality")))
server <- function(input,output,session) {
  base_sel <- reactive({req(input$domain,input$kind); idx[idx$domain==input$domain & idx$type==input$kind,,drop=FALSE]})
  observeEvent(base_sel(),{
    d<-base_sel(); p<-unique(d[,c("pollutant_tag","pollutant")])
    choices<-p$pollutant_tag
    updateSelectInput(session,"pollutant",choices=named_choices(choices,p$pollutant),
      selected=choose(choices,if(is.null(isolate(input$pollutant))||!nzchar(isolate(input$pollutant))) "no2" else isolate(input$pollutant)))
  })
  observeEvent(input$kind,{
    avail<-if(input$kind=="TOTAL")ys else future
    updateCheckboxGroupInput(session,"years",choices=avail,selected=avail)
  },ignoreInit=FALSE)
  observeEvent(list(base_sel(),input$pollutant),{
    d<-base_sel();d<-d[d$pollutant_tag %in% input$pollutant,,drop=FALSE]
    x<-unique(d[,c("sector","sector_description")]);x<-x[nzchar(x$sector),,drop=FALSE]
    updateSelectInput(session,"sector",choices=named_choices(x$sector,x$sector_description),selected=choose(x$sector,isolate(input$sector)))
  })
  selected <- reactive({
    d<-base_sel();d<-d[d$pollutant_tag %in% input$pollutant,,drop=FALSE]
    if(identical(input$kind,"SA"))d<-d[d$sector %in% input$sector,,drop=FALSE]
    d[order(d$year),,drop=FALSE]
  })
  show_years<-reactive(sort(as.integer(input$years)))
  scale<-reactive({
    d<-selected();pn<-if(identical(input$palette,"default"))field(d,"palette","YlOrRd") else input$palette
    common_scale(d,input$scale,input$low,input$high,startsWith(input$kind,"DIFF"),pn,input$bins)
  })
  output$selection<-renderUI({
    d<-selected();if(!nrow(d))return(div(class="alert alert-warning","No prepared layers for this selection."))
    tagList(h3(paste(toupper(input$domain),field(d,"pollutant"),names(types)[match(input$kind,types)],sep=" | ")),
      p(paste("Unit:",field(d,"unit"),"• Available years:",paste(d$year,collapse=", "))),
      if(input$kind=="DIFF_PCT")p(paste("100 × (projection −",baseline,") /",baseline,"; zero or missing baseline cells are excluded.")))
  })
  output$map_grid<-renderUI(year_grid("map",show_years(),selected()$year))
  for(y in ys)local({
    year<-y; id<-paste0("map",year)
    output[[id]]<-renderLeaflet({
      d<-selected()
      map_raster(row_year(d,year),scale(),input$provider,input$opacity,bounds_for(d),"cmaq")
    })
    observeEvent(input[[paste0(id,"_click")]],{
      e<-input[[paste0(id,"_click")]]
      updateNumericInput(session,"lon",value=e$lng);updateNumericInput(session,"lat",value=e$lat)
    })
  })
  point_table<-reactive({
    req(is.finite(input$lon),is.finite(input$lat))
    d<-selected();x<-vapply(show_years(),function(y)native_value(row_year(d,y),input$lon,input$lat),numeric(1))
    data.frame(year=show_years(),value=x,unit=rep(field(d,"unit"),length(x)))
  })
  output$point_table<-renderDT(render_dt(point_table()))
  output$sector_values<-renderDT({
    req(input$kind=="SA",input$pollutant)
    d<-idx[idx$type=="SA"&idx$domain==input$domain&idx$pollutant_tag==input$pollutant&idx$year%in%show_years(),,drop=FALSE]
    if(!nrow(d))return(render_dt(data.frame()))
    d$value<-vapply(seq_len(nrow(d)),function(i)native_value(d[i,],input$lon,input$lat),numeric(1))
    render_dt(d[,c("year","sector_description","value","unit")])
  })
  output$native_maps<-renderPlot({
    d<-selected();sc<-scale();years<-show_years();validate(need(length(years)>0,"Choose at least one year."))
    par(mfrow=c(ceiling(length(years)/2),min(2,length(years))),mar=c(3,3,3,4))
    for(y in years){
      z<-row_year(d,y)
      if(!nrow(z)){plot.new();title(paste(y,"not available"));next}
      r<-terra::rast(file.path(data_dir,z$file[1]))
      terra::plot(terra::clamp(r,lower=sc$low,upper=sc$high,values=TRUE),breaks=sc$breaks,col=sc$colors,main=paste(y,z$pollutant[1],z$unit[1]))
    }
  })
  stats<-reactive({
    d<-selected();columns<-intersect(c("year","pollutant","sector_description","unit","mean","minimum","p95","maximum","n_valid","n_cells","n_overlap","baseline_overlap_mean","projection_overlap_mean"),names(d))
    d[,columns,drop=FALSE]
  })
  output$stats_table<-renderDT(render_dt(stats()))
  output$stats_dl<-export_csv("cmaq_projection_statistics.csv",stats)
  output$mean_plot<-renderPlot({
    d<-selected();years<-if(input$kind=="TOTAL")ys else future
    year_bar(year_total_table(d,years,"mean",field(d,"unit")),"Grid-cell mean by year",field(d,"unit"))
  })
  output$stats_note<-renderUI(helpText("Means are unweighted means of finite native grid cells, not population-weighted or area-weighted exposure metrics. Difference means use only common valid cells. No model evaluation."))
  output$availability<-renderDT(render_dt(idx[,intersect(c("year","domain","type","pollutant","sector_description","unit","source_file","n_valid"),names(idx))]))
  output$quality<-renderDT(render_dt(quality))
}
shinyApp(ui,server)
