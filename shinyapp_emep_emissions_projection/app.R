source("app_helpers.R",local=TRUE)
d <- read_data("map_totals.csv")
points <- read_data("country_points.csv")
years <- read_data("years.csv")$year
quality <- read_data("quality.csv")
if(!nrow(d))stop("Run prepare.sh emep and restart this app.")
ui<-navbarPage("EMEP | Projection emissions",header=app_theme,
  tabPanel("Year comparison",sidebarLayout(sidebarPanel(width=3,
    selectInput("pollutant","Pollutant",sort(unique(d$pollutant))),
    selectInput("sector","GNFR sector",character()),
    selectInput("country","Country for comparison",c("All countries"="ALL",sort(unique(d$country)))),
    checkboxGroupInput("years","Show years",years,selected=years),
    provider_control(),selectInput("scale","Shared colour scale",c("Robust"="robust","Full range"="full")),
    helpText("Markers represent country totals at a stable grid-cell centre, not a gridded emissions map. Click a country marker to compare it across years.")),
    mainPanel(width=9,uiOutput("map_grid"),plotOutput("trend",height="320px"),DTOutput("year_table")))),
  tabPanel("Sector breakdown",h4("Selected pollutant and country"),
    plotOutput("sector_plot",height="450px"),DTOutput("sector_table"),downloadButton("sector_dl","Download sector comparison")),
  tabPanel("Summary",downloadButton("summary_dl","Download selected totals"),DTOutput("summary")),
  tabPanel("Data availability",DTOutput("quality")))
server<-function(input,output,session){
  observeEvent(input$pollutant,{
    z<-d[d$pollutant==input$pollutant,,drop=FALSE];choices<-unique(c("ALL_SECTORS",sort(z$sector)))
    updateSelectInput(session,"sector",choices=named_choices(choices,ifelse(choices=="ALL_SECTORS","All sectors",choices)),selected=choose(choices,isolate(input$sector)))
  })
  selected<-reactive({req(input$pollutant,input$sector);d[d$pollutant==input$pollutant&d$sector==input$sector,,drop=FALSE]})
  country_data<-reactive({z<-selected();if(input$country!="ALL")z<-z[z$country==input$country,,drop=FALSE];z})
  show_years<-reactive(sort(as.integer(input$years)))
  output$map_grid<-renderUI(year_grid("emep",show_years(),selected()$year,400))
  for(yy in years)local({
    y<-yy;id<-paste0("emep",y)
    output[[id]]<-renderLeaflet({
      z<-selected();sc<-common_scale(z,mode=input$scale,values=z$emission_tonne,palette="YlOrRd")
      v<-merge(row_year(z,y),points,by="country")
      m<-map_base(input$provider,c(-28,28,50,72))
      if(nrow(v)){
        radius<-4+16*sqrt(pmax(0,v$emission_tonne)/max(1,sc$high))
        m<-m%>%addCircleMarkers(lng=v$lon,lat=v$lat,layerId=v$country,radius=pmin(radius,24),
          color="#424b52",weight=1,fillColor=sc$pal(v$emission_tonne),fillOpacity=.85,
          label=paste(v$country,fmt(v$emission_tonne),"tonne"))%>%
          addLegend(colors=sc$colors,labels=sc$labels,title="tonne/year",opacity=1)
      } else m<-m%>%addControl("Data not available",position="topright")
      map_sync(m,"emep")
    })
    observeEvent(input[[paste0(id,"_marker_click")]],{v<-input[[paste0(id,"_marker_click")]];if(!is.null(v$id))updateSelectInput(session,"country",selected=v$id)})
  })
  yr<-reactive(year_total_table(country_data(),years,"emission_tonne","tonne"))
  output$trend<-renderPlot(year_bar(yr(),paste(input$country,input$pollutant,input$sector),"tonne/year"))
  output$year_table<-renderDT(render_dt(yr()))
  sector_data<-reactive({
    req(input$pollutant);z<-d[d$pollutant==input$pollutant&d$sector!="ALL_SECTORS",,drop=FALSE]
    if(input$country!="ALL")z<-z[z$country==input$country,,drop=FALSE]
    if(!nrow(z))return(data.frame(year=integer(),sector=character(),emission_tonne=numeric()))
    aggregate(emission_tonne~year+sector,z,sum)
  })
  output$sector_plot<-renderPlot({
    z<-sector_data();validate(need(nrow(z)>0,"No individual sector data."))
    # Side-by-side per-sector bars; NA years/sectors are omitted rather than filled as zero.
    op<-par(mar=c(10,5,3,1));on.exit(par(op))
    m<-xtabs(emission_tonne~year+sector,z)
    present<-xtabs(~year+sector,z);m[present==0]<-NA
    barplot(m,beside=TRUE,las=2,col=colorRampPalette(c("#b2d8e2","#104c6a"))(nrow(m)),
      legend.text=rownames(m),args.legend=list(x="topright",cex=.85),ylab="tonne/year",main="Emissions by GNFR sector and year")
  })
  output$sector_table<-renderDT(render_dt(sector_data()))
  output$sector_dl<-export_csv("emep_sector_comparison.csv",sector_data)
  output$summary<-renderDT(render_dt(country_data()))
  output$summary_dl<-export_csv("emep_projection_totals.csv",country_data)
  output$quality<-renderDT(render_dt(quality))
}
shinyApp(ui,server)
