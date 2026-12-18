source("app_helpers.R",local=TRUE)
d <- read_data("map_totals.csv")
points <- read_data("country_points.csv")
years <- sort(unique(read_data("years.csv")$year))
quality <- read_data("quality.csv")
if(!nrow(d))stop("Run prepare.sh emep and restart this app.")
species_choices<-sort(unique(d$pollutant))
sector_choices<-sort(unique(d$sector))
sector_labels<-ifelse(sector_choices=="ALL_SECTORS","All sectors (combined total)",sector_choices)
country_choices<-sort(unique(d$country))
ui<-navbarPage("EMEP | Projection emissions",header=app_theme,
  tabPanel("Year comparison",sidebarLayout(sidebarPanel(width=3,
    selectInput("pollutant","Pollutant",species_choices),
    selectInput("sector","GNFR sector",character()),
    selectInput("country","Country for location comparison",c("All countries"="ALL",country_choices)),
    checkboxGroupInput("years","Show years",years,selected=years),
    provider_control(),selectInput("scale","Shared colour scale",c("Robust"="robust","Full range"="full")),
    helpText("Country markers represent annual country totals, not a gridded cell value. Click a marker to compare the same country across all years.")),
    mainPanel(width=9,div(class="location-panel",h4("Country comparison"),
      uiOutput("country_label"),DTOutput("year_table"),plotOutput("trend",height="250px")),uiOutput("map_grid")))),
  tabPanel("Emissions table",sidebarLayout(sidebarPanel(width=3,
    selectInput("table_species","Pollutant",all_choices(species_choices,all_label="All pollutants"),selected="__ALL__"),
    selectInput("table_sector","GNFR sector",all_choices(sector_choices,sector_labels,"All sector rows"),selected="__ALL__"),
    selectInput("table_country","Country",c("All countries (individual rows)"="__ALL__",
      "All countries (combined)"="__COMBINED__",country_choices),selected="__ALL__"),
    checkboxGroupInput("table_years","Years",years,selected=years),
    helpText("Independent of the map controls. Combined sector totals and individual sectors are separate rows, not added together.")),
    mainPanel(width=9,h4("Annual emissions by pollutant, sector and country"),
      downloadButton("summary_dl","Download comparison CSV"),DTOutput("summary"),
      h4("Sector comparison"),helpText("Choose one pollutant for the chart; all selected rows remain in the table."),
      plotOutput("sector_plot",height="450px")))),
  tabPanel("Data availability",DTOutput("quality")))
server<-function(input,output,session){
  selected_country<-reactiveVal(NULL)
  observeEvent(input$pollutant,{
    z<-d[d$pollutant==input$pollutant,,drop=FALSE];choices<-unique(c("ALL_SECTORS",sort(z$sector)))
    updateSelectInput(session,"sector",choices=named_choices(choices,ifelse(choices=="ALL_SECTORS","All sectors",choices)),selected=choose(choices,isolate(input$sector)))
  })
  selected<-reactive({req(input$pollutant,input$sector);d[d$pollutant==input$pollutant&d$sector==input$sector,,drop=FALSE]})
  country_data<-reactive({z<-selected();if(input$country!="ALL")z<-z[z$country==input$country,,drop=FALSE];z})
  show_years<-reactive(sort(as.integer(input$years)))
  output$map_grid<-renderUI(year_grid("emep",show_years(),selected()$year,400))
  location_values<-function(country_code) {
    z<-selected();z<-z[z$country==country_code,,drop=FALSE]
    tab<-year_total_table(z,years,"emission_tonne","tonne/year")
    tab$status<-ifelse(is.finite(tab$value),"Available","No country record")
    tab
  }
  for(yy in years)local({
    y<-yy;id<-paste0("emep",y)
    output[[id]]<-renderLeaflet({
      z<-selected();sc<-common_scale(z,mode=input$scale,values=z$emission_tonne,palette="YlOrRd")
      v<-merge(row_year(z,y),points,by="country")
      m<-map_base(isolate(input$provider),c(-28,28,50,72))
      if(nrow(v)){
        radius<-4+16*sqrt(pmax(0,v$emission_tonne)/max(1,sc$high))
        m<-m%>%addCircleMarkers(lng=v$lon,lat=v$lat,layerId=v$country,radius=pmin(radius,24),
          color="#424b52",weight=1,fillColor=sc$pal(v$emission_tonne),fillOpacity=.85,
          label=paste(v$country,fmt(v$emission_tonne),"tonne/year"),options=pathOptions(bubblingMouseEvents=FALSE))%>%
          addLegend(colors=sc$colors,labels=sc$labels,title="tonne/year",opacity=1)
      } else m<-m%>%addControl("Data not available",position="topright")
      mark_query(map_sync(m,"emep"),isolate(selected_country()))
    })
    observeEvent(input[[paste0(id,"_marker_click")]],{
      v<-input[[paste0(id,"_marker_click")]]
      if(is.null(v$id)||!v$id%in%country_choices)return()
      p<-points[points$country==v$id,,drop=FALSE]
      if(!nrow(p))return()
      q<-list(lng=p$lon[1],lat=p$lat[1],id=id,country=v$id)
      selected_country(q)
      updateSelectInput(session,"country",selected=v$id)
      show_query_popup(session,map_ids("emep",show_years()),q,location_values(v$id),
                       paste(v$id,input$pollutant,input$sector,sep=" | "))
    })
  })
  observeEvent(input$provider,replace_basemap(session,map_ids("emep",show_years()),input$provider),ignoreInit=TRUE)
  yr<-reactive(year_total_table(country_data(),years,"emission_tonne","tonne/year"))
  output$country_label<-renderUI({
    req(input$country,input$pollutant,input$sector)
    tags$strong(paste(if(input$country=="ALL")"All countries" else input$country,input$pollutant,input$sector,sep=" | "))
  })
  output$trend<-renderPlot(year_bar(yr(),paste(input$country,input$pollutant,input$sector),"tonne/year"))
  output$year_table<-renderDT(render_dt(yr()))
  # Independent summary filters, including all pollutants and every distinct sector.
  table_long<-reactive({
    z<-d[all_or_one(d$pollutant,input$table_species)&all_or_one(d$sector,input$table_sector)&
           d$year%in%as.integer(input$table_years),,drop=FALSE]
    req(input$table_country)
    if(input$table_country=="__COMBINED__"){
      if(nrow(z)){
        z<-aggregate(emission_tonne~year+pollutant+sector+unit,z,sum)
        z$country<-"ALL_COUNTRIES"
      }
    } else if(input$table_country!="__ALL__")z<-z[z$country==input$table_country,,drop=FALSE]
    z
  })
  table_wide<-reactive(wide_year_table(table_long(),c("pollutant","sector","country","unit"),
      sort(as.integer(input$table_years)),"emission_tonne"))
  output$summary<-renderDT(render_dt(table_wide()))
  output$summary_dl<-export_csv("emep_emission_comparison.csv",table_wide)
  output$sector_plot<-renderPlot({
    z<-table_long()
    validate(need(nrow(z)>0,"No data available for these filters."),
      need(length(unique(z$pollutant))==1L,"Select one pollutant to chart annual sector totals."))
    z<-z[z$sector!="ALL_SECTORS",,drop=FALSE]
    validate(need(nrow(z)>0,"Select individual sectors to chart their emissions."))
    # The chart totals the displayed countries per sector, never combining sector rows with ALL_SECTORS.
    z<-aggregate(emission_tonne~year+sector,z,sum)
    op<-par(mar=c(10,5,3,1));on.exit(par(op))
    m<-xtabs(emission_tonne~year+sector,z)
    present<-xtabs(~year+sector,z);m[present==0]<-NA
    barplot(m,beside=TRUE,las=2,col=grDevices::hcl.colors(nrow(m),"Dark 3"),
      legend.text=rownames(m),args.legend=list(x="topright",cex=.85),ylab="tonne/year",main="Emissions by GNFR sector and year")
  })
  output$quality<-renderDT(render_dt(quality))
}
shinyApp(ui,server)
