source("app_helpers.R",local=TRUE)
source("emep_reference.R",local=TRUE)
d <- read_data("map_totals.csv")
points <- read_data("country_points.csv")
year_info <- read_data("years.csv")
years <- sort(unique(as.integer(year_info$year)))
baseline <- if("role"%in%names(year_info)&&any(year_info$role=="baseline",na.rm=TRUE))
  as.integer(year_info$year[which(year_info$role=="baseline")[1]]) else 2025L
future_years<-setdiff(years,baseline)
quality <- read_data("quality.csv")
metadata <- read_data("metadata.csv")
blank_records <- read_data("blank_emission_records.csv")
blank_notice <- function(){
  if(!nrow(metadata)||!"blank_emission_records"%in%names(metadata))return(NULL)
  n<-sum(metadata$blank_emission_records,na.rm=TRUE)
  if(!n)return(NULL)
  zero<-all(metadata$blank_as_zero[metadata$blank_emission_records>0]%in%TRUE)
  div(class="alert alert-warning",paste(format(n,big.mark=","),
    if(zero)"blank emissions fields treated as zero using the explicit configuration." else
      "blank emissions fields excluded, as in the compliance preparation. Totals and differences use known records only; see Data availability for affected years, species, sectors and countries."))
}
if(!nrow(d)||!baseline%in%d$year)stop("Run bash prepare.sh emep to prepare the required 2025 reference and projections.")
map_modes<-c("Annual emissions"="absolute",setNames("difference",paste("Change vs",baseline,"(tonne/year)")),
  setNames("percent",paste("Change vs",baseline,"(%)")))
species_choices<-sort(unique(d$pollutant))
sector_choices<-sort(unique(d$sector))
sector_labels<-ifelse(sector_choices=="ALL_SECTORS","All sectors (combined total)",sector_choices)
country_choices<-sort(unique(d$country))
ui<-navbarPage("EMEP | Projection emissions",header=app_theme,
  tabPanel("Year comparison",sidebarLayout(sidebarPanel(width=3,
    selectInput("pollutant","Pollutant",species_choices),
    selectInput("sector","GNFR sector",character()),
    selectInput("country","Country for location comparison",c("All countries"="ALL",country_choices)),
    selectInput("map_mode","Map display",map_modes,selected="absolute"),
    checkboxGroupInput("years","Show years",years,selected=years),
    provider_control(),selectInput("scale","Shared colour scale",c("Robust"="robust","Full range"="full")),
    helpText(paste("Country markers represent country totals, not a gridded cell value. Click a marker for annual emissions and change against",baseline,"in every year. Blue = decrease, red = increase."))),
    mainPanel(width=9,blank_notice(),div(class="location-panel",h4(paste("Country comparison against",baseline)),
      uiOutput("country_label"),DTOutput("year_table"),plotOutput("trend",height="250px")),uiOutput("map_grid")))),
  tabPanel("Emissions table",sidebarLayout(sidebarPanel(width=3,
    selectInput("table_species","Pollutant",all_choices(species_choices,all_label="All pollutants"),selected="__ALL__"),
    selectInput("table_sector","GNFR sector",all_choices(sector_choices,sector_labels,"All sector rows"),selected="__ALL__"),
    selectInput("table_country","Country",c("All countries (individual rows)"="__ALL__",
      "All countries (combined)"="__COMBINED__",country_choices),selected="__ALL__"),
    checkboxGroupInput("table_years","Projection years",future_years,selected=future_years),
    checkboxInput("table_changes",paste("Show absolute and percentage changes vs",baseline),TRUE),
    helpText(paste("The",baseline,"reference column is always included. Independent of the map controls. Combined sector totals and individual sectors are separate rows, not added together."))),
    mainPanel(width=9,blank_notice(),h4("Annual emissions by pollutant, sector and country"),
      helpText(paste("Blank changes mean no comparable",baseline,"record, no projected record, or different country coverage for combined totals. Percentage change also requires a positive reference.")),
      downloadButton("summary_dl","Download comparison CSV"),DTOutput("summary"),
      h4("Sector comparison"),helpText("Choose one pollutant for the chart; all selected rows remain in the table."),
      plotOutput("sector_plot",height="450px")))),
  tabPanel("Data availability",h4("Input record counts"),DTOutput("metadata"),
    h4("Blank emission records by year, species, sector and country"),DTOutput("blank_records"),
    downloadButton("blank_dl","Download blank-record counts"),
    h4("Preparation messages"),DTOutput("quality")))
server<-function(input,output,session){
  selected_country<-reactiveVal(NULL)
  observeEvent(input$pollutant,{
    z<-d[d$pollutant==input$pollutant,,drop=FALSE];choices<-unique(c("ALL_SECTORS",sort(z$sector)))
    updateSelectInput(session,"sector",choices=named_choices(choices,ifelse(choices=="ALL_SECTORS","All sectors",choices)),selected=choose(choices,isolate(input$sector)))
  })
  selected<-reactive({req(input$pollutant,input$sector);d[d$pollutant==input$pollutant&d$sector==input$sector,,drop=FALSE]})
  country_data<-reactive({z<-selected();if(input$country!="ALL")z<-z[z$country==input$country,,drop=FALSE];z})
  observeEvent(input$map_mode,{
    choices<-if(input$map_mode=="absolute")years else future_years
    updateCheckboxGroupInput(session,"years",choices=choices,selected=choices)
  },ignoreInit=TRUE)
  show_years<-reactive({
    y<-sort(as.integer(input$years))
    if(input$map_mode=="absolute")y else intersect(y,future_years)
  })
  map_values<-reactive({
    z<-emep_country_pairs(selected(),baseline)
    mode<-input$map_mode;req(mode)
    z$display_value<-switch(mode,absolute=z$emission_tonne,difference=z$absolute_change,percent=z$percentage_change)
    if(mode!="absolute")z<-z[z$year!=baseline,,drop=FALSE]
    z[is.finite(z$display_value),,drop=FALSE]
  })
  map_unit<-reactive(if(input$map_mode=="percent")paste("% vs",baseline) else if(input$map_mode=="difference")paste("tonne/year vs",baseline) else "tonne/year")
  output$map_grid<-renderUI(year_grid("emep",show_years(),map_values()$year,400))
  location_values<-function(country_code) {
    z<-selected();z<-z[z$country==country_code,,drop=FALSE]
    tab<-emep_reference_series(z,years,baseline)
    tab$status<-vapply(seq_len(nrow(tab)),function(i){
      if(!is.finite(tab$value[i]))return("No country record")
      if(tab$year[i]==baseline)return(paste(baseline,"reference"))
      if(!is.finite(tab$change_from_reference[i]))return(tab$comparison_status[i])
      paste("Change:",fmt(tab$change_from_reference[i]),"t/year;",
        if(is.finite(tab$percent_change_from_reference[i]))paste0(fmt(tab$percent_change_from_reference[i]),"%") else "% unavailable")
    },character(1))
    tab
  }
  for(yy in years)local({
    y<-yy;id<-paste0("emep",y)
    output[[id]]<-renderLeaflet({
      z<-map_values();sc<-common_scale(z,mode=input$scale,values=z$display_value,palette="YlOrRd",diverging=input$map_mode!="absolute")
      v<-merge(row_year(z,y),points,by="country")
      m<-map_base(isolate(input$provider),c(-28,28,50,72))
      if(nrow(v)){
        radius<-4+16*sqrt(abs(v$display_value)/max(1,abs(sc$low),abs(sc$high)))
        m<-m%>%addCircleMarkers(lng=v$lon,lat=v$lat,layerId=v$country,radius=pmin(radius,24),
          color="#424b52",weight=1,fillColor=sc$pal(v$display_value),fillOpacity=.85,
          label=paste(v$country,fmt(v$display_value),map_unit()),options=pathOptions(bubblingMouseEvents=FALSE))%>%
          addLegend(colors=sc$colors,labels=sc$labels,title=map_unit(),opacity=1)
      } else m<-m%>%addControl(if(input$map_mode=="absolute")"Data not available" else paste("No comparable",baseline,"records"),position="topright")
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
  yr<-reactive(emep_reference_series(country_data(),years,baseline))
  output$country_label<-renderUI({
    req(input$country,input$pollutant,input$sector)
    tags$strong(paste(if(input$country=="ALL")"All countries" else input$country,input$pollutant,input$sector,sep=" | "))
  })
  output$trend<-renderPlot(year_bar(yr(),paste(input$country,input$pollutant,input$sector),"tonne/year"))
  output$year_table<-renderDT(render_dt(yr()))
  # Independent summary filters, including all pollutants and every distinct sector.
  table_years<-reactive(sort(unique(c(baseline,as.integer(input$table_years)))))
  table_raw<-reactive({
    z<-d[all_or_one(d$pollutant,input$table_species)&all_or_one(d$sector,input$table_sector)&
           d$year%in%table_years(),,drop=FALSE]
    req(input$table_country)
    if(!input$table_country%in%c("__COMBINED__","__ALL__"))z<-z[z$country==input$table_country,,drop=FALSE]
    z
  })
  table_wide<-reactive(emep_wide_comparison(table_raw(),table_years(),baseline,
    combined=input$table_country=="__COMBINED__",include_changes=isTRUE(input$table_changes)))
  output$summary<-renderDT(render_dt(table_wide()))
  output$summary_dl<-export_csv("emep_emission_comparison_vs_reference.csv",table_wide)
  output$sector_plot<-renderPlot({
    z<-table_raw()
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
  output$metadata<-renderDT(render_dt(metadata))
  output$blank_records<-renderDT(render_dt(blank_records))
  output$blank_dl<-export_csv("emep_blank_emission_records.csv",function()blank_records)
  output$quality<-renderDT(render_dt(quality))
}
shinyApp(ui,server)
