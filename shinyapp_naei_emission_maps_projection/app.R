source("app_helpers.R",local=TRUE)
idx<-read_data("index.csv")
points<-read_data("point_sources.csv")
ptot<-read_data("point_totals.csv")
area<-read_data("summary_totals.csv")
country<-read_data("country_totals.csv")
all_main<-read_data("all_main_totals.csv")
ratios<-read_data("scaling_factors.csv")
factors<-read_data("point_factors.csv")
quality<-read_data("quality.csv")
years<-read_data("years.csv")$year
if(!nrow(idx)&&!nrow(ptot)&&!nrow(factors))stop("Run prepare.sh naei and restart this app.")
area_years<-setdiff(years,min(years))
point_years<-years
pollutants<-unique(rbind(idx[,c("pollutant_tag","pollutant"),drop=FALSE],
  data.frame(pollutant_tag=unique(ptot$pollutant_tag),pollutant=toupper(unique(ptot$pollutant_tag)))))
pollutants<-pollutants[!duplicated(pollutants$pollutant_tag),,drop=FALSE]
ui<-navbarPage("NAEI | Projection emissions",header=app_theme,
  tabPanel("Area maps",sidebarLayout(
    sidebarPanel(width=3,selectInput("pollutant","Pollutant",named_choices(pollutants$pollutant_tag,pollutants$pollutant)),
      selectInput("group","Sector level",c("Main SNAP sectors"="main","Subsectors"="subsector")),
      selectInput("sector","Sector",character()),checkboxGroupInput("ayears","Years",area_years,selected=area_years),
      provider_control("aprovider"),scale_controls("a"),
      checkboxInput("overlay","Overlay corresponding point sources (main SNAP only)",FALSE),
      helpText("Area grids show annual mass per native cell. Lower-resolution display copies average neighbouring cells; totals and queries always use original rasters."),
      helpText("Select a main sector or a subsector. They overlap, so are never added together.")),
    mainPanel(width=9,uiOutput("area_selection"),uiOutput("native_status"),uiOutput("area_grid"),
      h4("Same-location comparison"),fluidRow(column(4,numericInput("lon","Longitude",-0.1276,step=.01)),
        column(4,numericInput("lat","Latitude",51.5072,step=.01))),DTOutput("area_at_point"),
      plotOutput("area_trend",height="320px"),DTOutput("area_table")))),
  tabPanel("Point maps",sidebarLayout(
    sidebarPanel(width=3,selectInput("ppollutant","Pollutant",named_choices(unique(ptot$pollutant_tag),toupper(unique(ptot$pollutant_tag)))),
      selectInput("psector","SNAP sector",character()),checkboxGroupInput("pyears","Years",point_years,selected=point_years),
      provider_control("pprovider"),selectInput("pscale","Shared colour range",c("Robust"="robust","Full range"="full")),
      helpText("Point source emissions are the annual EmsToUse_YYYY values, not projection factors. Markers combine records at one coordinate for the selected sector and pollutant."),
      helpText("Unmapped emissions remain in the totals below.")),
    mainPanel(width=9,uiOutput("point_grid"),plotOutput("point_trend",height="320px"),DTOutput("point_table")))),
  tabPanel("Native area grid",helpText("Uses the Area maps selection and original raster, without geographical reprojection."),plotOutput("native_area",height="850px")),
  tabPanel("Area & point summary",h4("Area totals: selected sector"),DTOutput("summary_area"),downloadButton("area_dl","Download area totals"),
    h4("All main SNAP sectors"),helpText("Total across a01–a11, shown only when all 11 main-sector layers exist for a pollutant and year."),DTOutput("all_main"),h4("UK country area totals"),helpText("Raster cell centre assignment; cells outside country polygons are not assigned."),
    DTOutput("country_table"),downloadButton("country_dl","Download country totals"),
    h4("Point totals: selected pollutant and sector"),DTOutput("summary_point"),downloadButton("point_dl","Download point totals")),
  tabPanel("Projection factors",h4("Area: descriptive ratio to 2030"),helpText("These are calculated from projected area totals. They are not additional scaling factors."),
    DTOutput("ratios"),downloadButton("ratio_dl","Download area ratios"),
    h4("Point source: applied projection factors"),fluidRow(column(4,selectInput("fsp","Species",sort(unique(factors$Species)))),
      column(4,selectInput("fsnap","SNAP sector",c("All"="ALL",sort(unique(factors$SNAPSector)))))),
    DTOutput("factors"),downloadButton("factor_dl","Download factors")),
  tabPanel("Data availability",h4("Area layers"),DTOutput("availability"),h4("Preparation messages"),DTOutput("quality")))
server<-function(input,output,session){
  observeEvent(list(input$pollutant,input$group),{
    z<-idx[idx$pollutant_tag %in% input$pollutant & idx$group_type %in% input$group,,drop=FALSE]
    c<-unique(z[,c("sector","sector_description"),drop=FALSE])
    updateSelectInput(session,"sector",choices=named_choices(c$sector,paste(c$sector,c$sector_description,sep=" | ")),
      selected=choose(c$sector,isolate(input$sector)))
  })
  observeEvent(input$ppollutant,{
    z<-ptot[ptot$pollutant_tag %in% input$ppollutant,,drop=FALSE];s<-sort(unique(z$aq_group))
    s<-unique(c(intersect("ALL_POINT",s),s))
    updateSelectInput(session,"psector",choices=named_choices(s,ifelse(s=="ALL_POINT","All point sources",ifelse(grepl("^a[0-9]",s),paste("SNAP",sub("^a0?","",s)),s))),
      selected=choose(s,isolate(input$psector)))
  })
  area_data<-reactive(idx[idx$pollutant_tag %in% input$pollutant & idx$group_type %in% input$group & idx$sector %in% input$sector,,drop=FALSE])
  points_data<-reactive(points[points$pollutant_tag %in% input$ppollutant & points$aq_group %in% input$psector,,drop=FALSE])
  point_tot<-reactive(ptot[ptot$pollutant_tag %in% input$ppollutant & ptot$aq_group %in% input$psector,,drop=FALSE])
  ay<-reactive(sort(as.integer(input$ayears)));py<-reactive(sort(as.integer(input$pyears)))
  ascale<-reactive({z<-area_data();common_scale(z,input$ascale,input$alow,input$ahigh,FALSE,field(z,"palette","YlOrRd"),input$abins)})
  output$area_selection<-renderUI({z<-area_data();if(!nrow(z))return(div(class="alert alert-warning","Area data unavailable for this selection."))
    h3(paste(field(z,"pollutant"),field(z,"sector_description"),paste0(field(z,"unit"),"/native cell"),sep=" | "))})
  output$native_status<-renderUI({
    z<-area_data()
    if(nrow(z)&&any(!file.exists(file.path(data_dir,z$file))))div(class="alert alert-info",
      "This deployment contains display previews only. Exact native-cell queries and native maps are unavailable; annual totals still come from original rasters.")
  })
  output$area_grid<-renderUI(year_grid("area",ay(),area_data()$year))
  output$point_grid<-renderUI(year_grid("point",py(),point_tot()$year))
  for(yy in years)local({
    y<-yy;a_id<-paste0("area",y);p_id<-paste0("point",y)
    output[[a_id]]<-renderLeaflet({
      z<-area_data();d<-row_year(z,y)
      m<-map_raster(d,ascale(),input$aprovider,input$aopacity,bounds_for(z),"naei-area",
        legend_title=paste(field(z,"unit"),"/ native cell"))
      if(isTRUE(input$overlay)&&identical(input$group,"main")&&nrow(d)){
        p<-points[points$year==y&points$pollutant_tag==input$pollutant&points$aq_group==input$sector,,drop=FALSE]
        if(nrow(p))m<-m%>%addCircleMarkers(lng=p$lon,lat=p$lat,radius=3,color="#173f8a",weight=1,fillOpacity=.7,
          label=paste("Point:",fmt(p$point_emission),p$unit))
      }
      m
    })
    observeEvent(input[[paste0(a_id,"_click")]],{
      e<-input[[paste0(a_id,"_click")]];updateNumericInput(session,"lon",value=e$lng);updateNumericInput(session,"lat",value=e$lat)
    })
    output[[p_id]]<-renderLeaflet({
      p<-points_data();v<-row_year(p,y);t<-row_year(point_tot(),y)
      sc<-common_scale(data.frame(),input$pscale,values=p$point_emission,palette="YlOrRd")
      m<-map_base(input$pprovider,c(-9,49,3,61))
      if(nrow(v)){
        radius<-3+12*sqrt(pmax(v$point_emission,0)/max(sc$high,.Machine$double.eps))
        m<-m%>%addCircleMarkers(lng=v$lon,lat=v$lat,radius=pmin(18,radius),color="#545454",weight=.4,
          fillColor=sc$pal(v$point_emission),fillOpacity=.82,
          label=paste(fmt(v$point_emission),v$unit,"|",v$n_records,"records"))%>%
          addLegend(colors=sc$colors,labels=sc$labels,title=paste(field(v,"unit"),"/ location"),opacity=1)
      } else m<-m%>%addControl(if(nrow(t))"No mapped coordinates" else "Data not available",position="topright")
      map_sync(m,"naei-point")
    })
  })
  output$area_at_point<-renderDT({
    req(is.finite(input$lon),is.finite(input$lat));z<-area_data()
    render_dt(data.frame(year=ay(),value=vapply(ay(),function(y)native_value(row_year(z,y),input$lon,input$lat),numeric(1)),
                         unit=rep(field(z,"unit"),length(ay()))))
  })
  area_tot<-reactive(year_total_table(area_data(),area_years,"total",field(area_data(),"unit")))
  pyears_tot<-reactive(year_total_table(point_tot(),point_years,"point_source_emission",field(point_tot(),"unit")))
  output$area_trend<-renderPlot(year_bar(area_tot(),"Annual area emissions by year",field(area_data(),"unit")))
  output$point_trend<-renderPlot(year_bar(pyears_tot(),"Annual point emissions by year",field(point_tot(),"unit")))
  output$area_table<-renderDT(render_dt(area_tot()))
  output$point_table<-renderDT(render_dt(merge(pyears_tot(),point_tot()[,intersect(c("year","mapped_emission","unmapped_emission","n_records","n_mapped"),names(point_tot())),drop=FALSE],by="year",all.x=TRUE)))
  output$native_area<-renderPlot({
    z<-area_data();s<-ascale();ys<-ay();validate(need(length(ys)>0,"Select years in Area maps."))
    validate(need(!nrow(z)||all(file.exists(file.path(data_dir,z$file))),"Native GeoTIFFs are not included in this preview-only deployment."))
    par(mfrow=c(ceiling(length(ys)/2),min(2,length(ys))),mar=c(2,2,3,3))
    for(y in ys){
      d<-row_year(z,y);if(!nrow(d)){plot.new();title(paste(y,"not available"));next}
      r<-terra::rast(file.path(data_dir,d$file[1]))
      terra::plot(terra::clamp(r,lower=s$low,upper=s$high,values=TRUE),breaks=s$breaks,col=s$colors,
        main=paste(y,d$pollutant[1],d$unit[1]))
    }
  })
  area_summary<-reactive(area[area$pollutant_tag%in%input$pollutant&area$aq_group%in%input$sector,,drop=FALSE])
  country_summary<-reactive(country[country$pollutant_tag%in%input$pollutant&country$aq_group%in%input$sector,,drop=FALSE])
  ratio_summary<-reactive(ratios[ratios$pollutant_tag%in%input$pollutant&ratios$aq_group%in%input$sector,,drop=FALSE])
  factor_summary<-reactive({z<-factors[factors$Species%in%input$fsp,,drop=FALSE];if(!is.null(input$fsnap)&&input$fsnap!="ALL")z<-z[as.character(z$SNAPSector)==input$fsnap,,drop=FALSE];z})
  output$all_main<-renderDT(render_dt(all_main[all_main$pollutant_tag%in%input$pollutant,,drop=FALSE]))
  output$summary_area<-renderDT(render_dt(area_summary()));output$area_dl<-export_csv("naei_area_totals.csv",area_summary)
  output$country_table<-renderDT(render_dt(country_summary()));output$country_dl<-export_csv("naei_country_totals.csv",country_summary)
  output$summary_point<-renderDT(render_dt(point_tot()));output$point_dl<-export_csv("naei_point_totals.csv",point_tot)
  output$ratios<-renderDT(render_dt(ratio_summary()));output$ratio_dl<-export_csv("naei_area_year_ratios.csv",ratio_summary)
  output$factors<-renderDT(render_dt(factor_summary()));output$factor_dl<-export_csv("naei_point_projection_factors.csv",factor_summary)
  output$availability<-renderDT(render_dt(idx[,intersect(c("year","pollutant","sector","group_type","unit","source_file","n_valid"),names(idx))]))
  output$quality<-renderDT(render_dt(quality))
}
shinyApp(ui,server)
