source("app_helpers.R",local=TRUE)
source("naei_reference.R",local=TRUE)
idx<-read_data("index.csv")
points<-read_data("point_sources.csv")
ptot<-read_data("point_totals.csv")
area<-read_data("summary_totals.csv")
country<-read_data("country_totals.csv")
all_main<-read_data("all_main_totals.csv")
ratios<-read_data("scaling_factors.csv")
factors<-read_data("point_factors.csv")
quality<-read_data("quality.csv")
year_info<-read_data("years.csv")
years<-sort(unique(as.integer(year_info$year)))
baseline<-if("role"%in%names(year_info)&&any(year_info$role=="baseline",na.rm=TRUE))
  as.integer(year_info$year[which(year_info$role=="baseline")[1]]) else 2025L
if(!nrow(idx)&&!nrow(ptot)&&!nrow(factors))stop("Run prepare.sh naei and restart this app.")
if(!baseline%in%idx$year)stop("Run bash prepare.sh naei to prepare the actual 2025 area reference rasters.")
area_years<-if("area_year"%in%names(year_info))sort(year_info$year[year_info$area_year%in%TRUE]) else years
point_years<-if("point_year"%in%names(year_info))sort(year_info$year[year_info$point_year%in%TRUE]) else years
pollutants<-unique(rbind(idx[,c("pollutant_tag","pollutant"),drop=FALSE],
  data.frame(pollutant_tag=unique(ptot$pollutant_tag),pollutant=toupper(unique(ptot$pollutant_tag)))))
pollutants<-pollutants[!duplicated(pollutants$pollutant_tag),,drop=FALSE]
# Include failed source-layer attempts in the annual table inventory as unavailable.
# This does not create rasters, assign zero emissions or change the prepared totals.
area_table_inventory<-area
if(nrow(quality)&&all(c("dataset","severity","file","year")%in%names(quality))){
  fail<-quality[quality$dataset=="NAEI_AREA"&quality$severity=="error"&!is.na(quality$file),,drop=FALSE]
  for(i in seq_len(nrow(fail))){
    m<-regmatches(fail$file[i],regexec("^(.+)_([[:alnum:].]+)_([0-9]{4})[.]tif$",fail$file[i],ignore.case=TRUE))[[1]]
    if(!length(m))next
    key<-tolower(m[3]);if(key=="benz")key<-"bz";if(key=="pm2.5")key<-"pm25"
    sector<-tolower(m[2]);year<-as.integer(m[4])
    if(!year%in%years||any(area_table_inventory$year==year&area_table_inventory$pollutant_tag==key&
                           area_table_inventory$aq_group==sector,na.rm=TRUE))next
    species_row<-area[area$pollutant_tag==key,,drop=FALSE]
    sector_row<-area[area$aq_group==sector,,drop=FALSE]
    unit_default<-if(key%in%c("nox","voc","pm10","pm25","co","so2","nh3"))"tonne" else
      if(key%in%c("as","bap","bz","cd","ni","pb"))"kg" else "source units"
    area_table_inventory<-rbind(area_table_inventory,data.frame(year=year,pollutant_tag=key,
      pollutant=field(species_row,"pollutant",toupper(key)),aq_group=sector,
      group_type=if(sector%in%sprintf("a%02d",1:11))"main" else "subsector",
      sector_description=field(sector_row,"sector_description",sector),
      unit=field(species_row,"unit",unit_default),area_emission=NA_real_))
  }
}
table_pollutants<-unique(rbind(pollutants,area_table_inventory[,c("pollutant_tag","pollutant"),drop=FALSE]))
table_pollutants<-table_pollutants[!duplicated(table_pollutants$pollutant_tag),,drop=FALSE]
area_sectors<-unique(area_table_inventory[,c("aq_group","sector_description"),drop=FALSE])
point_sectors<-sort(unique(ptot$aq_group))
sector_name<-function(code) {
  x<-area_sectors$sector_description[match(code,area_sectors$aq_group)]
  fallback<-ifelse(code=="ALL_POINT","All point sources (combined)",
    ifelse(code=="__ALL_MAIN_TOTAL__","All main SNAP sectors (combined)",
      ifelse(grepl("^a[0-9]{2}$",code),paste("SNAP",sub("^a0?","",code)),code)))
  ifelse(is.na(x),fallback,x)
}
table_sector_values<-unique(c(sort(unique(area_sectors$aq_group)),point_sectors,"__ALL_MAIN_TOTAL__"))
table_sector_choices<-all_choices(table_sector_values,ifelse(startsWith(table_sector_values,"__"),sector_name(table_sector_values),paste(table_sector_values,sector_name(table_sector_values),sep=" | ")),
  "All sectors and subsectors")
table_species_choices<-all_choices(table_pollutants$pollutant_tag,table_pollutants$pollutant,"All species")
ui<-navbarPage("NAEI | Projection emissions",header=app_theme,
  tabPanel("Area maps",sidebarLayout(
    sidebarPanel(width=3,selectInput("pollutant","Pollutant",named_choices(pollutants$pollutant_tag,pollutants$pollutant)),
      selectInput("group","Sector level",c("Main SNAP sectors"="main","Subsectors"="subsector")),
      selectInput("sector","Sector",character()),checkboxGroupInput("ayears","Years",area_years,selected=area_years),
      provider_control("aprovider"),scale_controls("a"),
      checkboxInput("overlay","Overlay corresponding point sources (main SNAP only)",FALSE),
      helpText("Area grids show annual mass per native cell. Lower-resolution display copies average neighbouring cells; totals and queries always use original rasters."),
      helpText("Select a main sector or a subsector. They overlap, so are never added together.")),
    mainPanel(width=9,uiOutput("area_selection"),uiOutput("native_status"),
      div(class="location-panel",query_controls(title="Click any year map or enter coordinates. Compare original annual mass per native cell against the 2025 reference for every year."),
        uiOutput("area_location_label"),DTOutput("area_at_point")),
      uiOutput("area_grid"),h4(paste("Whole-grid annual area totals against",baseline)),plotOutput("area_trend",height="320px"),DTOutput("area_table")))),
  tabPanel("Point maps",sidebarLayout(
    sidebarPanel(width=3,selectInput("ppollutant","Pollutant",named_choices(unique(ptot$pollutant_tag),toupper(unique(ptot$pollutant_tag)))),
      selectInput("psector","SNAP sector",character()),checkboxGroupInput("pyears","Years",point_years,selected=point_years),
      provider_control("pprovider"),selectInput("pscale","Shared colour range",c("Robust"="robust","Full range"="full")),
      helpText("Point source emissions are the annual EmsToUse_YYYY values, not projection factors. Markers combine records at one coordinate for the selected sector and pollutant."),
      helpText("Unmapped emissions remain in the totals below.")),
    mainPanel(width=9,div(class="location-panel",h4(paste("Point-source location comparison against",baseline)),
      helpText("Click a source marker on any year map to compare emissions at exactly the same coordinates in every year."),uiOutput("point_location_label"),DTOutput("point_at_location")),
      uiOutput("point_grid"),h4(paste("All-location annual point totals against",baseline)),plotOutput("point_trend",height="320px"),DTOutput("point_table")))),
  tabPanel("Native area grid",helpText("Uses the Area maps selection and original raster, without geographical reprojection."),plotOutput("native_area",height="850px")),
  tabPanel("Emissions table",sidebarLayout(sidebarPanel(width=3,
    selectInput("table_species","Species",table_species_choices,selected="__ALL__"),
    selectInput("table_sector","Sector or subsector",table_sector_choices,selected="__ALL__"),
    checkboxGroupInput("table_years","Projection years",setdiff(years,baseline),selected=setdiff(years,baseline)),
    checkboxInput("table_changes",paste("Show changes vs",baseline),TRUE),
    selectInput("table_country","Area country",all_choices(sort(unique(country$country)),all_label="All countries"),selected="__ALL__"),
    helpText(paste("The",baseline,"reference column is always included. Filters are independent of the maps. Main SNAP sectors, subsectors and aggregate rows overlap and are never added together."))),
    mainPanel(width=9,
      h4("Area emissions by sector and year"),helpText("Blank values are unavailable, including empty or unreadable input rasters logged during preparation. They are not zero."),downloadButton("area_dl","Download area comparison"),DTOutput("summary_area"),
      h4("Combined main SNAP totals"),helpText("Total across a01–a11, shown only when all 11 main-sector layers exist for a pollutant and year."),
      DTOutput("all_main"),downloadButton("main_dl","Download main SNAP totals"),
      h4("Country area emissions"),helpText("Raster cell centre assignment; cells outside country polygons are not assigned."),
      downloadButton("country_dl","Download country comparison"),DTOutput("country_table"),
      h4("Point-source emissions by sector and year"),downloadButton("point_dl","Download point comparison"),DTOutput("summary_point"),
      h4("Point-source coverage and record counts"),DTOutput("point_coverage")))),
  tabPanel("Projection factors",h4(paste("Area: descriptive ratio to",baseline)),helpText("Calculated from the actual annual area totals. These are not additional scaling factors."),
    fluidRow(column(4,selectInput("ratio_species","Area species",table_species_choices,selected="__ALL__")),
      column(4,selectInput("ratio_sector","Area sector",all_choices(area_sectors$aq_group,area_sectors$sector_description,"All area sector rows"),selected="__ALL__"))),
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
  area_loc<-reactiveVal(NULL)
  point_loc<-reactiveVal(NULL)
  area_query<-reactive({
    q<-area_loc();req(q);z<-area_data()
    tab<-location_table(z,area_years,q$lng,q$lat)
    compatible<-if("grid_match_reference"%in%names(z))
      as.logical(z$grid_match_reference[match(tab$year,z$year)]) else rep(NA,nrow(tab))
    naei_reference_values(tab,baseline,compatible,popup=TRUE)
  })
  point_query<-reactive({
    q<-point_loc();req(q)
    naei_reference_values(point_location_table(points_data(),point_tot(),point_years,q$lng,q$lat),baseline,popup=TRUE)
  })
  output$area_location_label<-renderUI({q<-area_loc();if(is.null(q))return(helpText("No location selected."));tags$strong(coordinate_label(q))})
  output$point_location_label<-renderUI({q<-point_loc();if(is.null(q))return(helpText("No point source selected."));tags$strong(coordinate_label(q))})
  output$area_at_point<-renderDT({req(area_loc());render_dt(area_query())})
  output$point_at_location<-renderDT({req(point_loc());render_dt(point_query())})
  observeEvent(input$query,{
    if(!valid_location(input$lon,input$lat))return(showNotification("Enter valid longitude and latitude.",type="error"))
    record_query(session,area_loc,list(lng=input$lon,lat=input$lat),NULL)
  })
  observeEvent(area_loc(),{
    q<-area_loc();z<-area_data()
    show_query_popup(session,map_ids("area",ay()),q,area_query(),
      paste(field(z,"pollutant"),field(z,"sector_description"),"per native cell",sep=" | "))
  })
  observeEvent(point_loc(),{
    q<-point_loc()
    show_query_popup(session,map_ids("point",py()),q,point_query(),
      paste(toupper(input$ppollutant),sector_name(input$psector),"per source location",sep=" | "))
  })
  output$area_grid<-renderUI(year_grid("area",ay(),area_data()$year))
  output$point_grid<-renderUI(year_grid("point",py(),point_tot()$year))
  for(yy in years)local({
    y<-yy;a_id<-paste0("area",y);p_id<-paste0("point",y)
    output[[a_id]]<-renderLeaflet({
      z<-area_data();d<-row_year(z,y)
      m<-map_raster(d,ascale(),isolate(input$aprovider),input$aopacity,bounds_for(z),"naei-area",
        legend_title=paste(field(z,"unit"),"/ native cell"))
      if(isTRUE(input$overlay)&&identical(input$group,"main")&&nrow(d)){
        p<-points[points$year==y&points$pollutant_tag==input$pollutant&points$aq_group==input$sector,,drop=FALSE]
        if(nrow(p))m<-m%>%addCircleMarkers(lng=p$lon,lat=p$lat,layerId=point_key(p$lon,p$lat),radius=3,color="#173f8a",weight=1,fillOpacity=.7,
          label=paste("Point:",fmt(p$point_emission),p$unit),options=pathOptions(bubblingMouseEvents=FALSE))
      }
      mark_query(m,isolate(area_loc()))
    })
    observeEvent(input[[paste0(a_id,"_location_click")]],{
      record_query(session,area_loc,input[[paste0(a_id,"_location_click")]],a_id)
    })
    # A click on an optional point overlay also queries the native area cell underneath.
    observeEvent(input[[paste0(a_id,"_marker_click")]],{
      record_query(session,area_loc,input[[paste0(a_id,"_marker_click")]],a_id)
    })
    output[[p_id]]<-renderLeaflet({
      p<-points_data();v<-row_year(p,y);t<-row_year(point_tot(),y)
      sc<-common_scale(data.frame(),input$pscale,values=p$point_emission,palette="YlOrRd")
      m<-map_base(isolate(input$pprovider),c(-9,49,3,61))
      if(nrow(v)){
        radius<-3+12*sqrt(pmax(v$point_emission,0)/max(sc$high,.Machine$double.eps))
        m<-m%>%addCircleMarkers(lng=v$lon,lat=v$lat,layerId=point_key(v$lon,v$lat),radius=pmin(18,radius),color="#545454",weight=.4,
          fillColor=sc$pal(v$point_emission),fillOpacity=.82,options=pathOptions(bubblingMouseEvents=FALSE),
          label=paste(fmt(v$point_emission),v$unit,"|",v$n_records,"records"))%>%
          addLegend(colors=sc$colors,labels=sc$labels,title=paste(field(v,"unit"),"/ location"),opacity=1)
      } else m<-m%>%addControl(if(nrow(t))"No mapped coordinates" else "Data not available",position="topright")
      mark_query(map_sync(m,"naei-point"),isolate(point_loc()))
    })
    observeEvent(input[[paste0(p_id,"_marker_click")]],{
      e<-input[[paste0(p_id,"_marker_click")]]
      z<-points_data();p<-z[point_key(z$lon,z$lat)%in%e$id,,drop=FALSE]
      if(nrow(p))point_loc(list(lng=p$lon[1],lat=p$lat[1],id=p_id,nonce=Sys.time()))
    })
    # Background clicks report whether a source is recorded at that precise location.
    observeEvent(input[[paste0(p_id,"_location_click")]],{
      e<-input[[paste0(p_id,"_location_click")]]
      if(valid_location(e$lng,e$lat))point_loc(list(lng=e$lng,lat=e$lat,id=p_id,nonce=Sys.time()))
    })
  })
  observeEvent(input$aprovider,replace_basemap(session,map_ids("area",ay()),input$aprovider),ignoreInit=TRUE)
  observeEvent(input$pprovider,replace_basemap(session,map_ids("point",py()),input$pprovider),ignoreInit=TRUE)
  area_tot<-reactive(naei_reference_values(year_total_table(area_data(),area_years,"total",field(area_data(),"unit")),baseline))
  pyears_tot<-reactive(naei_reference_values(year_total_table(point_tot(),point_years,"point_source_emission",field(point_tot(),"unit")),baseline))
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
  # Tables use only their own independent species, sector, country and year selectors.
  ty<-reactive(sort(unique(c(baseline,as.integer(input$table_years)))))
  area_summary<-reactive({
    z<-area_table_inventory[all_or_one(area_table_inventory$pollutant_tag,input$table_species)&all_or_one(area_table_inventory$aq_group,input$table_sector)&
       area_table_inventory$year%in%ty(),,drop=FALSE]
    naei_reference_wide(z,c("pollutant","aq_group","sector_description","group_type","unit"),ty(),"area_emission",baseline,isTRUE(input$table_changes))
  })
  country_summary<-reactive({
    z<-country[all_or_one(country$pollutant_tag,input$table_species)&all_or_one(country$aq_group,input$table_sector)&
       all_or_one(country$country,input$table_country)&country$year%in%ty(),,drop=FALSE]
    z$pollutant<-toupper(z$pollutant_tag)
    naei_reference_wide(z,c("pollutant","aq_group","sector_description","country","unit"),ty(),"emission",baseline,isTRUE(input$table_changes))
  })
  main_summary<-reactive({
    z<-all_main[all_or_one(all_main$pollutant_tag,input$table_species)&all_main$year%in%ty(),,drop=FALSE]
    if(!is.null(input$table_sector)&&!input$table_sector%in%c("__ALL__","__ALL_MAIN_TOTAL__"))z<-z[0,,drop=FALSE]
    naei_reference_wide(z,c("pollutant","unit"),ty(),"area_emission",baseline,isTRUE(input$table_changes))
  })
  point_summary_long<-reactive({
    z<-ptot[all_or_one(ptot$pollutant_tag,input$table_species)&all_or_one(ptot$aq_group,input$table_sector)&
        ptot$year%in%ty(),,drop=FALSE]
    z$pollutant<-toupper(z$pollutant_tag);z$sector_description<-sector_name(z$aq_group)
    z
  })
  point_summary<-reactive(naei_reference_wide(point_summary_long(),c("pollutant","aq_group","sector_description","unit"),ty(),"point_source_emission",baseline,isTRUE(input$table_changes)))
  ratio_summary<-reactive(ratios[all_or_one(ratios$pollutant_tag,input$ratio_species)&all_or_one(ratios$aq_group,input$ratio_sector),,drop=FALSE])
  factor_summary<-reactive({z<-factors[factors$Species%in%input$fsp,,drop=FALSE];if(!is.null(input$fsnap)&&input$fsnap!="ALL")z<-z[as.character(z$SNAPSector)==input$fsnap,,drop=FALSE];z})
  output$all_main<-renderDT(render_dt(main_summary()));output$main_dl<-export_csv("naei_combined_main_snap_comparison.csv",main_summary)
  output$summary_area<-renderDT(render_dt(area_summary()));output$area_dl<-export_csv("naei_area_emissions_comparison.csv",area_summary)
  output$country_table<-renderDT(render_dt(country_summary()));output$country_dl<-export_csv("naei_country_emissions_comparison.csv",country_summary)
  output$summary_point<-renderDT(render_dt(point_summary()));output$point_dl<-export_csv("naei_point_emissions_comparison.csv",point_summary)
  output$point_coverage<-renderDT({
    z<-point_summary_long()
    render_dt(z[,intersect(c("year","pollutant","aq_group","unit","point_source_emission","mapped_emission","unmapped_emission","n_records","n_mapped"),names(z)),drop=FALSE])
  })
  output$ratios<-renderDT(render_dt(ratio_summary()));output$ratio_dl<-export_csv("naei_area_year_ratios.csv",ratio_summary)
  output$factors<-renderDT(render_dt(factor_summary()));output$factor_dl<-export_csv("naei_point_projection_factors.csv",factor_summary)
  output$availability<-renderDT(render_dt(idx[,intersect(c("year","pollutant","sector","group_type","unit","source_file","n_valid","grid_match_reference"),names(idx))]))
  output$quality<-renderDT(render_dt(quality))
}
shinyApp(ui,server)
