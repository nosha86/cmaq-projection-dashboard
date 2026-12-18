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
    mainPanel(width=9,uiOutput("selection"),
      div(class="location-panel",query_controls(title="Click any year map or enter coordinates. The popup and table compare all applicable years."),
          uiOutput("location_label"),DTOutput("point_table")),
      uiOutput("map_grid"),conditionalPanel("input.kind == 'SA'",h4("ISAM contributions at this location"),DTOutput("sector_values"))))),
  tabPanel("Native grid",sidebarLayout(
    sidebarPanel(helpText("Native model CRS and original pixel values, using the selection and colour scale from Year comparison."),
      helpText("Change domain, pollutant or years in Year comparison.")),
    mainPanel(plotOutput("native_maps",height="950px")))),
  tabPanel("Statistics",sidebarLayout(
    sidebarPanel(width=3,
      selectInput("stats_domain","Domain",c("Both domains"="__ALL__","UK10"="uk10","UK2"="uk2"),selected="__ALL__"),
      selectInput("stats_kind","Map type",types,selected="TOTAL"),
      selectInput("stats_pollutant","Pollutant",character()),
      conditionalPanel("input.stats_kind == 'SA'",selectInput("stats_sector","ISAM sector",character())),
      checkboxGroupInput("stats_years","Years",ys,selected=ys),
      selectInput("stats_metric","Chart statistic",c("Mean"="mean","Minimum"="minimum","95th percentile"="p95","Maximum"="maximum")),
      helpText("These controls are independent of the Year comparison map tab.")),
    mainPanel(width=9,plotOutput("mean_plot",height="380px"),uiOutput("stats_note"),
      downloadButton("stats_dl","Download selected statistics"),DTOutput("stats_table")))),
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
  loc<-reactiveVal(NULL)
  applicable_years<-reactive(if(input$kind=="TOTAL")ys else future)
  output$map_grid<-renderUI(year_grid("map",show_years(),selected()$year))
  for(y in ys)local({
    year<-y; id<-paste0("map",year)
    output[[id]]<-renderLeaflet({
      d<-selected()
      m<-map_raster(row_year(d,year),scale(),isolate(input$provider),input$opacity,bounds_for(d),"cmaq")
      mark_query(m,isolate(loc()))
    })
    observeEvent(input[[paste0(id,"_location_click")]],{
      record_query(session,loc,input[[paste0(id,"_location_click")]],id)
    })
  })
  observeEvent(input$provider,replace_basemap(session,map_ids("map",show_years()),input$provider),ignoreInit=TRUE)
  observeEvent(input$query,{
    if(!valid_location(input$lon,input$lat))return(showNotification("Enter valid longitude and latitude.",type="error"))
    record_query(session,loc,list(lng=input$lon,lat=input$lat),NULL)
  })
  point_table<-reactive({
    q<-loc();req(q)
    location_table(selected(),applicable_years(),q$lng,q$lat)
  })
  output$location_label<-renderUI({q<-loc();if(is.null(q))return(helpText("No location selected."));tags$strong(coordinate_label(q))})
  output$point_table<-renderDT({req(loc());render_dt(point_table())})
  observeEvent(loc(),{
    d<-selected();q<-loc()
    show_query_popup(session,map_ids("map",show_years()),q,point_table(),
      paste(toupper(input$domain),field(d,"pollutant"),names(types)[match(input$kind,types)],
        if(input$kind=="SA")field(d,"sector_description") else "",sep=" | "))
  })
  output$sector_values<-renderDT({
    q<-loc();req(q,input$kind=="SA",input$pollutant)
    d<-idx[idx$type=="SA"&idx$domain==input$domain&idx$pollutant_tag==input$pollutant&idx$year%in%applicable_years(),,drop=FALSE]
    if(!nrow(d))return(render_dt(data.frame()))
    d$value<-vapply(seq_len(nrow(d)),function(i)native_value(d[i,],q$lng,q$lat),numeric(1))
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
  # Statistics tab has a completely separate selection state.
  stats_base<-reactive({
    req(input$stats_domain,input$stats_kind)
    idx[all_or_one(idx$domain,input$stats_domain)&idx$type==input$stats_kind,,drop=FALSE]
  })
  observeEvent(stats_base(),{
    d<-stats_base();p<-unique(d[,c("pollutant_tag","pollutant"),drop=FALSE])
    choices<-all_choices(p$pollutant_tag,p$pollutant,"All pollutants")
    prev<-isolate(input$stats_pollutant)
    updateSelectInput(session,"stats_pollutant",choices=choices,
      selected=choose(unname(choices),if(is.null(prev)||!nzchar(prev))"no2" else prev))
  })
  observeEvent(input$stats_kind,{
    y<-if(input$stats_kind=="TOTAL")ys else future
    updateCheckboxGroupInput(session,"stats_years",choices=y,selected=y)
  })
  observeEvent(list(stats_base(),input$stats_pollutant),{
    d<-stats_base();x<-unique(d[all_or_one(d$pollutant_tag,input$stats_pollutant)&nzchar(d$sector),
                                  c("sector","sector_description"),drop=FALSE])
    choices<-all_choices(x$sector,x$sector_description,"All ISAM sectors")
    updateSelectInput(session,"stats_sector",choices=choices,
      selected=choose(unname(choices),isolate(input$stats_sector)))
  })
  stats_selected<-reactive({
    d<-stats_base()
    d<-d[all_or_one(d$pollutant_tag,input$stats_pollutant)&d$year%in%as.integer(input$stats_years),,drop=FALSE]
    if(identical(input$stats_kind,"SA"))d<-d[all_or_one(d$sector,input$stats_sector),,drop=FALSE]
    d[order(d$pollutant_tag,d$domain,d$sector,d$year),,drop=FALSE]
  })
  stats<-reactive({
    d<-stats_selected()
    columns<-intersect(c("year","domain","type","pollutant","sector_description","unit","mean","minimum","p95","maximum",
       "n_valid","n_cells","n_overlap","baseline_overlap_mean","projection_overlap_mean"),names(d))
    d[,columns,drop=FALSE]
  })
  output$stats_table<-renderDT(render_dt(stats()))
  output$stats_dl<-export_csv("cmaq_projection_statistics.csv",stats)
  output$mean_plot<-renderPlot({
    d<-stats_selected();metric<-input$stats_metric
    validate(need(nrow(d)>0,"No data for the statistics selection."),
      need(length(unique(d$pollutant_tag))==1L,"Select one pollutant to chart comparable units. All pollutants remain available in the table."),
      need(metric%in%names(d)&&any(is.finite(d[[metric]])),"No finite statistics for this selection."))
    y<-sort(as.integer(input$stats_years))
    groups<-unique(paste(toupper(d$domain),ifelse(nzchar(d$sector),d$sector,""),sep=" "))
    key<-paste(toupper(d$domain),ifelse(nzchar(d$sector),d$sector,""),sep=" ")
    mat<-matrix(NA_real_,nrow=length(y),ncol=length(groups),dimnames=list(y,groups))
    for(i in seq_len(nrow(d)))mat[as.character(d$year[i]),key[i]]<-d[[metric]][i]
    op<-par(mar=c(4,5,3,2));on.exit(par(op))
    cols<-grDevices::hcl.colors(length(groups),"Dark 3")
    matplot(y,mat,type="b",pch=19,lty=1,col=cols,xaxt="n",xlab="Year",ylab=field(d,"unit"),
      main=paste(field(d,"pollutant"),metric,"by domain and year"))
    axis(1,at=y,labels=y)
    legend("topright",legend=groups,col=cols,lty=1,pch=19,cex=.8,bg="white")
  })
  output$stats_note<-renderUI(helpText("Means are unweighted means of finite native grid cells, not population- or area-weighted exposure metrics. Difference means use only common valid cells. Missing years have no statistics."))
  output$availability<-renderDT(render_dt(idx[,intersect(c("year","domain","type","pollutant","sector_description","unit","source_file","n_valid"),names(idx))]))
  output$quality<-renderDT(render_dt(quality))
}
shinyApp(ui,server)
