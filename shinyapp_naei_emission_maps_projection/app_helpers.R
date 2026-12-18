# Shared functions copied to each independently deployable app.
library(shiny)
library(leaflet)
library(terra)
library(RColorBrewer)
library(DT)
library(htmlwidgets)
library(magrittr)
data_dir <- "processed_data"
read_data <- function(name) {
  p <- file.path(data_dir,name)
  if(!file.exists(p)) return(data.frame())
  read.csv(p, stringsAsFactors=FALSE,check.names=FALSE,na.strings=c("NA",""))
}
fmt <- function(x) ifelse(is.finite(x),formatC(x,digits=4,format="g"),"Unavailable")
named_choices <- function(v,l=v) setNames(as.character(v),as.character(l))
choose <- function(x,previous) if(length(x)&&!is.null(previous)&&previous %in% x) previous else head(x,1)
years_available <- function(d,ys) paste(ys,ifelse(ys %in% d$year,"","(not available)"))
row_year <- function(d,y) d[!is.na(d$year)&d$year==as.integer(y),,drop=FALSE]
field <- function(d,x,default="") if(nrow(d)&&x %in% names(d)&&!is.na(d[[x]][1])) d[[x]][1] else default
numeric_range <- function(x,fallback=c(0,1)) {
  x <- x[is.finite(x)]
  if(!length(x)) return(fallback)
  range(x)
}
# Fixed common bins for all available years, including those not displayed.
common_scale <- function(d,mode="robust",manual_lo=0,manual_hi=100,diverging=FALSE,palette="YlOrRd",nbins=8L,values=NULL) {
  nbins<-max(3L,as.integer(nbins))
  if(diverging && nbins%%2L!=0L) nbins<-nbins+1L
  if(!is.null(values)) {
    values <- values[is.finite(values)]
    full <- numeric_range(values)
    robust <- if(length(values)) as.numeric(quantile(abs(values),.98,names=FALSE)) else 1
  } else {
    full <- numeric_range(c(d$minimum,d$maximum))
    a <- d$q98_abs[is.finite(d$q98_abs)]
    robust <- if(length(a)) max(a) else 1
  }
  if(mode=="manual" && is.finite(manual_lo)&&is.finite(manual_hi)&&manual_hi>manual_lo) {
    lo<-manual_lo;hi<-manual_hi
  } else if(mode=="full") {lo<-full[1];hi<-full[2]} else {
    lo<-min(0,full[1]);hi<-max(0,robust)
  }
  if(diverging) {
    mx<-if(mode=="robust")robust else max(abs(c(lo,hi)),na.rm=TRUE)
    if(!is.finite(mx)||mx==0)mx<-1
    lo<--mx;hi<-mx
  }
  if(!is.finite(lo)||!is.finite(hi)||lo>=hi) {lo<-0;hi<-max(1,abs(lo))}
  b<-seq(lo,hi,length.out=nbins+1L)
  pn <- if(diverging) "RdBu" else if(palette %in% rownames(brewer.pal.info)) palette else "YlOrRd"
  cols<-colorRampPalette(brewer.pal(min(9,brewer.pal.info[pn,"maxcolors"]),pn))(nbins)
  if(diverging) cols<-rev(cols) # negative blue, positive red
  # Saturate outside the display range without modifying the native raster.
  pal <- function(v) {
    out <- rep("#00000000",length(v));ok<-is.finite(v)
    out[ok]<-cols[pmin(nbins,pmax(1L,findInterval(v[ok],b,all.inside=TRUE)))]
    out
  }
  labels<-paste(fmt(head(b,-1)),fmt(tail(b,-1)),sep=" to ")
  labels[1]<-paste0("≤ ",fmt(b[2]));labels[nbins]<-paste0("≥ ",fmt(b[nbins]))
  list(breaks=b,colors=cols,pal=pal,labels=labels,low=lo,high=hi)
}
basemap <- function(provider="CartoDB.Positron") leaflet(options=leafletOptions(preferCanvas=TRUE)) %>% addProviderTiles(provider)
bounds_for <- function(d,default=c(-12,48,4,61)) {
  if(!nrow(d)||!all(c("xmin","ymin","xmax","ymax")%in%names(d)))return(default)
  out<-c(min(d$xmin,na.rm=TRUE),min(d$ymin,na.rm=TRUE),max(d$xmax,na.rm=TRUE),max(d$ymax,na.rm=TRUE))
  if(any(!is.finite(out)))default else out
}
map_base <- function(provider,b) basemap(provider) %>% fitBounds(b[1],b[2],b[3],b[4])
map_sync <- function(m,group) {
  # Register in browser and copy pan/zoom to other currently visible maps in this group.
  htmlwidgets::onRender(m, "function(el,x,data){var m=this;window.projectionMaps=window.projectionMaps||{}; var g=window.projectionMaps[data]||{};window.projectionMaps[data]=g;g[el.id]=m;m.on('moveend',function(){if(g._busy)return;g._busy=true;Object.keys(g).forEach(function(k){if(k==='_busy'||g[k]===m||!document.getElementById(k))return;var n=g[k];try{if(n.getZoom()!==m.getZoom()||n.getCenter().distanceTo(m.getCenter())>1)n.setView(m.getCenter(),m.getZoom(),{animate:false});}catch(e){}});g._busy=false;});}",data=group)
}
map_raster <- function(d,scale,provider,opacity,b,group,legend_title=NULL) {
  m<-map_base(provider,b)
  if(!nrow(d))return(map_sync(m %>% addControl("Data not available",position="topright"),group))
  p<-file.path(data_dir,d$display_file[1])
  if(!file.exists(p))return(map_sync(m %>% addControl("Prepared raster missing",position="topright"),group))
  r<-terra::rast(p)
  # Leaflet expects Web Mercator; nearest-neighbour keeps cell values for display.
  m<-tryCatch(m %>% addRasterImage(r,colors=scale$pal,opacity=opacity,method="ngb",maxBytes=32*1024^2),
      error=function(e)m %>% addControl(paste("Raster display error:",htmltools::htmlEscape(conditionMessage(e))),position="topright"))
  m<-m %>% addLegend(colors=scale$colors,labels=scale$labels,
                     title=if(is.null(legend_title))d$unit[1] else legend_title,opacity=1,position="bottomright")
  map_sync(m,group)
}
year_grid <- function(prefix,ys,available,height=430) {
  if(!length(ys))return(div(class="alert alert-info","Select at least one year."))
  widths<-if(length(ys)==1L)12 else 6
  tagList(lapply(seq(1,length(ys),by=2),function(i) {
    ids<-seq(i,min(i+1,length(ys)))
    fluidRow(lapply(ids,function(j)column(widths,
      div(class="year-card",h4(paste(ys[j],if(!ys[j]%in%available)"(not available)" else "")),
          leafletOutput(paste0(prefix,ys[j]),height=paste0(height,"px"))))))
  }))
}
native_value <- function(d,lon,lat) {
  if(!nrow(d)||!is.finite(lon)||!is.finite(lat)||abs(lon)>180||abs(lat)>90)return(NA_real_)
  tryCatch({
    r<-terra::rast(file.path(data_dir,d$file[1]))
    pt<-terra::vect(data.frame(lon=lon,lat=lat),geom=c("lon","lat"),crs="EPSG:4326")
    pt<-terra::project(pt,terra::crs(r))
    as.numeric(terra::extract(r,pt)[1,2])
  },error=function(e)NA_real_)
}
year_total_table <- function(d,ys,field_name,unit) {
  values<-vapply(ys,function(y) {
    z<-row_year(d,y);if(nrow(z)) sum(z[[field_name]]) else NA_real_
  },numeric(1))
  available<-which(is.finite(values))
  ref<-if(length(available))available[1] else NA_integer_
  ref_year<-if(is.na(ref))NA_integer_ else ys[ref]
  ref_value<-if(is.na(ref))NA_real_ else values[ref]
  delta<-values-ref_value
  pct<-if(is.finite(ref_value)&&ref_value>0)100*delta/ref_value else rep(NA_real_,length(ys))
  data.frame(year=ys,value=values,unit=rep(unit,length(ys)),reference_year=rep(ref_year,length(ys)),
             change_from_reference=delta,percent_change_from_reference=pct)
}
year_bar <- function(d,main,ylab) {
  validate(need(nrow(d)>0&&any(is.finite(d$value)),"No data available for this selection."))
  vals<-d$value;v<-vals;v[!is.finite(v)]<-0
  yr<-range(c(v,0));if(diff(yr)==0)yr<-c(0,1)
  bp<-barplot(v,names.arg=d$year,main=main,ylab=ylab,col=ifelse(is.na(vals),"#dddddd","#287b94"),ylim=yr*1.1)
  abline(h=0,col="grey40")
  text(bp,ifelse(is.na(vals),0,vals),labels=ifelse(is.na(vals),"Unavailable",fmt(vals)),
       pos=ifelse(v<0,1,3),cex=.8,xpd=NA)
}
export_csv <- function(filename,reactive_data) downloadHandler(filename=function()filename,content=function(p)write.csv(reactive_data(),p,row.names=FALSE,na=""))
render_dt <- function(x) {
  if(!ncol(x)) x <- data.frame(Status="No records available")
  DT::datatable(x,rownames=FALSE,filter="top",options=list(pageLength=15,scrollX=TRUE))
}
app_theme <- tags$head(tags$style(HTML(".navbar-default{background:#123e55;border:0}.navbar-default .navbar-brand,.navbar-default .navbar-nav>li>a{color:#fff}.navbar-default .navbar-nav>.active>a{background:#d9eef2;color:#123e55}.year-card{border:1px solid #dbe5e9;border-radius:6px;padding:10px;background:white;margin-bottom:16px}.year-card h4{margin:0 0 9px;color:#123e55;font-weight:600}.well{background:#f4f8fa;border-color:#dbe5e9}.help-block{font-size:12px}.container-fluid{max-width:1800px}")))
provider_control <- function(id="provider") selectInput(id,"Basemap",choices=c("Light"="CartoDB.Positron","OpenStreetMap"="OpenStreetMap","Dark"="CartoDB.DarkMatter"))
scale_controls <- function(prefix="") tagList(
  selectInput(paste0(prefix,"scale"),"Shared colour range",c("Robust (98th percentile)"="robust","Full data range"="full","Manual"="manual")),
  conditionalPanel(paste0("input.",prefix,"scale == 'manual'"),numericInput(paste0(prefix,"low"),"Minimum",0),numericInput(paste0(prefix,"high"),"Maximum",100)),
  sliderInput(paste0(prefix,"bins"),"Colour classes",3,12,8),sliderInput(paste0(prefix,"opacity"),"Opacity",0.1,1,.8,.1))
