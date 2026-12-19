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
  if(!is.finite(lo)||!is.finite(hi)) {lo<-0;hi<-1}
  if(lo>=hi) {v<-lo;lo<-min(0,v);hi<-max(0,v);if(lo==hi)hi<-lo+1}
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
basemap_choices <- c("Street (OpenStreetMap)"="OpenStreetMap.Mapnik",
  "Street (Esri)"="Esri.WorldStreetMap","Satellite (Esri)"="Esri.WorldImagery",
  "Topographic (Esri)"="Esri.WorldTopoMap","Light grey (Esri)"="Esri.WorldGrayCanvas")
basemap <- function(provider="OpenStreetMap.Mapnik") {
  if(is.null(provider)||!provider %in% unname(basemap_choices))provider<-"OpenStreetMap.Mapnik"
  leaflet(options=leafletOptions(preferCanvas=TRUE)) %>% addProviderTiles(provider)
}
bounds_for <- function(d,default=c(-12,48,4,61)) {
  if(!nrow(d)||!all(c("xmin","ymin","xmax","ymax")%in%names(d)))return(default)
  out<-c(min(d$xmin,na.rm=TRUE),min(d$ymin,na.rm=TRUE),max(d$xmax,na.rm=TRUE),max(d$ymax,na.rm=TRUE))
  if(any(!is.finite(out)))default else out
}
map_base <- function(provider,b) basemap(provider) %>% fitBounds(b[1],b[2],b[3],b[4])
replace_basemap <- function(session,ids,provider) {
  if(is.null(provider)||!provider%in%unname(basemap_choices))return(invisible(NULL))
  for(id in ids)leafletProxy(id,session=session) %>% clearTiles() %>% addProviderTiles(provider)
}
map_sync <- function(m,group) {
  # Register in browser and copy pan/zoom to other currently visible maps in this group.
  htmlwidgets::onRender(m, "function(el,x,data){var m=this;if(m.getContainer){m.getContainer().style.cursor='crosshair';}m.on('click',function(e){if(window.Shiny)Shiny.setInputValue(el.id+'_location_click',{lat:e.latlng.lat,lng:e.latlng.lng,nonce:Date.now()+Math.random()},{priority:'event'});});window.projectionMaps=window.projectionMaps||{}; var g=window.projectionMaps[data]||{};window.projectionMaps[data]=g;g[el.id]=m;m.on('moveend',function(){if(g._busy)return;g._busy=true;Object.keys(g).forEach(function(k){if(k==='_busy'||g[k]===m||!document.getElementById(k))return;var n=g[k];try{if(n.getZoom()!==m.getZoom()||n.getCenter().distanceTo(m.getCenter())>1)n.setView(m.getCenter(),m.getZoom(),{animate:false});}catch(e){}});g._busy=false;});}",data=group)
}
# Leaflet draws PNGs on a spherical Web Mercator basemap. Warp the cell
# values first, then let Leaflet derive bounds from the *warped* raster.
# Passing a native LCC/BNG raster with project=TRUE can place the warped
# image at the extent of the transformed native corners instead.
web_mercator_raster <- function(r) {
  target <- terra::rast(nrows=1,ncols=1,xmin=0,xmax=1,ymin=0,ymax=1,crs="EPSG:3857")
  already <- terra::compareGeom(r,target,lyrs=FALSE,crs=TRUE,ext=FALSE,
                                rowcol=FALSE,res=FALSE,stopOnError=FALSE)
  if(isTRUE(already)) return(r)
  terra::project(r,"EPSG:3857",method="near")
}
add_aligned_raster <- function(m,r,colors,opacity) {
  warped <- web_mercator_raster(r)
  # SpatRaster retains its real metre-based extent and CRS. Do NOT relabel
  # its coordinates as WGS84 or reproject the pixels a second time.
  leaflet::addRasterImage(m,warped,colors=colors,opacity=opacity,
                          project=FALSE,method="ngb",maxBytes=32*1024^2)
}
map_raster <- function(d,scale,provider,opacity,b,group,legend_title=NULL) {
  m<-map_base(provider,b)
  if(!nrow(d))return(map_sync(m %>% addControl("Data not available",position="topright"),group))
  p<-file.path(data_dir,d$display_file[1])
  if(!file.exists(p))return(map_sync(m %>% addControl("Prepared raster missing",position="topright"),group))
  m<-tryCatch(add_aligned_raster(m,terra::rast(p),colors=scale$pal,opacity=opacity),
      error=function(e)m %>% addControl(paste("Raster display error:",htmltools::htmlEscape(conditionMessage(e))),position="topright"))
  m<-m %>% addLegend(colors=scale$colors,labels=scale$labels,
                     title=if(is.null(legend_title))d$unit[1] else legend_title,opacity=1,position="bottomright")
  map_sync(m,group)
}
map_ids <- function(prefix,ys) if(length(ys))paste0(prefix,ys) else character()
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
# All clicks use the original raster, never the projected/downsampled display image.
valid_location <- function(lon,lat) length(lon)==1L&&length(lat)==1L&&
  is.finite(lon)&&is.finite(lat)&&abs(lon)<=180&&abs(lat)<=90
native_sample <- function(d,lon,lat) {
  unavailable <- function(status) list(value=NA_real_,status=status)
  if(!valid_location(lon,lat))return(unavailable("Invalid coordinates"))
  if(!nrow(d))return(unavailable("Layer unavailable"))
  if(!file.exists(file.path(data_dir,d$file[1])))return(unavailable("Native raster not included"))
  tryCatch({
    r<-terra::rast(file.path(data_dir,d$file[1]))
    pt<-terra::vect(data.frame(lon=lon,lat=lat),geom=c("lon","lat"),crs="EPSG:4326")
    pt<-terra::project(pt,terra::crs(r))
    cell<-terra::cellFromXY(r,terra::crds(pt))
    if(!length(cell)||is.na(cell[1]))return(unavailable("Outside grid"))
    value<-as.numeric(terra::extract(r,pt)[1,2])
    if(!is.finite(value))return(unavailable("No data at location"))
    list(value=value,status="Available")
  },error=function(e)unavailable(paste("Query error:",conditionMessage(e))))
}
native_value <- function(d,lon,lat) native_sample(d,lon,lat)$value
location_table <- function(d,years,lon,lat) {
  r<-lapply(years,function(y)native_sample(row_year(d,y),lon,lat))
  data.frame(year=years,value=vapply(r,function(x)x$value,numeric(1)),
    unit=rep(field(d,"unit"),length(years)),status=vapply(r,function(x)x$status,character(1)))
}
coordinate_label <- function(loc) sprintf("Latitude %.5f, longitude %.5f",loc$lat,loc$lng)
location_popup <- function(title,loc,tab) {
  as.character(tags$div(style="min-width:230px",
    tags$strong(title),tags$p(style="margin:5px 0",coordinate_label(loc)),
    tags$table(style="width:100%;border-collapse:collapse;font-size:12px;",
      tags$thead(tags$tr(tags$th("Year"),tags$th("Value"),tags$th("Status"))),
      tags$tbody(lapply(seq_len(nrow(tab)),function(i)
        tags$tr(tags$td(style="padding:4px",tab$year[i]),
          tags$td(style="padding:4px;text-align:right;",if(is.finite(tab$value[i]))paste(fmt(tab$value[i]),tab$unit[i]) else "—"),
          tags$td(style="padding:4px",tab$status[i])))))))
}
# Draw a non-interactive marker on every visible map. Only the clicked map opens a popup.
mark_query <- function(m,loc) {
  if(is.null(loc)||!valid_location(loc$lng,loc$lat))return(m)
  m %>% addCircleMarkers(lng=loc$lng,lat=loc$lat,radius=7,color="#111111",
    weight=2,fill=FALSE,group="query-location",options=pathOptions(interactive=FALSE))
}
show_query_popup <- function(session,ids,loc,tab,title) {
  if(is.null(loc)||!valid_location(loc$lng,loc$lat)||!length(ids))return(invisible(NULL))
  target<-if(!is.null(loc$id)&&loc$id%in%ids)loc$id else ids[1]
  popup<-location_popup(title,loc,tab)
  for(id in ids) {
    m<-leafletProxy(id,session=session) %>% clearGroup("query-location") %>% clearGroup("query-popup")
    m<-mark_query(m,loc)
    if(id==target)m<-m %>% addPopups(lng=loc$lng,lat=loc$lat,popup=popup,group="query-popup",
      options=popupOptions(autoPan=FALSE,maxWidth=480,closeButton=TRUE))
  }
}
query_controls <- function(prefix="",title="Click a map or enter coordinates") {
  tagList(h4("Location comparison"),helpText(title),
    fluidRow(column(4,numericInput(paste0(prefix,"lon"),"Longitude",-0.1276,min=-180,max=180,step=.0001)),
             column(4,numericInput(paste0(prefix,"lat"),"Latitude",51.5072,min=-90,max=90,step=.0001)),
             column(4,div(style="padding-top:25px;",actionButton(paste0(prefix,"query"),"Query location",class="btn-primary")))))
}
record_query <- function(session,reactive_loc,event,id,prefix="") {
  if(is.null(event)||!valid_location(event$lng,event$lat))return(invisible(NULL))
  updateNumericInput(session,paste0(prefix,"lon"),value=event$lng)
  updateNumericInput(session,paste0(prefix,"lat"),value=event$lat)
  reactive_loc(list(lng=event$lng,lat=event$lat,id=id,nonce=Sys.time()))
}
# Wide annual comparison: one row per species/sector/location/unit, no mixing of units or aggregation rows.
wide_year_table <- function(d,keys,years,value_col) {
  stopifnot(all(c(keys,"year",value_col)%in%names(d)))
  keys<-unique(keys);out<-unique(d[,keys,drop=FALSE])
  for(y in years) {
    v<-unique(d[d$year==y & !is.na(d$year),c(keys,value_col),drop=FALSE])
    if(anyDuplicated(v[,keys,drop=FALSE]))stop("Duplicate year/species/sector rows in the prepared table; check the data.")
    names(v)[ncol(v)]<-as.character(y)
    if(nrow(v))out<-merge(out,v,by=keys,all.x=TRUE,sort=FALSE) else out[[as.character(y)]]<-rep(NA_real_,nrow(out))
  }
  if(nrow(out))out<-out[do.call(order,out[keys]),,drop=FALSE]
  out[,c(keys,as.character(years)),drop=FALSE]
}
all_or_one <- function(x,selection,all_code="__ALL__") {
  if(is.null(selection)||all_code%in%selection)rep(TRUE,length(x)) else x%in%selection
}
all_choices <- function(values,labels=values,all_label="All") c(setNames("__ALL__",all_label),named_choices(values,labels))
# Point locations are based on the prepared coordinates; match a marker across all years.
point_key <- function(lon,lat) sprintf("%.10f|%.10f",lon,lat)
point_location_table <- function(p,totals,years,lon,lat) {
  k<-point_key(lon,lat)
  v<-p[point_key(p$lon,p$lat)==k,,drop=FALSE]
  values<-vapply(years,function(y) {
    z<-row_year(v,y)
    if(nrow(z))sum(z$point_emission) else NA_real_
  },numeric(1))
  data.frame(year=years,value=values,unit=rep(field(totals,"unit",field(p,"unit")),length(years)),
    status=ifelse(is.finite(values),"Available",ifelse(years%in%totals$year,"No record at location","Year unavailable")))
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
app_theme <- tags$head(tags$style(HTML(".navbar-default{background:#123e55;border:0}.navbar-default .navbar-brand,.navbar-default .navbar-nav>li>a{color:#fff}.navbar-default .navbar-nav>.active>a{background:#d9eef2;color:#123e55}.year-card{border:1px solid #dbe5e9;border-radius:6px;padding:10px;background:white;margin-bottom:16px}.location-panel{border:1px solid #dbe5e9;background:#f7fbfc;border-radius:6px;padding:12px;margin:0 0 12px}.location-panel h4{margin-top:0}.year-card h4{margin:0 0 9px;color:#123e55;font-weight:600}.well{background:#f4f8fa;border-color:#dbe5e9}.help-block{font-size:12px}.container-fluid{max-width:1800px}")))
provider_control <- function(id="provider") radioButtons(id,"Basemap",choices=basemap_choices,selected="OpenStreetMap.Mapnik")
scale_controls <- function(prefix="") tagList(
  selectInput(paste0(prefix,"scale"),"Shared colour range",c("Robust (98th percentile)"="robust","Full data range"="full","Manual"="manual")),
  conditionalPanel(paste0("input.",prefix,"scale == 'manual'"),numericInput(paste0(prefix,"low"),"Minimum",0),numericInput(paste0(prefix,"high"),"Maximum",100)),
  sliderInput(paste0(prefix,"bins"),"Colour classes",3,12,8),sliderInput(paste0(prefix,"opacity"),"Opacity",0.1,1,.8,.1))
