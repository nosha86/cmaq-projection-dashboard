# Fixed baseline comparisons for annual totals and location queries.
# No absent emission is replaced by zero and no comparison falls back to a future year.
naei_reference_values <- function(tab,reference_year,compatible=rep(TRUE,nrow(tab)),popup=FALSE) {
  ref<-tab$value[tab$year==reference_year]
  b<-if(length(ref)==1L&&is.finite(ref))ref else NA_real_
  valid<-is.finite(tab$value)&is.finite(b)&!is.na(compatible)&compatible
  delta<-rep(NA_real_,nrow(tab))
  delta[valid]<-tab$value[valid]-b
  pct<-if(is.finite(b)&&b>0)100*delta/b else rep(NA_real_,nrow(tab))
  tab$reference_year<-rep(reference_year,nrow(tab))
  tab$reference_value<-rep(b,nrow(tab))
  tab$change_from_reference<-delta
  tab$percent_change_from_reference<-pct
  tab$comparison_status<-ifelse(!is.finite(tab$value),"Value unavailable",
    ifelse(!is.finite(b),"Reference unavailable",
      ifelse(is.na(compatible)|!compatible,"Native grid not comparable",
        ifelse(tab$year==reference_year,"Reference year",
          ifelse(b<=0,"Percentage unavailable: reference is not positive","Comparable")))))
  if(popup){
    original<-tab$status
    tab$status<-vapply(seq_len(nrow(tab)),function(i){
      if(!is.finite(tab$value[i]))return(original[i])
      if(tab$year[i]==reference_year)return(paste(reference_year,"reference"))
      if(!is.finite(delta[i]))return(tab$comparison_status[i])
      paste("Change:",fmt(delta[i]),tab$unit[i],";",
        if(is.finite(pct[i]))paste0(fmt(pct[i]),"%") else "% unavailable")
    },character(1))
  }
  tab
}
naei_reference_wide <- function(d,keys,years,value_col,reference_year,include_changes=TRUE) {
  years<-sort(unique(c(reference_year,as.integer(years))))
  w<-wide_year_table(d,keys,years,value_col)
  if(!include_changes)return(w)
  b<-w[[as.character(reference_year)]]
  for(y in setdiff(years,reference_year)){
    delta<-w[[as.character(y)]]-b
    w[[paste0("Change ",y," vs ",reference_year)]]<-delta
    w[[paste0("% change ",y," vs ",reference_year)]]<-ifelse(is.finite(b)&b>0,100*delta/b,NA_real_)
  }
  w
}
