# EMEP comparison helpers. Every change is relative to the designated reference year,
# never the first available projection. These functions use prepared annual country totals.
emep_reference_series <- function(d,years,reference_year) {
  ref <- d[d$year==reference_year,,drop=FALSE]
  base <- if(nrow(ref)&&all(is.finite(ref$emission_tonne)))sum(ref$emission_tonne) else NA_real_
  out <- data.frame(year=years,value=rep(NA_real_,length(years)),
    unit=rep("tonne/year",length(years)),reference_year=rep(reference_year,length(years)),
    reference_value=rep(base,length(years)),change_from_reference=rep(NA_real_,length(years)),
    percent_change_from_reference=rep(NA_real_,length(years)),
    comparison_status=rep("",length(years)))
  for(i in seq_along(years)){
    z<-d[d$year==years[i],,drop=FALSE]
    if(!nrow(z)||!all(is.finite(z$emission_tonne))){
      out$comparison_status[i]<-"Annual data unavailable";next
    }
    out$value[i]<-sum(z$emission_tonne)
    if(!is.finite(base)){
      out$comparison_status[i]<-"Reference unavailable";next
    }
    if(!setequal(z$country,ref$country)){
      out$comparison_status[i]<-"Country coverage differs from reference";next
    }
    out$change_from_reference[i]<-out$value[i]-base
    if(base>0)out$percent_change_from_reference[i]<-100*out$change_from_reference[i]/base
    out$comparison_status[i]<-if(years[i]==reference_year)"Reference year" else if(base<=0)"Percentage unavailable: reference is not positive" else "Comparable"
  }
  out
}
emep_country_pairs <- function(d,reference_year) {
  b<-d[d$year==reference_year,,drop=FALSE]
  v<-b$emission_tonne[match(d$country,b$country)]
  d$reference_emission<-v
  d$absolute_change<-d$emission_tonne-v
  d$percentage_change<-ifelse(is.finite(v)&v>0,100*d$absolute_change/v,NA_real_)
  d
}
emep_wide_comparison <- function(raw,years,reference_year,combined=FALSE,include_changes=TRUE) {
  years<-sort(unique(c(reference_year,as.integer(years))))
  raw<-raw[raw$year%in%years,,drop=FALSE]
  z<-raw
  if(combined&&nrow(z)){
    z<-aggregate(emission_tonne~year+pollutant+sector+unit,z,sum)
    z$country<-"ALL_COUNTRIES"
  }
  keys<-c("pollutant","sector","country","unit")
  out<-wide_year_table(z,keys,years,"emission_tonne")
  if(!include_changes)return(out)
  b<-out[[as.character(reference_year)]]
  for(y in setdiff(years,reference_year)){
    v<-out[[as.character(y)]]
    change<-v-b
    # A combined-country comparison is meaningful only for the same reporting coverage.
    if(combined&&nrow(out)){
      coverage_ok<-vapply(seq_len(nrow(out)),function(i){
        r<-raw[raw$pollutant==out$pollutant[i]&raw$sector==out$sector[i]&raw$unit==out$unit[i],,drop=FALSE]
        setequal(r$country[r$year==reference_year],r$country[r$year==y])
      },logical(1))
      change[!coverage_ok]<-NA_real_
    }
    out[[paste0("Change ",y," vs ",reference_year)]]<-change
    out[[paste0("% change ",y," vs ",reference_year)]]<-ifelse(is.finite(b)&b>0,100*change/b,NA_real_)
  }
  out
}
