# Real source inventory and ISAM pixel-level audit. No synthetic inputs.
parse_map <- function(path, kind, expected_year, domains) {
  rx <- if(kind=="TOTAL") "^defra_([[:alnum:]]+)_cmaq_(uk10|uk2)_([0-9]{4})\\.tif$" else
    "^defra_([[:alnum:]]+)_([[:alnum:]]+)_sa_(uk10|uk2)_([0-9]{4})\\.tif$"
  m <- regmatches(basename(path),regexec(rx,basename(path),ignore.case=TRUE))[[1]]
  if (!length(m)) return(NULL)
  out <- if(kind=="TOTAL") list(p=tolower(m[2]),sector="",domain=tolower(m[3]),year=as.integer(m[4])) else
    list(p=tolower(m[2]),sector=toupper(m[3]),domain=tolower(m[4]),year=as.integer(m[5]))
  if(out$year!=expected_year || !out$domain %in% domains) return(NULL)
  out
}
cmaq_source_key <- function(kind,inf) paste(kind,inf$domain,inf$p,inf$sector,inf$year,sep="|")
cmaq_layer_key <- function(kind,inf) paste(kind,inf$domain,inf$p,if(nzchar(inf$sector)) inf$sector else "all",inf$year,sep="_")
scan_cmaq_sources <- function(cfg,qc) {
  sources <- list(); ambiguous <- character()
  scan <- function(dir,kind,year) {
    if(!dir.exists(dir)) {qc_add(qc,"info",kind,year,dir,"Directory not available yet."); return(invisible(NULL))}
    files <- list.files(dir,pattern="\\.tif$",full.names=TRUE,ignore.case=TRUE)
    n <- 0L
    for(p in files) {
      inf <- parse_map(p,kind,year,cfg$domains); if(is.null(inf)) next
      key <- cmaq_source_key(kind,inf)
      if(key%in%ambiguous || !is.null(sources[[key]])) {
        qc_add(qc,"error",kind,year,p,"Duplicate map key; all ambiguous files excluded.")
        sources[key] <<- NULL
        ambiguous <<- unique(c(ambiguous,key))
        next
      }
      sources[[key]] <<- list(path=p,kind=kind,info=inf); n<-n+1L
    }
    if(!n) qc_add(qc,"info",kind,year,dir,"No matching maps yet.")
  }
  scan(cfg$baseline_total,"TOTAL",cfg$baseline_year)
  for(y in cfg$years) {
    scan(year_path(cfg$projection_total,y),"TOTAL",y)
    scan(year_path(cfg$projection_isam,y),"SA",y)
  }
  sources
}

# Compare the actual cell values, not file checksums, names or rounded statistics.
# Non-finite cells are all invalid for this dashboard; their mask must also match.
raster_payload <- function(path) {
  tryCatch({
    r <- open_raster(path)
    v <- terra::values(r,mat=FALSE)
    ok <- is.finite(v)
    if(!any(ok)) stop("No finite raster cells.")
    list(raster=r,values=v,finite=ok,n_nonzero=sum(v[ok]!=0),
         minimum=min(v[ok]),mean=mean(v[ok]),maximum=max(v[ok]),error="")
  },error=function(e)list(error=conditionMessage(e)))
}
same_payload <- function(a,b) {
  if(nzchar(a$error)||nzchar(b$error)) return(FALSE)
  same_grid(a$raster,b$raster) && identical(a$finite,b$finite) &&
    all(a$values[a$finite]==b$values[b$finite])
}
empty_isam_audit <- function() data.frame(
  key=character(),domain=character(),pollutant_tag=character(),year=integer(),sector=character(),
  source_file=character(),source_min=numeric(),source_mean=numeric(),source_max=numeric(),
  source_nonzero=integer(),source_duplicate_with=character(),matches_total=logical(),
  prepared_file=character(),prepared_check=character(),status=character(),blocked=logical())
audit_isam <- function(sources,index=NULL,prepared_dir=NULL) {
  sa <- Filter(function(x) x$kind=="SA",sources)
  if(!length(sa)) return(empty_isam_audit())
  groups <- split(sa,vapply(sa,function(x) paste(x$info$domain,x$info$p,x$info$year,sep="|"),character(1)))
  if(!is.null(index)) index <- as.data.frame(index,stringsAsFactors=FALSE)
  checked <- !is.null(prepared_dir)
  result <- list()
  for(gr in groups) {
    inf <- gr[[1]]$info; inf$sector <- ""
    total_src <- sources[[cmaq_source_key("TOTAL",inf)]]
    total <- if(is.null(total_src)) NULL else raster_payload(total_src$path)
    payloads <- lapply(gr,function(x) raster_payload(x$path))
    for(i in seq_along(gr)) {
      x <- gr[[i]]; z <- x$info; a <- payloads[[i]]
      key <- cmaq_layer_key("SA",z)
      expected <- paste0(key,"_original.tif")
      good <- !nzchar(a$error)
      dup <- character()
      if(good && a$n_nonzero>0L) {
        for(j in setdiff(seq_along(gr),i)) {
          if(same_payload(a,payloads[[j]])) dup <- c(dup,gr[[j]]$info$sector)
        }
      }
      same_total <- if(!good||is.null(total)||nzchar(total$error)) NA else
        a$n_nonzero>0L && same_payload(a,total)
      pcheck <- "Not checked"
      pfile <- ""
      if(checked) {
        k <- if(!is.null(index) && "key"%in%names(index)) which(index$key==key) else integer()
        if(length(k)!=1L) {
          pcheck <- if(length(k)>1L) "Ambiguous index rows" else "Missing index row"
        } else {
          row <- index[k,,drop=FALSE]
          pfile <- as.character(row$file[1])
          fields_ok <- all(c("type","domain","pollutant_tag","year","sector","source_file","file","display_file")%in%names(row)) &&
            isTRUE(row$type[1]=="SA" && row$domain[1]==z$domain && row$pollutant_tag[1]==z$p &&
              as.integer(row$year[1])==z$year && row$sector[1]==z$sector &&
              row$source_file[1]==basename(x$path) && row$file[1]==expected && row$display_file[1]==expected)
          if(!fields_ok) pcheck <- "Incorrect index/file mapping"
          else if(!file.exists(file.path(prepared_dir,expected))) pcheck <- "Prepared file missing"
          else if(!good) pcheck <- "Source unreadable"
          else {
            b <- raster_payload(file.path(prepared_dir,expected))
            pcheck <- if(nzchar(b$error)) paste("Prepared raster error:",b$error) else
              if(same_payload(a,b)) "Exact match" else "Prepared values or native grid differ from source"
          }
        }
      }
      blocked <- !good || length(dup)>0L || (checked && pcheck!="Exact match")
      reasons <- c(if(!good) paste("Source raster error:",a$error),
        if(length(dup)) paste("Identical nonzero source values and grid:",paste(sort(dup),collapse=", ")),
        if(checked && pcheck!="Exact match") pcheck,
        if(isTRUE(same_total)) "Identical to total concentration (check source attribution)")
      status <- if(length(reasons))paste(reasons,collapse="; ") else
        if(good && a$n_nonzero==0L) "Verified zero layer" else if(checked) "Verified source and prepared raster" else "Source readable"
      result[[length(result)+1L]] <- data.frame(
        key=key,domain=z$domain,pollutant_tag=z$p,year=z$year,sector=z$sector,source_file=basename(x$path),
        source_min=if(good)a$minimum else NA_real_,source_mean=if(good)a$mean else NA_real_,
        source_max=if(good)a$maximum else NA_real_,source_nonzero=if(good)a$n_nonzero else NA_integer_,
        source_duplicate_with=paste(sort(dup),collapse="|"),matches_total=same_total,
        prepared_file=pfile,prepared_check=pcheck,status=status,blocked=blocked)
    }
  }
  do.call(rbind,result)
}
