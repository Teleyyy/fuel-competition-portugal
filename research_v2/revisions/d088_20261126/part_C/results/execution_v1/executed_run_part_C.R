# One asymmetric differential cost model, under week FE (A) and brand-week FE (B).
run_part_C <- function(part_c = "research_v2/part_C", output_name = "execution_v1") {
  for (p in c("arrow","data.table","fixest","jsonlite","digest"))
    if (!requireNamespace(p,quietly=TRUE)) stop("Missing package: ",p)
  library(data.table)
  active <- jsonlite::fromJSON(file.path(part_c,"specification/ACTIVE_SPEC.json"))
  specification <- file.path(part_c,"specification",active$path)
  stopifnot(digest::digest(file=specification,algo="sha256")==active$sha256)
  cfg <- jsonlite::fromJSON(specification,simplifyVector=FALSE)
  prep <- jsonlite::fromJSON(file.path(part_c,"diagnostics/preparation_manifest.json"))
  stopifnot(identical(prep$design_sha256, active$sha256))
  prepared_hash <- unlist(prep$outputs)[grepl("regression_panel[.]parquet$",names(prep$outputs))]
  stopifnot(length(prepared_hash)==1L, digest::digest(file=file.path(part_c,"data/regression_panel.parquet"),algo="sha256") == unname(prepared_hash))
  d <- as.data.table(arrow::read_parquet(file.path(part_c,"data/regression_panel.parquet")))
  d[,fuel_id:=as.character(fuel_id)]
  d[,week:=as.IDate(week)]
  output <- file.path(part_c,"results",output_name)
  if (dir.exists(output)) stop("Output exists, choose a new version.")
  dir.create(output,recursive=TRUE)
  dir.create(file.path(output,"covariance"))
  file.copy(file.path(part_c,"code/run_part_C.R"),file.path(output,"executed_run_part_C.R"))
  warnings_log <- list()
  capture_warning <- function(expression,context) {
    withCallingHandlers(expression,warning=function(w) {
      warnings_log[[length(warnings_log)+1L]] <<- data.table(context=context,message=conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  }
  settings <- fixest::ssc(K.adj=TRUE,K.fixef="nonnested",G.adj=TRUE,G.df="min",t.df="min")
  responses <- list();coefficients <- list();models <- list();spectra <- list()
  key_columns <- c("research_site_id","fuel_id","week")
  key_hash <- function(x) {
    keys <- copy(x[,..key_columns]);setorderv(keys,key_columns)
    text <- paste0(paste(keys[,do.call(paste,c(.SD,sep="|"))],collapse="\n"),"\n")
    digest::digest(text,algo="sha256",serialize=FALSE)
  }
  for (fuel in c("2101","3201")) {
    base <- copy(d[fuel_id==fuel])
    stopifnot(!anyDuplicated(base[,..key_columns]),
              nrow(base)==prep$sample_keys[[fuel]]$rows,
              key_hash(base)==prep$sample_keys[[fuel]]$sha256)
    for (variant in c("A","B")) {
      z <- unlist(cfg[[paste0("Z_",variant)]],use.names=FALSE)
      data <- copy(base)
      target_terms <- character()
      for (variable in z) {
        for (direction in c("positive","negative")) for (lag in 0:4) {
          term <- paste(variable,direction,lag,sep="__")
          data[,(term):=get(variable)*get(paste0("cost_",direction,"_lag",lag))]
          target_terms <- c(target_terms,term)
        }
        for (lag in 0:3) {
          term <- paste(variable,"tax",lag,sep="__")
          data[,(term):=get(variable)*get(paste0("tax_lag",lag))]
          target_terms <- c(target_terms,term)
        }
      }
      fixed <- if (variant=="A") "research_site_id + week" else "research_site_id + brand_proxy^week"
      formula_text <- paste("delta_price_cents ~",paste(target_terms,collapse=" + "),"|",fixed)
      id <- paste(fuel,variant,sep="__")
      fit <- capture_warning(fixest::feols(as.formula(formula_text),data,vcov="iid",
          fixef.rm="none",notes=FALSE,warn=FALSE),paste(id,"fit"))
      stopifnot(nobs(fit)==nrow(base))
      raw <- capture_warning(fixest::vcov_cluster(fit,cluster=~municipality+week,
                              ssc=settings,vcov_fix=FALSE),paste(id,"raw covariance"))
      raw <- as.matrix(raw)
      eigenvalues <- eigen((raw+t(raw))/2,symmetric=TRUE,only.values=TRUE)$values
      tolerance <- 1e-8*max(abs(eigenvalues),1e-12)
      repair_needed <- min(eigenvalues)<0
      used <- if (repair_needed) capture_warning(fixest::vcov_cluster(fit,cluster=~municipality+week,
                         ssc=settings,vcov_fix=TRUE),paste(id,"used covariance")) else raw
      used <- as.matrix(used)
      material_non_psd <- min(eigenvalues)< -tolerance
      inference_status <- if (material_non_psd) "TWO_WAY_REPAIRED_MATERIAL_NON_PSD" else if (repair_needed) "TWO_WAY_REPAIRED_NUMERICAL" else "TWO_WAY_RAW"
      degrees <- min(uniqueN(base$municipality),uniqueN(base$week))-1L
      stopifnot(degrees>1L)
      estimates <- coef(fit)
      covariance_table <- function(matrix) {
        x<-as.data.table(as.table(matrix));setnames(x,c("term_row","term_column","covariance"));x
      }
      fwrite(covariance_table(raw),file.path(output,"covariance",paste0(id,"_raw.csv")))
      fwrite(covariance_table(used),file.path(output,"covariance",paste0(id,"_used.csv")))
      spectra[[id]] <- data.table(model_id=id,eigenvalue=eigenvalues,tolerance=tolerance)
      table <- data.table(model_id=id,fuel_id=fuel,variant=variant,term=target_terms)
      table[,estimate:=unname(estimates[term])]
      table[,std_error:=vapply(term,function(t) if(t %in% names(estimates)) sqrt(max(0,used[t,t])) else NA_real_,numeric(1))]
      table[,raw_variance:=vapply(term,function(t) if(t %in% names(estimates)) raw[t,t] else NA_real_,numeric(1))]
      table[,status:=fifelse(is.na(estimate),"ABSORBED_OR_COLLINEAR","ESTIMATED")]
      table[,statistic:=estimate/std_error]
      table[,p_value:=2*pt(-abs(statistic),df=degrees)]
      table[,ci95_low:=estimate-qt(.975,degrees)*std_error]
      table[,ci95_high:=estimate+qt(.975,degrees)*std_error]
      table[,inference_status:=inference_status]
      table[,degrees_freedom:=degrees]
      coefficients[[id]] <- table
      models[[id]] <- data.table(model_id=id,fuel_id=fuel,variant=variant,nobs=nobs(fit),
          sites=uniqueN(base$research_site_id),municipalities=uniqueN(base$municipality),weeks=uniqueN(base$week),
          first_tuesday=as.character(min(base$date)),last_tuesday=as.character(max(base$date)),
          sample_key_sha256=key_hash(base),formula=formula_text,expected_terms=length(target_terms),
          estimated_terms=length(estimates),dropped_terms=paste(fit$collin.var,collapse="|"),
          min_raw_eigenvalue=min(eigenvalues),raw_negative_eigenvalues=sum(eigenvalues<0),
          material_non_psd=material_non_psd,inference_status=inference_status,degrees_freedom=degrees)
      profiles <- cfg$responses[[paste0(variant,"_profiles")]]
      for (profile_name in names(profiles)) for (h in 0:4) {
        profile <- unlist(profiles[[profile_name]],use.names=TRUE)
        plus <- minus <- setNames(rep(0,length(target_terms)),target_terms)
        for (variable in names(profile)) for (lag in 0:h) {
          plus[paste(variable,"positive",lag,sep="__")] <- 10*profile[[variable]]
          minus[paste(variable,"negative",lag,sep="__")] <- -10*profile[[variable]]
        }
        weights <- list(R_positive=plus,R_negative=minus,asymmetry=plus+minus)
        for (response_name in names(weights)) {
          w <- weights[[response_name]]
          needs <- names(w)[abs(w)>0]
          row <- data.table(model_id=id,fuel_id=fuel,variant=variant,profile=profile_name,
                    horizon=h,response=response_name,inference_status=inference_status,
                    degrees_freedom=degrees,impulse_positive_cents=10,impulse_negative_cents=-10)
          if (!length(needs)) {
            row[,status:="REFERENCE_NORMALIZATION"]
            row[,estimate_cents:=0]
            row[,std_error:=NA_real_];row[,raw_variance:=NA_real_]
          } else if (!all(needs %in% names(estimates))) {
            row[,status:="NOT_ESTIMABLE_ALIASED_TERM"]
            row[,estimate_cents:=NA_real_];row[,std_error:=NA_real_];row[,raw_variance:=NA_real_]
          } else {
            vec <- w[names(estimates)]
            variance <- as.numeric(t(vec)%*%used%*%vec)
            raw_variance <- as.numeric(t(vec)%*%raw%*%vec)
            row[,status:="ESTIMATED_DIFFERENCE"]
            row[,estimate_cents:=sum(vec*estimates)]
            row[,std_error:=sqrt(max(0,variance))]
            row[,raw_variance:=raw_variance]
          }
          row[,ci95_low:=estimate_cents-qt(.975,degrees)*std_error]
          row[,ci95_high:=estimate_cents+qt(.975,degrees)*std_error]
          row[,p_value:=2*pt(-abs(estimate_cents/std_error),df=degrees)]
          row[,raw_std_error:=fifelse(raw_variance>=0,sqrt(pmax(raw_variance,0)),NA_real_)]
          responses[[length(responses)+1L]]<-row
        }
      }
      saveRDS(list(coefficients=estimates,covariance_raw=raw,covariance_used=used,
                   formula=formula_text,sample_key_sha256=key_hash(base),nobs=nobs(fit)),
              file.path(output,paste0(id,"_model.rds")))
      message("Completed ",id,"; ",nobs(fit)," rows, ",uniqueN(base$week)," weeks.")
    }
  }
  model_table<-rbindlist(models);response_table<-rbindlist(responses,fill=TRUE);coef_table<-rbindlist(coefficients)
  stopifnot(nrow(model_table)==4L,nrow(response_table)==150L,nrow(coef_table)==196L)
  response_table[,p_holm_family:=NA_real_]
  response_table[status=="ESTIMATED_DIFFERENCE",p_holm_family:=p.adjust(p_value,method="holm",n=120L)]
  response_table[,ci95_bonferroni_low:=estimate_cents-qt(1-.05/(2*120),degrees_freedom)*std_error]
  response_table[,ci95_bonferroni_high:=estimate_cents+qt(1-.05/(2*120),degrees_freedom)*std_error]
  fwrite(model_table,file.path(output,"model_registry.csv"))
  fwrite(coef_table,file.path(output,"all_coefficients.csv"))
  fwrite(response_table,file.path(output,"all_profile_responses.csv"))
  fwrite(rbindlist(spectra),file.path(output,"covariance_eigenvalues.csv"))
  warning_table <- if(length(warnings_log)) rbindlist(warnings_log) else data.table(context=character(),message=character())
  fwrite(warning_table,file.path(output,"warnings.csv"))
  keys <- base[,..key_columns]
  # The prepared sample key file covers both fuels; hashes in each model prove A/B identity.
  outputs<-list.files(output,recursive=TRUE,full.names=TRUE)
  jsonlite::write_json(list(created_utc=format(Sys.time(),tz="UTC",usetz=TRUE),
       design_sha256=active$sha256,preparation_sha256=digest::digest(file=file.path(part_c,"diagnostics/preparation_manifest.json"),algo="sha256"),
       code_sha256=digest::digest(file=file.path(part_c,"code/run_part_C.R"),algo="sha256"),
       models=4,contrast_rows=150,coefficient_rows=196,
       interpretation="Cumulative price-response differences from the normalized reference; common pass-through absorbed by time effects.",
       outputs=lapply(outputs,function(p)list(path=substring(p,nchar(output)+2),sha256=digest::digest(file=p,algo="sha256")))),
       file.path(output,"manifest.json"),pretty=TRUE,auto_unbox=TRUE)
  writeLines(capture.output(sessionInfo()),file.path(output,"sessionInfo.txt"))
  invisible(output)
}



