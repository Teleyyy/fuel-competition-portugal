# Portable reproduction entry point. Historical executed scripts remain immutable.
# Rscript research_v2/tools/reproduce_d088.R --suite primary --model-id MODEL_ID
# Rscript research_v2/tools/reproduce_d088.R --suite coarse --model-id MODEL_ID
args <- commandArgs(trailingOnly=TRUE)
option <- function(key, default=NULL) {
  at <- match(paste0("--", key), args)
  if (is.na(at)) return(default)
  if (at==length(args)) stop("Missing value for --", key)
  args[at+1L]
}
file_arg <- grep("^--file=", commandArgs(FALSE), value=TRUE)
if (!length(file_arg)) stop("Run this file with Rscript.")
script_dir <- dirname(normalizePath(sub("^--file=", "", file_arg[1]), winslash="/",mustWork=TRUE))
repo <- normalizePath(option("root", file.path(script_dir,"../..")),winslash="/",mustWork=TRUE)
version_arg <- option("version", "research_v2/revisions/d088_20261126")
version <- normalizePath(if (grepl("^(?:[A-Za-z]:|/)",version_arg)) version_arg else file.path(repo,version_arg),winslash="/",mustWork=TRUE)
for (pkg in c("data.table","arrow","fixest","jsonlite","digest")) if (!requireNamespace(pkg,quietly=TRUE)) stop("Required installed package: ",pkg)
library(data.table);fixest::setFixest_nthreads(1);setDTthreads(1)
suite <- option("suite","primary");stopifnot(suite %in% c("primary","coarse"))
folder <- if(suite=="primary") "primary_execution_v1" else "coarse_bands_v1"
registry_path <- file.path(version,"results",folder,"model_registry.csv")
coef_path <- file.path(version,"results",folder,"all_coefficients.csv")
reg <- fread(registry_path);model_id_arg <- option("model-id",if(suite=="primary") "3201__euclidean__basic__raw__circle__2__S5" else "3201__euclidean__S5")
selected <- reg[model_id==model_id_arg];stopifnot(nrow(selected)==1L)
frame_path <- file.path(version,"data/model_frames",paste0(selected$fuel_id,"_",selected$metric,".parquet"))
x <- as.data.table(arrow::read_parquet(frame_path));x[,fuel_id:=as.character(fuel_id)]
for(n in c("pop_ring_0_1km","pop_ring_1_2_5km","pop_ring_2_5_5km","pop_ring_5_10km","pop_ring_10_20km","pop_ring_20_40km","traffic_max_lv_adt_250m","traffic_mean_lv_adt_2500m")) x[,(paste0("l_",n)):=log1p(get(n))]
inputs <- c(registry_path,coef_path,frame_path)
if(suite=="primary" && selected$form=="log1p") {
 for(n in grep("^(?:n|cum)_",names(x),value=TRUE)) x[,(paste0("l_",n)):=log1p(get(n))]
}
if(suite=="coarse") {
 spec_path <- file.path(version,"specification/design_D076_frozen.json")
 coarse_path <- file.path(version,"code/coarse_bands_v1/specification_frozen.json")
 radii <- jsonlite::fromJSON(spec_path)$radii_km;ends <- jsonlite::fromJSON(coarse_path)$band_upper_km
 for(g in c("other","same","unknown")) for(i in seq_along(ends)) {
  lower <- if(i==1) 0 else ends[i-1];ix <- which(radii>lower & radii<=ends[i]);stopifnot(length(ix)>0)
  fields <- paste0("n_",g,"_",ix);x[,(paste0("coarse_",g,"_",i)):=rowSums(.SD),.SDcols=fields]
 }
 inputs <- c(inputs,spec_path,coarse_path)
}
keycols <- c("research_site_id","year","fuel_id");kk<-copy(x[,..keycols]);setorderv(kk,keycols)
key_text <- paste0(paste(kk[,do.call(paste,c(.SD,sep="|"))],collapse="\n"),"\n")
key_hash <- digest::digest(key_text,algo="sha256",serialize=FALSE);stopifnot(key_hash==selected$sample_key_sha256)
fml <- as.formula(selected$formula)
fit <- fixest::feols(fml,data=as.data.frame(x),vcov=~municipality,fixef.rm="none",notes=FALSE,warn=TRUE,ssc=fixest::ssc(K.adj=TRUE,K.fixef="nonnested",G.adj=TRUE,G.df="min",t.df="min"))
expected <- fread(coef_path)[model_id==model_id_arg & is.finite(estimate)]
estimated <- coef(fit);idx <- match(names(estimated),expected$term);stopifnot(!anyNA(idx))
beta_error <- max(abs(estimated-expected$estimate[idx]));cov_path <- file.path(version,"results",folder,if(suite=="primary")"covariance" else "models",paste0(model_id_arg,".rds"))
saved <- readRDS(cov_path)$covariance;used <- vcov(fit);stopifnot(identical(rownames(used),rownames(saved)))
cov_error <- max(abs(used-saved));stopifnot(beta_error<1e-8,cov_error<1e-8,nobs(fit)==nrow(x))
output_arg <- option("output",file.path(repo,"research_v2/diagnostics/reproduction_checks",paste0(format(Sys.time(),"%Y%m%d_%H%M%S"),"_",suite)))
output <- if(grepl("^(?:[A-Za-z]:|/)",output_arg)) output_arg else file.path(repo,output_arg)
if(dir.exists(output))stop("Output already exists; choose a new --output directory.")
dir.create(output,recursive=TRUE);write.csv(fixest::coeftable(fit),file.path(output,"coefficients.csv"));saveRDS(used,file.path(output,"covariance.rds"))
sha<-function(p)digest::digest(file=p,algo="sha256")
manifest<-list(status="PASS",suite=suite,model_id=model_id_arg,version=version,formula=selected$formula,observations=nobs(fit),sample_key_sha256=key_hash,max_coefficient_error=beta_error,max_covariance_error=cov_error,inputs_sha256=as.list(setNames(vapply(c(inputs,cov_path),sha,character(1)),c(inputs,cov_path))),entrypoint_sha256=sha(sub("^--file=","",file_arg[1])),environment=list(R=R.version.string,fixest=as.character(packageVersion("fixest"))),note="Registered model reproduction only; no new specification or source mutation.")
jsonlite::write_json(manifest,file.path(output,"manifest.json"),pretty=TRUE,auto_unbox=TRUE)
cat("PASS",model_id_arg,"N",nobs(fit),"beta error",beta_error,"covariance error",cov_error,"\n",normalizePath(output,winslash="/"),"\n")
