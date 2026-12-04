.libPaths(c('<R_USER_LIBRARY>',.libPaths()))
Sys.setlocale('LC_CTYPE','English_United States.utf8')
suppressPackageStartupMessages({library(data.table);library(arrow);library(fixest);library(digest);library(jsonlite)})
setwd('<PROJECT_ROOT>')
C <- '<D088_BUILD_WORKSPACE>/code/coarse_bands_v1';O <- '<D088_BUILD_WORKSPACE>/results/coarse_bands_v1'
sp <- file.path(C,'specification_frozen.json');cfg <- fromJSON(sp)
stopifnot(digest(file=sp,algo='sha256')==readLines(file.path(C,'specification_frozen.sha256'))[1])
stopifnot(!file.exists(file.path(O,'all_coefficients.csv')))
for (p in names(cfg$inputs_sha256)) stopifnot(digest(file=p,algo='sha256')==cfg$inputs_sha256[[p]])
d <- as.data.table(read_parquet('<D088_BUILD_WORKSPACE>/data/annual_common_sample.parquet'))
counts <- as.data.table(read_parquet('<D088_BUILD_WORKSPACE>/data/rival_counts_unified.parquet'))
d[,fuel_id:=as.character(fuel_id)];counts[,fuel_id:=as.character(fuel_id)]
keys <- c('research_site_id','year','fuel_id')
key_hash <- function(x) { z<-copy(x[,..keys]);setorderv(z,keys);digest(paste0(paste(z[,do.call(paste,c(.SD,sep='|'))],collapse='\n'),'\n'),algo='sha256',serialize=FALSE) }
prep<-fromJSON('<D088_BUILD_WORKSPACE>/diagnostics/preparation_manifest.json')
for(f in cfg$fuels)stopifnot(key_hash(d[fuel_id==f])==prep$common_sample_keys[[f]]$sha256)
radius<-fromJSON('<D088_BUILD_WORKSPACE>/specification/design_D076_frozen.json')$radii_km
ends<-cfg$band_upper_km; groups<-c('other','same','unknown');bounds<-c(0,head(ends,-1))
population<-paste0('pop_ring_',c('0_1','1_2_5','2_5_5','5_10','10_20','20_40'),'km')
access<-c('a_junction','ctrl_on_carriageway','ctrl_via_junction');traffic<-c('traffic_max_lv_adt_250m','traffic_mean_lv_adt_2500m')
for(v in c(population,traffic))d[,(paste0('l_',v)):=log1p(get(v))]
controls<-c(paste0('l_',population),access,paste0('l_',traffic))
settings<-ssc(K.adj=TRUE,K.fixef='nonnested',G.adj=TRUE,G.df='min',t.df='min')
setFixest_nthreads(2)
dir.create(file.path(O,'models'),showWarnings=FALSE)
results<-list();reg<-list();nn<-0L;aggregation<-list()
for(f in cfg$fuels)for(metric_value in cfg$metrics){
 base<-copy(d[fuel_id==f]);selected<-counts[fuel_id==f & metric==metric_value]
 selected<-selected[base[,..keys],on=keys,nomatch=0L]
 cols<-paste0('n_',groups)
 wide<-dcast(selected,research_site_id+year+fuel_id~band,value.var=cols)
 sample<-merge(base,wide,by=keys,all.x=TRUE,sort=FALSE)
 stopifnot(nrow(sample)==nrow(base),!anyDuplicated(sample[,..keys]),key_hash(sample)==key_hash(base))
 for(g in groups)for(b in seq_along(ends)){
  fine<-which(radius>bounds[b] & radius<=ends[b]);stopifnot(length(fine)>0)
  cc<-paste0('n_',g,'_',fine);dest<-paste0('coarse_',g,'_',b)
  stopifnot(!anyNA(sample[,..cc]));sample[,(dest):=rowSums(.SD),.SDcols=cc]
  # Counts from adjacent fine rings must equal the corresponding difference of cumulative counts.
  check<-selected[band==max(fine),c(keys,paste0('cum_',g)),with=FALSE]
  setnames(check,paste0('cum_',g),'upper')
  if(min(fine)>1){lo<-selected[band==min(fine)-1,c(keys,paste0('cum_',g)),with=FALSE];setnames(lo,paste0('cum_',g),'lower');check<-merge(check,lo,by=keys);check[,expected:=upper-lower]}else check[,expected:=upper]
  chk<-merge(sample[,c(keys,dest),with=FALSE],check[,c(keys,'expected'),with=FALSE],by=keys)
  stopifnot(nrow(chk)==nrow(sample),all(chk[[dest]]==chk$expected))
  aggregation[[length(aggregation)+1L]]<-data.table(fuel_id=f,metric=metric_value,group=g,band=b,lower_km=bounds[b],upper_km=ends[b],fine_bands=paste(fine,collapse=','),sum_count=sum(sample[[dest]]),nonzero_rows=sum(sample[[dest]]>0))
 }
 exposures<-unlist(lapply(groups,function(g)paste0('coarse_',g,'_',seq_along(ends))))
 for(st in cfg$steps){
  rhs<-paste(c(exposures,if(st!='S0')controls),collapse=' + ')
  fe<-if(st=='S5')'municipality^year + brand_record_year' else 'municipality^year'
  formula_text<-paste('relative_price_cents ~',rhs,'|',fe)
  fit<-feols(as.formula(formula_text),sample,vcov=~municipality,ssc=settings,fixef.rm='none',notes=FALSE,warn=TRUE)
  stopifnot(nobs(fit)==nrow(sample),!length(fit$collin.var))
  nn<-nn+1L;id<-paste(f,metric_value,st,sep='__');ct<-as.data.table(coeftable(fit),keep.rownames='term');setnames(ct,c('term','estimate','std_error','statistic','p_value'))
  ci<-as.data.table(confint(fit),keep.rownames='term');setnames(ci,c('term','ci95_low','ci95_high'));ct<-merge(ct,ci,by='term')
  ct[,`:=`(model_id=id,fuel_id=f,metric=metric_value,step=st,role=ifelse(term%in%exposures,'rival','control'))]
  ct[,group:=ifelse(role=='rival',sub('^coarse_(.+)_[0-9]+$','\\1',term),NA_character_)]
  ct[,band:=ifelse(role=='rival',as.integer(sub('^.*_','',term)),NA_integer_)]
  ct[,`:=`(lower_km=bounds[band],upper_km=ends[band])]
  results[[nn]]<-ct
  vv<-vcov(fit);ev<-eigen((vv+t(vv))/2,symmetric=TRUE,only.values=TRUE)$values
  reg[[nn]]<-data.table(model_id=id,fuel_id=f,metric=metric_value,step=st,nobs=nobs(fit),sites=uniqueN(sample$research_site_id),municipality_clusters=uniqueN(sample$municipality),sample_key_sha256=key_hash(sample),formula=formula_text,r_squared=unname(r2(fit,'r2')),within_r_squared=unname(r2(fit,'wr2')),min_vcov_eigenvalue=min(ev),max_vcov_eigenvalue=max(ev),dropped_terms=paste(fit$collin.var,collapse='|'))
  saveRDS(list(fit=fit,covariance=vv,sample_key_sha256=key_hash(sample),formula=formula_text),file.path(O,'models',paste0(id,'.rds')))
  message('Finished ',id)
 }
}
co<-rbindlist(results);rr<-co[role=='rival'];stopifnot(nrow(rr)==252L,all(is.finite(rr$estimate)),all(is.finite(rr$std_error)),all(rr$std_error>0))
co[,p_holm_new_family:=NA_real_];co[role=='rival',p_holm_new_family:=p.adjust(p_value,method='holm',n=252)]
fwrite(co,file.path(O,'all_coefficients.csv'));fwrite(rbindlist(reg),file.path(O,'model_registry.csv'));fwrite(rbindlist(aggregation),file.path(O,'aggregation_checks.csv'))
writeLines(capture.output(sessionInfo()),file.path(O,'sessionInfo.txt'))
write_json(list(decision='D-087',spec_sha256=digest(file=sp,algo='sha256'),code_sha256=digest(file=file.path(C,'run_coarse_bands.R'),algo='sha256'),models=nn,rival_slopes=252,new_Holm_family=252,no_sample_changes=TRUE,aggregation_checks=length(aggregation),covariance='original municipality clustering, no repairs',created_utc=format(Sys.time(),tz='UTC',usetz=TRUE)),file.path(O,'run_manifest.json'),pretty=TRUE,auto_unbox=TRUE)
message('COMPLETED ',nn,' models;252 rival slopes; all count aggregation and sample gates passed')
