#!/usr/bin/env Rscript
# MULTICENTRE BAYESIAN ASSURANCE: MULTI-TARGET DESIGN + EXTERNAL CHECK
# One self-contained RStudio Source-button script. No other R scripts needed.
# Based on 17Nov validation code & publication v2; graphics match the
# standardize_manuscript_figures_RStudio_COMPLETE.R STYLE/LAB system.
# DO NOT interpret lower targets as evidence of higher diagnostic accuracy.
# The 95% marginal credible level remains 95% at EVERY width target.
options(stringsAsFactors=FALSE)

# ===================== USER SETTINGS =====================
UCI_ZIP <- 'heart+disease.zip'
MODEL_JOBLIB <- 'cleveland_svm_frozen_verified.joblib'
CLEVELAND_HELDOUT_CSV <- 'cleveland_svm_z3_scores_R.csv'
OUTPUT_PARENT <- 'multitarget_heterogeneity_sensitivity'

# Select 'smoke' first to check setup; 'publication' for final analysis.
#RUN_MODE <- 'smoke'  # 'smoke' or 'publication'
RUN_MODE <- 'publication'


# External imputation uses Cleveland TRAINING medians. Exploratory ONLY.
EXTERNAL_MISSING_MODE <- 'cleveland_train_median'
# Set TRUE to run computationally expensive repeated external subsampling.
DO_EXTERNAL_RESAMPLING <- TRUE
# 'fixed', 'variable', or 'both'. External evaluation always uses locked cut.
THRESHOLD_REGIMES <- c('fixed','variable')
# Generator and posterior mapping for PRIMARY design selection.
# 'empirical'/'empirical' is conditional on the Cleveland residual distribution;
# Gaussian/Gaussian is provided as a sensitivity analysis if enabled.
DESIGN_DGPS <- c('empirical') # Add 'gaussian' for separate DGP sensitivity
PRIMARY_DGP <- 'empirical'
PRIMARY_MAPPING <- 'empirical'
# Define the 15 prespecified design criteria.
ASSURANCE_TARGETS <- c(.60,.65,.70,.75,.8)
WIDTH_TARGETS <- c(0.2,.25,.30)
CREDIBLE_LEVEL <- .95
# Focused exploratory study: J<=8. Real external evaluation has J<=3.
# Larger J and m can be restored for a separate full-scale design analysis.
CENTRE_COUNTS <- c(2L,3L,4L,6L,8L)
PATIENTS_PER_CENTRE_GRID <- c(10L,15L,20L,25L,30L,40L,50L,60L,
                              75L,90L,100L,110L,120L,125L,150L,
                              175L,200L,250L,300L)
TAU_RATIOS <- c(.01,.20,.45,.80)
# Design-generator ratios ONLY. Analysis posterior covariance mixture is unchanged.

#DESIGN_HETEROGENEITY_RATIOS <- c(0,.10,.20,.30,.45,.60,.80)
DESIGN_HETEROGENEITY_RATIOS <- c(0,.20,.60)


RANDOM_EFFECT_CORRELATION <- .25
PRIOR_SD_MULTIPLIER <- 3
REFERENCE_PREVALENCE <- .35
PREVALENCE_CENTRE_LOGIT_SD <- .55
PREVALENCE_STUDY_LOGIT_SD <- .30
TRANSPORT_SHIFT_SD_MULTIPLIER <- .25
# Strict simulation-based selection uses 95% Wilson lower bound instead of
# point estimate. The full result also reports point-estimate selection.
USE_WILSON_LOWER_FOR_SELECTION <- TRUE
EXPLICIT_LOCKED_THRESHOLD <- NA_real_
SEED <- 20261118L
# Study design replication counts. Publication mode can take a long time.
if (RUN_MODE == 'smoke') {
  BOOTSTRAP_THRESHOLDS <- 150L
  DESIGN_SCREEN_REPS <- 40L
  DESIGN_CONFIRM_REPS <- 200L
  POST_DRAWS_SCREEN <- 250L
  POST_DRAWS_CONFIRM <- 800L
  EXTERNAL_RESAMPLE_REPS <- 200L
} else if (RUN_MODE == 'publication') {
  BOOTSTRAP_THRESHOLDS <- 10000L
  DESIGN_SCREEN_REPS <- 1500L
  DESIGN_CONFIRM_REPS <- 10000L
  POST_DRAWS_SCREEN <- 2000L
  POST_DRAWS_CONFIRM <- 4000L
  EXTERNAL_RESAMPLE_REPS <- 10000L
} else stop('RUN_MODE must be smoke or publication')
# ===================== END USER SETTINGS =====================

CENTRE_COL <- 'centre'; OUTCOME_COL <- 'disease'
SCORE_COL <- 'score_svm_decision'; SCORE_SCALE <- 'decision_margin'
SCORING_MODE <- 'locked_model'
DEVELOPMENT_CENTRE <- 'Cleveland'
ALLOW_HELDOUT_MISMATCH_FOR_EXPLORATION <- FALSE
UCI_FIELDS <- c('age','sex','cp','trestbps','chol','fbs','restecg',
                'thalach','exang','oldpeak','slope','ca','thal','num')
MODEL_FEATURES <- UCI_FIELDS[1:13]
RAW_EXTERNAL_FILES <- c(Hungary='processed.hungarian.data',
                        Switzerland='processed.switzerland.data',
                        `VA Long Beach`='processed.va.data')
DESIGN_SCORE_GENERATOR <- 'empirical'
ACCURACY_MAPPING <- 'empirical'
LOCKED_THRESHOLD <- NA_real_
WIDTH_TARGET <- .20
ASSURANCE_TARGET <- .80
# Create versioned output, never overwrite published results.
dir.create(OUTPUT_PARENT,showWarnings=FALSE,recursive=TRUE)
k <- 1L
repeat {
  OUTPUT_DIR <- file.path(OUTPUT_PARENT,sprintf('%s_%03d',RUN_MODE,k))
  if (!file.exists(OUTPUT_DIR)) {dir.create(OUTPUT_DIR);break}
  k <- k+1L
}
CHECKPOINT_DIR <- file.path(OUTPUT_DIR,'checkpoints')
dir.create(CHECKPOINT_DIR)
write_csv <- function(x,filename) write.csv(x,file.path(OUTPUT_DIR,filename),
                                             row.names=FALSE,na='')

# Manuscript figure conventions (copied from provided COMPLETE standardizer).
STYLE <- list(font='sans',family='sans',base_pt=10.5,axis_cex=.93,
  label_cex=1.06,main_cex=1.03,legend_cex=.84,line_width=1.5,
  point_cex=.94,png_dpi=300,
  grey=c('#191919','#666666','#A0A0A0'),
  pale=c('#F0F0F0','#D4D4D4','#969696','#4F4F4F'))
LAB <- list(score='SVM decision score',totals='Total patients (J x m)',
  npc='Patients per center (m)',centers='Number of centers (J)',
  assurance='Joint precision assurance',
  width='95% credible-interval width',
  external='Empirical joint precision success')
set_style <- function(mar=c(4.5,4.7,2.0,1.0)) {
  par(family=STYLE$family,las=1,bty='l',cex.axis=STYLE$axis_cex,
      cex.lab=STYLE$label_cex,cex.main=STYLE$main_cex,
      mar=mar,mgp=c(2.6,.72,0),tcl=-.25)
}
export_fig <- function(stem,draw,width=10.5,height=5.4) {
  fpdf<-file.path(OUTPUT_DIR,paste0(stem,'.pdf'))
  fpng<-file.path(OUTPUT_DIR,paste0(stem,'.png'))
  grDevices::pdf(fpdf,width=width,height=height,family='Helvetica',
                 useDingbats=FALSE,pointsize=STYLE$base_pt)
  tryCatch({draw();grDevices::dev.off()},
           error=function(e){grDevices::dev.off();stop(e)})
  png_opts<-list(filename=fpng,width=round(width*STYLE$png_dpi),
                 height=round(height*STYLE$png_dpi),res=STYLE$png_dpi,
                 pointsize=STYLE$base_pt,bg='white')
  if(capabilities('cairo')) png_opts$type<-'cairo'
  do.call(grDevices::png,png_opts)
  tryCatch({draw();grDevices::dev.off()},
           error=function(e){grDevices::dev.off();stop(e)})
}
stopif <- function(cond, msg) if (isTRUE(cond)) stop(msg, call. = FALSE)
resolve_input <- function(p) {
  candidates <- unique(c(p, file.path(getwd(),p),
                         file.path("/mnt/data/files",p), file.path("/mnt/data",p)))
  hit <- candidates[file.exists(candidates)]
  stopif(length(hit)==0L, paste0("CSV not found: ",p,
        ". Set INPUT_CSV to its full path."))
  hit[1]
}
read_data <- function(path, require_centre=TRUE) {
  d <- read.csv(resolve_input(path), stringsAsFactors=FALSE, check.names=FALSE)
  needed <- c(OUTCOME_COL,SCORE_COL,if(require_centre) CENTRE_COL)
  stopif(!all(needed %in% names(d)), paste("Missing:",
         paste(setdiff(needed,names(d)),collapse=", ")))
  if(require_centre) d[[CENTRE_COL]] <- trimws(as.character(d[[CENTRE_COL]]))
  d[[OUTCOME_COL]] <- suppressWarnings(as.numeric(d[[OUTCOME_COL]]))
  d[[SCORE_COL]] <- suppressWarnings(as.numeric(d[[SCORE_COL]]))
  d <- d[is.finite(d[[OUTCOME_COL]]) & is.finite(d[[SCORE_COL]]),,drop=FALSE]
  if(require_centre) d <- d[!is.na(d[[CENTRE_COL]]) & nzchar(d[[CENTRE_COL]]),,drop=FALSE]
  stopif(nrow(d)==0,"No usable disease/score pairs.")
  stopif(any(!d[[OUTCOME_COL]] %in% c(0,1)), "Disease must be 0/1.")
  d
}
logsumexp <- function(x) { a <- max(x); a + log(sum(exp(x-a))) }
logdet <- function(x) {
  a <- determinant(x,logarithm=TRUE)
  stopif(a$sign <= 0, "Covariance matrix not positive definite.")
  as.numeric(a$modulus)
}
wilson <- function(x,n,conf=.95) {
  if(n==0) return(c(NA_real_,NA_real_))
  z<-qnorm((1+conf)/2); p<-x/n; den<-1+z*z/n
  mid<-(p+z*z/(2*n))/den
  half<-z*sqrt((p*(1-p)+z*z/(4*n))/n)/den
  c(max(0,mid-half),min(1,mid+half))
}
write_csv <- function(d,filename) write.csv(d,file.path(OUTPUT_DIR,filename),row.names=FALSE,na="")

# Return center-class means, counts, retaining a single observed disease class.
center_summaries <- function(z) {
  lapply(split(z,z[[CENTRE_COL]]),function(v) {
    y<-v[[OUTCOME_COL]]; s<-v[[SCORE_COL]]
    n<-c(sum(y==1),sum(y==0))
    mu<-c(if(n[1])mean(s[y==1])else NA_real_,
          if(n[2])mean(s[y==0])else NA_real_)
    list(n=n,mu=mu)
  })
}
# Numeric stable finite-mixture posterior for two class means; all centers
# have common Gaussian working likelihood, count-conditional as in the paper.
make_posterior <- function(centre_stats,devpars,M) {
  prior_mean<-devpars$mu; sig<-devpars$sig
  prior_var<-diag((PRIOR_SD_MULTIPLIER*mean(sig))^2,2)
  prior_prec<-solve(prior_var)
  grids<-expand.grid(r1=TAU_RATIOS,r0=TAU_RATIOS)
  comp<-vector("list",nrow(grids)); loglik<-numeric(nrow(grids))
  for(k in seq_len(nrow(grids))) {
    tau<-as.numeric(unlist(grids[k,],use.names=FALSE))*sig
    Omega<-matrix(c(tau[1]^2,RANDOM_EFFECT_CORRELATION*prod(tau),
                    RANDOM_EFFECT_CORRELATION*prod(tau),tau[2]^2),2,2)
    precision<-prior_prec; canonical<-as.numeric(prior_prec %*% prior_mean)
    quad<-0; log_base<-0
    for(o in centre_stats) {
      idx<-which(o$n>0)
      if(!length(idx)) next
      R<-diag(2)[idx,,drop=FALSE]
      y<-o$mu[idx]; n<-o$n[idx]
      W<-R%*%Omega%*%t(R)+diag(sig[idx]^2/n,nrow=length(idx))
      Winv<-solve(W)
      precision<-precision+t(R)%*%Winv%*%R
      canonical<-canonical+as.numeric(t(R)%*%Winv%*%y)
      quad<-quad+as.numeric(crossprod(y,Winv%*%y))
      log_base<-log_base-.5*(length(y)*log(2*pi)+logdet(W))
    }
    V<-solve(precision); mu<-as.numeric(V%*%canonical)
    loglik[k]<-log_base-.5*quad-.5*as.numeric(crossprod(prior_mean,prior_prec%*%prior_mean))+
      .5*as.numeric(crossprod(canonical,V%*%canonical))-.5*logdet(prior_var)-.5*logdet(precision)
    comp[[k]]<-list(mu=mu,V=V,tau=tau)
  }
  weights<-exp(loglik-logsumexp(loglik))
  idx<-sample.int(nrow(grids),M,replace=TRUE,prob=weights)
  draws<-matrix(NA_real_,M,2); taus<-matrix(NA_real_,M,2)
  for(k in unique(idx)) {
    sel<-which(idx==k); v<-comp[[k]]
    draws[sel,]<-matrix(rep(v$mu,each=length(sel)),ncol=2)+
      matrix(rnorm(length(sel)*2),ncol=2)%*%chol(v$V)
    taus[sel,]<-matrix(rep(v$tau,each=length(sel)),ncol=2)
  }
  list(mu=draws,tau=taus,weights=weights,grid=grids)
}
# Accuracy transformation: exactly the paper's eqs (5),(6) or (18),(19).
posterior_accuracy <- function(post, devpars,c, mapping=ACCURACY_MAPPING) {
  mu<-post$mu; tau<-post$tau; sig<-devpars$sig
  if(mapping=="gaussian") {
    return(cbind(sensitivity=pnorm((mu[,1]-c)/sqrt(sig[1]^2+tau[,1]^2)),
                 specificity=pnorm((c-mu[,2])/sqrt(sig[2]^2+tau[,2]^2))))
  }
  stopif(mapping!="empirical", "ACCURACY_MAPPING must be gaussian or empirical")
  n<-nrow(mu); ans<-matrix(NA_real_,n,2)
  # Vectorized over posterior draws for speed. Exact empirical mapping; uses
  # ONLY Cleveland residuals. No external score distribution is learned.
  for(d in 1:2) {
    valid <- which(tau[,d]>1e-10)
    zero <- which(tau[,d]<=1e-10)
    if(length(valid)) {
      if(d==1) {
        numerator<-outer(mu[valid,d]-c,devpars$resid[[d]],"+")
      } else {
        numerator<-outer(c-mu[valid,d],devpars$resid[[d]],"-")
      }
      ans[valid,d]<-rowMeans(pnorm(numerator/tau[valid,d]))
    }
    if(length(zero)) {
      if(d==1) {
        numerator<-outer(mu[zero,d]-c,devpars$resid[[d]],"+")
      } else {
        numerator<-outer(c-mu[zero,d],devpars$resid[[d]],"-")
      }
      ans[zero,d]<-rowMeans(numerator>=0)
    }
  }
  colnames(ans)<-c("sensitivity","specificity")
  ans
}
intervals_from_stats <- function(stats,devpars,c,M) {
  post<-make_posterior(stats,devpars,M)
  acc<-posterior_accuracy(post,devpars,c)
  q1<-as.numeric(quantile(acc[,1],c(.025,.975),names=FALSE))
  q0<-as.numeric(quantile(acc[,2],c(.025,.975),names=FALSE))
  c(sens_mean=mean(acc[,1]),sens_lower=q1[1],sens_upper=q1[2],sens_width=diff(q1),
    spec_mean=mean(acc[,2]),spec_lower=q0[1],spec_upper=q0[2],spec_width=diff(q0),
    success=as.numeric(all(c(diff(q1),diff(q0))<=WIDTH_TARGET)))
}
# Youden selection from Cleveland only, with midpoints between unique scores.
youden_cut <- function(s,y) {
  v<-sort(unique(s)); stopif(length(v)<2,"Too few distinct scores for Youden")
  cuts<-(v[-1]+v[-length(v)])/2
  se<-vapply(cuts,function(c)mean(s[y==1]>=c),numeric(1))
  sp<-vapply(cuts,function(c)mean(s[y==0]<c),numeric(1))
  cuts[which.max(se+sp-1)]
}
# Generate summary stats without generating an entire (potentially huge) data
# frame. With empirical generation, draw residuals from Cleveland's pool.
simulate_design_stats <- function(J,m,devpars,threshold_regime,tau_ratio) {
  sig<-devpars$sig; tau<-sig*tau_ratio
  Sigma<-matrix(c(tau[1]^2,RANDOM_EFFECT_CORRELATION*prod(tau),
                  RANDOM_EFFECT_CORRELATION*prod(tau),tau[2]^2),2,2)
  effects<-matrix(rnorm(J*2),J,2)%*%chol(Sigma+diag(1e-14,2))
  shared_shift<-rnorm(2,0,TRANSPORT_SHIFT_SD_MULTIPLIER*mean(sig))
  G<-rnorm(1,0,PREVALENCE_STUDY_LOGIT_SD)
  rho<-plogis(qlogis(REFERENCE_PREVALENCE)+G+rnorm(J,0,PREVALENCE_CENTRE_LOGIT_SD))
  n1<-rbinom(J,m,rho); n0<-m-n1
  out<-vector("list",J)
  for(j in seq_len(J)) {
    nn<-c(n1[j],n0[j]); means<-c(NA_real_,NA_real_)
    for(d in 1:2) if(nn[d]>0) {
      ebar <- if (DESIGN_SCORE_GENERATOR == "gaussian") {
        rnorm(1, 0, sig[d]/sqrt(nn[d]))
      } else {
        mean(sample(devpars$resid[[d]], nn[d], replace=TRUE))
      }
      means[d]<-devpars$mu[d]+shared_shift[d]+effects[j,d]+ebar
    }
    out[[j]]<-list(n=nn,mu=means)
  }
  out
}

resolve_required <- function(p) {
  src <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)),error=function(e) getwd())
  test <- unique(c(p,file.path(getwd(),p),file.path(src,p),
                   file.path('/mnt/data/files',p),file.path('/mnt/data',p)))
  hit <- test[file.exists(test)]
  stopif(!length(hit),paste0('Required original file missing: ',p,
                             '. Put the ZIP, model and Cleveland scores beside this script.'))
  normalizePath(hit[1])
}
read_original_uci <- function(path,site) {
  z <- read.csv(path,header=FALSE,na.strings=c('?','','NA'),
                strip.white=TRUE,stringsAsFactors=FALSE)
  stopif(ncol(z)!=14L,paste(site,'requires 14 raw UCI fields, found',ncol(z)))
  names(z)<-UCI_FIELDS
  for(nm in UCI_FIELDS) z[[nm]]<-suppressWarnings(as.numeric(z[[nm]]))
  z
}
score_with_frozen_pipeline <- function() {
  stopif(SCORING_MODE!='locked_model',
         'Only locked_model mode is allowed; NEVER retrain the SVM.')
  stopif(!EXTERNAL_MISSING_MODE %in% c('strict_complete_case','cleveland_train_median'),
         'Invalid EXTERNAL_MISSING_MODE.')
  if(!requireNamespace('reticulate',quietly=TRUE))
    stop('Install reticulate and Python numpy, pandas, scikit-learn, joblib.',call.=FALSE)
  joblib <- reticulate::import('joblib',convert=FALSE)
  pd <- reticulate::import('pandas',convert=FALSE)
  model_path <- resolve_required(MODEL_JOBLIB)
  model <- joblib$load(model_path)
  stopif(!reticulate::py_has_attr(model,'decision_function'),
         'Saved model does not have decision_function().')
  cls<-as.integer(reticulate::py_to_r(model$classes_))
  stopif(!identical(cls,c(0L,1L)),
         'Saved model must have classes (0,1), positive decision margins imply disease.')
  predict_margin <- function(df) {
    xx<-df[,MODEL_FEATURES,drop=FALSE]
    pyx<-pd$DataFrame(reticulate::r_to_py(xx))
    as.numeric(reticulate::py_to_r(model$decision_function(pyx)))
  }
  cl <- read.csv(resolve_required(CLEVELAND_HELDOUT_CSV),
                 stringsAsFactors=FALSE,check.names=FALSE)
  required<-c(MODEL_FEATURES,'partition','disease',SCORE_COL)
  stopif(!all(required %in% names(cl)),
         paste('Cleveland held-out data missing:',paste(setdiff(required,names(cl)),collapse=', ')))
  held<-cl[cl$partition=='held_out_test',,drop=FALSE]
  train<-cl[cl$partition=='train',,drop=FALSE]
  stopif(nrow(train)==0L,'Missing Cleveland train rows for fixed training-only imputation medians.')
  stopif(any(!complete.cases(train[,MODEL_FEATURES,drop=FALSE])),
         'Cleveland training rows are incomplete.')
  stopif(any(!complete.cases(held[,MODEL_FEATURES,drop=FALSE])),
         'Cleveland held-out rows are incomplete.')
  original_predictions<-predict_margin(held)
  max_delta<-max(abs(original_predictions-as.numeric(held[[SCORE_COL]])))
  stopif(!is.finite(max_delta)||max_delta>1e-6,
         paste0('LOCKED SVM FAILED identity check; max discrepancy=',signif(max_delta,5),
                '. Refusing external validation with a different model.'))
  stopif(nrow(held)!=72L||sum(held$disease==1)!=33L||sum(held$disease==0)!=39L,
         'Held-out Cleveland partition differs from manuscript (72: 33 diseased, 39 non-diseased).')
  fixed_medians<-vapply(train[,MODEL_FEATURES,drop=FALSE],median,numeric(1),na.rm=TRUE)
  write_csv(data.frame(feature=names(fixed_medians),
                       frozen_Cleveland_training_median=as.numeric(fixed_medians)),
            '00_fixed_Cleveland_training_medians.csv')
  zip_path<-resolve_required(UCI_ZIP)
  listings<-utils::unzip(zip_path,list=TRUE)$Name
  stopif(!all(unname(RAW_EXTERNAL_FILES) %in% listings),
         paste('ZIP is missing:',paste(setdiff(unname(RAW_EXTERNAL_FILES),listings),collapse=', ')))
  extract_dir<-file.path(OUTPUT_DIR,'source_external_uci')
  dir.create(extract_dir,recursive=TRUE,showWarnings=FALSE)
  utils::unzip(zip_path,files=unname(RAW_EXTERNAL_FILES),exdir=extract_dir)
  all_sites<-list(); inventory<-list(); detail<-list()
  for(site in names(RAW_EXTERNAL_FILES)) {
    p<-file.path(extract_dir,unname(RAW_EXTERNAL_FILES[[site]]))
    raw<-read_original_uci(p,site)
    raw$.original_row<-seq_len(nrow(raw))
    pred_ok<-complete.cases(raw[,MODEL_FEATURES,drop=FALSE])
    label_ok<-is.finite(raw$num)
    detail[[site]]<-data.frame(center=site,feature=MODEL_FEATURES,
      missing_count=vapply(raw[,MODEL_FEATURES,drop=FALSE],
                           function(x)sum(!is.finite(x)),integer(1)),
      missing_pct=100*vapply(raw[,MODEL_FEATURES,drop=FALSE],
                           function(x)mean(!is.finite(x)),numeric(1)))
    eligible<-if(EXTERNAL_MISSING_MODE=='strict_complete_case') pred_ok & label_ok else label_ok
    df<-raw[eligible,,drop=FALSE]
    inventory[[site]]<-data.frame(center=site,total_rows=nrow(raw),
      complete_13_predictor_rows=sum(pred_ok & label_ok),
      usable_after_missingness_policy=nrow(df),
      excluded=nrow(raw)-nrow(df),
      predictor_cells_imputed=if(EXTERNAL_MISSING_MODE=='cleveland_train_median')
        sum(!is.finite(as.matrix(df[,MODEL_FEATURES,drop=FALSE]))) else 0L,
      policy=EXTERNAL_MISSING_MODE)
    if(!nrow(df)) next
    if(EXTERNAL_MISSING_MODE=='cleveland_train_median') {
      # The SVM and scaler are frozen. These are PRECOMPUTED Cleveland training
      # medians, never fitted to external outcomes or predictors.
      for(nm in MODEL_FEATURES) {
        missing<-!is.finite(df[[nm]])
        if(any(missing)) df[[nm]][missing]<-fixed_medians[[nm]]
      }
    }
    stopif(any(!complete.cases(df[,MODEL_FEATURES,drop=FALSE])),
           paste('Unresolved predictors in',site))
    all_sites[[site]]<-data.frame(centre=site,
      source_row=df$.original_row,
      disease=as.integer(df$num>0),
      score_svm_decision=predict_margin(df),stringsAsFactors=FALSE)
  }
  inventory<-do.call(rbind,inventory)
  write_csv(inventory,'00_external_missingness_summary.csv')
  write_csv(do.call(rbind,detail),'00_external_missingness_by_feature.csv')
  if(EXTERNAL_MISSING_MODE=='strict_complete_case') {
    bad<-sum(inventory$usable_after_missingness_policy>0)<2L
    if(bad) {
      writeLines(c('STRICT ORIGINAL PIPELINE VALIDATION INFEASIBLE:',
                   'Fewer than two sites have any complete 13-feature rows.',
                   'No external validation results are computed.',
                   'Consider explicitly documented Cleveland-training-median imputation',
                   'as an EXPLORATORY missing-data sensitivity analysis, not as',
                   'an unchanged original clinical preprocessing protocol.'),
                 file.path(OUTPUT_DIR,'00_STOP_README.txt'))
      stop('Strict complete-case validation impossible. See 00_external_missingness_summary.csv.',
           call.=FALSE)
    }
  }
  stopif(!length(all_sites),'No eligible external patients.')
  scored<-do.call(rbind,all_sites)
  write_csv(scored,'00_locked_SVM_external_decision_margins.csv')
  writeLines(c(paste('Locked model:',model_path),
               paste('Cleveland held-out score identity max absolute discrepancy:',max_delta),
               paste('External missingness policy:',EXTERNAL_MISSING_MODE),
               'No SVM training, calibration, or scaler fitting on external records.',
               'External imputations, if selected, use Cleveland TRAINING medians only.',
               'IMPORTANT: Cleveland-only median imputation was not in the original pipeline.',
               'Its external results are exploratory and sensitive to extreme missingness.',
               'The original SVM decision margins are used; predict_proba is NEVER used.'),
             file.path(OUTPUT_DIR,'00_model_and_missingness_audit.txt'))
  list(external=scored,dev=held,inventory=inventory)
}



# ======================== PROSPECTIVE STAGE ========================
stopif(!all(ASSURANCE_TARGETS>0 & ASSURANCE_TARGETS<1),'Bad assurance targets')
stopif(!all(WIDTH_TARGETS>0 & WIDTH_TARGETS<=1),'Bad width targets')
stopif(!all(THRESHOLD_REGIMES %in% c('fixed','variable')),'Bad regime')
stopif(!all(DESIGN_DGPS %in% c('gaussian','empirical')),'Bad DGP')
set.seed(SEED)
cat('Loading and checking unchanged Cleveland SVM...\n')
locked <- score_with_frozen_pipeline()
dev <- locked$dev
s1<-dev[[SCORE_COL]][dev$disease==1]
s0<-dev[[SCORE_COL]][dev$disease==0]
mu<-c(mean(s1),mean(s0));sig<-c(sd(s1),sd(s0))
devpars<-list(mu=mu,sig=sig,resid=list(s1-mu[1],s0-mu[2]))
LOCKED_THRESHOLD <- if (is.finite(EXPLICIT_LOCKED_THRESHOLD)) {
  EXPLICIT_LOCKED_THRESHOLD
} else {
  youden_cut(dev[[SCORE_COL]], dev$disease)
}
write_csv(data.frame(locked_threshold=LOCKED_THRESHOLD,
                     score_scale='uncalibrated SVM decision margin'),
          '00_locked_threshold.csv')
thresholds<-numeric(BOOTSTRAP_THRESHOLDS)
for(b in seq_len(BOOTSTRAP_THRESHOLDS)) {
  x<-sample(s1,length(s1),replace=TRUE)
  y<-sample(s0,length(s0),replace=TRUE)
  thresholds[b]<-youden_cut(c(x,y),c(rep(1,length(x)),rep(0,length(y))))
}
write_csv(data.frame(threshold=thresholds),
          '00_cleveland_only_bootstrap_thresholds.csv')
external<-locked$external
records<-split(external,external$centre)
inventory<-do.call(rbind,lapply(names(records),function(ct){
  q<-records[[ct]]
  data.frame(center=ct,eligible=nrow(q),diseased=sum(q$disease==1),
             non_diseased=sum(q$disease==0))
}))
write_csv(inventory,'00_external_available_patients.csv')
# External records are never used in the design calculations below.
# Generate each (regime,DGP,J,m) ONCE and retain widths for all 3 criteria.
plan<-expand.grid(regime=THRESHOLD_REGIMES,DGP=DESIGN_DGPS,
                  heterogeneity_ratio=DESIGN_HETEROGENEITY_RATIOS,
                  J=CENTRE_COUNTS,m=PATIENTS_PER_CENTRE_GRID,
                  stringsAsFactors=FALSE)
plan<-plan[order(plan$regime,plan$DGP,plan$heterogeneity_ratio,plan$J,plan$m),,drop=FALSE]
write_csv(plan,'01_full_prospective_design_grid.csv')

run_width_reps<-function(J,m,regime,dgp,tau_ratio,B,M,seed) {
  set.seed(seed)
  DESIGN_SCORE_GENERATOR<<-dgp
  ww<-matrix(NA_real_,B,2,dimnames=list(NULL,c('width_sens','width_spec')))
  cov<-matrix(NA_real_,B,2)
  bias<-matrix(NA_real_,B,2)
  for(b in seq_len(B)) {
    c0<-if(regime=='fixed') LOCKED_THRESHOLD else sample(thresholds,1)
    stats<-simulate_design_stats(J,m,devpars,regime,tau_ratio)
    post<-make_posterior(stats,devpars,M)
    a<-posterior_accuracy(post,devpars,c0,
        mapping=if(dgp=='empirical') 'empirical' else 'gaussian')
    lo<-apply(a,2,quantile,probs=(1-CREDIBLE_LEVEL)/2,names=FALSE)
    hi<-apply(a,2,quantile,probs=1-(1-CREDIBLE_LEVEL)/2,names=FALSE)
    ww[b,]<-hi-lo
    # Truth for each DGP is not computed here, so coverage is NOT invented.
    if(b%%1000L==0L) cat('  replication',b,'/',B,'\n')
  }
  ww
}

# Seed assignment deterministic per cell, stage and parameter settings.
cell_seed<-function(regime,dgp,tau_ratio,J,m,stage) {
  as.integer((as.double(SEED)+match(regime,c('fixed','variable'))*1010003+
    match(dgp,c('gaussian','empirical'))*10000019+as.integer(round(tau_ratio*1000))*1700003+J*13007+m*173+
    if(stage=='confirm') 700000019 else 0) %% 2147483647)
}
cell_summary<-function(J,m,regime,dgp,tau_ratio,stage,B,M) {
  ck<-file.path(CHECKPOINT_DIR,sprintf('%s_%s_%s_tau%03d_J%d_m%d.rds',
                                      stage,regime,dgp,round(100*tau_ratio),J,m))
  if(file.exists(ck)) return(readRDS(ck))
  widths<-run_width_reps(J,m,regime,dgp,tau_ratio,B,M,
                          cell_seed(regime,dgp,tau_ratio,J,m,stage))
  rows<-lapply(WIDTH_TARGETS,function(w) {
    v<-as.integer(widths[,1]<=w & widths[,2]<=w)
    z<-wilson(sum(v),B)
    data.frame(regime=regime,DGP=dgp,heterogeneity_ratio=tau_ratio,
      score_icc=tau_ratio^2/(1+tau_ratio^2),J=J,m=m,n=J*m,stage=stage,
      width_target=w,assurance=mean(v),assurance_mc_lower=z[1],
      assurance_mc_upper=z[2],mean_width_sens=mean(widths[,1]),
      mean_width_spec=mean(widths[,2]),median_width_sens=median(widths[,1]),
      median_width_spec=median(widths[,2]),
      success_count=sum(v),n_sim=B,posterior_draws=M,
      stringsAsFactors=FALSE)
  })
  result<-list(summary=do.call(rbind,rows),widths=widths)
  saveRDS(result,ck)
  result
}
cat('Design screening:',nrow(plan),'cells\n')
screens<-vector('list',nrow(plan))
for(i in seq_len(nrow(plan))) {
  q<-plan[i,]
  cat(sprintf('Screen %d/%d: %s %s tau=%.2f J=%d m=%d\n',i,nrow(plan),
              q$regime,q$DGP,q$heterogeneity_ratio,q$J,q$m))
  screens[[i]]<-cell_summary(q$J,q$m,q$regime,q$DGP,q$heterogeneity_ratio,
                             'screen',DESIGN_SCREEN_REPS,POST_DRAWS_SCREEN)$summary
}
screen<-do.call(rbind,screens)
write_csv(screen,'02_design_screen_all_widths.csv')

# ADAPTIVE BOUNDARY CONFIRMATION (avoids confirming every screen-positive cell).
# Select the first crossing of each assurance target at each width plus the
# immediate lower-m neighbor, separately by regime, DGP, and J.
# Also select cells closest to the boundary when no crossing is screened.
# The 15 criteria are computed from identical underlying width replications.
# Retain small-m and large-m anchors, and a J=2/3 m=100 anchor when present.
# This is an exploratory grid search, NOT proof of a globally minimal design.
confirm_mask<-logical(nrow(plan))
for(reg in THRESHOLD_REGIMES) for(dgp in DESIGN_DGPS)
for(tau_ratio in DESIGN_HETEROGENEITY_RATIOS) for(j in CENTRE_COUNTS) {
  idx<-which(plan$regime==reg & plan$DGP==dgp &
             abs(plan$heterogeneity_ratio-tau_ratio)<1e-9 & plan$J==j)
  if(!length(idx)) next
  g<-plan[idx,,drop=FALSE]
  g<-g[order(g$m),,drop=FALSE]
  keep<-c(min(g$m),max(g$m))
  if(j %in% c(2L,3L) && 100L %in% g$m) keep<-c(keep,100L)
  for(w in WIDTH_TARGETS) {
    d<-screen[screen$regime==reg & screen$DGP==dgp &
                  abs(screen$heterogeneity_ratio-tau_ratio)<1e-9 & screen$J==j & abs(screen$width_target-w)<1e-9,,drop=FALSE]
    d<-d[order(d$m),,drop=FALSE]
    for(a in ASSURANCE_TARGETS) {
      # Use point estimates to locate the boundary; the Wilson lower bound
      # remains the rule for FINAL acceptance of confirmed candidates.
      crosses<-which(d$assurance>=a)
      if(length(crosses)) {
        k<-crosses[1L]
        keep<-c(keep,d$m[k],if(k>1L) d$m[k-1L] else integer(0))
      } else {
        # At least test the maximum feasible m, already an anchor.
        # Also inspect the most promising nearby screening estimate.
        k<-which.max(d$assurance)
        keep<-c(keep,d$m[k])
      }
    }
  }
  confirm_mask[idx] <- g$m %in% unique(keep)
}
confirmed_plan<-plan[confirm_mask,,drop=FALSE]
write_csv(confirmed_plan,'03_confirmed_grid.csv')
cat('Focused design confirmation:',nrow(confirmed_plan),'cells (maximum J=', max(CENTRE_COUNTS), ', maximum m=', max(PATIENTS_PER_CENTRE_GRID), ')\n')
confs<-vector('list',nrow(confirmed_plan))
for(i in seq_len(nrow(confirmed_plan))) {
  q<-confirmed_plan[i,]
  cat(sprintf('Confirm %d/%d: %s %s tau=%.2f J=%d m=%d\n',
      i,nrow(confirmed_plan),q$regime,q$DGP,q$heterogeneity_ratio,q$J,q$m))
  confs[[i]]<-cell_summary(q$J,q$m,q$regime,q$DGP,q$heterogeneity_ratio,
      'confirm',DESIGN_CONFIRM_REPS,POST_DRAWS_CONFIRM)$summary
}
confirmed<-do.call(rbind,confs)
write_csv(confirmed,'04_confirmed_all_widths.csv')

# Selection by (regime,DGP,J,width,assurance target). Output one row even if
# no confirmed design qualifies; never substitute a screening-only result.
selection<-list();t<-0L
for(reg in THRESHOLD_REGIMES) for(dgp in DESIGN_DGPS)
for(tau_ratio in DESIGN_HETEROGENEITY_RATIOS)
for(w in WIDTH_TARGETS) for(a in ASSURANCE_TARGETS)
for(j in CENTRE_COUNTS) {
  d<-confirmed[confirmed$regime==reg & confirmed$DGP==dgp &
    abs(confirmed$heterogeneity_ratio-tau_ratio)<1e-9 & confirmed$J==j & abs(confirmed$width_target-w)<1e-9,,drop=FALSE]
  pass<-if(USE_WILSON_LOWER_FOR_SELECTION)
    d$assurance_mc_lower>=a else d$assurance>=a
  good<-d[pass,,drop=FALSE]
  good<-good[order(good$m),,drop=FALSE]
  t<-t+1L
  selection[[t]]<-data.frame(regime=reg,DGP=dgp,
    heterogeneity_ratio=tau_ratio,score_icc=tau_ratio^2/(1+tau_ratio^2),J=j,
    width_target=w,assurance_target=a,
    required_m=if(nrow(good)) good$m[1] else NA_integer_,
    total_n=if(nrow(good)) good$n[1] else NA_integer_,
    achieved_assurance=if(nrow(good)) good$assurance[1] else NA_real_,
    achieved_mc_lower=if(nrow(good)) good$assurance_mc_lower[1] else NA_real_,
    status=if(nrow(good)) 'selected within confirmed grid' else 'none confirmed',
    stringsAsFactors=FALSE)
}
selected<-do.call(rbind,selection)
write_csv(selected,'05_selected_designs_all_15_targets.csv')
# Tables: one per width, 35 heterogeneity x assurance combinations per regime.
# Choose the minimum CONFIRMED total n within the TESTED J,m grid. A missing
# selection is NA; it is NOT evidence of a theoretical impossibility.
main_table <- function(w) {
  rows<-list(); ix<-0L
  for(reg in THRESHOLD_REGIMES) for(tau_ratio in DESIGN_HETEROGENEITY_RATIOS)
    for(a in ASSURANCE_TARGETS) {
      q<-selected[selected$regime==reg & selected$DGP==PRIMARY_DGP &
        abs(selected$heterogeneity_ratio-tau_ratio)<1e-9 &
        abs(selected$width_target-w)<1e-9 &
        abs(selected$assurance_target-a)<1e-9 & is.finite(selected$total_n),,drop=FALSE]
      q<-q[order(q$total_n,q$J,q$required_m),,drop=FALSE]
      ix<-ix+1L
      rows[[ix]]<-data.frame(regime=reg,heterogeneity_ratio=tau_ratio,
        score_icc=tau_ratio^2/(1+tau_ratio^2),width_target=w,
        assurance_target=a,
        centers_J=if(nrow(q))q$J[1] else NA_integer_,
        patients_per_center_m=if(nrow(q))q$required_m[1] else NA_integer_,
        total_patients=if(nrow(q))q$total_n[1] else NA_integer_,
        achieved_assurance=if(nrow(q))q$achieved_assurance[1] else NA_real_,
        assurance_MC_lower=if(nrow(q))q$achieved_mc_lower[1] else NA_real_,
        status=if(nrow(q)) 'selected within confirmed grid' else 'not confirmed within tested grid')
    }
  do.call(rbind,rows)
}
for(w in WIDTH_TARGETS) {
  tab<-main_table(w)
  write_csv(tab,sprintf('TABLE_main_width_%02d.csv',round(100*w)))
  for(reg in THRESHOLD_REGIMES)
    write_csv(tab[tab$regime==reg,,drop=FALSE],
      sprintf('TABLE_width_%02d_%s.csv',round(100*w),reg))
}
# Per-center-count detailed tables, including all 5 assurance targets.
for(w in WIDTH_TARGETS) for(reg in THRESHOLD_REGIMES) {
  x<-selected[selected$DGP==PRIMARY_DGP & selected$regime==reg &
                abs(selected$width_target-w)<1e-9,,drop=FALSE]
  write_csv(x[order(x$heterogeneity_ratio,x$assurance_target,x$J),,drop=FALSE],
    sprintf('TABLE_by_J_width_%02d_%s.csv',round(100*w),reg))
}

# ======================== EXTERNAL STAGE ========================
# The external cohort is finite. We only sample WITHOUT replacement.
# We NEVER use external outcomes/scores to pick design-stage m.
# Physical feasibility is checked separately from predicted assurance.
external_summary<-list();external_replicates<-list();idx<-0L
if(DO_EXTERNAL_RESAMPLING) {
  sets<-c(combn(names(records),2,simplify=FALSE),
          if(length(records)>=3L) list(names(records)) else list())
  for(reg in 'fixed') for(group in sets) {
    # Actual external SVM and threshold are locked; resampling is conditional.
    j<-length(group)
    cap<-min(vapply(records[group],nrow,integer(1)))
    # Evaluate every physically feasible m on grid. An external observed sample
    # can be studied even when no prospectively qualifying design exists.
    mm<-PATIENTS_PER_CENTRE_GRID[PATIENTS_PER_CENTRE_GRID<=cap]
    if(!length(mm)) next
    for(m in mm) {
      cat(sprintf('External: %s {%s}, m=%d\n',reg,paste(group,collapse=','),m))
      # Same posterior for all width thresholds; per-sample cut is FIXED.
      raw<-matrix(NA_real_,EXTERNAL_RESAMPLE_REPS,2,
         dimnames=list(NULL,c('width_sens','width_spec')))
      for(b in seq_len(EXTERNAL_RESAMPLE_REPS)) {
        sample_data<-do.call(rbind,lapply(group,function(site) {
          z<-records[[site]]
          z[sample.int(nrow(z),m,replace=FALSE),,drop=FALSE]
        }))
        st<-center_summaries(sample_data)
        posterior<-make_posterior(st,devpars,POST_DRAWS_CONFIRM)
        acc<-posterior_accuracy(posterior,devpars,LOCKED_THRESHOLD,
                                 mapping=PRIMARY_MAPPING)
        qlo<-apply(acc,2,quantile,probs=.025,names=FALSE)
        qhi<-apply(acc,2,quantile,probs=.975,names=FALSE)
        raw[b,]<-qhi-qlo
      }
      for(w in WIDTH_TARGETS) {
        successful<-raw[,1]<=w & raw[,2]<=w
        ci<-wilson(sum(successful),nrow(raw))
        idx<-idx+1L
        key<-paste(group,collapse=' + ')
        external_summary[[idx]]<-data.frame(regime=reg,J=j,center_set=key,
          m=m,n=j*m,width_target=w,mean_width_sens=mean(raw[,1]),
          mean_width_spec=mean(raw[,2]),
          median_width_sens=median(raw[,1]),
          median_width_spec=median(raw[,2]),
          empirical_success=mean(successful),
          mc_lower=ci[1],mc_upper=ci[2],
          n_resamples=nrow(raw),stringsAsFactors=FALSE)
      }
      # Individual resample widths: save just once per set/m (not per w).
      external_replicates[[paste(reg,paste(group,collapse='|'),m,sep='__')]]<-
        data.frame(regime=reg,J=j,center_set=paste(group,collapse=' + '),
          m=m,replicate=seq_len(nrow(raw)),width_sens=raw[,1],
          width_spec=raw[,2])
    }
  }
}
if(length(external_summary)) {
  es<-do.call(rbind,external_summary)
  write_csv(es,'06_external_resampling_all_widths.csv')
  write_csv(do.call(rbind,external_replicates),
            '07_external_individual_resample_widths.csv')
  target<-selected[selected$DGP==PRIMARY_DGP & selected$regime=='fixed',,drop=FALSE]
  joined<-merge(es,target,by=c('regime','J','width_target'),all.x=TRUE,sort=FALSE)
  # Joins each heterogeneity scenario's predicted design to the SAME observed
  # external widths; external posterior is NOT re-fitted under reduced tau.
  # Across 5 assurance goals for the FIXED-threshold regime only;
  # variable-threshold marginal assurance cannot be empirically validated
  # by repeatedly resampling one locked-threshold classifier.
  # No selection is made from observed success rates.
  joined$at_prospective_selected_m<-is.finite(joined$required_m) &
                                    joined$m==joined$required_m
  joined$observed_meets_target<-joined$empirical_success>=joined$assurance_target
  joined$gap_external_minus_predicted<-joined$empirical_success-
                                        joined$achieved_assurance
  write_csv(joined,'08_design_vs_external_all_targets.csv')
  write_csv(joined[joined$at_prospective_selected_m,,drop=FALSE],
           '09_external_at_prospective_selected_designs.csv')
} else {
  es<-data.frame()
  writeLines('External resampling disabled.',file.path(OUTPUT_DIR,'06_external_disabled.txt'))
}

# ====================== STANDARDIZED FIGURES ======================
# Grayscale PDF vector and 300dpi PNG. Same STYLE/LAB definitions as the
# COMPLETE manuscript standardizer, with separate panels for heterogeneity.
for(w in WIDTH_TARGETS) for(reg in THRESHOLD_REGIMES) {
  d<-confirmed[confirmed$regime==reg & confirmed$DGP==PRIMARY_DGP &
    abs(confirmed$width_target-w)<1e-9,,drop=FALSE]
  if(!nrow(d)) next
  export_fig(sprintf('figure_heterogeneity_assurance_width_%02d_%s',
                     round(w*100),reg),function() {
    op<-par(no.readonly=TRUE); on.exit(par(op));
    par(mfrow=c(2,4),oma=c(0,0,1.2,0))
    for(tau_ratio in DESIGN_HETEROGENEITY_RATIOS) {
      x<-d[abs(d$heterogeneity_ratio-tau_ratio)<1e-9,,drop=FALSE]
      set_style(mar=c(3.8,4.0,2.3,.7))
      plot(NA,xlim=range(plan$m),ylim=c(0,1.02),
        xlab=LAB$npc,ylab=LAB$assurance,
        main=sprintf('Tau/SD = %.2f  (ICC = %.3f)',tau_ratio,
                     tau_ratio^2/(1+tau_ratio^2)))
      for(a in ASSURANCE_TARGETS) abline(h=a,col=STYLE$grey[3],lty=3)
      for(i in seq_along(CENTRE_COUNTS)) {
        q<-x[x$J==CENTRE_COUNTS[i],,drop=FALSE]
        q<-q[order(q$m),,drop=FALSE]
        if(nrow(q)>0) lines(q$m,q$assurance,type='b',
          pch=c(16,1,15,17,2)[i],lty=i,
          col=STYLE$grey[(i-1)%%3+1],lwd=STYLE$line_width)
      }
      if(tau_ratio==DESIGN_HETEROGENEITY_RATIOS[1])
        legend('bottomright',legend=paste0('J = ',CENTRE_COUNTS),
          pch=c(16,1,15,17,2),lty=seq_along(CENTRE_COUNTS),
          col=STYLE$grey[(seq_along(CENTRE_COUNTS)-1)%%3+1],
          bty='n',cex=STYLE$legend_cex*.8)
    }
    plot.new()
    text(.5,.65,paste('Scenario:',reg),cex=1.1)
    text(.5,.47,paste('95% intervals; joint width target',w),cex=.85)
    text(.5,.3,'Missing curves: no confirmed cells',cex=.75)
  },width=16,height=8.5)
}
# Design feasibility heatmap: minimal confirmed n; blank = none confirmed.
for(w in WIDTH_TARGETS) for(reg in THRESHOLD_REGIMES) {
  d<-main_table(w); d<-d[d$regime==reg,,drop=FALSE]
  export_fig(sprintf('figure_minimum_N_width_%02d_%s',round(w*100),reg),function(){
    set_style(mar=c(4.5,5.5,2.5,1))
    xvals<-ASSURANCE_TARGETS; yvals<-DESIGN_HETEROGENEITY_RATIOS
    plot(NA,xlim=c(.5,length(xvals)+.5),ylim=c(.5,length(yvals)+.5),
      xaxt='n',yaxt='n',xlab='Target assurance',ylab='Between/within SD ratio',
      main=sprintf('%s threshold; maximum width %.2f',reg,w))
    axis(1,at=seq_along(xvals),labels=sprintf('%.2f',xvals))
    axis(2,at=seq_along(yvals),labels=sprintf('%.2f',yvals))
    z<-d$total_patients; mx<-if(any(is.finite(z))) max(z,na.rm=TRUE) else 1
    for(i in seq_along(yvals)) for(j in seq_along(xvals)) {
      q<-d[abs(d$heterogeneity_ratio-yvals[i])<1e-9 &
           abs(d$assurance_target-xvals[j])<1e-9,,drop=FALSE]
      n<-if(nrow(q))q$total_patients[1] else NA_real_
      shade<-if(is.finite(n)) grDevices::gray(1-.72*n/mx) else '#F0F0F0'
      rect(j-.48,i-.48,j+.48,i+.48,col=shade,border='white')
      text(j,i,if(is.finite(n))as.character(n) else 'NA',
           cex=.83,col=if(is.finite(n)&&n/mx>.72)'white' else 'black')
    }
    box(bty='l')
  },width=9.2,height=5.7)
}
if(nrow(es)) for(w in WIDTH_TARGETS) {
  d<-es[abs(es$width_target-w)<1e-9 & es$regime=='fixed',,drop=FALSE]
  export_fig(sprintf('figure_external_success_width_%02d',round(w*100)),function(){
    set_style()
    plot(NA,xlim=range(d$m),ylim=c(0,1),xlab=LAB$npc,
         ylab=LAB$external,main=paste('External subsampling; width <=',w))
    for(a in ASSURANCE_TARGETS) abline(h=a,lty=3,col=STYLE$grey[3])
    cs<-unique(d$center_set)
    for(i in seq_along(cs)) {
      x<-d[d$center_set==cs[i],];x<-x[order(x$m),]
      lines(x$m,x$empirical_success,type='b',
            col=STYLE$grey[(i-1)%%3+1],lty=i,pch=c(16,1,15,17)[i],
            lwd=STYLE$line_width,cex=STYLE$point_cex)
    }
    legend('bottomright',legend=cs,lty=seq_along(cs),
      pch=c(16,1,15,17)[seq_along(cs)],
      col=STYLE$grey[(seq_along(cs)-1)%%3+1],
      cex=STYLE$legend_cex,bty='n')
  })
}

# Durable metadata and warnings for scientific reproducibility.
meta<-list(date=as.character(Sys.time()),run_mode=RUN_MODE,
   seed=SEED,locked_model_md5=unname(tools::md5sum(resolve_required(MODEL_JOBLIB))),
   heldout_md5=unname(tools::md5sum(resolve_required(CLEVELAND_HELDOUT_CSV))),
   uci_zip_md5=unname(tools::md5sum(resolve_required(UCI_ZIP))),
   width_targets=WIDTH_TARGETS,assurance_targets=ASSURANCE_TARGETS,
   centre_counts=CENTRE_COUNTS,patients_per_centre=PATIENTS_PER_CENTRE_GRID,
   design_heterogeneity_ratios=DESIGN_HETEROGENEITY_RATIOS,
   analysis_tau_prior_grid=TAU_RATIOS,
   regimes=THRESHOLD_REGIMES,dgps=DESIGN_DGPS,
   primary_dgp=PRIMARY_DGP,primary_mapping=PRIMARY_MAPPING,
   scoring_policy=EXTERNAL_MISSING_MODE,
   screen_reps=DESIGN_SCREEN_REPS,confirm_reps=DESIGN_CONFIRM_REPS,
   screen_draws=POST_DRAWS_SCREEN,confirm_draws=POST_DRAWS_CONFIRM,
   external_reps=EXTERNAL_RESAMPLE_REPS,
   model_selection_uses_wilson_lower=USE_WILSON_LOWER_FOR_SELECTION)
saveRDS(meta,file.path(OUTPUT_DIR,'00_run_manifest.rds'))
writeLines(c(
 'Scientific interpretation and limitations',
 '1. Primary original criterion remains assurance >=0.80 and width <=0.20.',
 '2. Other assurance/width criteria are secondary design sensitivity analyses.',
 '3. Every interval is a marginal 95% posterior credible interval.',
 '3a. Heterogeneity ratio varies ONLY in prospective simulation generator; analysis mixture grid remains 0.01, 0.20, 0.45, 0.80. Consequently, external interval widths are identical across the heterogeneity scenarios.',
 '4. Design-stage numerical assurance is a model-based probability. External success is empirical subsampling frequency, not observed Bayesian assurance.',
 '5. The SVM, scaler and Cleveland-chosen threshold are fixed for actual external analysis. Only fixed-threshold external results are reported; variable-threshold planning averages hypothetical development-stage selection, which cannot be validated from one realized locked threshold.',
 '6. External missing-value imputation uses Cleveland-training medians; this was NOT part of original complete-case SVM training, and results are exploratory.',
 '7. Extreme structural predictor missingness makes actual clinical transport claims fragile.',
 '8. Only three external centers: repeated patients do not create new independent centers.',
 '9. The finite external cohorts restrict m. No patient resampling with replacement.',
 '10. Insufficient centers or no selected design is reported as NA, never imputed as success.',
 '11. No empirical coverage can be inferred without known population truths.',
 '12. Discrete focused grid J<=8 and m<=300; reports minimal confirmed n conditional on each heterogeneity assumption, not globally optimal.',
 '13. Boundary confirmations are adaptively chosen from screening; an unconfirmed smaller m is NOT evidence of failure.',
 '13a. Scenario ratios/assurance/width targets were prespecified for analysis, not fitted to external outcomes. A lower assumed heterogeneity ratio does not alter the observed external posterior widths.',
 '13. The Gaussian working likelihood and Cleveland residual mapping inherit structural model limitations.',
 '14. Publication mode is very costly; do not treat smoke output as publishable.',
 '15. Confirmation selection and coverage assessment are distinct; a width-only design does not guarantee calibration.',
 '16. For genuine regulatory use, missing-data handling, endpoints, operating threshold, and design assumptions need prospective prespecification.'
 ),file.path(OUTPUT_DIR,'README_INTERPRETATION.txt'))
cat('\nFinished. Results folder:',normalizePath(OUTPUT_DIR),'\n')
cat('Check TABLE_main_width_20.csv, TABLE_main_width_25.csv, TABLE_main_width_30.csv\n')
