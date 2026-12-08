# EPPS 6302 | Record linkage | Hanying Bi
# AI-assisted draft. Independent fallback, NOT Karl Ho's workshop generator.
# See README for how to substitute the original inputs and rule definitions.
# Run from the folder containing this file: source(file.choose(), chdir=TRUE)

pkgs <- c('tidyverse','stringdist','phonics','data.table','logger','knitr')
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly=TRUE)]
if(length(missing)) install.packages(missing, repos='https://cloud.r-project.org')
stopifnot(all(vapply(pkgs, requireNamespace, logical(1), quietly=TRUE)))
library(ggplot2)
print(packageVersion('stringdist'))
# Protect raw records before writing any output; preserve existing ignore rules.
old <- if(file.exists('.gitignore')) readLines('.gitignore', warn=FALSE) else character()
writeLines(unique(c(old, 'data/', '.Renviron', '.Rhistory', '.RData', '.Rproj.user/')), '.gitignore')
dir.create('data', showWarnings=FALSE)
dir.create('assign08-results', showWarnings=FALSE)
out <- 'assign08-results'
put <- function(x, name) write.csv(x, file.path(out,paste0(name,'.csv')),row.names=FALSE,na='')

# 0. Independent simulated data: 600 records per file, 100 genuine overlaps.
# Name-like strings are invented; IDs reveal no names. Seed fixed for each rate.
# Corrupt the first k of one random permutation, making scenarios nested.
generate_data <- function(rate) {
  set.seed(42)
  first_pool <- c('alven','alvin','bren','brenn','caren','carin','daven','devan','elrin','elren','falin','falen','gavin','gaven','halin','halen','iven','ivon','jaren','jarin','kalen','kalin','laven','lavin','marin','maren','nalen','nalin','orin','oren','paven','pavin','quinn','quin','raven','ravin','saren','sarin','talen','talin','uven','uvin','vanel','vanil','walen','walin','xaren','xarin','yalen','yalin','zaren','zarin')
  last_pool <- c('aldren','aldrin','bexlin','bexlen','corven','corvin','dornel','dornil','elvan','elven','forlan','forlen','garlon','garlan','helvar','helver','irvane','irvene','jolven','jolvin','kerven','kervin','lorven','lorvin','morlan','morlen','norven','norvin','oslan','oslen','parven','parvin','qorlan','qorlen','raveln','raviln','sorlan','sorlen','torven','torvin','ulven','ulvin','varlen','varlin','wexlan','wexlen','xolven','xolvin','yarlan','yarlen','zorvan','zorven')
  make <- function(n) data.frame(first=sample(first_pool,n,TRUE),last=sample(last_pool,n,TRUE),dob=as.character(as.Date('1960-01-01')+sample(0:16070,n,TRUE)),stringsAsFactors=FALSE)
  a <- make(600); b <- rbind(a[1:100,],make(500))
  a$id <- sprintf('A%04d',seq_len(nrow(a))); b$id <- sprintf('B%04d',seq_len(nrow(b)))
  b$cause <- 'none'
  # Nonmatches that happen to have similar names and birth years.
  # They remain different people by construction; not counted as true matches.
  for(i in 1:35) {
    b$first[100+i] <- a$first[i]; b$last[100+i] <- a$last[i]
    b$dob[100+i] <- paste0(substr(a$dob[i],1,4),'-01-01')
  }
  perm <- sample(1:100); kinds <- rep(c('typo','abbreviation','date corruption','last initial corruption'),length.out=100)
  for(j in seq_len(round(100*rate))) {
    i <- perm[j]; kind <- kinds[j]; b$cause[i] <- kind
    if(kind=='typo') b$first[i] <- paste0(substr(b$first[i],1,2),'x',substring(b$first[i],4))
    if(kind=='abbreviation') b$first[i] <- substr(b$first[i],1,1)
    if(kind=='date corruption') b$dob[i] <- as.character(as.Date(b$dob[i])+370)
    if(kind=='last initial corruption') b$last[i] <- paste0(ifelse(substr(b$last[i],1,1)=='z','a','z'),substring(b$last[i],2))
  }
  key <- data.frame(a_id=a$id[1:100],b_id=b$id[1:100],cause=b$cause[1:100])
  list(a=a,b=b,key=key,source='Independent fallback simulation (not instructor workshop)')
}

# Optional adapter: three private files per rate (10,20,40), standardized by student.
# IDs must be unique, fields nonmissing, dob ISO YYYY-MM-DD, key lists ALL true pairs.
# Original workshop rule definitions must also be reconciled before claiming replication.
input_data <- function(rate) {
  d <- file.path('data',paste0('workshop_',round(rate*100)))
  paths <- file.path(d,c('TRS.csv','TEA.csv','true_pairs.csv'))
  if(!any(file.exists(paths))) return(generate_data(rate))
  if(!all(file.exists(paths))) stop('Incomplete original workshop inputs: ',d)
  a <- read.csv(paths[1],colClasses='character'); b <- read.csv(paths[2],colClasses='character'); k <- read.csv(paths[3],colClasses='character')
  stopifnot(all(c('id','first','last','dob')%in%names(a)),all(c('id','first','last','dob')%in%names(b)),all(c('a_id','b_id')%in%names(k)),!anyDuplicated(a$id),!anyDuplicated(b$id),!anyDuplicated(k$a_id),!anyDuplicated(k$b_id),all(k$a_id%in%a$id),all(k$b_id%in%b$id),nrow(k)==100)
  if(!'cause'%in%names(k)) k$cause <- 'not recorded'
  list(a=a,b=b,key=k,source='Imported workshop records; rule definitions still require verification')
}

std <- function(x) gsub('[^a-z]','',tolower(trimws(x)))
pair_key <- function(a,b) paste(a,b,sep='|')
# Construct all possible pairs, including negatives; the full key is evaluated.
score_pairs <- function(d) {
  a <- d$a; b <- d$b
  stopifnot(!any(grepl('|',c(a$id,b$id),fixed=TRUE)),!anyNA(a[c('id','first','last','dob')]),!anyNA(b[c('id','first','last','dob')]),all(nzchar(std(a$first))),all(nzchar(std(b$first))),all(nzchar(std(a$last))),all(nzchar(std(b$last))),all(!is.na(as.Date(a$dob))),all(!is.na(as.Date(b$dob))))
  i <- rep(seq_len(nrow(a)),each=nrow(b)); j <- rep(seq_len(nrow(b)),times=nrow(a))
  af<-std(a$first); bf<-std(b$first); al<-std(a$last); bl<-std(b$last)
  fs <- stringdist::stringsim(af[i],bf[j],method='jw',p=0.1)
  ls <- stringdist::stringsim(al[i],bl[j],method='jw',p=0.1)
  exact_date <- a$dob[i]==b$dob[j]
  same_year <- substr(a$dob[i],1,4)==substr(b$dob[j],1,4)
  ds <- ifelse(exact_date,1,ifelse(same_year,0.5,0))
  # Use Soundex from phonics; exact rules and field mapping are fallback choices.
  pa <- phonics::soundex(toupper(al)); pb <- phonics::soundex(toupper(bl))
  key <- pair_key(a$id[i],b$id[j]); truth <- match(key,pair_key(d$key$a_id,d$key$b_id))
  data.frame(a_id=a$id[i],b_id=b$id[j],pair=key,truth=!is.na(truth),cause=ifelse(is.na(truth),'unrelated people with similar fields',d$key$cause[truth]),first_sim=fs,last_sim=ls,date_sim=ds,first_eq=af[i]==bf[j],last_eq=al[i]==bl[j],date_eq=exact_date,year_eq=same_year,phonetic_eq=!is.na(pa[i]) & !is.na(pb[j]) & pa[i]==pb[j],block=substr(al[i],1,1)==substr(bl[j],1,1),stringsAsFactors=FALSE)
}
base_w <- c(first_sim=.40,last_sim=.30,date_sim=.30)
add_score <- function(p,w) {p$score<-as.numeric(as.matrix(p[,names(w)])%*%w);p}
# Greedy one-to-one linkage: highest score first, deterministic tie-break by ID.
# Deterministic rules instead accept only pairs unique on both sides within a rule.
unique_pairs <- function(x) x[!duplicated(x$a_id)&!duplicated(x$a_id,fromLast=TRUE)&!duplicated(x$b_id)&!duplicated(x$b_id,fromLast=TRUE),,drop=FALSE]
remaining <- function(p,x) p[!p$a_id%in%x$a_id & !p$b_id%in%x$b_id,,drop=FALSE]
deterministic <- function(p) {
  p$rule <- rep('',nrow(p))
  x <- p[FALSE,]
  for(r in 1:3) {
    q<-remaining(p,x)
    ok<-switch(r,q$first_eq&q$last_eq&q$date_eq,q$first_eq&q$phonetic_eq&q$date_eq,q$first_eq&q$last_eq&q$year_eq)
    v<-unique_pairs(q[which(ok),,drop=FALSE]);v$rule<-rep(paste('Rule',r),nrow(v));x<-rbind(x,v)
  }
  x
}
greedy <- function(x,threshold) {
  x <- x[which(x$score>=threshold),,drop=FALSE]
  x <- x[order(-x$score,x$a_id,x$b_id),,drop=FALSE]
  used_a<-new.env(hash=TRUE,parent=emptyenv());used_b<-new.env(hash=TRUE,parent=emptyenv());keep<-logical(nrow(x))
  for(i in seq_len(nrow(x))) if(!exists(x$a_id[i],used_a,inherits=FALSE)&&!exists(x$b_id[i],used_b,inherits=FALSE)) {
    keep[i]<-TRUE;assign(x$a_id[i],TRUE,used_a);assign(x$b_id[i],TRUE,used_b)
  }
  x<-x[keep,,drop=FALSE];x$rule<-rep('Probabilistic',nrow(x));x
}
metrics <- function(links,truth) {
  tp <- sum(links%in%truth); fp <- sum(!links%in%truth); fn <- sum(!truth%in%links)
  precision <- if(tp+fp>0) tp/(tp+fp) else NA_real_; recall <- if(tp+fn>0) tp/(tp+fn) else NA_real_
  f1 <- if(2*tp+fp+fn>0) 2*tp/(2*tp+fp+fn) else NA_real_
  data.frame(links=length(links),TP=tp,FP=fp,FN=fn,precision=precision,recall=recall,F1=f1)
}
fit <- function(p,threshold=.95,blocking=FALSE) {
  det<-deterministic(p); q<-remaining(p,det);q$rule<-rep('',nrow(q))
  z<-greedy(if(blocking) q[q$block,] else q,threshold)
  list(det=det,candidates=q,prob=z,all=rbind(det,z))
}
counts <- function(x) as.list(setNames(as.integer(table(factor(x$all$rule,levels=c('Rule 1','Rule 2','Rule 3','Probabilistic')))),c('rule1','rule2','rule3','probabilistic')))

# 2a. Sensitivity to corruption using identical seed, weights and threshold.
message('2a: corruption rates 10%, 20%, 40%')
rates<-c(.10,.20,.40); scenarios<-list(); sources<-character()
for(r in rates) {
  d<-input_data(r); sources<-c(sources,d$source);p<-add_score(score_pairs(d),base_w);truth<-p$pair[p$truth]
  stopifnot(length(truth)==100,!anyDuplicated(p$pair))
  f<-fit(p)
  scenarios[[length(scenarios)+1]]<-cbind(data.frame(corruption=r,source=d$source),as.data.frame(counts(f)),metrics(f$all$pair,truth))
  # Only private storage contains records or raw names.
  saveRDS(d,file.path('data',paste0('simulation_',round(r*100),'.rds')))
  if(r==.20){baseline<-p;basefit<-f;baseline_truth<-truth;baseline_source<-d$source;baseline_d<-d}
  rm(p,f,d);gc(verbose=FALSE)
}
if(length(unique(sources))!=1) stop('Do not mix fallback and imported workshop scenarios.')
scenarios<-do.call(rbind,scenarios);put(scenarios,'corruption_metrics'); print(scenarios)

# 2b. Demonstrate biased truncation using an explicit ordered validation set.
# Original workshop validation order is unknown. If available, supply full ordered
# pair IDs in data/workshop_20/validation_order.csv (all Cartesian pairs, no omissions).
# Otherwise use an illustrative order: 50 matches, then 50 random nonmatches, then rest.
set.seed(42)
vp<-file.path('data','workshop_20','validation_order.csv')
if(file.exists(vp)) {
  v<-read.csv(vp,colClasses='character'); vv<-pair_key(v$a_id,v$b_id)
  stopifnot(length(vv)==nrow(baseline),!anyDuplicated(vv),setequal(vv,baseline$pair))
  short<-head(vv,100);validation_order<-'Imported complete ordered validation set'
} else {
  short<-c(sample(baseline_truth,50),sample(baseline$pair[!baseline$truth],50))
  validation_order<-'Illustrative first-100 subset: 50 matches + 50 random nonmatches; not instructor order'
}
thresholds<-seq(.70,.99,by=.01)
curve_for <- function(p,det,q,truth,short=NULL) {
  do.call(rbind,lapply(thresholds,function(t){
    z<-greedy(q,t); L<-c(det$pair,z$pair)
    a<-cbind(threshold=t,key='Full',metrics(L,truth))
    if(!is.null(short)) a<-rbind(a,cbind(threshold=t,key='First 100',metrics(intersect(L,short),intersect(truth,short))))
    a
  }))
}
message('2b: full versus truncated validation curve')
curves<-curve_for(baseline,basefit$det,basefit$candidates,baseline_truth,short)
full<-curves[curves$key=='Full',];small<-curves[curves$key=='First 100',]
delta<-data.frame(threshold=full$threshold,precision_change=full$precision-small$precision,recall_change=full$recall-small$recall,F1_change=full$F1-small$F1)
put(curves,'validation_curves');put(delta,'validation_curve_change')

# 2c. Blocking uses the first letter of standardized last names, only after rules.
message('2c: blocking audit')
blocked<-fit(baseline,.95,TRUE)
q<-basefit$candidates
block_stats<-data.frame(candidates_before=nrow(q),candidates_after=sum(q$block),removed_true=sum(q$truth&!q$block),true_unreachable_before=sum(!baseline_truth%in%c(basefit$det$pair,q$pair)),recall_before=metrics(basefit$all$pair,baseline_truth)$recall,recall_after=metrics(blocked$all$pair,baseline_truth)$recall)
block_stats$recall_change<-block_stats$recall_after-block_stats$recall_before
put(block_stats,'blocking');print(block_stats)

# 2d. Learn agreement weights from full labeled pairs, Laplace smoothing.
# This is a normalized heuristic using log(m/u), NOT posterior match probabilities.
# In-sample estimates and evaluation are optimistic; no independent test is claimed.
message('2d: estimate weights')
fields<-c('first_eq','last_eq','date_eq')
m<-vapply(fields,function(x)(sum(baseline[[x]][baseline$truth])+1)/(sum(baseline$truth)+2),numeric(1))
u<-vapply(fields,function(x)(sum(baseline[[x]][!baseline$truth])+1)/(sum(!baseline$truth)+2),numeric(1))
lr<-log(m/u);stopifnot(all(lr>0)); w<-setNames(lr/sum(lr),names(base_w))
weights<-data.frame(field=names(w),m=unname(m),u=unname(u),log_m_u=unname(lr),old_weight=unname(base_w),new_weight=unname(w));put(weights,'weights')
weighted<-add_score(baseline,w);wf<-fit(weighted,.95,FALSE)
put(rbind(cbind(method='Original weights',metrics(basefit$all$pair,baseline_truth)),cbind(method='Estimated weights',metrics(wf$all$pair,baseline_truth))),'weight_metrics')

# 3. Calibrate the final weighted, unblocked linkage with the complete key.
# Policy: a false link costs 5 times a missed link, reflecting confidentiality.
message('3: threshold calibration')
curve<-curve_for(weighted,wf$det,wf$candidates,baseline_truth)
curve$loss<-5*curve$FP+curve$FN
pick<-curve[order(curve$loss,-curve$precision,-curve$recall,-curve$threshold,na.last=TRUE),][1,]
t<-pick$threshold; final<-fit(weighted,t,FALSE)
put(curve,'threshold_curve')
long<-tidyr::pivot_longer(curve,cols=c('precision','recall','F1'),names_to='metric',values_to='value')
g<-ggplot(long,aes(threshold,value,color=metric))+geom_line(linewidth=.9)+geom_point(size=1.1)+geom_vline(xintercept=t,linetype='dashed')+scale_y_continuous(limits=c(0,1),labels=scales::label_percent())+labs(title='Linkage quality across decision thresholds',subtitle=sprintf('Full validation key | Selected threshold %.2f | FP cost = 5, FN cost = 1',t),x='Minimum match score',y='Quality metric',color=NULL)+theme_minimal(base_size=12)+theme(legend.position='bottom')
ggsave(file.path(out,'threshold_curve.png'),g,width=8,height=4.7,dpi=180,bg='white')
# Review only rejected pairs whose records have not already been accepted.
# Capacity = 50 pairs, review cost = .2 per pair, perfect reviewer assumed for illustration.
# Select a lower boundary from the grid that maximizes recoverable matches minus review cost.
review_pool<-remaining(weighted,final$all); lower_grid<-seq(.70,t,by=.01)
review_options<-do.call(rbind,lapply(lower_grid,function(l){r<-review_pool[review_pool$score>=l & review_pool$score<t,]; data.frame(lower=l,upper=t,pairs=nrow(r),true=sum(r$truth),benefit=sum(r$truth)-.2*nrow(r))}))
review_options<-review_options[review_options$pairs<=50,];if(!nrow(review_options))review_options<-data.frame(lower=t,upper=t,pairs=0,true=0,benefit=0)
rv<-review_options[order(-review_options$benefit,review_options$pairs,-review_options$lower),][1,];rv$share_correct<-if(rv$pairs>0)rv$true/rv$pairs else NA_real_
put(rv,'review_band');put(pick,'chosen_threshold')

# 4. Diagnostics and downstream effects. Only anonymized example indices are public.
message('4: error diagnostics and downstream counts')
L<-final$all$pair
fn<-weighted[weighted$truth & !weighted$pair%in%L,];fp<-final$all[!final$all$truth,]
# If an omitted true pair scored above the cutoff, competition/rules caused the miss.
# Otherwise describe the field with largest weighted similarity deficit (ties first).
err <- function(x,type){
  if(!nrow(x))return(data.frame(error=character(),example=integer(),first_sim=numeric(),last_sim=numeric(),date_sim=numeric(),score=numeric(),main_field=character(),cause=character(),decision_reason=character()))
  deficit<-sweep(1-as.matrix(x[,names(w)]),2,w,'*'); main<-names(w)[max.col(deficit,ties.method='first')]
  main[apply(deficit,1,max)==0]<-'none (all agree)'
  cause<-if(type=='FP')rep('unrelated people with similar fields',nrow(x)) else x$cause
  reason<-if(type=='FN')ifelse(x$score<t,'Below threshold or competing rule','Competition / earlier rule') else paste('Accepted by',x$rule)
  data.frame(error=type,example=seq_len(nrow(x)),first_sim=x$first_sim,last_sim=x$last_sim,date_sim=x$date_sim,score=x$score,main_field=main,cause=cause,decision_reason=reason)
}
errors<-rbind(err(fn,'FN'),err(fp,'FP'));put(errors,'all_anonymous_errors')
examples<-rbind(head(errors[errors$error=='FN',],10),head(errors[errors$error=='FP',],10));put(examples,'error_examples')
causes<-if(nrow(errors))as.data.frame(table(error=errors$error,cause=errors$cause)) else data.frame(error=character(),cause=character(),Freq=integer());put(causes,'error_causes')
quality<-rbind(cbind(step='Deterministic',metrics(final$det$pair,baseline_truth)),cbind(step='Probabilistic additions',metrics(final$prob$pair,baseline_truth)),cbind(step='Combined',metrics(L,baseline_truth)))
# For additions, recall is the share of ALL true pairs found at that step.
put(quality,'final_quality')
last<-quality[3,]; downstream<-data.frame(true_overlap=length(baseline_truth),estimated_overlap=length(L),overcount=last$FP,undercount=last$FN,net_bias=last$FP-last$FN,true_added=quality$TP[2],false_added=quality$FP[2]);put(downstream,'downstream')
put(data.frame(source=baseline_source,seed=42,corruption_rates='0.10, 0.20, 0.40',n_trs=nrow(baseline_d$a),n_tea=nrow(baseline_d$b),truth_pairs=length(baseline_truth),validation_order=validation_order,rule1='Exact first + last + DOB',rule2='Exact first + Soundex last + DOB',rule3='Exact first + last + birth year',blocking_final=FALSE,threshold=t,false_link_cost=5,missed_link_cost=1,review_capacity=50,weight_training='Full key; in-sample evaluation',workshop_replication_verified=FALSE),'data_note')
writeLines(capture.output(sessionInfo()),file.path(out,'session_info.txt'))
print(quality);print(downstream);message('DONE: results written to assign08-results. Review and render assign_linkage.qmd.')
