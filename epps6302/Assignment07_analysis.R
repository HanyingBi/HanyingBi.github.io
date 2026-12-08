# Offline analysis: can rerun without further API calls.
suppressPackageStartupMessages({library(dplyr); library(tidyr); library(readr); library(tibble); library(stringr); library(ggplot2); library(quanteda); library(quanteda.textstats)})
public <- 'assign07-data'; private <- 'data/youtube'
put <- function(x,n) write_csv(x,file.path(public,paste0(n,'.csv')))
plot_save <- function(p,n) ggsave(file.path(public,paste0(n,'.png')),p,width=9,height=5,dpi=160,bg='white')
stopifnot(file.exists(file.path(private,'collection.rds')))
z <- readRDS(file.path(private,'collection.rds'))
if(Sys.Date()>=z$delete_by) stop('Retention deadline reached. Run delete_private_data.R; do not analyze expired data.')
comments <- z$comments; log <- z$log
if(!nrow(comments)) stop('No comments received; inspect collection_log.csv.')
# 3a. Concentration, likes, replies, duplicates; never publish IDs or text.
share <- function(x,k) if(length(x)&&sum(x)>0) sum(head(sort(x,decreasing=TRUE),k))/sum(x) else NA_real_
metrics <- function(d) {
 likes <- d$like_count[is.finite(d$like_count)]; ids <- d$author_id[!is.na(d$author_id)&nzchar(d$author_id)]
 a <- as.numeric(table(ids)); t <- str_squish(d$text)
 tibble(comments=nrow(d),reply_share=mean(d$is_reply),likes_observed=length(likes),like_median=if(length(likes)) median(likes) else NA_real_,like_p90=if(length(likes)) as.numeric(quantile(likes,.9)) else NA_real_,top1pct_like_share=share(likes,ceiling(length(likes)*.01)),known_authors=length(a),comments_with_author=length(ids),top10pct_author_share=share(a,ceiling(length(a)*.1)),exact_duplicate_texts=sum(duplicated(d$text)),normalized_duplicate_texts=sum(duplicated(t)))
}
put(metrics(comments),'overall_metrics'); put(comments |> group_by(channel_title,period) |> group_modify(~metrics(.x)) |> ungroup(),'group_metrics')
plot_save(ggplot(log,aes(x=channel_title,y=received,fill=period))+geom_col(position='dodge')+labs(title='Comments received across selected videos',x=NULL,y='Comments (sum across videos)')+theme_minimal(),'collection_plot')
plot_save(ggplot(comments,aes(x=log1p(like_count)))+geom_histogram(bins=35)+facet_wrap(~period)+labs(title='Distribution of comment likes',x='log(1 + likes)',y='Comments')+theme_minimal(),'likes_plot')
# 3b. Comment is the document; preserve original private text for validation.
corp <- corpus(comments,text_field='text',docid_field='comment_id')
# Only remove URLs/mentions and symbols (including emoji) from model tokens, not original comments.
tok <- tokens(corp,remove_punct=TRUE,remove_symbols=TRUE,remove_url=TRUE) |> tokens_tolower() |> tokens_remove('@*',valuetype='glob')
patterns <- c('democrat*','republican*','trump','vote*','ballot*')
set.seed(6302)
kw <- bind_rows(lapply(patterns,function(p){
 k <- as_tibble(kwic(tok,pattern=p,window=6,valuetype='glob')); if(!nrow(k)) return(tibble())
 k |> slice_sample(n=min(20,nrow(k))) |> transmute(term=p,pre,keyword,post)
}))
kw_path <- file.path(private,'kwic_review.csv')
if(!file.exists(kw_path)&&nrow(kw)) write_csv(mutate(kw,category='',notes=''),kw_path,na='')
if(file.exists(kw_path)) {
 review <- read_csv(kw_path,show_col_types=FALSE)
 categories <- c('party','candidate','process','grievance','other')
 put(review |> group_by(term) |> summarise(sampled=n(),coded=sum(category %in% categories),.groups='drop'),'kwic_coverage')
 put(review |> filter(category %in% categories) |> count(term,category,name='lines'),'kwic_tally')
}
# Additional phrases are suggestions, not claims of manual KWIC reading.
phrase_path <- file.path(private,'additional_phrases.txt')
if(!file.exists(phrase_path)) writeLines(c('voter turnout','polling station'),phrase_path)
extra <- trimws(readLines(phrase_path,warn=FALSE)); extra <- head(extra[nzchar(extra)],2)
phrases <- c('house majority','senate race','early voting','mail in','election fraud',extra)
put(tibble(phrase=phrases,origin=c(rep('assigned',5),rep('local candidate; confirm from KWIC',length(extra)))),'phrases')
model_tok <- tokens_compound(tok,pattern=phrase(phrases)) |> tokens_remove(stopwords('en'))
m <- dfm(model_tok)
# One channel versus the others, then reverse the target, and before vs after.
key <- list()
for(ch in unique(comments$channel_title)) {
 target <- docvars(m,'channel_title')==ch
 if(any(target)&&any(!target)) {
  for(reverse in c(FALSE,TRUE)) {
   g <- dfm_group(m,groups=ifelse(if(reverse) !target else target,'target','other'))
   if(all(ntoken(g)>0)) {
    k <- textstat_keyness(g,target='target') |> as_tibble() |> slice_head(n=15)
    key[[length(key)+1]] <- mutate(k,contrast=if(reverse) paste('Other channels vs',ch) else paste(ch,'vs other channels'),.before=1)
   }
  }
 }
}
if(n_distinct(comments$period)==2) {
 g <- dfm_group(m,groups=docvars(m,'period'))
 if(all(ntoken(g)>0)) key[[length(key)+1]] <- textstat_keyness(g,target='before') |> as_tibble() |> slice_head(n=15) |> mutate(contrast='Before vs after (video cohorts)',.before=1)
}
if(length(key)) {
 keys <- bind_rows(key); put(keys,'keyness')
 plot_save(ggplot(keys |> group_by(contrast) |> slice_head(n=5) |> ungroup(),aes(x=chi2,y=reorder(feature,chi2)))+geom_col()+facet_wrap(~contrast,scales='free',ncol=2)+labs(title='Distinctive vocabulary by contrast',x='Signed chi-square',y=NULL)+theme_minimal(),'keyness_plot')
}
# LSD2015 positive/negative and negated categories. No stopword removal for sentiment.
lex <- dfm_lookup(dfm(tok),dictionary=data_dictionary_LSD2015)
counts <- as.data.frame(lex); getcol <- function(n) if(n %in% names(counts)) counts[[n]] else rep(0,nrow(counts))
pos <- getcol('positive')+getcol('neg_negative'); neg <- getcol('negative')+getcol('neg_positive')
# Match dictionary score with three-category human judgments, not a model of voter attitudes.
sent <- tibble(comment_id=docnames(lex),positive=pos,negative=neg,dictionary=case_when(pos>neg~'positive',neg>pos~'negative',TRUE~'neither')) |> left_join(comments |> select(comment_id,channel_title,period,text),by='comment_id',relationship='many-to-one')
put(sent |> group_by(channel_title,period) |> summarise(n=n(),positive_share=mean(dictionary=='positive'),negative_share=mean(dictionary=='negative'),neither_share=mean(dictionary=='neither'),.groups='drop'),'sentiment')
plot_save(ggplot(sent |> count(channel_title,period,dictionary),aes(x=channel_title,y=n,fill=dictionary))+geom_col(position='fill')+facet_wrap(~period)+labs(title='Dictionary sentiment by channel and video cohort',x=NULL,y='Share')+theme_minimal(),'sentiment_plot')
validation_path <- file.path(private,'sentiment_review.csv')
if(!file.exists(validation_path)) {
 set.seed(2026); sample <- sent |> slice_sample(n=min(40,nrow(sent))) |> select(comment_id,text) |> mutate(human_label='',notes='')
 write_csv(sample,validation_path,na='')
}
review <- read_csv(validation_path,show_col_types=FALSE) |> select(comment_id,human_label)
review <- review |> left_join(sent |> select(comment_id,dictionary),by='comment_id',relationship='many-to-one')
valid <- review |> filter(human_label %in% c('positive','negative','neither'),!is.na(dictionary))
put(tibble(sample_size=nrow(review),human_coded=nrow(valid),agreement=if(nrow(valid)) mean(valid$human_label==valid$dictionary) else NA_real_,complete_40=nrow(valid)==40),'validation')
put(count(valid,human_label,dictionary,name='comments'),'validation_confusion')
# Title-filter human review, counts only.
tr_path <- file.path(private,'title_review.csv')
if(file.exists(tr_path)) {
 tr <- read_csv(tr_path,show_col_types=FALSE)
 put(tr |> group_by(kept) |> summarise(sampled=n(),reviewed=sum(relevant %in% c('yes','no')),relevant=sum(relevant=='yes',na.rm=TRUE),irrelevant=sum(relevant=='no',na.rm=TRUE),.groups='drop'),'title_review_summary')
}
message('Analysis complete. Private review files: ',private,'. Fill them, rerun analysis, then Render assign07.qmd. No API requests needed.')
