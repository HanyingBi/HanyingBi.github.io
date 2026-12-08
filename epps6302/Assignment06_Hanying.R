# EPPS 6302 | Assignment 6 | Hanying Bi
# Run in the extracted folder. Never publish raw documents or credentials.
# install.packages(c('quanteda','quanteda.textstats','quanteda.textplots',
# 'quanteda.textmodels','tidyverse','httr2','jsonlite','rvest','pdftools','knitr'))
pkgs <- c('quanteda','quanteda.textstats','quanteda.textplots','quanteda.textmodels',
          'tidyverse','httr2','jsonlite','rvest','pdftools','knitr')
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly=TRUE)]
if(length(missing)) install.packages(missing, repos='https://cloud.r-project.org')
suppressPackageStartupMessages({library(quanteda); library(quanteda.textstats); library(quanteda.textplots); library(quanteda.textmodels); library(tidyverse); library(httr2)})
quanteda_options(threads=2)
set.seed(6302)
out <- 'assign06-data'; private <- 'assign06-private'
dir.create(out, showWarnings=FALSE); dir.create(private, showWarnings=FALSE)
old <- if(file.exists('.gitignore')) readLines('.gitignore',warn=FALSE) else character()
writeLines(unique(c(old,'.Renviron','.Rhistory','.RData','assign06-private/','summit_11162021.csv')), '.gitignore')
now <- function() format(Sys.time(),'%Y-%m-%dT%H:%M:%SZ',tz='UTC')
put <- function(x, name) readr::write_csv(x,file.path(out,paste0(name,'.csv')))
plot_save <- function(p,name,w=8,h=5) ggplot2::ggsave(file.path(out,paste0(name,'.png')),p,width=w,height=h,dpi=160,bg='white')
run_status <- tibble(stage=character(),status=character(),time_utc=character())
run <- function(stage, fn) {
  status <- tryCatch({fn(); 'completed'},error=function(e) {message(stage, ': failed; review inputs/packages/network.'); 'failed (see local diagnostics)'})
  run_status <<- bind_rows(run_status,tibble(stage=stage,status=status,time_utc=now())); put(run_status,'run_status')
}
clean_tokens <- function(x) tokens(x,remove_punct=TRUE,remove_symbols=TRUE,remove_numbers=TRUE,remove_url=TRUE) |> tokens_tolower() |> tokens_remove(stopwords('en'))
# 2.a.i: archive, no new Twitter API access.
run('Tweets',function(){
  url <- 'https://raw.githubusercontent.com/datageneration/datamethods/master/textanalytics/summit_11162021.csv'
  f <- file.path(private,'summit_11162021.csv')
  if(!file.exists(f)) {
    if(file.exists('summit_11162021.csv')) file.copy('summit_11162021.csv',f) else download.file(url,f,mode='wb',quiet=TRUE)
  }
  tw <- read_csv(f,show_col_types=FALSE); stopifnot('text' %in% names(tw))
  tw_text <- tw$text[!is.na(tw$text) & nzchar(trimws(tw$text))]
  corp <- corpus(tw_text); d <- dfm(clean_tokens(corp)); d <- d[ntoken(d) > 0,]
  freq <- topfeatures(d,20); ft <- tibble(word=names(freq),count=as.numeric(freq)); put(ft,'tweet_frequency')
  put(tibble(raw_rows=nrow(tw),nonempty_texts=length(tw_text),nonempty_dfm=ndoc(d),features=nfeat(d),source=url,archive_md5=unname(tools::md5sum(f)),retrieved_utc=now()),'tweet_summary')
  plot_save(ggplot(ft,aes(reorder(word,count),count))+geom_col(fill='#246a86')+coord_flip()+labs(title='Summit tweets: frequent terms',x=NULL,y='Count')+theme_minimal(),'tweet_frequency')
  # Extract tags and mentions separately so punctuation settings do not remove #/@.
  # Each edge counts co-occurrence within tweets, not person-to-person interaction.
  for(kind in c('hashtag','mention')) {
    pattern <- if(kind=='hashtag') '#[\\p{L}\\p{N}_]+' else '@[A-Za-z0-9_]+'
    tok <- as.tokens(lapply(stringr::str_extract_all(tw_text,pattern),tolower))
    dd <- dfm(tok); ff <- topfeatures(dd,50)
    put(tibble(term=names(ff),count=as.numeric(ff)),paste0('tweet_',kind,'_terms'))
    if(length(ff)<2) next
    dd <- dfm_select(dd,pattern=names(ff),valuetype='fixed'); mat_fcm <- fcm(dd,context='document',count='boolean',tri=FALSE)
    m <- as.matrix(mat_fcm); diag(m)<-0; ix <- which(upper.tri(m)&m>0,arr.ind=TRUE)
    if(!nrow(ix)) next
    edges <- tibble(from=rownames(m)[ix[,1]],to=colnames(m)[ix[,2]],weight=m[ix]); put(edges,paste0('tweet_',kind,'_edges'))
    cutoff <- max(1, min(if(kind=='hashtag') 50 else 20, max(edges$weight)))
    png(file.path(out,paste0('tweet_',kind,'_network.png')),width=1400,height=1000,res=150)
    tryCatch({p<-textplot_network(mat_fcm,min_freq=cutoff,edge_alpha=.65,edge_size=1); if(inherits(p,'ggplot')) print(p)},finally=dev.off())
  }
  # LSA on a trimmed count matrix; signs are arbitrary.
  l <- dfm_trim(d,min_docfreq=2); l <- l[ntoken(l)>0,]
  k <- min(4L,ndoc(l)-1L,nfeat(l)-1L); stopifnot(k>=2)
  lsa <- textmodel_lsa(l,nd=k,margin='both')
  feat <- as.matrix(lsa$features); if(is.null(rownames(feat))) rownames(feat)<-featnames(l)
  terms <- bind_rows(lapply(seq_len(ncol(feat)),function(i){z<-feat[,i]; j<-head(order(abs(z),decreasing=TRUE),10);tibble(dimension=i,term=rownames(feat)[j],loading=z[j])})); put(terms,'tweet_lsa_terms')
  sc <- as.matrix(lsa$docs); pts <- tibble(LSA1=sc[,1],LSA2=sc[,2]); plot_save(ggplot(pts,aes(LSA1,LSA2))+geom_point(alpha=.25,size=.8,color='#246a86')+theme_minimal()+labs(title='Summit tweets: LSA document positions'),'tweet_lsa')
})
# 2.b and 3: inaugurals. Run before CPD so API trouble does not block this part.
run('Inaugurals',function(){
  data(data_corpus_inaugural,package='quanteda'); corp <- corpus_subset(data_corpus_inaugural,Year>=1945)
  md <- as_tibble(docvars(corp)); md$document <- docnames(corp)
  tk <- tokens(corp,remove_punct=TRUE,remove_symbols=TRUE); tk <- tokens_tolower(tk)
  div <- textstat_lexdiv(dfm(tk),measure='TTR'); rd <- textstat_readability(corp,measure=c('Flesch','Flesch.Kincaid'))
  metrics <- tibble(document=docnames(corp),year=md$Year,president=md$President,party=as.character(md$Party),words=as.numeric(ntoken(tk))) |> left_join(as_tibble(div),by='document') |> left_join(as_tibble(rd),by='document')
  put(metrics,'inaugural_metrics')
  plot_save(ggplot(metrics,aes(year,words,color=party))+geom_line(aes(group=1),color='grey65')+geom_point(size=3)+theme_minimal()+labs(title='Inaugural address length',x='Year',y='Words',color='Party'),'inaugural_length')
  d <- dfm(clean_tokens(corp)); sim <- as.matrix(textstat_simil(d,margin='documents',method='cosine'))
  pairs <- as.data.frame(as.table(sim)) |> as_tibble(); names(pairs)<-c('document1','document2','cosine'); put(pairs,'inaugural_cosine')
  plot_save(ggplot(pairs,aes(document1,document2,fill=cosine))+geom_tile()+scale_fill_viridis_c(limits=c(0,1))+theme_minimal()+theme(axis.text.x=element_text(angle=90,hjust=1,vjust=.5,size=7),axis.text.y=element_text(size=7))+labs(title='Cosine similarity of inaugural addresses',x=NULL,y=NULL),'inaugural_cosine',9,8)
  party <- as.character(docvars(d,'Party')); dd <- d[party %in% c('Democratic','Republican'),]; group <- dfm_group(dd,groups=docvars(dd,'Party'))
  target <- match('Democratic',docnames(group)); stopifnot(!is.na(target)); kk <- textstat_keyness(group,target=target,measure='chi2'); put(kk,'inaugural_keyness'); plot_save(textplot_keyness(kk,n=15),'inaugural_keyness')
  # Wordfish: frequency counts, rare terms removed, first and last speeches anchor sign only.
  wf_d <- dfm_trim(d,min_docfreq=2); wf_d <- wf_d[ntoken(wf_d)>0,]; anchors <- c(1L,ndoc(wf_d)); wf <- textmodel_wordfish(wf_d,dir=anchors)
  pos <- tibble(document=wf$docs,theta=as.numeric(wf$theta),se=as.numeric(wf$se.theta)) |> left_join(metrics |> select(document,year,party,president),by='document')
  terms <- tibble(feature=wf$features,beta=as.numeric(wf$beta)); put(pos,'wordfish_positions'); put(terms,'wordfish_terms')
  put(tibble(first_anchor=docnames(wf_d)[anchors[1]],second_anchor=docnames(wf_d)[anchors[2]],latest_year=max(md$Year),documents=ndoc(corp)), 'wordfish_info')
  plot_save(ggplot(pos,aes(year,theta,color=party))+geom_hline(yintercept=0,color='grey80')+geom_errorbar(aes(ymin=theta-1.96*se,ymax=theta+1.96*se),width=.5)+geom_point(size=3)+theme_minimal()+labs(title='Wordfish: inaugural address positions',y='Latent position (theta)',x='Year',color='Party'),'wordfish')
})
# 2.a.ii: full paginated CPD search, public metadata only; cache documents privately.
run('CPD',function(){
  if(!nzchar(Sys.getenv('GOVINFO_API_KEY'))) readRenviron('~/.Renviron')
  key <- Sys.getenv('GOVINFO_API_KEY'); stopifnot(nzchar(key))
  base <- 'https://api.govinfo.gov'; query <- 'collection:(CPD) AND "Xi Jinping" AND publishdate:range(2021-01-20,)'
  req <- function(path,body=NULL){
    r <- request(paste0(base,path)) |> req_url_query(api_key=key) |> req_timeout(120) |> req_retry(max_tries=3) |> req_error(is_error=function(resp) FALSE)
    if(!is.null(body)) r<-req_body_json(r,body)
    tryCatch(req_perform(r),error=function(e) NULL)
  }
  val <- function(x,default=NA_character_) if(length(x)) as.character(x[[1]]) else default
  offset <- '*'; hits <- list(); pages <- 0L; complete <- FALSE; expected <- NA_integer_
  repeat {
    r <- req('/search',list(query=query,pageSize=100,offsetMark=offset,sorts=list(list(field='publishdate',sortOrder='DESC'))))
    if(is.null(r)||resp_status(r)!=200L) break
    j <- resp_body_json(r,simplifyVector=FALSE); pages<-pages+1L
    jsonlite::write_json(j,file.path(private,sprintf('cpd_search_%03d.json',pages)),auto_unbox=TRUE,pretty=TRUE)
    if(is.na(expected)) expected<-suppressWarnings(as.integer(val(j$count)))
    if(!length(j$results)){complete<-TRUE;break}; hits<-c(hits,j$results)
    nextoff<-val(j$offsetMark,''); if(!nzchar(nextoff)||identical(offset,nextoff)){complete<-!is.na(expected)&&length(hits)>=expected;break}
    offset<-nextoff; if(pages>=500L) break; Sys.sleep(.6)
  }
  put(tibble(query=query,search_utc=now(),pages=pages,raw_hits=length(hits),reported_count=expected,pagination_complete=complete),'cpd_search_note')
  stopifnot(length(hits)>0)
  man <- bind_rows(lapply(hits,function(x) tibble(package_id=val(x$packageId),title=val(x$title),date=val(x$dateIssued,val(x$publishDate))))) |> filter(grepl('^DCPD-[0-9]+$',package_id)) |> distinct(package_id,.keep_all=TRUE)
  stopifnot(nrow(man)>0); man$date<-as.Date(substr(man$date,1,10)); man$administration<-ifelse(man$date<as.Date('2025-01-20'),'Biden','Trump')
  man$source_url<-paste0('https://www.govinfo.gov/app/details/',man$package_id); put(man,'cpd_manifest')
  log <- tibble(package_id=character(),format=character(),status=character(),characters=integer(),phrase_in_text=logical(),retrieved_utc=character()); texts<-list()
  for(i in seq_len(nrow(man))){
    id<-man$package_id[i]; cached<-file.path(private,paste0(id,'.txt')); fmt<-'cached'; status<-'failed'; txt<-''
    if(file.exists(cached)){txt<-paste(readLines(cached,warn=FALSE,encoding='UTF-8'),collapse='\n')}
    else {
      r<-req(paste0('/packages/',id,'/htm')); fmt<-'html'
      if(!is.null(r)&&resp_status(r)==200L){
        txt<-tryCatch({h<-xml2::read_html(resp_body_raw(r)); pre<-rvest::html_elements(h,'pre'); if(length(pre)) paste(rvest::html_text2(pre),collapse='\n') else rvest::html_text2(rvest::html_element(h,'body'))},error=function(e) '')
      }
      if(is.na(txt)||nchar(txt)<100){
        r<-req(paste0('/packages/',id,'/pdf')); fmt<-'pdf'; txt<-''
        if(!is.null(r)&&resp_status(r)==200L){pf<-file.path(private,paste0(id,'.pdf'));writeBin(resp_body_raw(r),pf);txt<-tryCatch(paste(pdftools::pdf_text(pf),collapse='\n'),error=function(e) '')}
      }
      if(!is.na(txt)&&nchar(txt)>=100){writeLines(txt,cached,useBytes=TRUE)}
      Sys.sleep(.5)
    }
    # Remove common appended metadata sections; exact body phrase checked after this step.
    if(!is.na(txt)&&nchar(txt)>=100){txt<-sub('(?is)\\n\\s*(Categories|Subjects|Names|Locations):.*$','',txt,perl=TRUE);status<-'readable'} else txt<-''
    phrase<-grepl('\\bXi\\s+Jinping\\b',txt,ignore.case=TRUE,perl=TRUE)
    log<-bind_rows(log,tibble(package_id=id,format=fmt,status=status,characters=nchar(txt),phrase_in_text=phrase,retrieved_utc=now())); put(log,'cpd_download_log')
    if(status=='readable'&&phrase&&!is.na(man$date[i])&&man$date[i]>=as.Date('2021-01-20')) texts[[id]]<-txt
  }
  man<-left_join(man,log,by='package_id'); man$included<-man$package_id %in% names(texts);put(man,'cpd_manifest'); stopifnot(length(texts)>0)
  meta<-man[match(names(texts),man$package_id),]; corp<-corpus(unlist(texts,use.names=TRUE)); docvars(corp,'administration')<-meta$administration
  put(count(meta,administration,name='documents'),'cpd_counts')
  # KWIC: aggregate context frequency for public report; keep raw excerpts private.
  kw<-kwic(tokens(corp),pattern=quanteda::phrase('Xi Jinping'),window=5,case_insensitive=TRUE)
  readr::write_csv(as.data.frame(kw),file.path(private,'cpd_kwic_private.csv'))
  kwdf<-as_tibble(as.data.frame(kw)); contexts<-str_extract_all(tolower(paste(kwdf$pre,kwdf$post)), '[a-z]+'); ct<-table(unlist(contexts)); ct<-sort(ct[!names(ct)%in%c(stopwords('en'),'xi','jinping')],decreasing=TRUE)
  put(tibble(term=names(head(ct,20)),count=as.numeric(head(ct,20))),'cpd_kwic_terms');put(tibble(matches=nrow(kw)),'cpd_kwic_summary')
  d<-dfm(clean_tokens(corp)); d<-d[ntoken(d)>0,]; group<-dfm_group(d,groups=docvars(d,'administration'))
  if(ndoc(group)==2){k<-textstat_keyness(group,target=match('Biden',docnames(group)),measure='chi2');put(k,'cpd_keyness');plot_save(textplot_keyness(k,n=15),'cpd_keyness')}
})
message('Finished. Review assign06-data/run_status.csv. Keep assign06-private and keys off GitHub.')
