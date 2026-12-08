# EPPS 6302 | Assignment 7 | Hanying Bi
# Run from this file's directory. Public outputs: assign07-data only.
# No OAuth, scraping, key printing, or public comment text.
options(timeout = 120)
pkgs <- c('httr2','tuber','dplyr','tidyr','readr','tibble','stringr','ggplot2','quanteda','quanteda.textstats','knitr')
missing <- setdiff(pkgs, rownames(installed.packages()))
if(length(missing)) install.packages(missing, repos='https://cloud.r-project.org')
if(packageVersion('httr2') < '1.1.0' || !all(c('get_channel_details','get_video_stats','yt_get_quota_usage') %in% getNamespaceExports('tuber'))) {
  if(!requireNamespace('pak',quietly=TRUE)) install.packages('pak', repos='https://cloud.r-project.org')
  pak::pak(c('soodoku/tuber','httr2'))
  message('Packages updated. Restart R, then run this script again.'); stop('Restart required.',call.=FALSE)
}
suppressPackageStartupMessages({library(httr2); library(dplyr); library(tidyr); library(readr); library(tibble); library(stringr); library(ggplot2); library(quanteda); library(quanteda.textstats)})
if(!nzchar(Sys.getenv('YOUTUBE_KEY'))) readRenviron('~/.Renviron')
stopifnot(nzchar(Sys.getenv('YOUTUBE_KEY')))
public <- 'assign07-data'; private <- 'data/youtube'
dir.create(public,showWarnings=FALSE); dir.create(private,recursive=TRUE,showWarnings=FALSE)
old <- if(file.exists('.gitignore')) readLines('.gitignore',warn=FALSE) else character()
writeLines(unique(c(old,'.Renviron','.Rhistory','.RData','data/')), '.gitignore')
# Refuse to extend a previous raw data retention deadline by overwriting manifests.
if(file.exists(file.path(private,'collection.rds'))) stop('Collection already exists. Run Assignment07_analysis.R instead. To recollect, delete the old private data first.')
if(length(list.files(private,all.files=FALSE))) stop('Private folder contains a prior or partial collection. Review/delete it before recollecting.')
put <- function(x,n) write_csv(x,file.path(public,paste0(n,'.csv')))
now <- function() format(Sys.time(),'%Y-%m-%dT%H:%M:%SZ',tz='UTC')
collected <- now(); today <- as.Date(substr(collected,1,10)); delete_by <- today+30
term <- 'US midterm election'; title_pattern <- 'midterm|election|senate|house race|ballot'
channels <- tibble(channel_title=c('NBC News','Fox News','BBC News'), kind=c('National broadcast','Cable news','International broadcaster'), channel_id=c('UCeY0bbntWzzVIaj2z3QigXg','UCXIJgqnII2ZOINSWNOGFThA','UC16niRr50-MSBwiO3YDb3RA'))
windows <- tibble(period=c('before','after'),start=c('2026-09-01T00:00:00Z','2026-11-04T00:00:00Z'),end=c('2026-10-28T00:00:00Z',collected))
# 2a: planned BEFORE making a request. 3 videos/channel/period, 300 comments each.
# Each video uses <=3 thread pages + <=12 extra reply pages; upload cap 160/channel.
plan <- tribble(~endpoint,~planned_pages_max,~search_calls,~data_units,
 'search.list (4 lists x 2)',8L,8L,0L,
 'channels.list (batched)',1L,0L,1L,
 'playlistItems.list (3 x 160)',480L,0L,480L,
 'videos.list (up to 418 distinct IDs, batches of 50)',9L,0L,9L,
 'commentThreads.list (18 x 3)',54L,0L,54L,
 'comments.list (18 x 12)',216L,0L,216L)
put(plan,'quota_plan'); print(plan)
for(i in seq_len(nrow(windows))) put(tibble(period=windows$period[i],query=term,published_after=windows$start[i],published_before=windows$end[i],retrieved_utc=collected,delete_by=as.character(delete_by),orders='relevance;viewCount',search_cap=100,channels=paste(channels$channel_title,collapse='; '),title_filter=title_pattern,videos_per_channel=3,comment_cap=300,thread_order='time (newest first)',upload_page_cap=160,reply_page_cap=12,collection_design='Retrospective retrieval; video publication cohorts, not historical snapshots'),paste0('manifest_',windows$period[i]))
writeLines(as.character(delete_by),file.path(private,'delete_by.txt'))
# Track REST calls separately from tuber's session-local estimate.
rest_calls <- tibble(endpoint=character(),status=integer(),period=character())
val <- function(x,default=NA_character_) if(is.null(x)||!length(x)) default else as.character(x[[1]])
num <- function(x) suppressWarnings(as.numeric(val(x)))
req <- function(endpoint,args,period='both') {
  if(nrow(rest_calls)>=800) stop('Local safety cap reached.')
  r <- request(paste0('https://www.googleapis.com/youtube/v3/',endpoint)) |>
    req_url_query(!!!args,key=Sys.getenv('YOUTUBE_KEY')) |> req_timeout(60) |> req_error(is_error=function(resp) FALSE)
  response <- tryCatch(req_perform(r),error=function(e) NULL)
  code <- if(is.null(response)) 0L else resp_status(response)
  rest_calls <<- bind_rows(rest_calls,tibble(endpoint=endpoint,status=code,period=period))
  put(count(rest_calls,endpoint,status,period,name='calls'),'rest_quota_log')
  Sys.sleep(.12)
  if(is.null(response)) return(list(code=code,reason='network_error'))
  j <- tryCatch(resp_body_json(response),error=function(e) list())
  if(code!=200L) {
    err <- j$error$errors
    reason <- if(length(err)) val(err[[1]]$reason,'api_error') else 'api_error'
    return(list(code=code,reason=reason))
  }
  list(code=code,data=j)
}
# Search via tuber; use its total_results attribute before deduplication.
searches <- list(); ss <- list(); dominance <- list(); overlaps <- list()
for(i in seq_len(nrow(windows))) {
 w <- windows[i,]; p <- w$period
 for(o in c('relevance','viewCount')) {
  message('Search: ',p,' / ',o)
  x <- tuber::yt_search(term=term,type='video',order=o,max_results=100,max_pages=2,published_after=w$start,published_before=w$end,auth='key')
  stopifnot('video_id' %in% names(x))
  total <- attr(x,'total_results'); if(is.null(total)) total <- NA_real_
  ct <- if('channel_title' %in% names(x)) x$channel_title else rep(NA_character_,nrow(x))
  y <- tibble(video_id=x$video_id,channel_title=ct)
  ss[[length(ss)+1]] <- tibble(period=p,order=o,reported_total=as.numeric(total[1]),returned=nrow(y),duplicates=sum(duplicated(y$video_id)),unique_videos=n_distinct(y$video_id))
  y <- distinct(y,video_id,.keep_all=TRUE); searches[[paste(p,o)]] <- y
  dominance[[length(dominance)+1]] <- count(y,channel_title,sort=TRUE,name='videos') |> slice_head(n=10) |> mutate(period=p,order=o,.before=1)
 }
 overlaps[[p]] <- tibble(period=p,overlap=length(intersect(searches[[paste(p,'relevance')]]$video_id,searches[[paste(p,'viewCount')]]$video_id)))
}
put(bind_rows(ss),'search_summary'); put(bind_rows(dominance),'search_channels'); put(bind_rows(overlaps),'search_overlap')
# Channel metadata with tuber; fetch uploads playlist pages directly via the same API
# to expose each page cost and stop as soon as the date boundary is reached.
cd <- tuber::get_channel_details(channel_ids=channels$channel_id,part=c('snippet','contentDetails','statistics'),simplify=FALSE,auth='key')
video_rows <- list(); reach <- list()
for(i in seq_len(nrow(channels))) {
 ch <- channels[i,]; message('Uploads: ',ch$channel_title)
 matches <- Filter(function(z) identical(val(z$id),ch$channel_id),cd$items)
 if(!length(matches)) stop('Channel details missing: ',ch$channel_title)
 playlist <- val(matches[[1]]$contentDetails$relatedPlaylists$uploads)
 stopifnot(!is.na(playlist)); token <- NULL; rows <- list(); reached <- FALSE; status <- 'page_cap'; pages <- 0L
 for(pg in seq_len(160L)) {
  args <- list(part='snippet,contentDetails',playlistId=playlist,maxResults=50)
  if(!is.null(token)) args$pageToken <- token
  z <- req('playlistItems',args); pages <- pg
  if(z$code!=200L) {status <- paste('error',z$code); break}
  items <- z$data$items
  if(!length(items)) {status <- 'exhausted'; break}
  t <- bind_rows(lapply(items,function(a) tibble(video_id=val(a$contentDetails$videoId),title=val(a$snippet$title),published=val(a$contentDetails$videoPublishedAt,val(a$snippet$publishedAt)),channel_title=ch$channel_title)))
  rows[[pg]] <- t
  if(any(t$published < windows$start[1],na.rm=TRUE)) {reached <- TRUE;status <- 'boundary_reached';break}
  token <- z$data$nextPageToken
  if(is.null(token)) {status <- 'exhausted';break}
  if(pg%%10==0) message('  pages: ',pg)
 }
 video_rows[[i]] <- bind_rows(rows)
 reach[[i]] <- tibble(channel_title=ch$channel_title,upload_pages=pages,units=pages,reached_september=reached,status=status)
}
put(bind_rows(reach),'upload_pages')
all_uploads <- bind_rows(video_rows) |> filter(!is.na(video_id),!is.na(published)) |> distinct(video_id,.keep_all=TRUE) |>
 mutate(period=case_when(published>=windows$start[1]&published<windows$end[1]~'before',published>=windows$start[2]&published<windows$end[2]~'after',TRUE~NA_character_),kept=str_detect(title,regex(title_pattern,ignore_case=TRUE))) |> filter(!is.na(period))
stopifnot(nrow(all_uploads)>0)
route <- all_uploads |> filter(kept) |> group_by(period,channel_title) |> summarise(eligible=n(),missed_by_search=sum(!video_id %in% union(searches[[paste(first(period),'relevance')]]$video_id,searches[[paste(first(period),'viewCount')]]$video_id)),.groups='drop')
put(route,'channel_route')
# Read 20 retained and 20 rejected titles; user fills labels locally, not public.
set.seed(6302); review_titles <- all_uploads |> group_by(kept) |> slice_sample(n=20) |> ungroup() |> select(kept,channel_title,period,title) |> mutate(relevant='')
write_csv(review_titles,file.path(private,'title_review.csv'),na='')
# Deterministic newest-three eligible videos per channel and period, before seeing comments.
selected <- all_uploads |> filter(kept) |> group_by(channel_title,period) |> arrange(desc(published),video_id,.by_group=TRUE) |> slice_head(n=3) |> ungroup() |> distinct(video_id,.keep_all=TRUE)
stopifnot(nrow(selected)>0)
put(selected |> count(channel_title,period,name='selected_videos'),'selection_counts')
# Fetch stats for deduplicated search results and selected videos, then join many-to-one.
ids <- unique(c(unlist(lapply(searches,function(x)x$video_id),use.names=FALSE),selected$video_id)); ids <- ids[!is.na(ids)]
stats <- as_tibble(tuber::get_video_stats(video_ids=ids,auth='key')) |> distinct(video_id,.keep_all=TRUE)
stopifnot(all(c('video_id','comment_count') %in% names(stats)))
selected <- selected |> left_join(stats |> select(video_id,comment_count),by='video_id',relationship='many-to-one')
# 2d/e. Explicit thread/reply pagination implements the instructor's collect_comments helper.
# Cap total rows at 300; never collect names; author IDs only private for concentration.
empty_comments <- tibble(comment_id=character(),video_id=character(),text=character(),author_id=character(),is_reply=logical(),like_count=double(),date=character())
extract_comment <- function(c,vid,reply) tibble(comment_id=val(c$id),video_id=vid,text=val(c$snippet$textOriginal,val(c$snippet$textDisplay)),author_id=val(c$snippet$authorChannelId$value),is_reply=reply,like_count=num(c$snippet$likeCount),date=val(c$snippet$publishedAt))
collect_comments <- function(vid,p) {
 out <- empty_comments; token <- NULL; status <- 'ok'; reason <- ''; reply_pages <- 0L; thread_pages <- 0L; reply_limited <- FALSE
 for(pg in 1:3) {
  args <- list(part='snippet',videoId=vid,maxResults=100,order='time',textFormat='plainText'); if(!is.null(token)) args$pageToken <- token
  z <- req('commentThreads',args,p); thread_pages <- pg
  if(z$code!=200L) {status <- if(identical(z$reason,'commentsDisabled')) 'disabled' else 'error';reason <- z$reason;break}
  if(!length(z$data$items)) break
  for(t in z$data$items) {
   top <- t$snippet$topLevelComment; out <- bind_rows(out,extract_comment(top,vid,FALSE))
   if(nrow(out)>=300) break
   nrep <- num(t$snippet$totalReplyCount)
   if(!is.na(nrep)&&nrep>0) {
    if(reply_pages>=12L) {reply_limited <- TRUE;next}
    rt <- NULL
    repeat {
     a <- list(part='snippet',parentId=val(top$id),maxResults=100,textFormat='plainText'); if(!is.null(rt)) a$pageToken <- rt
     zz <- req('comments',a,p); reply_pages <- reply_pages+1L
     if(zz$code!=200L) {status <- 'error';reason <- paste0('reply_',zz$reason);break}
     if(length(zz$data$items)) out <- bind_rows(out,bind_rows(lapply(zz$data$items,extract_comment,vid=vid,reply=TRUE)))
     rt <- zz$data$nextPageToken
     if(nrow(out)>=300||is.null(rt)) break
     if(reply_pages>=12L) {reply_limited <- TRUE;break}
    }
   }
   if(nrow(out)>=300) break
  }
  token <- z$data$nextPageToken
  if(nrow(out)>=300||is.null(token)) break
 }
 if(status=='ok'&&!nrow(out)) status <- 'none'
 raw <- nrow(out); out <- out |> filter(!is.na(comment_id),!is.na(text)) |> distinct(comment_id,.keep_all=TRUE) |> slice_head(n=300)
 list(data=out,log=tibble(video_id=vid,period=p,status=status,reason=reason,thread_pages=thread_pages,reply_pages=reply_pages,reply_cap_reached=reply_limited,raw_rows=raw,received=nrow(out),cap_reached=nrow(out)>=300))
}
comments <- list(); logs <- list()
for(i in seq_len(nrow(selected))) {
 v <- selected[i,]; message('Comments ',i,'/',nrow(selected),' | ',v$channel_title,' | ',v$period)
 result <- collect_comments(v$video_id,v$period); comments[[i]] <- result$data; logs[[i]] <- result$log
 put(bind_rows(logs) |> left_join(selected |> select(video_id,channel_title,comment_count),by='video_id',relationship='many-to-one'),'collection_log')
}
log <- bind_rows(logs) |> left_join(selected |> select(video_id,channel_title,comment_count),by='video_id',relationship='many-to-one') |> mutate(gap=comment_count-received)
raw_comments <- bind_rows(comments); duplicate_ids <- sum(duplicated(raw_comments$comment_id))
comments <- raw_comments |> distinct(comment_id,.keep_all=TRUE) |> left_join(selected |> select(video_id,channel_title,period,title),by='video_id',relationship='many-to-one')
put(log,'collection_log'); put(count(log,channel_title,period,status),'status_counts'); put(tibble(duplicate_comment_ids=duplicate_ids),'deduplication')
for(p in windows$period) put(filter(log,period==p),paste0('collection_log_',p))
put(as_tibble(tuber::yt_get_quota_usage()),'tuber_quota_usage')
put(tibble(tuber_version=as.character(packageVersion('tuber')),httr2_version=as.character(packageVersion('httr2')),rest_calls=nrow(rest_calls),retrieved_utc=collected),'run_metadata')
saveRDS(list(comments=comments,selected=selected,stats=stats,searches=searches,all_uploads=all_uploads,log=log,delete_by=delete_by),file.path(private,'collection.rds'))
message('Collection finished. Running text analysis...')
source('Assignment07_analysis.R',local=TRUE)
