library(shiny)
library(DT)
library(plotly)
library(base64enc)
# Sourcing defines the shared names/helpers without refreshing or using the network.
source("forecast.R", local=TRUE)
competition_choices <- setNames(competitions$league,competitions$label)

read_csv_safe <- function(path) tryCatch(read.csv(path,stringsAsFactors=FALSE,encoding="UTF-8",na.strings=c("","NA")),error=function(e)NULL)
file_hash <- function(path) unname(tools::md5sum(path))

app_state <- function() {
  run <- tryCatch(readRDS("data/internal/forecast_state.rds"),error=function(e)NULL)
  d <- read_csv_safe("data/europe_match_data.csv")
  matches <- read_csv_safe("data/latest_match_probabilities.csv")
  projections <- read_csv_safe("data/season_projections.csv")
  required <- c("europe_match_data.csv","latest_match_probabilities.csv","season_projections.csv")
  ready <- !is.null(run) && identical(run$version,1L) && !is.null(d) && !is.null(matches) &&
    !is.null(projections) && all(required %in% names(run$hashes)) &&
    all(vapply(required,function(p) identical(unname(run$hashes[p]),file_hash(file.path("data",p))),logical(1))) &&
    identical(run$override_hash,file_hash("data/match_status_overrides.csv"))
  if(!is.null(d)) d$match_status <- match_status_values(d)
  list(ready=ready,data=d,ratings=run$ratings,status=run$status,logos=run$logo_registry,
       matches=matches,projections=projections,generated_utc=run$generated_utc)
}

forecast_state <- function(s,id) {
  if(!s$ready) return(list(ready=FALSE,message='Ratings are being updated or the data has changed. Run forecast.R to refresh them.'))
  problems<-s$data[s$data$competition_id==id & (s$data$match_status=='pending_result' | (s$data$match_status=='suspended' & !continuation_supported(s$data))),]
  if(nrow(problems)) {
    texts<-vapply(seq_len(nrow(problems)),function(i)paste(problems$home[i],'vs',problems$away[i],
      if(problems$match_status[i]=='pending_result')'— awaiting final result.' else '— suspended; a reviewed continuation model is required.'),character(1))
    return(list(ready=FALSE,message=paste(texts,collapse=' ')))
  }
  if(is.null(s$status)) return(list(ready=FALSE,message='Forecasts have not been generated yet.'))
  z<-s$status[s$status$competition_id==id,,drop=FALSE]
  if(is.null(z)||nrow(z)!=1L||z$status!='complete') return(list(ready=FALSE,message='Forecast awaiting a complete, validated schedule and results.'))
  approximate<-grepl('APPROXIMATE UEFA',z$detail,fixed=TRUE)
  continuation_note<-continuation_summary(s$data[s$data$competition_id==id,,drop=FALSE])
  list(ready=TRUE,message=paste(format(z$simulations,big.mark=','),'simulations using the supplied results and schedule.',
    paste0("Forecast generated: ",s$generated_utc,"."),
    if(approximate)'UEFA late tie-breaks are approximate.' else if(id=='danish-superliga')'Danish regular-season points only; split-stage, title and relegation odds are not simulated.' else if(id=='austrian-bundesliga')'Austrian Bundesliga regular-season points only (first 22 rounds); the championship and relegation groups, where points are halved, and title and relegation odds are not simulated.' else if(id=='norwegian-eliteserien')'Norwegian Eliteserien 2026 calendar-year season; points only, no title or relegation odds.' else if(id=='greek-super-league')'Greek regular-season points only, including the 2026/27 Volos points deduction; split-stage, title and relegation odds are not simulated.' else if(id=='eredivisie')'Dutch regular season only. Goal difference and goals scored break point ties; remaining ties are randomized. Playoff column is the chance of finishing 16th.' else if(id=='liga-portugal')'Liga Portugal regular season. Goal difference and goals scored break point ties (the official first tiebreak, head-to-head, is not modeled); remaining ties are randomized. Playoff column is the chance of finishing 16th.' else if(id=='turkish-super-lig')'Turkish S\u00fcper Lig regular season. Goal difference and goals scored break point ties (the official first tiebreak, head-to-head, is not modeled); remaining ties are randomized.' else if(id=='belgian-pro-league')'Belgian regular season; points ties use wins, goal difference, and goals scored, then the corresponding away records. A remaining tie is randomized.' else if(id %in% competitions$league[competitions$kind=='domestic'])'Domestic tied-point ranks are resolved randomly.' else 'Official tie-break inputs are included.',continuation_note))
}

points_now <- function(s,id,ids) {
  ans<-setNames(rep(0,length(ids)),ids);d<-s$data[s$data$competition_id==id & s$data$match_status=='completed',]
  for(i in seq_len(nrow(d))) {
    h<-d$home_team_id[i];a<-d$away_team_id[i]
    ans[h]<-ans[h]+if(d$home_goals[i]>d$away_goals[i])3 else if(d$home_goals[i]==d$away_goals[i])1 else 0
    ans[a]<-ans[a]+if(d$away_goals[i]>d$home_goals[i])3 else if(d$away_goals[i]==d$home_goals[i])1 else 0
  }
  adj<-domestic_points_adjustments(id,unique(d$season))
  adj<-adj[names(adj) %in% ids]
  if(length(adj)) ans[names(adj)]<-ans[names(adj)]+adj
  unname(ans[ids])
}

forecast_data <- function(s,id) {
  if(!forecast_state(s,id)$ready) return(NULL)
  x<-s$projections[s$projections$competition_id==id,,drop=FALSE]
  if(!nrow(x)) return(NULL)
  if(!'pts_now' %in% names(x)) x$pts_now<-points_now(s,id,x$team_id)
  if(id %in% regular_points_only) return(x[order(-x$exp_pts,x$team),])
  x[order(x$exp_rank),]
}

graph_data <- function(s,id) {
  if(!s$ready) return(NULL)
  d<-s$data[s$data$competition_id==id,];ids<-unique(c(d$home_team_id,d$away_team_id))
  x<-s$ratings[s$ratings$team_id %in% ids,]
  x$uri<-club_logo_uris(x$team_id,s$logos,strict=FALSE)
  x$pts_now<-points_now(s,id,x$team_id);x$exp_pts<-x$exp_rank<-NA_real_
  f<-forecast_data(s,id)
  if(!is.null(f)) {j<-match(x$team_id,f$team_id);x$exp_pts<-f$exp_pts[j];x$exp_rank<-f$exp_rank[j]}
  x
}

next_matchday_data <- function(s,id='all',now=Sys.time()) {
  empty<-data.frame(date=character(),kickoff_utc=character(),league=character(),home=character(),away=character(),win=numeric(),draw=numeric(),lose=numeric())
  if(!s$ready) return(empty)
  d<-s$matches
  d$kickoff_time<-as.POSIXct(d$kickoff_utc,format="%Y-%m-%dT%H:%M:%S",tz="UTC")
  d<-d[!is.na(d$kickoff_time)&d$kickoff_time>now,]
  if(id!='all') d<-d[d$competition_id==id,]
  keep<-integer()
  for(comp in unique(d$competition_id)) {
    ix<-which(d$competition_id==comp);z<-d[ix,]
    first<-tapply(c(as.numeric(z$kickoff_time),as.numeric(z$kickoff_time)),c(z$home_team_id,z$away_team_id),min)
    keep<-c(keep,ix[as.numeric(z$kickoff_time)<=max(first)])
  }
  d<-d[keep,];if(!nrow(d)) return(empty)
  data.frame(date=d$date,kickoff_utc=d$kickoff_utc,league=competitions$label[match(d$competition_id,competitions$league)],
    home=d$home,away=d$away,win=d$home_win_pct,draw=d$draw_pct,lose=d$away_win_pct)
}

crest_plot <- function(d) {
  span<-function(x){r<-range(x);w<-max(diff(r),.1);r+c(-1,1)*.15*w}
  xr<-span(d$exp_rtg);yr<-span(d$massey_rtg);sx<-.075*diff(xr);sy<-.075*diff(yr)
  imgs<-lapply(which(!is.na(d$uri)),function(i)list(source=d$uri[i],xref='x',yref='y',x=d$exp_rtg[i],y=d$massey_rtg[i],
    sizex=sx,sizey=sy,sizing='contain',xanchor='center',yanchor='middle',layer='above'))
  d$hover<-paste0('<b>',d$team,'</b><br>Underlying rating: ',sprintf('%+.2f',d$exp_rtg),
    '<br>Massey rating: ',sprintf('%+.2f',d$massey_rtg),'<br>Luck: ',sprintf('%+.2f',d$luck),'<br><br>Points now: ',d$pts_now,
    ifelse(is.na(d$exp_pts),'<br>Projection awaiting data',
      paste0('<br>Projected: ',round(d$exp_pts,1),' pts',
             ifelse(is.na(d$exp_rank),'',paste0(' (',round(d$exp_rank,1),')')))))
  lim<-range(c(xr,yr))
  plot_ly(d,x=~exp_rtg,y=~massey_rtg,type='scatter',mode='markers',marker=list(size=34,opacity=0),hoverinfo='text',text=~hover) |>
    layout(images=imgs,xaxis=list(title='Underlying rating (match statistics)',range=xr,zeroline=TRUE,zerolinecolor='#bbb',zerolinewidth=2),
      yaxis=list(title='Massey rating (wins, draws and losses)',range=yr,zeroline=TRUE,zerolinecolor='#bbb',zerolinewidth=2),
      shapes=list(list(type='line',x0=lim[1],x1=lim[2],y0=lim[1],y1=lim[2],line=list(dash='dot',color='#999',width=2))),
      hoverlabel=list(align='left'),margin=list(t=20)) |> config(displayModeBar=FALSE)
}

info_panel <- function(id) wellPanel(tags$div('Created by ',tags$a('Josh Martin',href='https://joshmartinecon.github.io/')),
  textOutput(id),tags$div(tags$a('Source Code & Data',href='https://github.com/joshmartinecon/epl-forecast')))
competition_picker <- function(id,all=FALSE) wellPanel(selectInput(id,'Competition',choices=if(all)c('All competitions'='all',competition_choices) else competition_choices,
  selected=if(all)'all' else 'epl'))

ui<-fluidPage(tags$head(tags$style(HTML('.lede {color:#555;margin-bottom:18px;} table.dataTable {width:auto !important;} table.dataTable th,table.dataTable td {white-space:nowrap;} .data-note {color:#555;margin-bottom:12px;} .dt-wrap {overflow-x:auto;}')),
  tags$script(HTML("$(document).on('shiny:connected',function(){Shiny.setInputValue('tz',Intl.DateTimeFormat().resolvedOptions().timeZone);});"))),
  titlePanel('Soccer Ratings & Forecasts'),
  tabsetPanel(type='tabs',
    tabPanel('Forecast',fluidRow(column(3,competition_picker('lg_forecast'),info_panel('info_forecast'),
      wellPanel(tags$div(tags$b('Massey'),' — strength from wins, draws and losses'),tags$br(),
        tags$div(tags$b('Underlying'),' — strength from match statistics'),tags$br(),tags$div(tags$b('Luck'),' — the gap between them'))),
      column(9,div(class='lede',p('Team strength is estimated across European matches, then each competition is simulated separately. Probabilities are the share of simulations ending in each outcome.')),
        div(class='data-note',textOutput('forecast_note')),div(class='dt-wrap',DTOutput('forecast'))))),
    tabPanel('Next matchday',fluidRow(column(3,competition_picker('lg_next',TRUE),info_panel('info_next')),
      column(9,div(class='lede',p("Win/draw/loss probabilities are stated from the home team's perspective. Dates and kickoff times are in your local time zone; use the search box to filter.")),
        div(class='data-note',textOutput('next_note')),div(class='dt-wrap',DTOutput('nextday'))))),
    tabPanel('Interactive Graph',fluidRow(column(3,competition_picker('lg_graph'),info_panel('info_graph')),
      column(9,div(class='lede',p('Realised results against what the match statistics support. Clubs above the dotted line have collected more than their performances merit; clubs below have collected less. Hover a club for detail.')),
        div(class='data-note',textOutput('graph_note')),plotlyOutput('crest',height='560px'))))))

forecast_columns <- function(id,available) {
  if(id %in% competitions$league[competitions$kind=='uefa']) {
    c('team',intersect(c('champion','final','sf','qf','r16','top8','playoff'),available),
      'pts_now','exp_pts','massey_rtg','exp_rtg','luck')
  } else if(id %in% regular_points_only) {
    c('team','pts_now','exp_pts','massey_rtg','exp_rtg','luck')
  } else {
    c('team','pts_now','exp_pts','exp_rank',intersect(c('p_title','p_top4','p_releg',if(id %in% c('eredivisie','liga-portugal')) 'p_releg_playoff'),available),
      'massey_rtg','exp_rtg','luck')
  }
}

server<-function(input,output,session) {
  # Reload only when the forecast files change (checked every 30 seconds), so tables keep
  # a visitor's sorting instead of redrawing on a timer.
  state<-reactivePoll(30000,session,
    checkFunc=function() tools::md5sum(c('data/internal/forecast_state.rds','data/europe_match_data.csv','data/latest_match_probabilities.csv','data/season_projections.csv','data/match_status_overrides.csv')),
    valueFunc=app_state)
  for(id in c('info_forecast','info_next','info_graph')) local({target<-id;output[[target]]<-renderText({s<-state();if(!s$ready)'Ratings awaiting update' else paste('Results through:',max(s$data$date[s$data$match_status=='completed']))})})
  observeEvent(input$lg_forecast,ignoreInit=TRUE,updateSelectInput(session,'lg_graph',selected=input$lg_forecast))
  observeEvent(input$lg_graph,ignoreInit=TRUE,updateSelectInput(session,'lg_forecast',selected=input$lg_graph))
  output$forecast_note<-renderText({req(input$lg_forecast);forecast_state(state(),input$lg_forecast)$message})
  output$forecast<-renderDT({
    req(input$lg_forecast);s<-state();d<-forecast_data(s,input$lg_forecast);req(!is.null(d))
    cols<-forecast_columns(input$lg_forecast,names(d))
    pc<-intersect(cols,c('p_title','champion','p_top4','p_releg','p_releg_playoff','top8','playoff','r16','qf','sf','final'))
    labels<-c(team='Team',pts_now='Pts',exp_pts='Proj. pts',exp_rank='Proj. rank',p_title='Title',p_top4='Top 4',p_releg=if(input$lg_forecast %in% c('eredivisie','belgian-pro-league','liga-portugal')) 'Bottom two (direct drop)' else 'Bottom three',p_releg_playoff='16th (relegation playoff)',
      top8='Top 8',playoff='Play-off entry',r16='Last 16',qf='Quarter-final',sf='Semi-final',final='Final',champion='Title',massey_rtg='Massey',exp_rtg='Underlying',luck='Luck')
    datatable(d[,cols],rownames=FALSE,class='compact stripe hover',width='auto',colnames=unname(labels[cols]),
      options=list(pageLength=nrow(d),paging=FALSE,lengthChange=FALSE,dom='t',autoWidth=TRUE)) |>
      formatRound(intersect(c('exp_pts','exp_rank'),cols),digits=1) |> formatRound(c('massey_rtg','exp_rtg','luck'),digits=2) |>
      formatCurrency(pc,currency='%',before=FALSE,digits=0)
  })
  output$next_note<-renderText({s<-state();if(!s$ready)return('Refresh ratings before viewing match probabilities.')
    paste('Schedule snapshot; dates may change. Matches awaiting results, unsupported suspended continuations and elapsed kickoffs are excluded. Supported continuations use remaining-time Poisson odds.',
      'Probabilities use current point ratings and recorded venue assumptions.')})
  nxt_local<-reactive({
    req(input$lg_next);d<-next_matchday_data(state(),input$lg_next)
    tz<-if(is.null(input$tz)||!nzchar(input$tz))'America/New_York' else input$tz
    if(!tz %in% OlsonNames()) tz<-'UTC'
    k<-as.POSIXct(d$kickoff_utc,format='%Y-%m-%dT%H:%M:%S',tz='UTC')
    d$date<-format(k,'%Y-%m-%d',tz=tz);d$time<-sub('^0','',format(k,'%I:%M %p',tz=tz))
    d<-d[order(k,d$league),];d[,c('date','time','league','home','away','win','draw','lose')]
  })
  output$nextday<-renderDT({
    datatable(nxt_local(),rownames=FALSE,class='compact stripe hover',width='auto',
      colnames=c('Date','Time','Competition','Home','Away','Home win','Draw','Away win'),
      options=list(pageLength=25,lengthChange=FALSE,dom='ftp',autoWidth=TRUE,ordering=FALSE)) |>
      formatStyle(c('win','draw','lose'),background=styleColorBar(c(0,100),'#e8eef7'),backgroundSize='98% 70%',backgroundRepeat='no-repeat',backgroundPosition='center') |>
      formatCurrency(c('win','draw','lose'),currency='%',before=FALSE,digits=0)
  })
  output$graph_note<-renderText({req(input$lg_graph);s<-state();if(!s$ready)'Refresh ratings to view the graph.' else
    paste('Completed results only; pending and suspended matches are excluded.',if(!forecast_state(s,input$lg_graph)$ready)'Season projection is awaiting data.' else '')})
  output$crest<-renderPlotly({req(input$lg_graph);d<-graph_data(state(),input$lg_graph);req(!is.null(d),nrow(d)>0);crest_plot(d)})
}
shinyApp(ui,server)
