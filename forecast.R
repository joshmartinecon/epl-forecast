#!/usr/bin/env Rscript
# Run from this folder in RStudio: source("forecast.R"); run_forecast()
# This script uses saved match data only. No network requests or collection.
FORECAST_SETTINGS <- list(
  simulations = 10000L,
  bootstrap = 100L,
  seed = 1L
)

# Competition catalogue
competitions <- data.frame(
  league = c("epl", "la-liga", "bundesliga", "serie-a", "ligue-1", "eredivisie", "belgian-pro-league", "danish-superliga",
             "champions-league", "europa-league", "conference-league"),
  label = c("Premier League", "La Liga", "Bundesliga", "Serie A", "Ligue 1", "Eredivisie", "Belgian Pro League", "Danish Superliga",
            "Champions League", "Europa League", "Conference League"),
  id = c("47", "87", "54", "55", "53", "57", "40", "46", "42", "73", "10216"),
  slug = c("premier-league", "laliga", "bundesliga", "serie", "ligue-1", "eredivisie", "first-division", "superliga",
           "champions-league", "europa-league", "conference-league"),
  association = c("ENG", "ESP", "GER", "ITA", "FRA", "NED", "BEL", "DEN", NA, NA, NA),
  kind = c(rep("domestic", 8), rep("uefa", 3)),
  forecast_enabled = c(rep(TRUE, 11)),
  n_teams = c(20L, 20L, 18L, 20L, 18L, 18L, 18L, 12L, rep(NA_integer_, 3)),
  n_top = c(rep(4L, 8), rep(NA_integer_, 3)),
  n_releg = c(rep(3L, 5), 2L, 2L, 2L, rep(NA_integer_, 3)),
  relegation_playoff = c(rep(FALSE, 5), TRUE, rep(FALSE, 5)),
  domestic_tiebreak = c(rep("points", 5), "goal_difference", "belgian", "goal_difference", rep(NA_character_, 3)),
  tz = c("Europe/London", "Europe/Madrid", "Europe/Berlin", "Europe/Rome",
         "Europe/Paris", "Europe/Amsterdam", "Europe/Brussels", "Europe/Copenhagen", rep("UTC", 3)),
  title = rep("Title", 11),
  stringsAsFactors = FALSE
)

greek_competition <- transform(competitions[competitions$league=="danish-superliga",],
  league="greek-super-league", label="Greek Super League", id="135", slug="super-league-1",
  association="GRE", n_teams=14L, tz="Europe/Athens")
competitions <- rbind(competitions[competitions$kind=="domestic",], greek_competition,
                      competitions[competitions$kind=="uefa",])
norwegian_competition <- transform(competitions[competitions$league=="danish-superliga",],
  league="norwegian-eliteserien", label="Norwegian Eliteserien", id="59", slug="eliteserien",
  association="NOR", n_teams=16L, tz="Europe/Oslo")
competitions <- rbind(competitions[competitions$kind=="domestic",], norwegian_competition,
                      competitions[competitions$kind=="uefa",])
portuguese_competition <- transform(competitions[competitions$league=="eredivisie",],
  league="liga-portugal", label="Liga Portugal", id="61", slug="liga-portugal",
  association="POR", tz="Europe/Lisbon")
competitions <- rbind(competitions[competitions$kind=="domestic",], portuguese_competition,
                      competitions[competitions$kind=="uefa",])
turkish_competition <- transform(competitions[competitions$league=="liga-portugal",],
  league="turkish-super-lig", label="Turkish S\u00fcper Lig", id="71", slug="super-lig",
  association="TUR", n_releg=3L, relegation_playoff=FALSE, tz="Europe/Istanbul")
competitions <- rbind(competitions[competitions$kind=="domestic",], turkish_competition,
                      competitions[competitions$kind=="uefa",])
austrian_competition <- transform(competitions[competitions$league=="danish-superliga",],
  league="austrian-bundesliga", label="Austrian Bundesliga", id="38", slug="bundesliga",
  association="AUT", tz="Europe/Vienna")
competitions <- rbind(competitions[competitions$kind=="domestic",], austrian_competition,
                      competitions[competitions$kind=="uefa",])
regular_points_only <- c("danish-superliga","greek-super-league","norwegian-eliteserien","austrian-bundesliga")
competition_season <- function(competition_id) ifelse(competition_id=="norwegian-eliteserien","2026","2026/2027")

# The federation upheld Volos's three-point deduction on 29 Oct 2026.
# https://www.epo.gr/el/arthra/apofaseis-epitropis-efeseon-98
# This changes standings, not historical scores, team ratings, or match probabilities.
domestic_points_adjustments <- function(competition_id,season) {
  if (identical(competition_id,"greek-super-league") && identical(season,"2026/2027"))
    return(c("club-00209"=-3L))
  numeric()
}

# Shared match data, identities and status helpers
read_logo_registry <- function(data_dir = "data") {
  read <- function(name) read.csv(file.path(data_dir, name), stringsAsFactors = FALSE,
                                  encoding = "UTF-8", colClasses = "character",
                                  na.strings = c("", "NA"))
  teams <- read("team_registry.csv")
  aliases <- read("team_aliases.csv")
  if (anyNA(teams$team_id) || anyDuplicated(teams$team_id) ||
      any(!aliases$team_id %in% teams$team_id)) stop("Invalid logo team registry")
  paths <- teams$logo_path[!is.na(teams$logo_path)]
  if (any(!startsWith(paths, "logos/")) || any(grepl("(^|[/\\\\])\\.\\.([/\\\\]|$)", paths)))
    stop("Logo paths must remain inside logos/")
  list(teams = teams, aliases = aliases)
}

club_logo_paths <- function(team_ids, registry = read_logo_registry(), root = ".", strict = TRUE) {
  i <- match(team_ids, registry$teams$team_id)
  if (anyNA(i)) stop("Unknown stable club ID in logo lookup")
  relative <- registry$teams$logo_path[i]
  paths <- file.path(root, relative)
  missing <- is.na(relative) | !file.exists(paths)
  if (strict && any(missing)) stop("Missing canonical logo: ", paste(team_ids[missing], collapse = ", "))
  paths[missing] <- NA_character_
  unname(paths)
}

club_logo_uris <- function(team_ids, registry = read_logo_registry(), root = ".", strict = TRUE) {
  paths <- club_logo_paths(team_ids, registry, root, strict=strict)
  vapply(paths, function(path) if(is.na(path)) NA_character_ else base64enc::dataURI(file = path, mime = "image/png"),
         character(1), USE.NAMES = FALSE)
}
# Consolidated from scripts/shared_data.R; reviewed source MD5 5b5848e7762526eec2fcb7b0e3dbbdcc
# Offline, reproducible data assembly. No model fitting or network access.

read_data_csv <- function(path) {
  read.csv(path, stringsAsFactors = FALSE, check.names = FALSE,
           encoding = "UTF-8", colClasses = "character", na.strings = c("", "NA"))
}

read_team_registry <- function(data_dir = "data") {
  teams <- read_data_csv(file.path(data_dir, "team_registry.csv"))
  aliases <- read_data_csv(file.path(data_dir, "team_aliases.csv"))
  external <- read_data_csv(file.path(data_dir, "team_source_ids.csv"))
  if (anyNA(teams$team_id) || anyDuplicated(teams$team_id)) stop("Invalid team registry IDs")
  if (any(!aliases$team_id %in% teams$team_id) || any(!external$team_id %in% teams$team_id))
    stop("Team mapping references an unknown ID")
  ak <- paste(aliases$provider, aliases$scope, aliases$source_name, sep = "|")
  ek <- paste(external$provider, external$source_team_id, sep = "|")
  if (anyNA(aliases) || anyDuplicated(ak) || anyNA(external) || anyDuplicated(ek))
    stop("Missing or duplicate team mapping keys")
  list(teams = teams, aliases = aliases, external = external)
}

store_fields <- c('match_uid','match_id','competition_id','season','stage','date',
  'home_team_id','away_team_id','home','away','neutral','finished','score_basis',
  'home_goals','away_goals','slot','leg','home_et','away_et','shootout_winner','source')

store_bind <- function(a,b) {
  columns<-union(names(a),names(b))
  for(v in setdiff(columns,names(a))) a[[v]]<-rep(NA_character_,nrow(a))
  for(v in setdiff(columns,names(b))) b[[v]]<-rep(NA_character_,nrow(b))
  rbind(a[,columns,drop=FALSE],b[,columns,drop=FALSE])
}

validate_match_store <- function(d,registry=read_team_registry()) {
  if(!all(store_fields %in% names(d)) || !nrow(d)) stop('Missing canonical match fields or empty store')
  required<-c('match_uid','match_id','competition_id','season','stage','date','home_team_id','away_team_id','neutral','finished','score_basis','leg','source')
  if(anyNA(d[,required]) || anyDuplicated(d$match_uid)) stop('Missing required values or duplicate matches')
  if(any(!grepl('^[^:]+:.+$',d$match_uid) | sub('^[^:]+:','',d$match_uid)!=d$match_id)) stop('Match UID must namespace its source match_id')
  if(any(!d$home_team_id %in% registry$teams$team_id | !d$away_team_id %in% registry$teams$team_id | d$home_team_id==d$away_team_id)) stop('Invalid team reference')
  if(anyNA(as.Date(d$date))) stop('Invalid date')
  # Season is explicit: calendar-year leagues may be imported for training too.
  if(any(!grepl('^[0-9]{4}(/[0-9]{4})?$',d$season))) stop('Invalid season label')
  if(any(!d$neutral %in% c('TRUE','FALSE') | !d$finished %in% c('TRUE','FALSE'))) stop('Invalid logical flags')
  if(any(!d$score_basis %in% 'regulation90')) stop('Explicit regulation90 score basis required')
  if(any(!d$stage %in% c('domestic-league','league-phase','P','R16','QF','SF','F'))) stop('Unknown match stage')
  for(v in c('home_goals','away_goals','home_et','away_et','slot','leg')) {
    x<-suppressWarnings(as.numeric(d[[v]]));present<-!is.na(d[[v]])
    if(any(present & (!is.finite(x)|x<0|x!=floor(x)))) stop('Invalid scores/slot/leg: ',v)
  }
  if(any(!d$leg %in% c('1','2'))) stop('Invalid leg')
  state<-match_status_values(d)
  if(any(!state %in% c('completed','scheduled','pending_result','suspended')) || any((state=='completed')!=(d$finished=='TRUE'))) stop('Match status conflicts with completion flag')
  if('continuation_method' %in% names(d)) {
    specified<-!is.na(d$continuation_method) & nzchar(d$continuation_method)
    if(any(specified & !continuation_supported(d))) stop('Invalid or unsupported continuation metadata')
  }
  played<-d$finished=='TRUE'
  if(any(played & (is.na(d$home_goals)|is.na(d$away_goals))) ||
     any(!played & (!is.na(d$home_goals)|!is.na(d$away_goals)|!is.na(d$home_et)|!is.na(d$away_et)|!is.na(d$shootout_winner))))
    stop('Completed scores required; unplayed or live results must be empty')
  league<-d$stage %in% c('domestic-league','league-phase')
  if(any(league & (d$leg!='1'|!is.na(d$home_et)|!is.na(d$away_et)|!is.na(d$shootout_winner)))) stop('League matches cannot have extra time/penalties')
  if(any(!league & is.na(d$slot))) stop('Knockout match requires bracket slot')
  if(any(xor(is.na(d$home_et),is.na(d$away_et)))) stop('Extra-time scores must be supplied together')
  if(any(!is.na(d$shootout_winner) & d$shootout_winner!=d$home_team_id & d$shootout_winner!=d$away_team_id)) stop('Invalid shootout winner')
  if(anyDuplicated(paste(d$competition_id,d$season,d$date,d$home_team_id,d$away_team_id))) stop('Duplicate event under different match IDs')
  for(side in c('home','away')) {
    keys<-paste(sub(':.*$','',d$match_uid),d$competition_id,d[[side]],sep='|')
    aliases<-registry$aliases
    known_name<-aliases$team_id[match(keys,paste(aliases$provider,aliases$scope,aliases$source_name,sep='|'))]
    if(any(!is.na(known_name) & known_name!=d[[paste0(side,'_team_id')]])) stop('Source name conflicts with stable club identity')
    col<-paste0(side,'_fotmob_id')
    if(col %in% names(d)) {
      ix<-which(!is.na(d[[col]]))
      for(i in ix) {
        known<-registry$external$team_id[match(paste('fotmob',d[[col]][i]),paste(registry$external$provider,registry$external$source_team_id))]
        if(is.na(known)||known!=d[[paste0(side,'_team_id')]][i]) stop(
          'Unverified or conflicting provider team ID: match ',d$match_uid[i],', ',side,
          ' ',d[[side]][i],', provider ID ',d[[col]][i],', expected ',d[[paste0(side,'_team_id')]][i],
          ', registry ',if(is.na(known))'unmapped' else known)
      }
    }
  }
  invisible(TRUE)
}

canonical_order <- function(d) {
  d<-d[order(d$date,d$competition_id,d$match_uid),c(store_fields,sort(setdiff(names(d),store_fields))),drop=FALSE]
  rownames(d)<-NULL;d
}

write_store_csv <- function(d,path,backup=FALSE) {
  # R's C locale escapes non-ASCII names even when fileEncoding is UTF-8.
  old_locale<-Sys.getlocale('LC_CTYPE')
  if(!isTRUE(l10n_info()[['UTF-8']])) {
    locale<-if(.Platform$OS.type=='windows') 'English_United States.utf8' else 'C.UTF-8'
    if(!nzchar(Sys.setlocale('LC_CTYPE',locale))) stop('A UTF-8 locale is required to preserve club names')
    on.exit(Sys.setlocale('LC_CTYPE',old_locale),add=TRUE)
  }
  dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
  tmp<-tempfile(pattern='store-',tmpdir=dirname(path),fileext='.csv')
  on.exit(unlink(tmp),add=TRUE)
  write.csv(d,tmp,row.names=FALSE,na='',fileEncoding='UTF-8')
  if(file.exists(path) && identical(unname(tools::md5sum(path)),unname(tools::md5sum(tmp)))) return(invisible(FALSE))
  if(backup && file.exists(path)) {
    dest<-file.path(dirname(path),'backups',paste0(basename(path),'.',unname(tools::md5sum(path)),'.bak'))
    dir.create(dirname(dest),recursive=TRUE,showWarnings=FALSE)
    if(!file.exists(dest) && !file.copy(path,dest)) stop('Cannot back up canonical store')
  }
  # All validation precedes replacement. Retained hashed backup permits recovery.
  if(!file.copy(tmp,path,overwrite=TRUE)) stop('Cannot replace ',path)
  invisible(TRUE)
}

read_canonical_matches <- function(data_dir='data') {
  d<-read_data_csv(file.path(data_dir,'europe_match_data.csv'))
  validate_match_store(d,read_team_registry(data_dir));d
}

typed_canonical <- function(d) {
  d$finished<-d$finished=='TRUE';d$neutral<-d$neutral=='TRUE'
  for(v in intersect(c('slot','leg','home_goals','away_goals','home_et','away_et','continuation_home_goals','continuation_away_goals','continuation_elapsed_seconds'),names(d))) d[[v]]<-as.numeric(d[[v]])
  d
}


match_status_values <- function(d) {
  out<-ifelse(as.character(d$finished)=='TRUE','completed','scheduled')
  if('match_status' %in% names(d)) {
    present<-!is.na(d$match_status) & nzchar(d$match_status)
    out[present]<-d$match_status[present]
  }
  out
}

read_status_overrides <- function(data_dir='data') {
  path<-file.path(data_dir,'match_status_overrides.csv')
  if(!file.exists(path)) return(data.frame())
  x<-read_data_csv(path)
  if(anyDuplicated(x$match_uid)||any(!x$match_status %in% c('pending_result','suspended'))) stop('Invalid match status overrides')
  x
}

apply_match_status_overrides <- function(data_dir='data') {
  x<-read_status_overrides(data_dir)
  if(!nrow(x)) return(invisible(NULL))
  path<-file.path(data_dir,'europe_match_data.csv');d<-read_canonical_matches(data_dir)
  d$match_status<-match_status_values(d)
  for(v in c('original_date','kickoff','resumption_kickoff_utc','behind_closed_doors','status_source','status_note',continuation_fields)) if(!v %in% names(d)) d[[v]]<-NA_character_
  for(i in seq_len(nrow(x))) {
    j<-match(x$match_uid[i],d$match_uid)
    if(is.na(j)) next
    if(x$match_status[i]=='pending_result' && d$finished[j]=='TRUE') {d$match_status[j]<-'completed';next}
    if(x$match_status[i]=='suspended') {
      archive_path<-file.path(data_dir,'match_record_archive.csv')
      archive<-if(file.exists(archive_path)) read_data_csv(archive_path) else data.frame()
      if(!nrow(archive)||!x$match_uid[i] %in% archive$match_uid) {
        original<-d[j,,drop=FALSE];original$archive_reason<-x$notes[i]
        original$archive_source<-x$source[i];original$archived_utc<-format(Sys.time(),tz='UTC',format='%Y-%m-%dT%H:%M:%SZ')
        write_store_csv(store_bind(archive,original),archive_path,backup=TRUE)
      }
      # Original cached score/statistics remain in both the archive and raw cache.
      # The canonical record is explicitly not a final result or fresh 90-minute game.
      d$finished[j]<-'FALSE';d$home_goals[j]<-d$away_goals[j]<-d$outcome[j]<-NA_character_
      d$original_date[j]<-x$original_date[i];d$date[j]<-substr(x$resumption_kickoff_utc[i],1,10)
      d$kickoff[j]<-x$resumption_kickoff_utc[i]
      d$resumption_kickoff_utc[j]<-x$resumption_kickoff_utc[i];d$behind_closed_doors[j]<-'TRUE'
      for(v in intersect(continuation_fields,names(x))) d[[v]][j]<-x[[v]][i]
    }
    d$match_status[j]<-x$match_status[i];d$status_source[j]<-x$source[i];d$status_note[j]<-x$notes[i]
  }
  validate_match_store(d,read_team_registry(data_dir))
  write_store_csv(canonical_order(d),path,backup=TRUE)
  invisible(d)
}


# A suspension remains factual. Only explicitly supplied, valid continuation
# metadata makes it forecastable; unknown methods and other suspensions block.
continuation_fields <- c('continuation_method','continuation_home_goals','continuation_away_goals',
                         'continuation_elapsed_seconds','continuation_source','continuation_notes')
continuation_supported <- function(d) {
  ok<-rep(FALSE,nrow(d))
  required<-c('finished','stage',setdiff(continuation_fields,'continuation_notes'))
  if(!all(required %in% names(d))) return(ok)
  h<-suppressWarnings(as.numeric(d$continuation_home_goals))
  a<-suppressWarnings(as.numeric(d$continuation_away_goals))
  t<-suppressWarnings(as.numeric(d$continuation_elapsed_seconds))
  ok<-match_status_values(d)=='suspended' & as.character(d$finished)=='FALSE' &
    d$stage=='domestic-league' & d$continuation_method=='poisson_remaining_v1' &
    is.finite(h) & h>=0 & h==floor(h) & is.finite(a) & a>=0 & a==floor(a) &
    is.finite(t) & t>=0 & t<=5400 & t==floor(t) &
    !is.na(d$continuation_source) & nzchar(d$continuation_source)
  ok[is.na(ok)]<-FALSE
  ok
}

continuation_summary <- function(d) {
  ix<-which(continuation_supported(d))
  if(!length(ix)) return('')
  descriptions<-vapply(ix,function(i) {
    seconds<-as.numeric(d$continuation_elapsed_seconds[i])
    paste0(d$home[i],' vs ',d$away[i],': ',d$continuation_home_goals[i],'-',
      d$continuation_away_goals[i],' at ',sprintf('%02d:%02d',as.integer(seconds%/%60),as.integer(seconds%%60)),
      '; remaining-time Poisson goals, fixed rates and normal home advantage; no separate closed-door or stoppage-time adjustment.')
  },character(1))
  paste('APPROXIMATE continuation:',paste(descriptions,collapse=' '))
}
# Pooled xGOT model and season simulation
match_components <- function(d, teams = sort(unique(c(d$home_team_id, d$away_team_id)))) {
  component <- setNames(seq_along(teams), teams)
  for (i in seq_len(nrow(d))) {
    a <- component[d$home_team_id[i]]; b <- component[d$away_team_id[i]]
    component[component == b] <- a
  }
  component
}

require_connected <- function(model, teams) {
  if (any(!teams %in% names(model$rating))) stop("Unrated clubs: ", paste(setdiff(teams, names(model$rating)), collapse = ", "))
  if (length(unique(model$component[teams])) != 1L)
    stop("Cross-league strengths unidentified: supplied matches do not connect these clubs. Bridging matches are required.")
  invisible(TRUE)
}

validate_training <- function(d) {
  required <- c("match_uid", "competition_id", "season", "date", "home_team_id", "away_team_id", "home_goals", "away_goals", "neutral", "score_basis")
  if (!all(required %in% names(d)) || !nrow(d) || anyNA(d[, required])) stop("Missing training fields")
  if (anyDuplicated(d$match_uid) || any(d$home_team_id == d$away_team_id)) stop("Duplicate match or self fixture")
  if (anyDuplicated(paste(d$competition_id,d$season,d$date,d$home_team_id,d$away_team_id)))
    stop("Potential duplicate event under different provider IDs; reconcile before fitting")
  if (any(d$score_basis != "regulation90")) stop("Training requires explicit regulation90 scores, excluding extra time and penalties")
  if (anyNA(as.Date(d$date)) || !is.logical(d$neutral)) stop("Invalid training dates or neutral flags")
  for (v in c("home_goals", "away_goals"))
    if (!is.numeric(d[[v]]) || any(!is.finite(d[[v]]) | d[[v]] < 0 | d[[v]] != floor(d[[v]]))) stop("Invalid regulation scores")
  invisible(d)
}

prepare_pooled_matches <- function(x) {
    z <- as.numeric(x$home_xgot) - as.numeric(x$away_xgot)
    if (length(z)!=nrow(x) || mean(!is.finite(z))>.25 ||
        !isTRUE(sd(z[is.finite(z)])>0)) stop("Insufficient usable net xGOT")
    z[!is.finite(z)] <- median(z[is.finite(z)])
    list(m=x, z=z)
}

# Positive case weights retain weak bridges without selecting connected resamples.
weighted_pooled_core <- function(p, weights=rep(1,nrow(p$m))) {
    m <- p$m; xgot <- p$z
    if(length(weights)!=nrow(m) || any(!is.finite(weights) | weights<=0)) stop("Invalid positive case weights")
    weights <- weights/mean(weights)
    y <- sign(m$home_goals-m$away_goals)
    # The replay regressed W/D/L on an index equal to net xGOT times a
    # nonzero scalar. That rescaling cannot change its fitted values.
    index_fit <- lm(y~xgot,weights=weights)
    expected <- fitted(index_fit)
    teams <- sort(unique(c(m$home_team_id,m$away_team_id)))
    X <- matrix(0,nrow(m),length(teams),dimnames=list(NULL,teams))
    X[cbind(seq_len(nrow(m)),match(m$home_team_id,teams))] <- 1
    X[cbind(seq_len(nrow(m)),match(m$away_team_id,teams))] <- -1
    X <- cbind(hfa=as.numeric(!m$neutral),X)
    # A tiny penalty only prevents a zero neutral-only home column being singular.
    P <- diag(c(1e-8,rep(3,length(teams))))
    solve_rating <- function(y) setNames(as.numeric(solve(crossprod(X,weights*X)+P,crossprod(X,weights*y)))[-1],teams)
    list(rating=solve_rating(expected),actual=solve_rating(y),component=match_components(m,teams),
         beta=coef(index_fit)["xgot"],used=m$match_uid)
}

bootstrap_pooled_ratings <- function(model,d,B=100L,seed=1L) {
  if(length(B)!=1L || !is.finite(B) || B!=as.integer(B) || B<0L || B==1L) stop("Use 0 or >=2 draws")
  p <- prepare_pooled_matches(d)
  if(!identical(as.character(p$m$match_uid),as.character(model$used))) stop("Bootstrap training snapshot differs from fitted model")
  set.seed(seed)
  boot <- matrix(NA_real_,B,length(model$rating),dimnames=list(NULL,names(model$rating)))
  diagnostics <- data.frame(draw=seq_len(B),min_weight=numeric(B),effective_matches=numeric(B))
  for(i in seq_len(B)) {
    w <- rexp(nrow(p$m)); w <- w/mean(w)
    # No connectivity screening, rejection, weight floor or replacement draws.
    b <- weighted_pooled_core(p,w)
    boot[i,] <- b$rating[colnames(boot)]
    if(any(!is.finite(boot[i,]))) stop("Non-finite weighted draw ",i)
    diagnostics$min_weight[i] <- min(w)
    diagnostics$effective_matches[i] <- sum(w)^2/sum(w^2)
  }
  model$bootstrap <- boot
  model$bootstrap_attempts <- B
  model$bootstrap_diagnostics <- diagnostics
  model$bootstrap_method <- "Bayesian bootstrap: normalized exponential case weights; fixed preprocessing and outcome/goal calibration"
  model
}

fit_pooled_model <- function(d, B = 100L, seed = 1L, folds = 5L) {
  validate_training(d)
  if (nrow(d) < 30L || (B != 0L && B < 2L) || folds < 3L) stop("Need at least 30 training matches, 0 or >=2 bootstrap draws and 3 folds")
  target <- function(x) factor(sign(x$home_goals-x$away_goals), levels = c(-1,0,1), ordered = TRUE)
  # Recompute the training median independently inside each calibration fold.
  fit_core <- function(x) {
    if (any(table(target(x))<3)) stop("Too few examples of a W/D/L class")
    weighted_pooled_core(prepare_pooled_matches(x))
  }
  set.seed(seed)
  full <- fit_core(d)
  groups <- integer(nrow(d))
  for (level in levels(target(d))) {
    ix <- which(target(d)==level); groups[ix] <- sample(rep(seq_len(folds),length.out=length(ix)))
  }
  gap <- rep(NA_real_,nrow(d))
  for (k in seq_len(folds)) {
    f <- fit_core(d[groups!=k,]); ix <- which(groups==k)
    h <- d$home_team_id[ix]; a <- d$away_team_id[ix]
    valid <- !is.na(f$component[h]) & !is.na(f$component[a]) & f$component[h]==f$component[a]
    gap[ix[valid]] <- f$rating[h[valid]]-f$rating[a[valid]]
  }
  train <- data.frame(outcome=target(d),gap=gap,neutral=d$neutral)
  # Fit regulation home matches; neutral forecasts are symmetrized below.
  train <- train[is.finite(train$gap) & !train$neutral,]
  if (nrow(train)<20L || any(table(train$outcome)<3L)) stop("Too little connected out-of-fold calibration data")
  calibration <- MASS::polr(outcome~gap,data=train,Hess=TRUE)
  if (!is.finite(coef(calibration)[1]) || coef(calibration)[1]<=0) stop("W/D/L calibration has no positive rating signal")
  g <- data.frame(goals=c(d$home_goals,d$away_goals),gap=c(gap,-gap),
                  home=c(as.numeric(!d$neutral),rep(0,nrow(d))))
  goal_model <- glm(goals~gap+home,data=g[is.finite(g$gap),],family=poisson())
  if (any(!is.finite(coef(goal_model))) || coef(goal_model)['gap']<0) stop("Invalid goal-rate calibration")
  model <- c(full,list(calibration=calibration,goal_model=goal_model,
    calibration_rows=nrow(train),training_rows=nrow(d),seed=seed,
    method="pooled net xGOT only (home minus away); ridge Massey; cross-fitted ordered logit"))
  bootstrap_pooled_ratings(model,d,B,seed+1L)
}

match_probabilities <- function(model, home, away, neutral=FALSE, rating=model$rating) {
  # Restored RDS models need their registered S3 prediction methods loaded too.
  if(!'MASS' %in% loadedNamespaces()) loadNamespace('MASS')
  require_connected(model,c(home,away))
  gap <- unname(rating[home]-rating[away])
  if (!is.finite(gap)) stop("Missing sampled rating")
  p <- as.numeric(predict(model$calibration,data.frame(gap=gap),type="probs"))
  if (neutral) p <- (p+rev(as.numeric(predict(model$calibration,data.frame(gap=-gap),type="probs"))))/2
  setNames(p,c("lose","draw","win"))
}

shootout_probabilities <- function(p) {
  if (!all(c("win","draw","lose") %in% names(p)) || any(!is.finite(p)) || any(p<0) || abs(sum(p)-1)>1e-7)
    stop("Invalid pre-match W/D/L probabilities")
  q <- p[c("win","lose")]
  # Explicit all-draw edge case: no relative win information, use equal odds.
  if (sum(q)==0) q[] <- .5 else q <- q/sum(q)
  setNames(as.numeric(q),c("home","away"))
}

goal_rates <- function(model,home,away,neutral=FALSE,rating=model$rating) {
  require_connected(model,c(home,away))
  gap <- unname(rating[home]-rating[away])
  rates <- as.numeric(predict(model$goal_model,data.frame(gap=c(gap,-gap),home=c(as.numeric(!neutral),0)),type="response"))
  if (any(!is.finite(rates) | rates<=0 | rates>20)) stop("Goal-rate extrapolation outside supported range")
  rates
}

# Draw W/D/L first, then a conditional Poisson score. This preserves the existing
# ordered-logit outcome probabilities rather than replacing them with Poisson W/D/L.
score_distribution <- function(p,rates) {
  max_goal <- max(12L,as.integer(qpois(1-1e-12,max(rates))))
  grid <- expand.grid(home=0:max_goal,away=0:max_goal)
  mass <- dpois(grid$home,rates[1])*dpois(grid$away,rates[2])
  result <- sign(grid$home-grid$away)+2L
  for (k in 1:3) mass[result==k] <- mass[result==k]/sum(mass[result==k])*p[k]
  cbind(grid,probability=mass/sum(mass))
}

draw_score <- function(model,home,away,neutral=FALSE,rating=model$rating) {
  key<-paste(home,away,neutral,paste(sprintf("%.17g",rating[c(home,away)]),collapse=":"),sep="|")
  cache<-model$score_cache
  if(is.environment(cache) && exists(key,envir=cache,inherits=FALSE)) grid<-get(key,envir=cache) else {
    p <- match_probabilities(model,home,away,neutral,rating)
    grid <- score_distribution(p,goal_rates(model,home,away,neutral,rating))
    if(is.environment(cache)) assign(key,grid,envir=cache)
  }
  as.numeric(grid[sample.int(nrow(grid),1,prob=grid$probability),1:2])
}

# ==============================================================================
# 8. Continuation score kernel and domestic/UEFA tournament simulations
# ==============================================================================

# Consolidated from scripts/continuation_forecast.R; reviewed source MD5 6492c8aaa8f7c1589f1b36779b58a1b5
# Approximation for reviewed domestic suspended matches only. Full-match goal
# rates are scaled by regulation time remaining; recorded goals are never reset.
# This uses Poisson continuation W/D/L, not the full-game ordered-logit W/D/L.
continuation_score_distribution <- function(model,row,rating=model$rating) {
  if(nrow(row)!=1L || !continuation_supported(row)) stop('Unsupported suspended continuation')
  elapsed<-as.numeric(row$continuation_elapsed_seconds)
  observed<-as.numeric(row[,c('continuation_home_goals','continuation_away_goals')])
  neutral<-as.logical(row$neutral)
  key<-paste('continuation-v1',row$home_team_id,row$away_team_id,neutral,elapsed,
    paste(observed,collapse=':'),paste(sprintf('%.17g',rating[c(row$home_team_id,row$away_team_id)]),collapse=':'),sep='|')
  cache<-model$score_cache
  if(is.environment(cache) && exists(key,envir=cache,inherits=FALSE)) return(get(key,envir=cache))
  rates<-goal_rates(model,row$home_team_id,row$away_team_id,neutral,rating)*(5400-elapsed)/5400
  limit<-max(12L,as.integer(qpois(1-1e-12,max(rates))))
  grid<-expand.grid(home=0:limit,away=0:limit)
  grid$probability<-dpois(grid$home,rates[1])*dpois(grid$away,rates[2])
  grid$probability<-grid$probability/sum(grid$probability)
  grid$home<-grid$home+observed[1];grid$away<-grid$away+observed[2]
  if(is.environment(cache)) assign(key,grid,envir=cache)
  grid
}

fixture_probabilities <- function(model,row,rating=model$rating) {
  if(nrow(row)!=1L) stop('One fixture required')
  state<-match_status_values(row)
  if(state=='pending_result') stop('Match is awaiting a result')
  if(state=='suspended') {
    grid<-continuation_score_distribution(model,row,rating)
    return(c(lose=sum(grid$probability[grid$home<grid$away]),
             draw=sum(grid$probability[grid$home==grid$away]),
             win=sum(grid$probability[grid$home>grid$away])))
  }
  match_probabilities(model,row$home_team_id,row$away_team_id,as.logical(row$neutral),rating)
}
# Consolidated from scripts/tournament_forecast.R; reviewed source MD5 89904bfb3a99ac4a730629fbf5c82b9d

uefa_rules <- function(competition,season="2026/2027") {
  if (season!="2026/2027" || !competition %in% c("champions-league","europa-league","conference-league"))
    stop("Rules are verified only for the three 2026/2027 UEFA competitions")
  list(matches=if(competition=="conference-league") 6L else 8L,
       # Adjacent R16 slots meet in QF, adjacent QFs in SF; sides meet only in final.
       seed_band=c(1L,7L,3L,5L,1L,7L,3L,5L),playoff_band=c(15L,9L,13L,11L,15L,9L,13L,11L))
}

validate_fixtures <- function(f,ids) {
  required <- c("match_uid","competition_id","season","stage","slot","leg","date","home_team_id","away_team_id",
                "neutral","finished","home_goals","away_goals","home_et","away_et","shootout_winner")
  if (!all(required %in% names(f))) stop("Missing offline fixture columns")
  if(any(match_status_values(f)=="pending_result" | (match_status_values(f)=="suspended" & !continuation_supported(f)))) stop("Pending results or unsupported suspended continuations cannot be simulated as unplayed full matches")
  always <- setdiff(required,c("home_goals","away_goals","home_et","away_et","shootout_winner","slot"))
  if (anyNA(f[,always]) || anyDuplicated(f$match_uid)) stop("Missing fixture identity or duplicate fixture")
  if (!is.logical(f$neutral) || !is.logical(f$finished) || anyNA(as.Date(f$date))) stop("Invalid fixture date/flags")
  if (any(!f$home_team_id %in% ids | !f$away_team_id %in% ids | f$home_team_id==f$away_team_id)) stop("Unknown or self fixture")
  for(v in c("home_goals","away_goals","home_et","away_et")) {
    z <- f[[v]]
    if (!is.numeric(z) || any(!is.na(z) & (!is.finite(z) | z<0 | z!=floor(z)))) stop("Invalid score field: ",v)
  }
  if (any(f$finished & (is.na(f$home_goals)|is.na(f$away_goals))) ||
      any(!f$finished & (!is.na(f$home_goals)|!is.na(f$away_goals)|!is.na(f$home_et)|!is.na(f$away_et)|!is.na(f$shootout_winner))))
    stop("Scores must represent completed matches only; live matches are unsupported")
  if (any(xor(is.na(f$home_et),is.na(f$away_et)))) stop("Extra-time scores must be supplied together")
  if (any(!is.na(f$shootout_winner) & !f$shootout_winner %in% ids)) stop("Invalid shootout winner")
  invisible(f)
}

league_standings <- function(f,teams,discipline=NULL,coefficient=NULL,uefa=TRUE,tiebreak_mode="strict",domestic_tiebreak="points",points_adjustment=numeric()) {
  ids <- teams
  stats <- matrix(0,length(ids),6,dimnames=list(ids,c("pts","gd","gf","ag","wins","aw")))
  opponents <- setNames(vector("list",length(ids)),ids)
  belgian <- !uefa && domestic_tiebreak=="belgian"
  if(belgian) away_gd <- setNames(numeric(length(ids)),ids)
  for(i in seq_len(nrow(f))) {
    h<-f$home_team_id[i]; a<-f$away_team_id[i]; hg<-f$home_goals[i]; ag<-f$away_goals[i]
    stats[h,] <- stats[h,]+c(if(hg>ag)3 else if(hg==ag)1 else 0,hg-ag,hg,0,as.numeric(hg>ag),0)
    stats[a,] <- stats[a,]+c(if(ag>hg)3 else if(ag==hg)1 else 0,ag-hg,ag,ag,as.numeric(ag>hg),as.numeric(ag>hg))
    if(belgian) away_gd[a] <- away_gd[a]+ag-hg
    opponents[[h]]<-c(opponents[[h]],a); opponents[[a]]<-c(opponents[[a]],h)
  }
  if (length(points_adjustment)) {
    adj_ids <- names(points_adjustment)
    if (uefa || is.null(adj_ids) || anyDuplicated(adj_ids) || !all(adj_ids %in% ids) ||
        !all(is.finite(points_adjustment))) stop("Invalid domestic points adjustment")
    stats[adj_ids,"pts"] <- stats[adj_ids,"pts"] + points_adjustment
  }
  if (!uefa) {
    # Use league-specific first tie-breakers when configured; otherwise preserve legacy ordering.
    ord<-if (belgian)
      order(-stats[,"pts"],-stats[,"wins"],-stats[,"gd"],-stats[,"gf"],
            -stats[,"aw"],-away_gd,-stats[,"ag"],runif(length(ids))) else if (domestic_tiebreak=="goal_difference")
      order(-stats[,"pts"],-stats[,"gd"],-stats[,"gf"],runif(length(ids))) else
      order(-stats[,"pts"],runif(length(ids)))
  } else {
    if(tiebreak_mode=="strict" && (is.null(discipline)||is.null(coefficient)||anyNA(discipline[ids])||anyNA(coefficient[ids]))) stop("UEFA requires disciplinary points and club coefficients")
    opp<-t(vapply(opponents,function(x) colSums(stats[x,c("pts","gd","gf"),drop=FALSE]),numeric(3)))
    key<-cbind(-stats,-opp)
    if(tiebreak_mode=="strict") key<-cbind(key,discipline[ids],-coefficient[ids])
    fallback<-anyDuplicated(as.data.frame(key))>0L
    if(tiebreak_mode=="approximate") key<-cbind(key,runif(length(ids)))
    if(anyDuplicated(as.data.frame(key))) stop("League ranking unresolved after all supplied UEFA tie-breakers; official ranking needed")
    ord<-do.call(order,as.data.frame(key))
  }
  out<-data.frame(team_id=ids[ord],stats[ord,,drop=FALSE],rank=seq_along(ids),row.names=NULL)
  attr(out,"tie_fallback")<-uefa && tiebreak_mode=="approximate" && fallback
  out
}

fill_scores <- function(f,model,rating) {
  continuation<-continuation_supported(f)
  if(any(match_status_values(f)=="pending_result" | (match_status_values(f)=="suspended" & !continuation))) stop("Match is awaiting a result or unsupported continuation")
  for(i in which(!f$finished)) {
    if(continuation[i]) {
      grid<-continuation_score_distribution(model,f[i,,drop=FALSE],rating)
      s<-as.numeric(grid[sample.int(nrow(grid),1,prob=grid$probability),1:2])
    } else s<-draw_score(model,f$home_team_id[i],f$away_team_id[i],f$neutral[i],rating)
    f$home_goals[i]<-s[1]; f$away_goals[i]<-s[2]
  }
  f
}

# The first team is nominal home in leg 1, and away in leg 2.
simulate_tie <- function(model,a,b,stage,slot,fixtures,rating,final=FALSE) {
  nlegs<-if(final)1L else 2L; total<-setNames(c(0,0),c(a,b)); last<-NULL
  rows<-fixtures[fixtures$stage==stage & fixtures$slot==slot & !is.na(fixtures$slot),,drop=FALSE]
  if(nrow(rows) && !setequal(c(rows$home_team_id,rows$away_team_id),c(a,b))) stop("Official pairing conflicts with bracket path")
  if(anyDuplicated(rows$leg) || any(!rows$leg %in% seq_len(nlegs))) stop("Invalid tie legs")
  if(any(rows$leg==2L & rows$finished) && !any(rows$leg==1L & rows$finished)) stop("Completed return leg requires completed first leg")
  if(nrow(rows) && rows$home_team_id[which.min(rows$leg)] != if(min(rows$leg)==1L)a else b) {
    tmp<-a;a<-b;b<-tmp # Official home order overrides the default draw order.
  }
  for(leg in seq_len(nlegs)) {
    h<-if(leg==1L)a else b; aw<-if(leg==1L)b else a
    row<-rows[rows$leg==leg,,drop=FALSE]
    neutral<-final
    if(nrow(row)) {
      if(row$home_team_id!=h || row$away_team_id!=aw) stop("Legs must reverse home/away clubs")
      neutral<-row$neutral
      if(final && !neutral) stop("UEFA final must be neutral")
    }
    observed<-nrow(row)==1L && row$finished
    s<-if(observed)c(row$home_goals,row$away_goals) else draw_score(model,h,aw,neutral,rating)
    total[c(h,aw)]<-total[c(h,aw)]+s
    if(leg<nlegs && nrow(row) && (!is.na(row$home_et)||!is.na(row$shootout_winner))) stop("Extra time/shootout cannot occur in first leg")
    last<-list(row=row,observed=observed,h=h,a=aw,neutral=neutral)
  }
  row<-last$row
  if(total[a]!=total[b]) {
    if(nrow(row) && (!is.na(row$home_et)||!is.na(row$shootout_winner))) stop("Extra time recorded for an untied aggregate")
    return(names(which.max(total)))
  }
  if(last$observed) {
    if(is.na(row$home_et)||is.na(row$away_et)) stop("Completed tied tie needs actual extra-time scores")
    et<-c(row$home_et,row$away_et)
  } else {
    # 30-minute independent Poisson increments; rates and ratings remain fixed.
    et<-rpois(2,goal_rates(model,last$h,last$a,last$neutral,rating)/3)
  }
  total[c(last$h,last$a)]<-total[c(last$h,last$a)]+et
  if(total[a]!=total[b]) {
    if(nrow(row) && !is.na(row$shootout_winner)) stop("Shootout recorded without tied aggregate after extra time")
    return(names(which.max(total)))
  }
  if(last$observed) {
    if(is.na(row$shootout_winner)||!row$shootout_winner %in% c(a,b)) stop("Completed tied tie needs actual shootout winner")
    return(row$shootout_winner)
  }
  # Josh's rule: normalize pre-match regulation win probabilities, omit draw.
  q<-shootout_probabilities(match_probabilities(model,last$h,last$a,last$neutral,rating))
  sample(c(last$h,last$a),1,prob=q)
}

# Each rank pair is split across opposite bracket halves. Supplied official slots
# constrain the draw; no repeat-opponent or same-association prohibition is added.
draw_pair_into_slots <- function(ids,slots,official,stage) {
  ans<-setNames(rep(NA_character_,length(slots)),as.character(slots))
  for(j in seq_along(slots)) {
    f<-official[official$stage==stage & official$slot==slots[j] & !is.na(official$slot),,drop=FALSE]
    hit<-intersect(ids,c(f$home_team_id,f$away_team_id))
    if(length(hit)>1L) stop("Official draw violates seeded rank band")
    if(length(hit)) ans[j]<-hit
  }
  if(anyDuplicated(ans[!is.na(ans)])) stop("Club assigned to multiple bracket slots")
  remaining<-setdiff(ids,ans)
  if(length(remaining)) ans[is.na(ans)]<-sample(remaining,length(remaining))
  ans
}

validate_uefa <- function(f,participants,competition,season,tiebreak_mode="strict") {
  rules<-uefa_rules(competition,season); ids<-participants$team_id
  if(length(ids)!=36L || anyDuplicated(ids)) stop("Expected 36 distinct participants")
  if(!tiebreak_mode %in% c("strict","approximate")) stop("Unknown tie-break mode")
  if(tiebreak_mode=="strict" && (any(!c("discipline","coefficient") %in% names(participants)) ||
     anyNA(participants[,c("discipline","coefficient")]) ||
     any(!is.finite(participants$discipline)|participants$discipline<0|participants$discipline!=floor(participants$discipline)) ||
     any(!is.finite(participants$coefficient)|participants$coefficient<0))) stop("Invalid discipline/coefficient inputs")
  validate_fixtures(f,ids)
  if(any(f$competition_id!=competition|f$season!=season)) stop("Mixed competition/season forecast")
  if(any(!f$stage %in% c("league-phase","P","R16","QF","SF","F"))) stop("Unsupported stage")
  lp<-f[f$stage=="league-phase",]
  if(nrow(lp)!=36L*rules$matches/2L || any(table(factor(lp$home_team_id,levels=ids))!=rules$matches/2L) ||
     any(table(factor(lp$away_team_id,levels=ids))!=rules$matches/2L)) stop("Incomplete or unbalanced official league-phase fixture schedule")
  pairs<-vapply(seq_len(nrow(lp)),function(i)paste(sort(c(lp$home_team_id[i],lp$away_team_id[i])),collapse="|"),character(1))
  if(anyDuplicated(pairs)||any(lp$leg!=1L)||any(!is.na(lp$home_et)|!is.na(lp$shootout_winner))) stop("Invalid league-phase fixtures")
  ko<-f[f$stage!="league-phase",]
  if(nrow(ko)) {
    if(!all(lp$finished)) stop("Official knockout fixtures require completed league phase")
    limits<-c(P=8,R16=8,QF=4,SF=2,F=1)
    if(anyNA(ko$slot)||any(ko$slot<1|ko$slot!=floor(ko$slot)|ko$slot>limits[ko$stage]) ||
       anyDuplicated(paste(ko$stage,ko$slot,ko$leg))) stop("Invalid official bracket slot")
    # A downstream fixed pairing must not condition unknown earlier outcomes by accident.
    stages<-names(limits)
    for(k in seq_along(stages)[-1]) if(any(ko$stage==stages[k])) {
      prev<-ko[ko$stage==stages[k-1],]
      if(nrow(prev)!=limits[stages[k-1]]*2L || !all(prev$finished))
        stop("Supply completed preceding stage before fixed downstream club pairings")
    }
  }
  invisible(rules)
}

simulate_uefa_once <- function(model,fixtures,participants,competition,season="2026/2027",rating=model$rating,tiebreak_mode="strict") {
  rules<-uefa_rules(competition,season); ids<-participants$team_id
  lp<-fill_scores(fixtures[fixtures$stage=="league-phase",],model,rating)
  standings<-league_standings(lp,ids,if(tiebreak_mode=="strict")setNames(participants$discipline,ids) else NULL,
    if(tiebreak_mode=="strict")setNames(participants$coefficient,ids) else NULL,tiebreak_mode=tiebreak_mode)
  ranked<-standings$team_id
  top<-low<-seed<-rep(NA_character_,8)
  for(band in c(1,3,5,7)) {
    slots<-which(rules$seed_band==band)
    top[slots]<-draw_pair_into_slots(ranked[c(band,band+1)],slots,fixtures,"R16")
  }
  for(band in c(9,11,13,15)) {
    slots<-which(rules$playoff_band==band)
    seed[slots]<-draw_pair_into_slots(ranked[c(band,band+1)],slots,fixtures,"P")
    other<-33L-band # 9->24/23, 11->22/21, etc.
    low[slots]<-draw_pair_into_slots(ranked[c(other-1,other)],slots,fixtures,"P")
  }
  playoff<-vapply(1:8,function(i)simulate_tie(model,low[i],seed[i],"P",i,fixtures,rating),character(1))
  qf<-vapply(1:8,function(i)simulate_tie(model,playoff[i],top[i],"R16",i,fixtures,rating),character(1))
  # The top seeded path retains home priority even when that team is eliminated.
  sf<-vapply(1:4,function(i)simulate_tie(model,qf[2*i],qf[2*i-1],"QF",i,fixtures,rating),character(1))
  finalists<-vapply(1:2,function(i)simulate_tie(model,sf[2*i],sf[2*i-1],"SF",i,fixtures,rating),character(1))
  champion<-simulate_tie(model,finalists[1],finalists[2],"F",1,fixtures,rating,TRUE)
  list(tie_fallback=attr(standings,"tie_fallback"),standings=standings,playoff=ranked[9:24],r16=c(top,playoff),qf=qf,sf=sf,final=finalists,champion=champion,
       draw=list(top=top,seed=seed,low=low,playoff_winners=playoff))
}

# Simulations need fixture/result fields, not hundreds of match-stat columns.
simulation_fixtures <- function(f) f[,c("match_uid","competition_id","season","stage","slot","leg","date",
  "home_team_id","away_team_id","neutral","finished","home_goals","away_goals","home_et","away_et","shootout_winner",intersect(c("match_status",continuation_fields),names(f))),drop=FALSE]

forecast_uefa <- function(model,fixtures,participants,competition,season="2026/2027",B=10000L,seed=1L,tiebreak_mode="strict") {
  if(is.null(model$bootstrap)||nrow(model$bootstrap)<2L) stop('Bootstrap uncertainty unavailable')
  validate_uefa(fixtures,participants,competition,season,tiebreak_mode)
  fixtures<-simulation_fixtures(fixtures)
  require_connected(model,participants$team_id)
  if(B<1L||B!=as.integer(B)) stop("Invalid simulation count")
  ids<-participants$team_id
  counts<-matrix(0,length(ids),7,dimnames=list(ids,c("top8","playoff","r16","qf","sf","final","champion")))
  pts<-rank<-setNames(rep(0,length(ids)),ids)
  set.seed(seed)
  fallback_count<-0L
  model$score_cache<-new.env(hash=TRUE,parent=emptyenv())
  for(b in seq_len(B)) {
    if(b %% max(1L,as.integer(B/4L))==0L) message("Simulation ",b,"/",B)
    r<-model$bootstrap[sample.int(nrow(model$bootstrap),1),] # one draw, fixed throughout tournament
    sim<-simulate_uefa_once(model,fixtures,participants,competition,season,r,tiebreak_mode)
    fallback_count<-fallback_count+as.integer(sim$tie_fallback)
    pts[sim$standings$team_id]<-pts[sim$standings$team_id]+sim$standings$pts
    rank[sim$standings$team_id]<-rank[sim$standings$team_id]+sim$standings$rank
    counts[sim$standings$team_id[1:8],"top8"]<-counts[sim$standings$team_id[1:8],"top8"]+1
    for(v in setdiff(colnames(counts),"top8")) counts[sim[[v]],v]<-counts[sim[[v]],v]+1
  }
  out<-data.frame(team_id=ids,exp_pts=unname(pts/B),exp_rank=unname(rank/B),100*counts/B,row.names=NULL)
  attr(out,"tie_fallback_simulations")<-fallback_count
  out
}

forecast_domestic <- function(model,fixtures,teams,B=10000L,seed=1L,n_top=4L,n_releg=3L,
                              relegation_playoff=FALSE,domestic_tiebreak="points") {
  if(is.null(model$bootstrap)||nrow(model$bootstrap)<2L) stop('Bootstrap uncertainty unavailable')
  validate_fixtures(fixtures,teams); require_connected(model,teams)
  fixtures<-simulation_fixtures(fixtures)
  if(B<1L||B!=as.integer(B)) stop("Invalid simulation count")
  if(length(unique(fixtures$competition_id))!=1L || length(unique(fixtures$season))!=1L || any(fixtures$stage!="domestic-league")) stop("One domestic competition and season required")
  if(any(fixtures$leg!=1L | !is.na(fixtures$home_et) | !is.na(fixtures$shootout_winner))) stop("Domestic league fixtures cannot have extra time or penalties")
  # Full double round robin only; missing matches must not look like complete forecasts.
  if(nrow(fixtures)!=length(teams)*(length(teams)-1L) || anyDuplicated(paste(fixtures$home_team_id,fixtures$away_team_id))) stop("Incomplete domestic fixture schedule")
  adjustment<-domestic_points_adjustments(unique(fixtures$competition_id),unique(fixtures$season))
  metrics<-c("exp_pts","exp_rank","p_title","p_top4","p_releg",if(relegation_playoff) "p_releg_playoff")
  sums<-matrix(0,length(teams),length(metrics),dimnames=list(teams,metrics))
  set.seed(seed)
  fallback_count<-0L
  model$score_cache<-new.env(hash=TRUE,parent=emptyenv())
  for(b in seq_len(B)) {
    if(b %% max(1L,as.integer(B/4L))==0L) message("Simulation ",b,"/",B)
    r<-model$bootstrap[sample.int(nrow(model$bootstrap),1),]
    st<-league_standings(fill_scores(fixtures,model,r),teams,uefa=FALSE,domestic_tiebreak=domestic_tiebreak,points_adjustment=adjustment)
    totals<-cbind(st$pts,st$rank,100*(st$rank==1),100*(st$rank<=n_top),100*(st$rank>length(teams)-n_releg))
    if(relegation_playoff) totals<-cbind(totals,100*(st$rank==length(teams)-n_releg))
    sums[st$team_id,]<-sums[st$team_id,]+totals
  }
  now<-league_standings(fixtures[fixtures$finished,],teams,uefa=FALSE,domestic_tiebreak=domestic_tiebreak,points_adjustment=adjustment)
  data.frame(team_id=teams,pts_now=now$pts[match(teams,now$team_id)],sums/B,row.names=NULL)
}

read_offline_csv <- function(path) read.csv(path,stringsAsFactors=FALSE,encoding="UTF-8",na.strings=c("","NA"),check.names=FALSE)

offline_training <- function(data_dir="data") {
  d <- typed_canonical(read_canonical_matches(data_dir))
  d <- d[d$finished, , drop=FALSE]
  validate_training(d)
  d
}

write_offline_csv <- function(x,path) write_store_csv(x,path)

run_offline_forecasts <- function(input_dir="data/offline",output_dir="data/offline_forecasts",
                                  B=10000L,B_boot=100L,seed=1L,check_only=FALSE,data_dir="data") {
  dir.create(output_dir,recursive=TRUE,showWarnings=FALSE)
  training<-offline_training(data_dir)
  all_matches<-typed_canonical(read_canonical_matches(data_dir))
  components<-match_components(training)
  registry<-read_offline_csv(file.path(data_dir,"team_registry.csv"))
  audit<-data.frame(team_id=registry$team_id,component=unname(components[registry$team_id]))
  write_offline_csv(audit,file.path(output_dir,"connectivity.csv"))
  status<-data.frame(competition_id=competitions$league,status="blocked",detail="",simulations=0L,
                     fixture_source_md5=unname(tools::md5sum(file.path(data_dir,"europe_match_data.csv"))),
                     updated_utc=format(Sys.time(),tz="UTC",format="%Y-%m-%dT%H:%M:%SZ"))
  # Invalidate previous outputs before work, so a failed/interrupted run cannot expose stale forecasts.
  status$detail<-"Offline run not completed"
  write_offline_csv(status,file.path(output_dir,"status.csv"))
  model<-NULL
  model_state<-data.frame(status="not_fitted",detail="Check-only run",matches=nrow(training),bootstrap_draws=0L,
    source_md5=unname(tools::md5sum(file.path(data_dir,"europe_match_data.csv"))),
    status_overrides_md5=if(file.exists(file.path(data_dir,"match_status_overrides.csv"))) unname(tools::md5sum(file.path(data_dir,"match_status_overrides.csv"))) else NA_character_)
  write_offline_csv(model_state,file.path(output_dir,"model_status.csv"))
  if(!check_only) {
    model<-tryCatch(fit_pooled_model(training,B=B_boot,seed=seed),error=function(e)e)
    if(inherits(model,"error")) {
      model_state$status<-"blocked";model_state$detail<-conditionMessage(model)
      model<-NULL
    } else {
      model_state$status<-"complete";model_state$detail<-model$method;model_state$bootstrap_draws<-nrow(model$bootstrap)
      model_state$detail<-paste(model_state$detail,model$bootstrap_method)
      rating_ids<-names(model$rating)
      ratings<-data.frame(team_id=rating_ids,team=registry$team[match(rating_ids,registry$team_id)],
        component=unname(model$component[rating_ids]),massey_rtg=unname(model$actual[rating_ids]),
        exp_rtg=unname(model$rating[rating_ids]),luck=unname(model$actual[rating_ids]-model$rating[rating_ids]))
      used<-training[training$match_uid %in% model$used,]
      counts<-table(c(used$home_team_id,used$away_team_id));ratings$matches<-as.integer(counts[ratings$team_id])
      write_offline_csv(ratings,file.path(output_dir,"pooled_ratings.csv"))
      write_offline_csv(data.frame(variable=names(model$beta),coefficient=unname(model$beta)),file.path(output_dir,"pooled_selected_vars.csv"))
      audit$component<-unname(model$component[audit$team_id])
      write_offline_csv(audit,file.path(output_dir,"connectivity.csv"))
      saveRDS(model,file.path(output_dir,"pooled_model.rds"))
      model_state$model_md5<-unname(tools::md5sum(file.path(output_dir,"pooled_model.rds")))
      write_offline_csv(model$bootstrap_diagnostics,file.path(output_dir,"bootstrap_diagnostics.csv"))
    }
    write_offline_csv(model_state,file.path(output_dir,"model_status.csv"))
  }
  status$model_md5<-if(!is.null(model)) unname(tools::md5sum(file.path(output_dir,"pooled_model.rds"))) else NA_character_
  for(i in seq_len(nrow(competitions))) {
    comp<-competitions[i,]; id<-comp$league
    result<-tryCatch({
      tiebreak_mode<-"strict"
      f<-all_matches[all_matches$competition_id==id & all_matches$season==competition_season(id),,drop=FALSE]
      if(!nrow(f)) stop("Awaiting supplied fixtures in canonical match store")
      if(comp$kind=="uefa") {
        participants<-read_offline_csv(file.path(data_dir,"uefa_participants.csv"))
        participants<-participants[participants$competition_id==id,]
        meta<-file.path(input_dir,paste0(id,"_tiebreakers.csv"))
        if(!file.exists(meta)) {
          tiebreak_mode<-"approximate"
        } else {
          t<-read_offline_csv(meta)
          if(anyDuplicated(t$team_id)||!setequal(t$team_id,participants$team_id)) stop("Tie-break metadata must cover exactly the participants")
          participants$discipline<-t$discipline[match(participants$team_id,t$team_id)]
          participants$coefficient<-t$coefficient[match(participants$team_id,t$team_id)]
        }
        validate_uefa(f,participants,id,"2026/2027",tiebreak_mode)
        ids<-participants$team_id
      } else {
        ids<-sort(unique(c(f$home_team_id,f$away_team_id)))
        validate_fixtures(f,registry$team_id)
        if(length(ids)!=comp$n_teams || nrow(f)!=comp$n_teams*(comp$n_teams-1L) ||
           any(f$stage!="domestic-league") || anyDuplicated(paste(f$home_team_id,f$away_team_id))) stop("Incomplete domestic fixture schedule")
      }
      require_connected(list(rating=setNames(rep(0,length(components)),names(components)),component=components),ids)
      # Every finished fixture must have matching regulation results in the training snapshot.
      if(any(f$match_uid[!f$finished] %in% training$match_uid)) stop("Unplayed fixture already present in completed training data")
      played<-f[f$finished,]; pos<-match(played$match_uid,training$match_uid)
      if(anyNA(pos) || any(training$competition_id[pos]!=played$competition_id | training$season[pos]!=played$season |
          training$neutral[pos]!=played$neutral | training$home_team_id[pos]!=played$home_team_id | training$away_team_id[pos]!=played$away_team_id |
          training$home_goals[pos]!=played$home_goals | training$away_goals[pos]!=played$away_goals)) stop("Finished fixture results missing or conflicting in training snapshot")
      if(check_only) list(status="ready",detail="Input checks passed; model not fitted") else {
        if(is.null(model)) stop("Pooled model unavailable: ",model_state$detail)
        if(nrow(model$bootstrap)<2L) stop('Bootstrap uncertainty is unavailable; cannot publish simulations')
        message("Forecasting ",id," with ",B," simulations")
        out<-if(comp$kind=="uefa") forecast_uefa(model,f,participants,id,B=B,seed=seed,tiebreak_mode=tiebreak_mode) else
          forecast_domestic(model,f,ids,B=B,seed=seed,n_top=comp$n_top,n_releg=comp$n_releg,
            relegation_playoff=comp$relegation_playoff,domestic_tiebreak=comp$domestic_tiebreak)
        fallback_count<-attr(out,"tie_fallback_simulations")
        if(id %in% regular_points_only) out <- out[,c("team_id","pts_now","exp_pts")]
        out$team<-registry$team[match(out$team_id,registry$team_id)]
        out$massey_rtg<-unname(model$actual[out$team_id]); out$exp_rtg<-unname(model$rating[out$team_id])
        out$luck<-out$massey_rtg-out$exp_rtg
        write_offline_csv(out,file.path(output_dir,paste0(id,"_forecast.csv")))
        future<-f[!f$finished,]
        next_matches<-data.frame(match_uid=future$match_uid,date=future$date,home_team_id=future$home_team_id,away_team_id=future$away_team_id)
        probs<-t(vapply(seq_len(nrow(future)),function(j)fixture_probabilities(model,future[j,,drop=FALSE]),numeric(3)))
        colnames(probs)<-c("lose","draw","win")
        next_matches<-cbind(next_matches,100*probs)
        write_offline_csv(next_matches,file.path(output_dir,paste0(id,"_matches.csv")))
        list(status="complete",detail=paste("Pooled model;",B,"simulations; fixed ratings;",
          if(comp$kind=="uefa" && tiebreak_mode=="approximate") paste("APPROXIMATE UEFA late tie-breaks: discipline/coefficients omitted; random resolution after score/opponent criteria; used in",fallback_count,"simulations.") else "See documented tie-break assumptions.",
          "Snapshot forecasts, not live results; listed home venues assumed non-neutral.",continuation_summary(f)))
      }
    },error=function(e)list(status="blocked",detail=conditionMessage(e)))
    status$status[i]<-result$status; status$detail[i]<-result$detail
    status$updated_utc[i]<-format(Sys.time(),tz="UTC",format="%Y-%m-%dT%H:%M:%SZ")
    if(result$status=="complete") status$simulations[i]<-B
    write_offline_csv(status,file.path(output_dir,"status.csv"))
  }
  invisible(status)
}

# Reference metadata is separate from the single match table.
stage_forecast_inputs <- function(data_dir, stage) {
  reference <- readRDS(file.path(data_dir,"internal","reference.rds"))
  required <- c("team_registry.csv","team_aliases.csv","team_source_ids.csv","uefa_participants.csv")
  if (!identical(reference$version,1L) || !all(required %in% names(reference$files)))
    stop("Missing or invalid saved team/competition metadata")
  for (n in intersect(names(reference$files),c(required,"match_record_archive.csv")))
    writeBin(reference$files[[n]],file.path(stage,n))
  for (n in c("europe_match_data.csv","match_status_overrides.csv"))
    if (!file.copy(file.path(data_dir,n),file.path(stage,n))) stop("Cannot stage ",n)
  tb <- file.path(data_dir,"internal","uefa_tiebreakers.csv")
  if (file.exists(tb)) {
    d <- read_data_csv(tb)
    fields <- c("competition_id","team_id","discipline","coefficient")
    if (!all(fields %in% names(d)) || anyNA(d$competition_id) ||
        any(!d$competition_id %in% competitions$league[competitions$kind=="uefa"]))
      stop("Invalid UEFA tie-break table")
    for (id in unique(d$competition_id))
      write_store_csv(d[d$competition_id==id,fields[-1L]],
                      file.path(stage,"offline",paste0(id,"_tiebreakers.csv")))
  }
}

with_data_lock <- function(data_dir, work) {
  if (!requireNamespace("filelock",quietly=TRUE)) stop("Install the filelock R package.")
  lock <- filelock::lock(file.path(data_dir,"internal",".refresh.lock"),timeout=0)
  if (is.null(lock)) stop("The match data or forecast is already being updated.")
  on.exit(filelock::unlock(lock),add=TRUE)
  work()
}

compact_stage_exports <- function(stage, out) {
  raw <- file.path(stage,"offline_forecasts")
  status <- read_offline_csv(file.path(raw,"status.csv"))
  ms <- read_offline_csv(file.path(raw,"model_status.csv"))
  if (nrow(ms)!=1L || ms$status!="complete" || anyDuplicated(status$competition_id) ||
      !setequal(status$competition_id,competitions$league) || any(status$status!="complete"))
    stop("Not all forecasts completed: ",paste(status$competition_id[status$status!="complete"],
         status$detail[status$status!="complete"],collapse="; "))
  matches <- read_canonical_matches(stage)
  if (anyDuplicated(matches$match_uid)) stop("Duplicate canonical fixtures")
  run_utc <- max(status$updated_utc)
  named <- read_logo_registry(stage)$teams
  source_file <- function(id,suffix) read_offline_csv(file.path(raw,paste0(id,suffix,".csv")))
  fixture_parts <- projection_parts <- list()
  for (id in competitions$league) {
    p <- source_file(id,"_matches")
    f <- matches[match(p$match_uid,matches$match_uid),,drop=FALSE]
    if (anyNA(f$match_uid) || anyDuplicated(p$match_uid) || any(f$competition_id!=id) ||
        any(f$home_team_id!=p$home_team_id | f$away_team_id!=p$away_team_id))
      stop("Forecast fixture identity mismatch: ",id)
    pr <- as.matrix(p[,c("win","draw","lose")])
    if (any(!is.finite(pr)) || any(pr<0 | pr>100) || any(abs(rowSums(pr)-100)>1e-8))
      stop("Invalid probabilities: ",id)
    status_values <- match_status_values(f)
    eligible <- status_values=="scheduled" | continuation_supported(f)
    p <- p[eligible,,drop=FALSE];f <- f[eligible,,drop=FALSE]
    kickoff <- as.POSIXct(f$kickoff,format="%Y-%m-%dT%H:%M:%S",tz="UTC")
    fixture_parts[[id]] <- data.frame(match_uid=f$match_uid,competition_id=f$competition_id,
      season=f$season,date=f$date,kickoff_utc=f$kickoff,
      kickoff_eastern=format(kickoff,"%Y-%m-%d %H:%M %Z",tz="America/New_York"),
      home_team_id=f$home_team_id,away_team_id=f$away_team_id,
      home=named$team[match(f$home_team_id,named$team_id)],
      away=named$team[match(f$away_team_id,named$team_id)],match_status=status_values[eligible],
      home_win_pct=p$win,draw_pct=p$draw,away_win_pct=p$lose,generated_utc=rep(run_utc,nrow(f)))
    z <- source_file(id,"_forecast")
    if (anyDuplicated(z$team_id)) stop("Duplicate team projection: ",id)
    projection_parts[[id]] <- cbind(competition_id=id,season=competition_season(id),generated_utc=run_utc,z)
  }
  f <- do.call(rbind,fixture_parts)
  if (anyNA(f$home) || anyNA(f$away) || anyDuplicated(f$match_uid)) stop("Invalid consolidated match export")
  f <- f[order(is.na(f$kickoff_utc),f$kickoff_utc,f$competition_id,f$match_uid),]
  z <- do.call(store_bind,unname(projection_parts[1:2]))
  for (p in projection_parts[-(1:2)]) z <- store_bind(z,p)
  v <- read_offline_csv(file.path(raw,"pooled_selected_vars.csv"))
  v <- cbind(model_scope="pooled_europe",generated_utc=run_utc,v)
  write_store_csv(f,file.path(out,"latest_match_probabilities.csv"))
  write_store_csv(z,file.path(out,"season_projections.csv"))
  write_store_csv(v,file.path(out,"model_variables.csv"))
  canonical <- "europe_match_data.csv"
  if (!file.copy(file.path(stage,canonical),file.path(out,canonical))) stop("Cannot copy canonical match data")
  dir.create(file.path(out,"internal"))
  path <- c(canonical,"latest_match_probabilities.csv","season_projections.csv","model_variables.csv")
  hash <- setNames(as.character(tools::md5sum(file.path(out,path))),path)
  state <- list(version=1L, generated_utc=run_utc, hashes=hash,
    override_hash=unname(tools::md5sum(file.path(stage,"match_status_overrides.csv"))),
    status=status, model_status=ms, logo_registry=read_logo_registry(stage),
    ratings=read_offline_csv(file.path(raw,"pooled_ratings.csv")),
    model=readRDS(file.path(raw,"pooled_model.rds")),
    bootstrap_diagnostics=read_offline_csv(file.path(raw,"bootstrap_diagnostics.csv")))
  saveRDS(state,file.path(out,"internal","forecast_state.rds"))
  invisible(state)
}


compact_publish <- function(out, data_dir, paths = c("europe_match_data.csv","latest_match_probabilities.csv","season_projections.csv",
    "model_variables.csv","internal/forecast_state.rds")) {
  prior <- tempfile("forecast-rollback-")
  if (!dir.create(prior)) stop("Cannot create temporary rollback workspace")
  on.exit(unlink(prior,recursive=TRUE),add=TRUE)
  existing <- file.exists(file.path(data_dir,paths))
  for (n in paths[existing]) {
    backup <- file.path(prior,n)
    dir.create(dirname(backup),recursive=TRUE,showWarnings=FALSE)
    if (!file.copy(file.path(data_dir,n),backup)) stop("Cannot stage rollback for ",n)
  }
  replaced <- character()
  replace <- function(from,dest) {
    dir.create(dirname(dest),recursive=TRUE,showWarnings=FALSE)
    tmp <- tempfile(".forecast-",tmpdir=dirname(dest))
    on.exit(unlink(tmp),add=TRUE)
    if (!file.copy(from,tmp)) return(FALSE)
    if (file.rename(tmp,dest)) return(TRUE)
    if (.Platform$OS.type!="windows") return(FALSE)
    file.copy(tmp,dest,overwrite=TRUE)
  }
  rollback <- function(e) {
    ok <- vapply(rev(replaced),function(n) {
      dest <- file.path(data_dir,n)
      if (file.exists(file.path(prior,n))) replace(file.path(prior,n),dest)
      else !file.exists(dest) || unlink(dest)==0L
    },logical(1))
    if (!all(ok)) stop(conditionMessage(e),"; unable to roll back: ",paste(names(ok)[!ok],collapse=", "))
    stop(conditionMessage(e),"; previous output restored")
  }
  tryCatch(for (n in paths) {
    replaced <- c(replaced,n)
    if (!replace(file.path(out,n),file.path(data_dir,n))) stop("Cannot publish ",n)
  }, error=rollback, interrupt=rollback)
  invisible(TRUE)
}


run_forecast <- function(settings=FORECAST_SETTINGS,data_dir="data") {
  valid_int <- function(x,min) is.numeric(x) && length(x)==1L && is.finite(x) &&
    x>=min && x<=.Machine$integer.max && x==floor(x)
  if (!is.list(settings) || !identical(sort(names(settings)),sort(names(FORECAST_SETTINGS))) ||
      !valid_int(settings$simulations,1L) || !valid_int(settings$bootstrap,2L) ||
      !valid_int(settings$seed,1L))
    stop("Check FORECAST_SETTINGS at the top of forecast.R.")
  if (!requireNamespace("MASS",quietly=TRUE)) stop("Install the MASS R package.")
  with_data_lock(data_dir, function() {
    work <- tempfile("football-forecast-")
    if (!dir.create(work)) stop("Cannot stage forecast")
    on.exit(unlink(work,recursive=TRUE),add=TRUE)
    stage <- file.path(work,"data")
    out <- file.path(work,"publish")
    stopifnot(dir.create(stage),dir.create(out))
    match_file <- file.path(data_dir,"europe_match_data.csv")
    initial_hash <- unname(tools::md5sum(match_file))
    stage_forecast_inputs(data_dir,stage)
    apply_match_status_overrides(stage)
    run_offline_forecasts(input_dir=file.path(stage,"offline"),
      output_dir=file.path(stage,"offline_forecasts"),data_dir=stage,
      B=settings$simulations,B_boot=settings$bootstrap,seed=settings$seed)
    state <- compact_stage_exports(stage,out)
    if (!identical(initial_hash,unname(tools::md5sum(match_file))) ||
        !identical(state$override_hash,unname(tools::md5sum(file.path(data_dir,"match_status_overrides.csv")))))
      stop("Match data or overrides changed during the run; rerun with the new inputs.")
    paths <- c("latest_match_probabilities.csv","season_projections.csv","model_variables.csv",
               "internal/forecast_state.rds")
    # Overrides can update canonical statuses. Avoid rewriting unchanged input.
    if (!identical(initial_hash,unname(state$hashes["europe_match_data.csv"])))
      paths <- c("europe_match_data.csv",paths)
    compact_publish(out,data_dir,paths)
    message("Forecast refreshed: ",file.path(data_dir,"latest_match_probabilities.csv"),
            " and ",file.path(data_dir,"season_projections.csv"))
    invisible(state)
  })
}

if (sys.nframe()==0L) run_forecast()
