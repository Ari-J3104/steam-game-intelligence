# Steam Game Intelligence: test whether PCA longevity factors improve 12-month forecasts.
# Run from project root. Does not modify existing models, data collection, or dashboard.
local({
  if (!requireNamespace('ranger', quietly=TRUE)) stop('Install ranger first: install.packages("ranger")')
  out <- 'data/expansion/longevity_factors'
  pca_path <- file.path(out,'longevity_pca_bundle.rds')
  panel_path <- 'data/expansion/master_panel.rds'
  model_path <- 'data/expansion/models/model_bundle.rds'
  stopifnot(all(file.exists(c(pca_path,panel_path,model_path))))
  b <- readRDS(pca_path); panel <- as.data.frame(readRDS(panel_path)); mb <- readRDS(model_path)
  s <- as.data.frame(b$historical_scores)
  factors <- c('factor_1','factor_2','factor_3')
  labels <- setNames(c('Player persistence','Growth momentum','Volatility and revival'),factors)
  cutoff <- as.Date('2025-01-01'); end <- as.Date('2026-10-01')
  stopifnot(as.Date(b$training_cutoff)==cutoff, max(as.Date(b$training_keys$target_month))<cutoff)
  s$appid <- as.character(s$appid); s$forecast_origin <- as.Date(s$forecast_origin); s$target_month <- as.Date(s$target_month)
  panel$appid <- as.character(panel$appid); panel$month <- as.Date(panel$month)
  stopifnot(!anyDuplicated(s[c('appid','forecast_origin')]),!anyDuplicated(panel[c('appid','month')]))
  # Rebuild the exact activity/update predictor definitions at each origin. Unlike
  # forecast_data.rds, this does not select rows based on next month's outcome.
  needed <- c('appid','month','avg_players','players_lag_1','players_lag_3','players_lag_6',
    'rolling_players_3','patch_count','major_update_count','general_update_count','version_update_count',
    'dlc_count_month','promotion_count','rolling_updates_3','news_month_covered','observed')
  stopifnot(all(needed %in% names(panel)))
  p <- panel[which(panel$observed & panel$news_month_covered & is.finite(panel$avg_players) & panel$avg_players>0),needed]
  p$forecast_origin <- p$month
  p$current_log_players <- log1p(p$avg_players)
  p$lag_log_players <- log1p(p$players_lag_1)
  p$rolling_log_players <- log1p(p$rolling_players_3)
  p$log_growth_1 <- p$current_log_players-log1p(p$players_lag_1)
  p$log_growth_3 <- p$current_log_players-log1p(p$players_lag_3)
  p$log_growth_6 <- p$current_log_players-log1p(p$players_lag_6)
  next_month_number <- as.integer(format(p$month,'%m')) %% 12 + 1L
  p$season_sin <- sin(2*pi*next_month_number/12); p$season_cos <- cos(2*pi*next_month_number/12)
  base <- mb$update_features
  stopifnot(length(base)>0,all(base %in% names(p)),all(factors %in% names(s)))
  d <- merge(s,p[,c('appid','forecast_origin',base)],by=c('appid','forecast_origin'),sort=FALSE)
  d <- d[which(is.finite(d$target_log_growth_12m) & is.finite(d$target_retention_12m) &
      is.finite(d$target_players_12m) & d$origin_players>0 & d$target_month<=end &
      complete.cases(d[,factors,drop=FALSE])),,drop=FALSE]
  stopifnot(all(abs(log1p(d$origin_players)-d$current_log_players)<1e-8))
  stopifnot(all(is.finite(as.matrix(d[,factors]))),all(d$target_month>d$forecast_origin))
  # Strict temporal separation: training outcomes end in 2024. Test forecasts start
  # in 2025, therefore their 12-month outcomes occur in 2026. Gap rows are unused.
  train <- d[d$target_month<cutoff,,drop=FALSE]
  test <- d[d$forecast_origin>=cutoff,,drop=FALSE]
  stopifnot(nrow(train)>100,nrow(test)>100,max(train$target_month)<min(test$forecast_origin))
  stopifnot(!anyDuplicated(test[c('appid','forecast_origin')]))
  split <- data.frame(training_rows=nrow(train),test_rows=nrow(test),training_games=length(unique(train$appid)),
    test_games=length(unique(test$appid)),last_training_target=max(train$target_month),
    first_test_origin=min(test$forecast_origin),last_test_origin=max(test$forecast_origin),
    first_test_target=min(test$target_month),last_test_target=max(test$target_month))
  print(split,row.names=FALSE)
  # Same train-only preprocessing for all models, and equal RF hyperparameters.
  preprocess <- function(tr,te,vars) {
    a <- as.data.frame(tr[,vars,drop=FALSE]); b <- as.data.frame(te[,vars,drop=FALSE])
    med <- setNames(numeric(length(vars)),vars)
    for (v in vars) {
      bad1 <- !is.finite(a[[v]]); bad2 <- !is.finite(b[[v]])
      med[v] <- if(all(bad1)) 0 else median(a[[v]][!bad1])
      a[[paste0(v,'_missing')]] <- as.integer(bad1); b[[paste0(v,'_missing')]] <- as.integer(bad2)
      a[[v]][bad1] <- med[v]; b[[v]][bad2] <- med[v]
    }
    active <- names(a)[vapply(a,function(v) length(unique(v))>1L,logical(1))]
    list(train=a[,active,drop=FALSE],test=b[,active,drop=FALSE],medians=med,active=active)
  }
  threads <- suppressWarnings(parallel::detectCores(logical=FALSE)); if(is.na(threads)) threads<-2L
  threads <- max(1L,min(4L,threads))
  base_prep <- preprocess(train,test,base)
  shared_mtry <- max(1L,floor(sqrt(ncol(base_prep$train))))
  sets <- list('RF Updates (direct 12m)'=base,'RF Updates + PCA factors'=c(base,factors),'RF PCA factors only'=factors)
  fits <- list(); pred <- list('Persistence'=rep(0,nrow(test)))
  for (nm in names(sets)) {
    prep <- preprocess(train,test,sets[[nm]])
    cat('\nTraining ',nm,' (',nrow(train),' rows, ',ncol(prep$train),' active features)\n',sep='')
    fit <- ranger::ranger(x=prep$train,y=train$target_log_growth_12m,num.trees=500L,
      mtry=min(shared_mtry,ncol(prep$train)),min.node.size=10L,seed=42L,num.threads=threads,
      importance='none',write.forest=TRUE)
    pred[[nm]] <- predict(fit,data=prep$test,num.threads=threads)$predictions
    fits[[nm]] <- list(model=fit,medians=prep$medians,active_columns=prep$active,features=sets[[nm]])
    if(nm=='RF Updates + PCA factors') augmented_x <- prep$test
  }
  to_players <- function(g, origin) pmax(0,expm1(log1p(origin)+g))
  metric <- function(actual,predicted,origin,id) {
    e <- abs(log1p(actual)-log1p(predicted)); r <- abs(actual-predicted)/origin
    c(log_MAE=mean(e),log_RMSE=sqrt(mean(e^2)),retention_MAE_pp=100*mean(r),
      macro_log_MAE=mean(tapply(e,id,mean)))
  }
  predictions <- do.call(rbind,lapply(names(pred),function(nm) {
    pp <- to_players(pred[[nm]],test$origin_players)
    data.frame(appid=test$appid,steam_name=test$steam_name,forecast_origin=test$forecast_origin,
      target_month=test$target_month,origin_players=test$origin_players,actual_players=test$target_players_12m,
      predicted_players=pp,actual_retention=test$target_retention_12m,predicted_retention=pp/test$origin_players,
      model=nm,absolute_log_error=abs(log1p(test$target_players_12m)-log1p(pp)))
  }))
  stopifnot(all(is.finite(predictions$predicted_players)),all(predictions$predicted_players>=0))
  summarize <- function(z) {
    ans <- do.call(rbind,lapply(base::split(z,z$model),function(x) {
      data.frame(model=x$model[1],observations=nrow(x),games=length(unique(x$appid)),
        as.list(metric(x$actual_players,x$predicted_players,x$origin_players,x$appid)))
    }))
    rownames(ans)<-NULL; ans[order(ans$log_MAE),,drop=FALSE]
  }
  performance <- summarize(predictions)
  base_mae <- performance$log_MAE[performance$model=='RF Updates (direct 12m)']
  performance$improvement_vs_direct_RF_pct <- 100*(base_mae-performance$log_MAE)/base_mae
  by_origin <- do.call(rbind,lapply(base::split(predictions,predictions$forecast_origin),function(z) {
    cbind(forecast_origin=z$forecast_origin[1],summarize(z))
  }))
  # Paired game-block bootstrap: preserves repeat observations from the same game.
  # Conditional on the observed calendar periods, not a correction for shared time shocks.
  e0 <- abs(log1p(test$target_players_12m)-log1p(to_players(pred[['RF Updates (direct 12m)']],test$origin_players)))
  e1 <- abs(log1p(test$target_players_12m)-log1p(to_players(pred[['RF Updates + PCA factors']],test$origin_players)))
  sums <- rowsum(cbind(base=e0,aug=e1,n=rep(1,length(e0))),test$appid)
  set.seed(92L)
  boot <- replicate(1000L,{
    z <- colSums(sums[sample.int(nrow(sums),nrow(sums),replace=TRUE),,drop=FALSE]);
    c(mae_gain=(z['base']-z['aug'])/z['n'],relative_gain_pct=100*(z['base']-z['aug'])/z['base'])
  })
  bootstrap <- data.frame(metric=c('Log MAE reduction','Relative MAE improvement (%)'),
    estimate=c(mean(e0-e1),100*(mean(e0)-mean(e1))/mean(e0)),
    lower_95=apply(boot,1,quantile,.025,names=FALSE),upper_95=apply(boot,1,quantile,.975,names=FALSE),row.names=NULL)
  # Held-out permutation importance: shuffle one factor among games within each origin.
  # A positive error increase means the fitted model uses that information predictively.
  aug <- fits[['RF Updates + PCA factors']]$model
  origins <- base::split(seq_len(nrow(test)),test$forecast_origin)
  set.seed(73L)
  importance <- do.call(rbind,lapply(factors,function(f) {
    stopifnot(f %in% names(augmented_x))
    inc <- replicate(5L,{
      x <- augmented_x
      for(ii in origins) x[[f]][ii] <- augmented_x[[f]][ii[sample.int(length(ii))]]
      pp <- to_players(predict(aug,data=x,num.threads=threads)$predictions,test$origin_players)
      mean(abs(log1p(test$target_players_12m)-log1p(pp)))-mean(e1)
    })
    data.frame(factor=f,label=unname(labels[f]),log_MAE_increase=mean(inc),permutation_sd=sd(inc),
      test_spearman_retention=cor(test[[f]],test$target_retention_12m,method='spearman'))
  }))
  importance <- importance[order(-importance$log_MAE_increase),]
  # Optional comparison with original recursive RF on identical game/origin pairs.
  common <- data.frame()
  backfile <- 'data/expansion/forecasts/backtest_predictions.rds'
  if(file.exists(backfile)) {
    bt <- as.data.frame(readRDS(backfile))
    if(all(c('appid','origin','month','horizon','model','actual_players','predicted_players') %in% names(bt))) {
      bt <- bt[which(bt$horizon==12 & bt$model=='Random Forest - Updates'),]
      bt$appid <- as.character(bt$appid); bt$forecast_origin <- as.Date(bt$origin)
      z <- merge(test[,c('appid','steam_name','forecast_origin','target_month','origin_players','target_players_12m','target_retention_12m')],
         bt[,c('appid','forecast_origin','month','actual_players','predicted_players')],by=c('appid','forecast_origin'))
      z <- z[which(as.Date(z$month)==z$target_month & abs(z$actual_players-z$target_players_12m)<1e-6),]
      stopifnot(!anyDuplicated(z[c('appid','forecast_origin')]))
      if(nrow(z)>0) {
        pp <- merge(predictions,z[,c('appid','forecast_origin')],by=c('appid','forecast_origin'))
        rr <- data.frame(appid=z$appid,steam_name=z$steam_name,forecast_origin=z$forecast_origin,target_month=z$target_month,
           origin_players=z$origin_players,actual_players=z$actual_players,predicted_players=z$predicted_players,
           actual_retention=z$target_retention_12m,predicted_retention=z$predicted_players/z$origin_players,
           model='Original recursive RF Updates',absolute_log_error=abs(log1p(z$actual_players)-log1p(z$predicted_players)))
        common <- summarize(rbind(pp[,names(rr)],rr))
      }
    }
  }
  save <- function(x,n) write.csv(x,file.path(out,n),row.names=FALSE,na='')
  save(split,'factor_prediction_split.csv'); save(performance,'factor_model_performance.csv')
  save(by_origin,'factor_performance_by_origin.csv'); save(bootstrap,'factor_paired_bootstrap.csv')
  save(importance,'factor_predictive_importance.csv'); save(predictions,'factor_test_predictions.csv')
  if(nrow(common)) save(common,'factor_recursive_comparison.csv')
  saveRDS(list(models=fits,performance=performance,by_origin=by_origin,bootstrap=bootstrap,importance=importance,
    predictions=predictions,common_recursive_comparison=common,split=split,labels=labels,cutoff=cutoff,
    window_months=24L,horizon=12L,base_features=base,method='Direct 12-month log growth RF; same temporal sample'),
    file.path(out,'longevity_prediction_bundle.rds'))
  png(file.path(out,'factor_model_performance.png'),width=1800,height=1000,res=160)
  par(mar=c(5,15,4,2)); q <- performance[order(performance$log_MAE,decreasing=TRUE),]
  barplot(q$log_MAE,names.arg=q$model,horiz=TRUE,las=1,col=ifelse(q$model=='RF Updates + PCA factors','#238b78','#468cb8'),
    border=NA,main='12-month longevity prediction: held-out 2026 outcomes',xlab='Log MAE (lower is better)',xlim=c(0,max(q$log_MAE)*1.10)); dev.off()
  png(file.path(out,'factor_predictive_importance.png'),width=1600,height=900,res=160)
  par(mar=c(5,12,4,2)); q <- importance[order(importance$log_MAE_increase),]
  barplot(q$log_MAE_increase,names.arg=q$label,horiz=TRUE,las=1,border=NA,col=ifelse(q$log_MAE_increase>0,'#238b78','#c77d48'),
    main='Held-out permutation importance of longevity factors',xlab='Increase in log MAE after shuffling (higher = more useful)'); abline(v=0,lty=2); dev.off()
  cat('\n========================================\nLONGEVITY PREDICTOR VALIDATION COMPLETED\n========================================\n')
  print(split,row.names=FALSE); cat('\nModel performance:\n'); print(performance,row.names=FALSE)
  cat('\nPaired game-block bootstrap (conditional on tested months):\n'); print(bootstrap,row.names=FALSE)
  cat('\nHeld-out factor importance and marginal correlation:\n'); print(importance,row.names=FALSE)
  if(nrow(common)) {cat('\nSame-origin comparison with original recursive RF:\n'); print(common,row.names=FALSE)}
  cat('\nSaved to: ',out,'\nOriginal models and dashboard were not modified.\n',sep='')
})
