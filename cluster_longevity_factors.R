# Steam Game Intelligence: optional longevity factor research.
# Run from project root. No external data or changes to existing model/dashboard files.
local({
  out <- 'data/expansion/longevity_factors'
  src <- file.path(out, 'longevity_statistics_bundle.rds')
  if (!file.exists(src)) stop('Missing ', src, '. Run build_longevity_statistics.R first.')
  b <- readRDS(src)
  snap <- as.data.frame(b$snapshots)
  latest <- as.data.frame(b$latest)
  cutoff <- as.Date('2025-01-01')
  excluded <- c('half_life_months','mean_revival_magnitude','revival_durability')
  features <- setdiff(b$feature_names, excluded)
  required <- c('appid','steam_name','forecast_origin','target_month','target_retention_12m',features)
  stopifnot(length(features)==12L, all(required %in% names(snap)),
            all(c('appid','steam_name','forecast_origin',features) %in% names(latest)))
  snap$forecast_origin <- as.Date(snap$forecast_origin)
  snap$target_month <- as.Date(snap$target_month)
  latest$forecast_origin <- as.Date(latest$forecast_origin)
  stopifnot(!anyDuplicated(snap[c('appid','forecast_origin')]), !anyDuplicated(latest$appid))
  complete_features <- function(d, fs) {
    x <- as.matrix(d[,fs,drop=FALSE]); rowSums(!is.finite(x))==0L
  }
  # Use a single latest labeled training-period row per game for exploratory fitting,
  # so games with more complete historical windows do not dominate the PCA.
  training <- snap[!is.na(snap$target_month) & snap$target_month < cutoff &
      is.finite(snap$target_retention_12m) & complete_features(snap,features),,drop=FALSE]
  training <- training[order(training$appid,training$forecast_origin,decreasing=TRUE),,drop=FALSE]
  training <- training[!duplicated(training$appid),,drop=FALSE]
  stopifnot(nrow(training)>30L, all(training$forecast_origin < training$target_month),
            all(training$target_month < cutoff))
  # All fitted parameters below come solely from the training-period rows.
  fit_factors <- function(d, fs, k=3L) {
    d <- d[complete_features(d,fs),,drop=FALSE]
    stopifnot(nrow(d)>30L, k>=2L,k<length(fs))
    x <- as.matrix(d[,fs,drop=FALSE])
    lo <- apply(x,2,quantile,probs=.01,names=FALSE)
    hi <- apply(x,2,quantile,probs=.99,names=FALSE)
    clipped <- x
    for (j in seq_along(fs)) clipped[,j] <- pmin(hi[j],pmax(lo[j],x[,j]))
    # Spearman clustering measures monotonic association, including inverse association.
    rho <- cor(x,method='spearman')
    stopifnot(all(is.finite(rho)),all(apply(clipped,2,sd)>0))
    dm <- 1-abs(rho); dm[dm<0] <- 0; diag(dm) <- 0
    tree <- hclust(as.dist(dm),method='average')
    membership <- cutree(tree,k=k)
    # Average silhouette width; singleton clusters score zero.
    silhouette_width <- function(z) {
      s <- vapply(seq_along(z),function(i) {
        own <- which(z==z[i] & seq_along(z)!=i)
        if (!length(own)) return(0)
        a <- mean(dm[i,own]); other <- setdiff(unique(z),z[i])
        bb <- min(vapply(other,function(g) mean(dm[i,z==g]),numeric(1)))
        if (max(a,bb)==0) 0 else (bb-a)/max(a,bb)
      },numeric(1)); mean(s)
    }
    diagnostics <- do.call(rbind,lapply(2:min(6,length(fs)-1L),function(n) {
      z <- cutree(tree,k=n)
      data.frame(clusters=n,mean_silhouette=silhouette_width(z),smallest_cluster=min(table(z)))
    }))
    pcs <- lapply(sort(unique(membership)),function(g) {
      vars <- names(membership)[membership==g]
      p <- prcomp(clipped[,vars,drop=FALSE],center=TRUE,scale.=TRUE)
      # Fix arbitrary PC1 sign: the largest absolute loading is positive.
      w <- p$rotation[,1]; anchor <- names(w)[which.max(abs(w))]
      sign_pc <- if (w[anchor]<0) -1 else 1
      list(variables=vars,center=p$center,scale=p$scale,weights=w*sign_pc,
           anchor=anchor,explained_variance=p$sdev[1]^2/sum(p$sdev^2))
    })
    names(pcs) <- paste0('factor_',seq_along(pcs))
    list(features=fs,lower=lo,upper=hi,correlation=rho,tree=tree,membership=membership,
         diagnostics=diagnostics,pcs=pcs,k=k)
  }
  score_factors <- function(d,fit) {
    x <- as.matrix(d[,fit$features,drop=FALSE]); result <- matrix(NA_real_,nrow(x),length(fit$pcs),
       dimnames=list(NULL,names(fit$pcs)))
    for (j in seq_along(fit$features)) {
      v <- x[,j]; v[!is.finite(v)] <- NA_real_
      x[,j] <- pmin(fit$upper[j],pmax(fit$lower[j],v))
    }
    for (j in seq_along(fit$pcs)) {
      p <- fit$pcs[[j]]; z <- x[,p$variables,drop=FALSE]
      z <- sweep(sweep(z,2,p$center,'-'),2,p$scale,'/')
      result[,j] <- as.numeric(z %*% p$weights)
    }
    as.data.frame(result)
  }
  fit <- fit_factors(training,features,k=3L)
  category <- setNames(b$feature_coverage$category,b$feature_coverage$feature)
  loadings <- do.call(rbind,lapply(names(fit$pcs),function(n) {
    p <- fit$pcs[[n]]
    data.frame(factor=n,feature=p$variables,original_category=unname(category[p$variables]),
               loading=as.numeric(p$weights),absolute_loading=abs(as.numeric(p$weights)))
  }))
  rownames(loadings) <- NULL
  loadings <- loadings[order(loadings$factor,-loadings$absolute_loading),]
  factor_summary <- do.call(rbind,lapply(names(fit$pcs),function(n) {
    p <- fit$pcs[[n]]
    data.frame(factor=n,variables=length(p$variables),variance_explained_pct=100*p$explained_variance,
               anchor=p$anchor,members=paste(p$variables,collapse=', '))
  }))
  historical_scores <- cbind(snap,score_factors(snap,fit))
  latest_scores <- cbind(latest,score_factors(latest,fit))
  train_scores <- score_factors(training,fit)
  stopifnot(all(is.finite(as.matrix(train_scores))),
    all(abs(colMeans(train_scores))<1e-7),
    all(vapply(fit$pcs,function(p) abs(sum(p$weights^2)-1)<1e-7,logical(1))))
  # Scoring is a fixed transform: appending an unseen row must not change existing scores.
  stopifnot(isTRUE(all.equal(score_factors(training[1,,drop=FALSE],fit),
                             train_scores[1,,drop=FALSE],check.attributes=FALSE)))
  summary <- data.frame(training_games=nrow(training),last_training_origin=max(training$forecast_origin),
     last_training_target=max(training$target_month),features_used=length(features),factors=length(fit$pcs),
     latest_games=nrow(latest_scores),historical_rows=nrow(historical_scores),
     complete_latest_scores=sum(complete.cases(latest_scores[,names(fit$pcs),drop=FALSE])))
  write.csv(data.frame(feature=rownames(fit$correlation),fit$correlation,check.names=FALSE),file.path(out,'feature_correlations.csv'),row.names=FALSE)
  write.csv(fit$diagnostics,file.path(out,'cluster_count_diagnostics.csv'),row.names=FALSE)
  write.csv(loadings,file.path(out,'factor_loadings.csv'),row.names=FALSE)
  write.csv(factor_summary,file.path(out,'factor_summary.csv'),row.names=FALSE)
  write.csv(latest_scores,file.path(out,'game_factor_scores.csv'),row.names=FALSE,na='')
  write.csv(historical_scores,file.path(out,'historical_factor_scores.csv'),row.names=FALSE,na='')
  write.csv(summary,file.path(out,'factor_analysis_summary.csv'),row.names=FALSE)
  saveRDS(list(fit=fit,latest_scores=latest_scores,historical_scores=historical_scores,
      loadings=loadings,factor_summary=factor_summary,summary=summary,training_cutoff=cutoff,
      training_keys=training[,c('appid','forecast_origin','target_month')],excluded=excluded),
      file.path(out,'longevity_pca_bundle.rds'))
  # Export presentation figures with base R; no extra packages required.
  labels <- function(x) gsub('_',' ',x,fixed=TRUE)
  png(file.path(out,'longevity_correlation_heatmap.png'),width=1800,height=1500,res=160)
  par(mar=c(12,12,4,2)); ord <- fit$tree$order; r <- fit$correlation[ord,ord]
  n <- nrow(r); pal <- colorRampPalette(c('#b54b40','#ffffff','#2279b4'))(101)
  image(seq_len(n),seq_len(n),t(r[n:1,,drop=FALSE]),col=pal,zlim=c(-1,1),axes=FALSE,
      xlab='',ylab='',main='Longevity statistics: training-period Spearman correlations')
  axis(1,at=seq_len(n),labels=labels(colnames(r)),las=2,cex.axis=.75)
  axis(2,at=seq_len(n),labels=rev(labels(rownames(r))),las=2,cex.axis=.75)
  for(i in seq_len(n)) for(j in seq_len(n)) text(j,n+1-i,sprintf('%.2f',r[i,j]),cex=.65,
       col=if(abs(r[i,j])>.7) 'white' else '#152434')
  box(); dev.off()
  png(file.path(out,'longevity_variable_clusters.png'),width=1800,height=1250,res=160)
  par(mar=c(11,5,4,2)); tree_plot <- fit$tree; tree_plot$labels <- labels(tree_plot$labels)
  plot(tree_plot,main='Hierarchical clustering of longevity statistics',xlab='',sub='',
       ylab='Distance (1 - absolute Spearman correlation)',cex=.8)
  rect.hclust(tree_plot,k=fit$k,border=c('#247ba0','#cc8733','#29926c')); dev.off()
  png(file.path(out,'longevity_pca_loadings.png'),width=1800,height=1300,res=160)
  par(mfrow=c(1,3),mar=c(5,11,4,1))
  for (nm in names(fit$pcs)) {
    z <- fit$pcs[[nm]]; w <- sort(z$weights)
    barplot(w,horiz=TRUE,names.arg=labels(names(w)),las=1,xlim=c(-1,1),
      col=ifelse(w>=0,'#247ba0','#cc8733'),border=NA,cex.names=.75,
      main=paste0(nm,'\n',round(100*z$explained_variance,1),'% variance'),xlab='PC1 loading')
    abline(v=0,lty=2)
  }; dev.off()
  cat('\n========================================\nLONGEVITY CLUSTERING AND PCA COMPLETED\n========================================\n')
  print(summary,row.names=FALSE)
  cat('\nCluster count diagnostics (three selected a priori):\n'); print(fit$diagnostics,row.names=FALSE)
  cat('\nFactor summary:\n'); print(factor_summary,row.names=FALSE)
  cat('\nPC1 loadings:\n'); print(loadings,row.names=FALSE)
  cat('\nSaved to: ',out,'\nExisting models and dashboard were not modified.\n',sep='')
})
