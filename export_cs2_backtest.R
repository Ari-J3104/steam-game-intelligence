# Export a genuine saved historical backtest for a presentation.
# Run from the steam_final_project root; no network or retraining needed.
library(tidyverse)

path <- 'data/expansion/forecasts/backtest_predictions.rds'
stopifnot(file.exists(path))
all_predictions <- readRDS(path)
stopifnot(all(c('appid','origin','month','model','actual_players',
                'predicted_players','origin_players') %in% names(all_predictions)))

# Fixed origin chosen to cover all ten observed months of 2026.
origin_date <- as.Date('2025-10-01')
model_name <- 'Random Forest - Updates'
cs2 <- all_predictions |>
  filter(as.character(appid) == '730', as.Date(origin) == origin_date,
         model == model_name) |>
  transmute(month = as.Date(month), actual_players, predicted_players, origin_players) |>
  arrange(month)
stopifnot(nrow(cs2) > 0, !anyDuplicated(cs2$month))
base <- cs2$origin_players[1]
stopifnot(is.finite(base), base > 0, all(cs2$origin_players == base))
cs2 <- cs2 |> mutate(actual_retention = actual_players/base,
                     predicted_retention = predicted_players/base,
                     absolute_retention_error = abs(actual_retention-predicted_retention))
calendar <- seq(as.Date('2026-01-01'), as.Date('2026-10-01'), by='month')
stopifnot(all(calendar %in% cs2$month))
plot_data <- bind_rows(tibble(month=origin_date, actual_retention=1,predicted_retention=1),
                       select(cs2,month,actual_retention,predicted_retention)) |>
  pivot_longer(c(actual_retention,predicted_retention),names_to='Series',values_to='Retention') |>
  mutate(Series=recode(Series,actual_retention='Actual',predicted_retention='Predicted'))

p <- ggplot(plot_data,aes(month,Retention,color=Series,linetype=Series,group=Series))+
  geom_hline(yintercept=1,linetype=3,color='#64748b')+
  geom_line(linewidth=1.1)+geom_point(size=2.6)+
  scale_color_manual(values=c(Actual='#1769aa',Predicted='#c66a12'))+
  scale_linetype_manual(values=c(Actual='solid',Predicted='dashed'))+
  scale_x_date(date_breaks='2 months',date_labels='%b %Y')+
  scale_y_continuous(labels=scales::percent)+
  labs(title='Counter-Strike 2: Predicted vs. Actual Retention',
       subtitle='Random Forest – Updates | Forecast origin: October 2025 | Through October 2026',
       x=NULL,y='Concurrent activity relative to October 2025',color=NULL,linetype=NULL,
       caption='Source: saved recursive historical backtest. Model fitted on pre-2025 target months.\nFuture maintenance assumed from historical data; model selection is not an independent test.')+
  theme_minimal(base_size=15)+theme(legend.position='bottom',plot.title=element_text(face='bold',size=20),
       panel.grid.minor=element_blank(),plot.caption=element_text(hjust=0,size=10),
       plot.margin=margin(18,22,12,18))

out <- 'data/expansion/forecasts'
write_csv(mutate(cs2,origin=origin_date,model=model_name),file.path(out,'cs2_retention_backtest.csv'))
ggsave(file.path(out,'cs2_retention_backtest.png'),p,width=12,height=6.75,dpi=300,bg='white')
print(p)
cat('\nCS2 HISTORICAL BACKTEST SUMMARY\n')
print(cs2 |> filter(month >= as.Date('2026-01-01')) |>
  transmute(Month=month, Actual=round(actual_players), Predicted=round(predicted_players),
            Actual_retention_pct=round(100*actual_retention,2),
            Predicted_retention_pct=round(100*predicted_retention,2)),n=Inf)
print(cs2 |> filter(month >= as.Date('2026-01-01')) |>
  summarise(months=n(),retention_MAE_pp=100*mean(absolute_retention_error),
            log_MAE=mean(abs(log1p(actual_players)-log1p(predicted_players)))))
cat('Saved:',file.path(out,'cs2_retention_backtest.png'),'\n')
