analyse_stunting <- function() {
 study<-'family';d<-cohort('stunting',c(2008,2013,2018,2024));flow_add(study,'Eligible stunting cohort',d)
 verified<-d$partner_link%in%TRUE&d$mr_verified%in%TRUE
 household<-verified&d$pr_link%in%TRUE&d$hh_link%in%TRUE
 analytic<-household&is.finite(d$partner_wt)&d$partner_wt>0
 selection<-data.table(year=d$year,state=d$state,wt=d$wt,verified=verified,household=household,analytic=analytic)[,
  .(eligible=.N,verified_partner=sum(verified),verified_household_and_partner=sum(household),analytic_linked=sum(analytic),
    excluded_household_link=sum(verified&!household),excluded_partner_weight=sum(household&!analytic),
    analytic_linked_percent_unweighted=100*mean(analytic),analytic_linked_percent_survey_weighted=100*wm(as.numeric(analytic),wt)),by=.(year,state)]
 flow_add(study,'Verified current-partner CR–MR link',d[verified]);flow_add(study,'Verified household and partner links',d[household])
 d<-d[analytic];d[,wt:=partner_wt];flow_add(study,'Final linked analytic cohort with valid partner weights',d);cohort_table(d,study)
 a<-setdiff(NUTR,c(HHV,FAMILY));ab<-unique(c(a,HHV,'n_u5','n_adults','dependency'));abc<-unique(c(ab,PARTNER,'v743a','v743b','v743d','v739'));review_missingness(d,abc,study)
 stopifnot(sum(selection$analytic_linked)==nrow(d))
 publication_table(selection,study,'Table_linkage_selection','Staged selection into the current-partner cohort','Counts are unweighted. The explicitly labelled weighted linkage percentage uses the original eligible-child weights; prediction uses valid partner weights. Current partners are not necessarily biological fathers.')
 tr<-d[year<2024];te<-d[year==2024];flow_add(study,'Development: 2008–2018',tr);flow_add(study,'Held-out test: 2024 (parallel branch)',te)
 cfg<-tune_tree(tr[year<2018],tr[year==2018],abc,study,'common');vars<-list(mother_child=a,plus_household=ab,plus_partner=abc);preds<-lapply(vars,function(v)predict_tree(train_tree(tr,v,cfg),te));z<-review_report_predictions(te,preds,study);publication_table(z,study,'Table_performance','Incremental information on identical linked children');final_compare(te,preds$plus_partner,preds$mother_child,study,'Mother/household/partner minus mother/child')
 refit_comparison(tr,te,function(x,t)list(predict_tree(train_tree(x,abc,cfg),t),predict_tree(train_tree(x,a,cfg),t)),study,
                  specification=list(variables=list(enriched=abc,mother_child=a),config=cfg,comparison='enriched_minus_mother_child'))
 no_illness_sensitivity(tr,te,a,abc,cfg)
}
no_illness_sensitivity <- function(tr,te,a,abc,cfg) {
 aa<-setdiff(a,c('h11','h22','h31','h31b','h31c'));cc<-setdiff(abc,c('h11','h22','h31','h31b','h31c'))
 preds<-list(mother_child=predict_tree(train_tree(tr,aa,cfg),te),enriched=predict_tree(train_tree(tr,cc,cfg),te))
 publication_table(paired_ci(te,preds$enriched,preds$mother_child),'family','Table_no_illness_contrast','Linked-information sensitivity without current child illness',
  'Secondary analysis added after review; same linked cohort and frozen primary settings. Removes questionnaire-routed respiratory fields along with other current illness measures. Fixed-model interval; training-refit interval reported separately.')
 report_predictions(te,preds,'family','no_illness_sensitivity')
 review_prediction_intervals(te,preds,'family','no_illness_sensitivity')
 refit_comparison(tr,te,function(x,t)list(predict_tree(train_tree(x,cc,cfg),t),predict_tree(train_tree(x,aa,cfg),t)),
  'family',tag='no_illness_sensitivity',specification=list(variables=list(enriched=cc,baseline=aa),config=cfg,comparison='enriched_minus_baseline_no_illness'))
 review_scope('family','No-current-illness sensitivity','executed_secondary','Same population; all current illness predictors removed; conditional and training-refit uncertainty with fixed hyperparameters.')
}
