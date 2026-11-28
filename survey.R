`%||%` <- function(x,y) if(is.null(x))y else x
clean_feature <- function(x) {
 labs<-attr(x,'labels');bad<-labs[grepl("don't know|dont know|^dk$|missing|inconsistent|not applicable|not present|refused|flagged|out of plausible|not weighed",names(labs),ignore.case=TRUE)]
 if(is.numeric(x)){z<-num(x);z[z%in%bad]<-NA_real_}else z<-as.character(x)
 if(length(labs)>0){z<-as.character(haven::as_factor(x));z[num(x)%in%bad]<-NA_character_;z<-tolower(trimws(z))}
 if(grepl('^NA([ -]|$)',attr(x,'label')%||%'',ignore.case=TRUE))z[]<-NA
 z
}
numeric_features<-c('b11','bord','v012','v133','v201','v212','v438','v445','v715','v730','mv012','mv133','hv009','hv012','hv013','hv220','hv216','m14','m13','fw104','fw107','fw110')
features <- function(d,vars) {
 o<-data.table(row=seq_len(nrow(d)))
 for(v in intersect(vars,names(d))){
  x<-d[[v]];z<-clean_feature(x)
  if(v%in%numeric_features){z<-num(x);labs<-attr(x,'labels');bad<-labs[grepl("don't know|^dk$|missing|inconsistent|not applicable|not weighed|flagged|not present|refused|out of plausible",names(labs),ignore.case=TRUE)];z[z%in%bad]<-NA_real_;if(grepl('^NA([ -]|$)',attr(x,'label')%||%'',ignore.case=TRUE))z[]<-NA}
  if(v=='v438')z[!is.na(z)&(z<1000|z>2200)]<-NA_real_;if(v=='v445')z[!is.na(z)&(z<1200|z>6000)]<-NA_real_;o[[v]]<-z
 };o[,row:=NULL];o
}
MATV <- c('v106','v714','v717','v501','v201','v130','v131','v701','v705','v190','v025','v157','v158','v159','v481','v467b','v467c','v467d','v467f','v438','v445','v743a','v743b','v743d','v739')
CARE <- c('m14','m13','m1','m2a','m2b','m2c','m15','m3a','m3b','m3c','m18','h11','h22','h31','h31b','h31c')
HHV<-c('hv009','hv012','hv013','hv219','hv220','hv201','hv205','hv206','hv213','hv214','hv215','hv226','hv216')
PARTNER<-c('mv012','mv106','mv133','mv714','mv717','mv505','mv602','mv605','mv613')
design_fields <- function(d,y,p='v') {
 cluster<-getn(d,paste0(p,'021'));cluster[is.na(cluster)]<-getn(d,paste0(p,'001'))[is.na(cluster)]
 st<-getn(d,paste0(p,'022'));if(length(unique(na.omit(st)))<2){st<-getn(d,paste0(p,'024'))*10+getn(d,paste0(p,'025'));log_msg('Documented legacy stratum reconstruction for ',y,' ',p)}
 data.table(year=y,wt=getn(d,paste0(p,'005'))/1e6,psu=key(y,cluster),strata=key(y,st),hh=key(y,getn(d,paste0(p,'001')),getn(d,paste0(p,'002'))),state=state_name(getlab(d,if(p=='hv')'shstate' else 'sstate')),zone=tools::toTitleCase(tolower(getlab(d,paste0(p,'024')))))
}
make_household <- function(y) {
 h<-raw(y,'HR');r<-raw(y,'PR');o<-cbind(data.table(hh=key(y,getn(h,'hv001'),getn(h,'hv002'))),features(h,HHV));o[,hh_link:=TRUE];assert_unique(o,'hh','HR')
 r[,hh:=key(y,getn(r,'hv001'),getn(r,'hv002'))];age<-getn(r,'hv105');age[age>95]<-NA;r[,a:=age];r[,resident:=getn(r,'hv102')==1]
 ag<-r[resident==TRUE,.(n_u5=sum(a<5,na.rm=TRUE),n_adults=sum(a>=18,na.rm=TRUE),dependency=sum(a<15|a>=65,na.rm=TRUE)/max(1,sum(a>=15&a<65,na.rm=TRUE))),by=hh]
 join_safe(o,ag,'hh','PR household aggregates')
}
make_child <- function(y) {
 d<-raw(y,'KR');ir<-raw(y,'IR');d[,mother:=key(y,d$caseid)]
 ir[,mother:=key(y,ir$caseid)];extra<-setdiff(MATV,names(d));d<-join_safe(d,ir[,c('mother',intersect(extra,names(ir))),with=FALSE],'mother','IR')
 o<-cbind(design_fields(d,y),features(d,c(MATV,CARE,'b4','b0','bord','b11')))
 o[,`:=`(mother=d$mother,id=key(d$mother,getn(d,'bidx')),alive=getn(d,'b5')==1,age=getn(d,'b19'),maternal_birth_age=(getn(d,'b3')-getn(d,'v011'))/12,first_birth=getn(d,'bord')==1,b16=getn(d,'b16'),birth_cmc=getn(d,'b3'))]
 o[is.na(age),age:=getn(d,'v008')[is.na(o$age)]-getn(d,'b3')[is.na(o$age)]]
 haz<-getn(d,'hw70')/100;haz[haz< -6|haz>6]<-NA;h3<-getn(d,'h3')
 o[,`:=`(haz=haz,stunting=ifelse(is.na(haz),NA_integer_,as.integer(haz< -2)),zero=ifelse(h3%in%0:3,as.integer(h3==0),NA_integer_))]
 o[,facility:=facility_code(getn(d,'m15'),y)]
 o<-join_safe(o,make_household(y),'hh','household')
 pr<-raw(y,'PR');pr[,`:=`(hh=key(y,getn(pr,'hv001'),getn(pr,'hv002')),b16=getn(pr,'hvidx'))]
 roster <- pr[, .(hh, b16, pr_link = TRUE)]
 o <- join_safe(o, roster, c('hh','b16'), 'PR child')
 ambiguous <- o[pr_link == TRUE & b16 > 0 & b16 < 99, .N, by = .(hh, b16)][N > 1]
 if (nrow(ambiguous)) o[ambiguous, on = c('hh','b16'), pr_link := FALSE]
 cr<-raw(y,'CR');if(!is.null(cr)){cp<-cbind(data.table(mother=key(y,cr$caseid),partner_id=key(y,getn(cr,'mv001'),getn(cr,'mv002'),getn(cr,'mv003')),partner_wt=getn(cr,'mv005')/1e6,partner_line=getn(cr,'mv003')),features(cr,PARTNER));cp[,partner_link:=TRUE];o<-join_safe(o,cp,'mother','CR woman');mr<-raw(y,'MR');mid<-key(y,getn(mr,'mv001'),getn(mr,'mv002'),getn(mr,'mv003'));o[,mr_verified:=partner_id%in%mid]}else{o[,`:=`(partner_link=FALSE,mr_verified=FALSE,partner_wt=NA_real_)]}
 assert_unique(o,'id','KR');o
}
facility_code <- function(x,year) {yes<-if(year==2024)c(21:27,31,32,35:38,41,42,46)else c(21,22,23,26,31,32,36);no<-if(year==2024)c(11,12,33,34,96)else c(11,12,96);ifelse(x%in%yes,1L,ifelse(x%in%no,0L,NA_integer_))}
# Full respondent design frame, retained before restricting to outcome domains.
# Zero-domain PSUs remain in the bootstrap sampling population.
survey_frame <- function() {
 if(exists('DHS_PSU_FRAME',envir=.GlobalEnv,inherits=FALSE))return(get('DHS_PSU_FRAME',envir=.GlobalEnv))
 u<-unique(rbindlist(lapply(YEARS,function(y)design_fields(raw(y,'IR'),y)[,.(year,psu,strata)])))
 assert_unique(u,'psu','full survey PSU frame');assign('DHS_PSU_FRAME',u,envir=.GlobalEnv);u
}

# The maternal delivery outcome uses the woman's most recent recorded live birth
# within the preceding 24 months. Ordering also resolves multiple births in the
# same month in the same way as the original birth-history preparation.
recent_deliveries <- function(y, children) {
  b <- raw(y, "BR")
  births <- data.table(
    mother = key(y, b$caseid), bidx = getn(b, "bidx"), birth_cmc = getn(b, "b3"),
    age_month = getn(b, "v008") - getn(b, "b3"), weight = getn(b, "v005") / 1e6
  )
  births[, id := key(mother, bidx)]
  assert_unique(births, "id", "BR")
  setorder(births, mother, birth_cmc, bidx)
  births[, recent := birth_cmc == max(birth_cmc, na.rm = TRUE), by = mother]
  births <- births[recent == TRUE & age_month >= 0 & age_month < 24 & weight > 0]
  births <- join_safe(births, children[, .(id, facility)], "id", "KR delivery module")
  births[!is.na(facility)][!duplicated(mother), .(mother, nonfacility = 1 - facility)]
}

unmet_need <- function(y) {
  d <- raw(y, "IR")
  status <- getn(d, "v626a")
  in_union <- getn(d, "v502") == 1
  data.table(mother = key(y, d$caseid),
             unmet = ifelse(in_union & status %in% c(0,1,2,3,4,7,8,9),
                            as.integer(status %in% c(1,2)), NA_integer_))
}
