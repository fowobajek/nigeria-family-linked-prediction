# Plot the four manuscript figures from the released aggregate results.
# Usage: Rscript plot_family_figures.R /path/to/aggregate_csv /path/to/figures
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) stop("Supply the aggregate CSV directory and a figure output directory.")
input_dir <- normalizePath(args[1], mustWork = TRUE)
output_dir <- args[2]
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
read_result <- function(file) read.csv(file.path(input_dir, paste0(file, ".csv")), check.names = FALSE)
fmt <- function(x) formatC(x, digits = 0, format = "f", big.mark = ",")

flow <- read_result("cohort_flow")
cohort <- read_result("Table_1_cohort")
links <- read_result("Table_linkage_selection")
primary <- read_result("Table_performance")
no_illness <- read_result("no_illness_sensitivity_performance")
p_cal <- read_result("primary_calibration")
s_cal <- read_result("no_illness_sensitivity_calibration")
primary_ci <- read_result("Table_primary_contrast")
illness_ci <- read_result("Table_no_illness_contrast")
tasks_ci <- read_result("Table_multitask_contrasts")
tasks <- read_result("Table_multitask_transfer")

# Cross-check the stages, outcome counts, calibration inputs and contrast sign.
stopifnot(nrow(flow) == 6L, all(diff(flow$n[1:4]) <= 0),
          all(unname(unlist(flow[1:4, "n"])) ==
                  unname(colSums(links[c("eligible", "verified_partner",
                                         "verified_household_and_partner", "analytic_linked")]))),
          all(unlist(flow[4,c("n","events","psus")]) ==
                colSums(flow[5:6,c("n","events","psus")])),
          sum(cohort$children) == flow$n[4], sum(cohort$events) == flow$events[4],
          cohort$children[cohort$year == 2024] == flow$n[6])
check_calibration <- function(x, perf) {
  stopifnot(setequal(x$model, perf$model), all(table(x$model) == 10),
            all(tapply(x$n,x$model,sum) == flow$n[6]),
            all(x$predicted >= 0 & x$predicted <= 1), all(x$observed >= 0 & x$observed <= 1))
}
check_calibration(p_cal, primary)
check_calibration(s_cal, no_illness)
delta <- function(x, a, b) x$brier[match(a,x$model)] - x$brier[match(b,x$model)]
stopifnot(abs(primary_ci$estimate - delta(primary,"plus_partner","mother_child")) < 1e-12,
          abs(illness_ci$estimate - delta(no_illness,"enriched","mother_child")) < 1e-12)
task_order <- c("stunting","zero","nonfacility","unmet")
tasks_ci <- tasks_ci[match(task_order,tasks_ci$task),]
for (j in seq_along(task_order)) {
  pair <- tasks[tasks$task == task_order[j],]
  stopifnot(nrow(pair)==2, abs(tasks_ci$estimate[j] - delta(pair,"multitask","single")) < 1e-12)
}

ink <- "#203642"
muted <- "#48606D"
blue <- "#126886"
teal <- "#16756A"
ochre <- "#9D562A"
rule <- "#AFBFC4"
light <- "#F4F7F8"
pale_blue <- "#E4F0F3"
pale_green <- "#E5F1EC"

page <- function() {
  par(mar = rep(.1,4), xaxs = "i", yaxs = "i")
  plot.new()
  plot.window(xlim=c(0,1),ylim=c(0,1))
}
box_text <- function(x1,y1,x2,y2,heading,detail,colour=light,hcex=.92,dcex=.86) {
  rect(x1,y1,x2,y2,col=colour,border=rule,lwd=1)
  text((x1+x2)/2,y1+(y2-y1)*.70,heading,font=2,col=ink,cex=hcex)
  text((x1+x2)/2,y1+(y2-y1)*.33,detail,col=muted,cex=dcex)
}
draw_arrow <- function(x1,y1,x2,y2) arrows(x1,y1,x2,y2,length=.065,angle=22,col=muted,lwd=1.2)
count_detail <- function(i) paste0(fmt(flow$n[i])," children   ·   ",fmt(flow$events[i])," with stunting")
draw_flow <- function() {
  page()
  # Space on the right separates exclusions from the eligible analytic branches.
  x <- .35
  stages <- c(.90,.70,.50)
  box_text(.035,.837,.665,.963,"Children aged 0–59 months with valid height-for-age",
           count_detail(1),pale_blue)
  box_text(.035,.637,.665,.763,"Current partner verified in the men’s interview file",
           count_detail(2))
  box_text(.035,.437,.665,.563,"Current partner and household records verified",
           count_detail(3))
  for (i in 1:2) {
    top <- stages[i]-.063; bottom <- stages[i+1]+.063
    draw_arrow(x,top,x,bottom+.002)
    mid <- (top+bottom)/2
    segments(x,mid,.70,mid,col=rule,lwd=1)
    lost <- flow$n[i]-flow$n[i+1]
    detail <- if(i==1) "without a verified\ncurrent-partner link" else "without verified\nhousehold linkage"
    text(.72,mid,paste0(fmt(lost)," ",detail),adj=c(0,.5),col=muted,cex=.83)
  }
  draw_arrow(x,.437,x,.365)
  box_text(.035,.239,.665,.365,"Analytic cohort with positive partner survey weights",
           count_detail(4),pale_green)
  lost_weight <- flow$n[3]-flow$n[4]
  segments(x,.400,.70,.400,col=rule)
  text(.72,.400,paste0(fmt(lost_weight)," excluded for\npartner weight"),adj=c(0,.5),col=muted,cex=.83)
  segments(x,.239,x,.19,col=muted,lwd=1.2)
  segments(.25,.19,.75,.19,col=muted,lwd=1.2)
  for (b in c(.25,.75)) draw_arrow(b,.19,b,.142)
  box_text(.01,.012,.49,.14,"Development in 2008, 2013 and 2018",count_detail(5),pale_blue,hcex=.90)
  box_text(.51,.012,.99,.14,"Temporal evaluation in 2024",count_detail(6),pale_blue,hcex=.90)
}
draw_linkage <- function() {
  page()
  lanes <- c(.17,.5,.83)
  lane <- function(x,title,records,key_lines) {
    rect(x-.155,.405,x+.155,.948,border=rule,col=light,lwd=1)
    rect(x-.155,.806,x+.155,.948,border=rule,col=pale_blue,lwd=1)
    text(x,.876,title,font=2,col=ink,cex=.93)
    text(x,.693,records,col=ink,cex=.84)
    segments(x-.13,.593,x+.13,.593,col=rule)
    text(x,.502,key_lines,cex=.81,col=muted)
  }
  lane(lanes[1],"Mother and child","Child recode (KR)\nWomen’s interview (IR)",
       "Maternal case identifier\nwithin survey year")
  lane(lanes[2],"Household and roster","Household (HR)\nMember roster (PR)",
       "Household identifier and\nchild’s roster line")
  lane(lanes[3],"Current partner","Couples recode (CR)\nMen’s interview (MR)",
       "Maternal case identifier and\nverified male record key")
  segments(lanes,.405,lanes,.331,col=muted,lwd=1.3)
  segments(lanes[1],.331,lanes[3],.331,col=muted,lwd=1.3)
  draw_arrow(.5,.331,.5,.249)
  box_text(.19,.035,.81,.245,"One record per eligible linked child",
            "Stunting from the child recode; weight from the couples recode",pale_green,hcex=1,dcex=.81)
}
draw_calibration <- function() {
  panels <- list(
    list(p_cal,"mother_child","A.  Mother and child",blue),
    list(p_cal,"plus_household","B.  Add household",blue),
    list(p_cal,"plus_partner","C.  Add current partner and decisions",blue),
    list(s_cal,"mother_child","D.  Mother and child",teal),
    list(s_cal,"enriched","E.  All three blocks",teal))
  par(mfrow=c(2,3),mar=c(2.2,2.1,1.5,.5),oma=c(1.9,2.1,.2,.2),mgp=c(1.5,.40,0),tcl=-.20,cex=1)
  ticks <- c(0,.25,.5,.75)
  for (a in panels) {
    dat <- a[[1]][a[[1]]$model == a[[2]],]
    dat <- dat[order(dat$predicted),]
    plot(0,type="n",xlim=c(0,.8),ylim=c(0,.8),asp=1,axes=FALSE,xlab="",ylab="")
    abline(h=ticks[-1],v=ticks[-1],col="#E7ECED",lwd=.7)
    abline(0,1,col=muted,lty=2,lwd=1)
    axis(1,at=ticks,labels=c("0",".25",".50",".75"),cex.axis=.8,col=muted,col.axis=ink)
    axis(2,at=ticks,labels=c("0",".25",".50",".75"),cex.axis=.8,col=muted,col.axis=ink,las=1)
    lines(dat$predicted,dat$observed,col=a[[4]],lwd=1.5)
    points(dat$predicted,dat$observed,pch=16,cex=.74,col=a[[4]])
    title(main=a[[3]],cex.main=.83,col.main=ink,line=.25)
  }
  plot.new()
  legend("center",legend=c("Primary models","Illness items removed","Perfect calibration"),
         lty=c(1,1,2),pch=c(16,16,NA),col=c(blue,teal,muted),bty="n",cex=.80,text.col=ink)
  mtext("Mean predicted probability of stunting",side=1,outer=TRUE,line=.25,col=ink,cex=.98)
  mtext("Observed proportion with stunting",side=2,outer=TRUE,line=.4,col=ink,cex=.98)
}
draw_contrasts <- function() {
  cols <- c("estimate","lower","upper")
  vals <- rbind(primary_ci[cols],illness_ci[cols],tasks_ci[cols])
  stopifnot(all(vals$lower <= vals$estimate & vals$estimate <= vals$upper))
  dat <- 1000*vals # Scale the axis only; source files contain all decimals.
  labels <- c("Primary stunting analysis","Recent illness items removed","Stunting","Zero-dose vaccination",
              "Non-facility delivery","Unmet need for family planning")
  y <- c(7.4,6.4,4.1,3.1,2.1,1.1)
  left <- -11.6
  par(mar=c(4.25,.45,.35,.7),mgp=c(1.8,.52,0),tcl=-.25)
  plot.new();plot.window(xlim=c(left-.15,3.35),ylim=c(.38,8.85),xaxs="i",yaxs="i")
  ticks <- seq(-4,3)
  for(t in ticks)segments(t,.6,t,8,col=if(t==0)muted else "#DEE5E6",lty=if(t==0)2 else 1,lwd=.9)
  text(left,8.42,"Household and partner blocks added to the mother–child model",adj=0,font=2,col=ink,cex=.94)
  text(left,5.12,"Multitask model compared with single-task models",adj=0,font=2,col=ink,cex=.94)
  text(left+.12,y,labels,adj=0,col=ink,cex=.88)
  line_col <- c(rep(blue,2),rep(teal,4))
  segments(dat$lower,y,dat$upper,y,col=line_col,lwd=2)
  segments(dat$lower,y-.11,dat$lower,y+.11,col=line_col,lwd=1.2)
  segments(dat$upper,y-.11,dat$upper,y+.11,col=line_col,lwd=1.2)
  points(dat$estimate,y,pch=21,bg=line_col,col="white",lwd=.8,cex=1.3)
  axis(1,at=ticks,col=muted,col.axis=ink,cex.axis=.89)
  mtext("Paired difference in Brier score (× 1,000)",side=1,line=2.05,at=-.62,col=ink,cex=.91)
}
render <- function(n,width,height,draw){
  stem <- file.path(output_dir,paste0("Figure_",n))
  for(format in c("pdf","png")){
    if(format == "pdf") grDevices::cairo_pdf(paste0(stem,".pdf"),width,height,pointsize=10,family="sans")
    else grDevices::png(paste0(stem,".png"),width=width,height=height,units="in",res=450,
                        pointsize=10,type="cairo",bg="white")
    tryCatch(draw(),finally=grDevices::dev.off())
  }
}
render(1,7.25,4.75,draw_flow)
render(2,7.25,3.10,draw_linkage)
render(3,7.25,4.95,draw_calibration)
render(4,7.25,4.35,draw_contrasts)
