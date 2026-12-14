suppressMessages({library(data.table);library(metafor)}); tl<-fread("results/descriptives/table_level.csv"); L<-fread("results/left_bias/per_table.csv")[is.na(note)|note==""]; L<-merge(L,tl[,.(table,doi_data)],by="table"); L[,dep:=fifelse(is.na(doi_data)|doi_data=="",table,doi_data)]
cat("tables",nrow(L),"deposits",uniqueN(L$dep),"largest",max(table(L$dep)),"\n")
sh<-function(n,m,ci=c(m$ci.lb,m$ci.ub)) cat(sprintf("%-28s %.4f [%.4f, %.4f]\n",n,plogis(coef(m)),plogis(ci[1]),plogis(ci[2])))
m0<-rma(yi=logit_adj,sei=logit_adj_se,data=L); sh("table RE (paper)",m0); pi0<-predict(m0); cat("  95% prediction interval",round(plogis(c(pi0$pi.lb,pi0$pi.ub)),3),"\n")
r0<-robust(m0,cluster=L$dep,clubSandwich=FALSE); sh("cluster-robust by deposit",r0)
m1<-rma.mv(logit_adj,logit_adj_se^2,random=~1|dep/table,data=L,sparse=TRUE); sh("deposit + table RE",m1); cat("  sd deposit/table",round(sqrt(m1$sigma2),3),"\n")
for(o in c(TRUE,FALSE)){m<-rma(yi=logit_adj,sei=logit_adj_se,data=L[flag_optout_in_forced%in%o]); sh(paste("opt-out",o,m$k),m)}
O<-fread("results/task_order/per_table.csv")[n_flags==0]; O<-merge(O,tl[,.(table,doi_data)],by="table"); for(v in c("decay","drift")){y<-O[[v]];s<-O[[paste0(v,"_se")]]; a<-rma(yi=y,sei=s,control=list(stepadj=.5,maxiter=1000)); b<-robust(a,cluster=O$doi_data); cat(v,round(c(coef(a),a$ci.lb,a$ci.ub,b$ci.lb,b$ci.ub),4),"\n")}
