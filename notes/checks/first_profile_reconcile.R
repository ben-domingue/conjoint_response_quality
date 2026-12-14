suppressMessages({library(data.table);library(metafor)}); options(width=170)
O<-"/home/ben/Dropbox/projects/orchestra/conjoint_automated_duplication/analysis/out/"
L<-fread("results/left_bias/per_table.csv")[is.na(note)|note==""]; T<-fread("results/task_order/per_table.csv"); tl<-fread("results/descriptives/table_level.csv")[,.(table,doi_data)]
L<-merge(L,tl,by="table"); L[,se:=sqrt(raw_share*(1-raw_share)/n_tasks)]
f<-function(d,y,s,lab){a<-rma(yi=d[[y]],sei=d[[s]],control=list(stepadj=.5,maxiter=1000)); m<-rma.mv(d[[y]],d[[s]]^2,random=~1|doi_data/table,data=d,sparse=TRUE); r<-robust(m,cluster=d$doi_data); cat(sprintf("%-34s k=%d tableRE %.4f | deposit+table %.4f [%.4f,%.4f]\n",lab,nrow(d),coef(a),coef(r),r$ci.lb,r$ci.ub))}
no<-L[!(flag_optout_in_forced%in%TRUE)]; op<-L[flag_optout_in_forced%in%TRUE]
f(no,"raw_share","se","ours raw share, no opt-out"); f(op,"raw_share","se","ours raw share, opt-out")
f(no,"logit_adj","logit_adj_se","ours adj logit, no opt-out"); f(op,"logit_adj","logit_adj_se","ours adj logit, opt-out"); f(L,"logit_adj","logit_adj_se","ours adj logit, all")
d<-fread(paste0(O,"d1_tables.csv")); print(names(d)); print(head(d,3))
