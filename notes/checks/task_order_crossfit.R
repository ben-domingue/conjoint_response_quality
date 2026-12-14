source("R/common.R"); setDTthreads(1); tabs<-fread("results/task_order/per_table.csv")[(is.na(note)|note=="")&n_flags==0,table]
one<-function(tab){ set.seed(20261214); tf<-tasks_frame(read_conj(tab)); t<-copy(tf$t); D<-tf$D; y<-t$y
 b<-coef(glm.fit(cbind(1,D),y,family=binomial()))[-1]; b[is.na(b)]<-0; t[,s_in:=drop(D%*%b)]
 ids<-unique(t$id); fo<-setNames(sample(rep(1:2,length.out=length(ids))),ids)[as.character(t$id)]; s<-numeric(nrow(D))
 for(f in 1:2){b<-coef(suppressWarnings(glm.fit(cbind(1,D[fo!=f,,drop=FALSE]),y[fo!=f],family=binomial())))[-1]; b[is.na(b)]<-0; s[fo==f]<-drop(D[fo==f,,drop=FALSE]%*%b)}
 t[,s_cv:=s]; nt<-t[,.N,by=id]; comp<-t$id%in%nt[N==max(N),id]; np<-t[,.N,by=pos][N>=200&pos<=10,pos]; if(!1%in%np) return(NULL)
 rbindlist(lapply(np,function(p){g<-function(v,w=TRUE){i<-t$pos==p&w; if(sum(i)<100) return(NA_real_); coef(suppressWarnings(glm.fit(cbind(1,t[[v]][i]),t$y[i],family=binomial())))[2]}; data.table(table=tab,pos=p,l_in=g("s_in"),l_cv=g("s_cv"),l_comp=g("s_in",comp))}))}
r<-parallel::mclapply(tabs,function(x) tryCatch(one(x),error=function(e) data.table(table=x,err=conditionMessage(e))),mc.cores=4,mc.preschedule=FALSE)
fwrite(rbindlist(r,fill=TRUE),file.path(Sys.getenv("S"),"xfit.csv"))
