suppressMessages(library(data.table)); options(width=150); d<-fread(file.path(Sys.getenv("S"),"xfit.csv")); if("err"%in%names(d)) print(d[!is.na(err)&err!="",.(table,err)]); d<-d[!is.na(pos)]
for(v in c("l_in","l_cv","l_comp")) d[,paste0("r_",v):=get(v)/get(v)[pos==1],by=table]
m<-function(x) round(median(x,na.rm=TRUE),3); print(d[,.(k=.N,in_sample=m(r_l_in),crossfit=m(r_l_cv),completers=m(r_l_comp)),by=pos][order(pos)])
cs<-d[,.(mx=max(pos)),by=table]; for(M in c(5,8,10)){x<-d[table%in%cs[mx>=M,table]&pos<=M]; cat("same tables through task",M,"k",uniqueN(x$table),":",x[,m(r_l_in),by=pos][order(pos),V1],"\n   crossfit:",x[,m(r_l_cv),by=pos][order(pos),V1],"\n")}
cat("median slope task1 crossfit",m(d[pos==1,l_cv]),"\n")
