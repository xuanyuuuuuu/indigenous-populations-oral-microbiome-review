export_svg <- Sys.getenv("REVIEW_SVG") == "1"
root <- dirname(dirname(dirname(normalizePath(sub("^--file=", "",grep("^--file=",commandArgs(),value=TRUE)[1])))))
library(grid)
out <- file.path(root,"figures","risk_of_bias")
result_dir <- file.path(root, "results", "risk_of_bias")
dir.create(result_dir, recursive=TRUE, showWarnings=FALSE)
dir.create(out,recursive=TRUE,showWarnings=FALSE)
a <- lapply(c("risk_of_bias_cross_sectional.csv","risk_of_bias_longitudinal.csv"),function(s){
 d <- read.csv(file.path(root,"data","risk_of_bias",s),encoding="UTF-8",check.names=FALSE)
 d <- d[!is.na(d[[1]]),]
 d[[ncol(d)]] <- trimws(d[[ncol(d)]])
 d[order(-d[[4]]),]
})
stopifnot(identical(sort(as.integer(unlist(lapply(a,'[[',1)))),1:37))
risk <- unlist(lapply(a,function(d)d[[ncol(d)]]))
print(table(risk))
write.csv(as.data.frame(table(Risk=risk)),file.path(result_dir,"risk_summary.csv"),row.names=FALSE)
heads <- list(c("Representativeness","Sample size","Exposure assessment","Outcome assessment","Confounder adjustment","Confounder assessment","Overall risk"),
 c("Representativeness of\nexposed cohort","Selection of\nnon-exposed cohort","Ascertainment\nof exposure","Outcome absent\nat baseline","Comparability\nof cohorts","Assessment\nof outcome","Follow-up\nduration","Adequacy of\nfollow-up","Overall risk"))
draw <- function(){
 grid.newpage()
 grid.rect(gp=gpar(fill="white",col=NA))
 pushViewport(viewport(xscale=c(0,1200),yscale=c(0,554)))
 gp <- function(sz,b=FALSE) gpar(fontfamily="Arial",fontsize=sz,fontface=if(b)2 else 1,col="#13191C",lineheight=1)
 txt <- function(x,y,t,size,b=FALSE,h=.5,angle=0)grid.text(t,x,y,default.units="native",hjust=h,rot=angle,gp=gp(size,b))
 colors <- c("#EE6B63","#F6C945","#30A86A")
 theta <- seq(0,2*pi,length.out=81)
 panel <- function(d,k,left,top,step,rh){
   m <- if(k==1)c(1,1,2,2,2,1) else c(1,1,1,1,2,1,1,1)
   nc <- length(m)+1
   for(j in seq_len(nc)){
     x <- left+(j-.5)*step
     if(k==1)txt(x-4,top+20,heads[[k]][j],7.7,h=0,angle=34) else txt(x,top+25,heads[[k]][j],5.95)
   }
   for(i in seq_len(nrow(d))){
     row <- d[i,]; y <- top-(i-1)*rh
     v <- as.numeric(row[5+seq_along(m)]);r <- row[[ncol(d)]]
     stopifnot(sum(v)==row[[ncol(d)-1]],all(v<=m),all(v>=0))
     if(i%%2==0)grid.rect(left+nc*step/2,y,nc*step,rh,default.units="native",gp=gpar(fill="#F5F7F8",col=NA))
     label <- row[[5]]
     if(row[[1]] %in% c(4,5)) label <- sub("2021",if(row[[1]]==4)"2021a" else "2021b",label)
     txt(left-8,y,label,7.3,h=1)
     idx <- c(1+2*v/m,match(r,c("High","Moderate","Low")))
     for(j in seq_len(nc)){
       x <- left+(j-.5)*step
       grid.polygon(x+.303*step*cos(theta),y+.27*rh*sin(theta),default.units="native",gp=gpar(fill=colors[idx[j]],col=NA))
       txt(x,y,if(j==nc)substr(r,1,1) else v[j],if(j==nc)8.25 else 7,TRUE)
     }
   }
   if(nc>1)for(j in 1:(nc-1))grid.lines(rep(left+j*step,2),c(top+rh/2,top-(nrow(d)-.5)*rh),default.units="native",gp=gpar(col="#E4E8EB",lwd=.6))
 }
 panel(a[[1]][1:17,],1,130,466,65,18)
 panel(a[[1]][18:34,],1,730,466,65,18)
 panel(a[[2]],2,105,72,54,23)
}
if (export_svg) {
  svglite::svglite(file.path(out,"risk_of_bias.svg"),width=1200/72,height=554/72)
  draw()
  dev.off()
}
png(file.path(out,"risk_of_bias.png"),width=1200/72,height=554/72,units="in",type="cairo",res=432);draw();dev.off()
