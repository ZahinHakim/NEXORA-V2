d <- read.csv('data/03_aquaculture_feed_manova.csv')
v <- names(d)[3:6]
stopifnot(nx_advise(d,'groups',v,'feed_formula')$id=='manova',!('fish_id' %in% nx_groups(d)),
 nx_advise(d,'reference',v)$id=='h1',nx_advise(d,'reference',v[4])$id=='t1',
 nx_advise(d,'relation',v[1:2])$id=='reg',is.null(nx_advise(d,'groups',v[1],'feed_formula')$id))
b <- subset(d,feed_formula!='Standard_Pellet')
stopifnot(nx_advise(b,'groups',v,'feed_formula')$id=='h2',nx_advise(b,'groups',v[1],'feed_formula')$id=='t2')
invisible(nx_manova_fit(d,v,'feed_formula'))
x <- data.frame(code=c(1,1,2,2),word=c(' a','a',' ',NA),score=c(4,4,NA,8))
a <- nx_clean(x,TRUE,'code',TRUE,'median','score')
stopifnot(nrow(a$data)==3,a$data$score[2]==6,is.factor(a$data$code),nrow(x)==4,
 nx_profile(x)$Missing[3]==1,nrow(nx_clean(x,missing='drop',columns='score')$data)==3,
 inherits(try(nx_clean(x,missing='drop',columns='nonexistent'),silent=TRUE),'try-error'))
stopifnot(
  nx_advise(iris,"groups",names(iris)[1:2],"Species")$id=="manova",
  nx_advise(mtcars,"relation",c("wt","mpg"))$id=="reg",
  is.null(nx_advise(data.frame(x=1:4,y=2:5),"reference",c("x","y"))$id),
  is.null(nx_advise(data.frame(x=rep(4,5)),"reference","x")$id),
  inherits(try(nx_clean(data.frame(x=c(NA,NA)),missing="drop",columns="x"),silent=TRUE),"try-error"),
  nx_clean(x,missing="mean",columns="score")$data$score[3]==mean(c(4,4,8)),
  is.finite(hotelling_one_sample(d,v,rep(0,4))$p_value),
  is.finite(hotelling_two_sample(b,v,"feed_formula","Algae_Enriched","Probiotic_Blend")$p_value)
)
