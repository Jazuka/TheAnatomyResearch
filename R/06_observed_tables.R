obslabels<-c(labels_domain,'Cash-income shortage (not counted)','Mean number of frequently lacking necessities (0–4)')
obsfun<-function(g,j){
  if(j<=4) return(num(one(preval[preval$employment==g & preval$domain==domains[j],])$pct))
  if(j==5) return(num(sum(profiles$pct[profiles$employment==g & profiles$domain=='cash' & profiles$frequency>=3])))
  z <- breadth[breadth$employment==g,]
  num(sum(z$domains*z$pct/100),3)
}
t2<-wide(obslabels,groups,obsfun,first='Measure')
emit('Table_2','Table 2. Frequent deprivation by paid employment status',t2,'Weighted percentages except mean number of domains. Frequent = many times or always. Cash income excluded from four-domain count; cash percentages use 1,078 available responses (428 of 429 job seekers).')
