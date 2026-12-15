joint <- readout('joint_ordering_summary.csv')
order_label <- function(order, comparison) {
  ifelse(order == 'First', sub(' / .*', '', comparison),
    ifelse(order == 'Second', sub('.* / ', '', comparison),
      ifelse(order == 'Incomparable', 'Mixed profiles',
        ifelse(order == 'Equal', 'Equal profiles', order))))
}
j3 <- joint[joint$threshold==3,]
ordering_at <- function(cutoff) {
  z <- joint[joint$threshold==cutoff,]
  order_label(z$joint, z$comparison)
}
t7 <- data.frame(`Employment comparison`=j3$comparison,
  `Once/twice or more`=ordering_at(1), `Several times or more`=ordering_at(2),
  `Many times or always`=ordering_at(3), Always=ordering_at(4),
  `Event range at frequent cutoff (pp)`=paste0('[',num(j3$min_pp),', ',num(j3$max_pp),']'),check.names=FALSE)
emit('Table_7','Table 7. Employment groups with lower observed joint deprivation by minimum shortage frequency',t7,
  'Named groups have lower estimated joint deprivation under first-order dominance. Mixed profiles means different shortage combinations favour different groups. Event range: second minus first across 166 upward-closed sets at the frequent cutoff; not a confidence interval.')
