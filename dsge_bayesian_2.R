### Bayes : Introduction : Kamatani / Kumaki (p.8) ###
Contingency table
diamonds<- edit(data.frame())
save(diamonds, file = "diamonds.RDate")
load(diamonds, file = "diamonds.RDate")
data(diamonds)
diamonds[1:4,]

diamonds[1:4,]
table(diamonds[,c(2,3)])
