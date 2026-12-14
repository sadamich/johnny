https://cran.r-project.org/web/packages/eulerr/
library(eulerr)
https://de.wikipedia.org/wiki/Potenzmenge
https://de.wikipedia.org/wiki/%CE%A3-Algebra
https://de.wikipedia.org/wiki/Dynkin-System

https://de.wikipedia.org/wiki/Topologie_(Mathematik)
https://de.wikipedia.org/wiki/Cantor-Menge
https://de.wikipedia.org/wiki/Kontinuumshypothese
https://de.wikipedia.org/wiki/Hausdorff-Raum
https://de.wikipedia.org/wiki/Satz_von_Poincar%C3%A9-Hopf

https://de.wikipedia.org/wiki/Beschr%C3%A4nkte_Menge
https://de.wikipedia.org/wiki/Abgeschlossene_Menge
https://de.wikipedia.org/wiki/%C3%9Cberdeckung_(Mathematik)
https://de.wikipedia.org/wiki/Konvexe_Menge



menge1<- list(A=c(1,2,3,4,5,6), B=c(1,3,5),C=c(2,4,6))
plot(venn(menge1))
plot(euler(menge1, shape = "ellipse"), quantities = TRUE)

menge2<- list(A=c(1,2,3,4,5,6), B=c(1,3,5),C=c(2,4,6),
              D=c(1,2), E=c(1,3))
plot(venn(menge2))


po<- list(A= c(1), B= c(1,2),
             C =c(2,3), D=c(1,2,3))
plot(venn(po))
plot(euler(po, shape = "ellipse"), quantities = TRUE)