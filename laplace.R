https://de.wikipedia.org/wiki/Pierre-Simon_Laplace
https://de.wikipedia.org/wiki/Leibniz-Reihe

https://de.wikipedia.org/wiki/Newtonsche_Gesetze
https://de.wikipedia.org/wiki/Riemannsche_Mannigfaltigkeit
https://de.wikipedia.org/wiki/Albert_Einstein

Mathematik ist die abstrakte Schöpfung des Denkens, das von der Empirie
unabhängig entsteht. Warum kann die Mathematik trotzdem das Naturphänomen
so gut beschreiben?
https://de.wikipedia.org/wiki/Vis_viva


https://de.wikipedia.org/wiki/Thermische_Zustandsgleichung_idealer_Gase
https://de.wikipedia.org/wiki/Induktivit%C3%A4t
https://de.wikipedia.org/wiki/Stringtheorie#Superstringtheorie
a<- sum(1 - 1/3 + 1/5 - 1/7 + 1/9)
a
[1] 0.8349206

b<- 1 - 1/3 + 1/5 - 1/7 + 1/9 - 1/11 + 1/13
b
[1] 0.8209346

c<- 1 - 1/3 + 1/5 - 1/7 + 1/9 - 1/11 + 1/13 - 1/15 + 1/17 - 1/19 +1/21
c
[1] 0.808079

d<- 1 - 1/3 + 1/5 - 1/7 + 1/9 - 1/11 + 1/13 - 1/15 + 1/17 - 1/19 +1/21
      - 1/23 + 1/25 - 1/27 

d

pi/4
[1] 0.7853982

L<- function(x){
result<- sum(((-1)^x)/(2*x+1))
return(result)
}
L(0:4)
[1] 0.8349206
L(0:6)
[1] 0.8209346
L(0:100)
[1] 0.7878734
L(0:10000)
[1] 0.7854232
L(0:1000000)
[1] 0.7853984