
pyramidgv <- function(data, Laxis=NULL, Raxis=NULL,
                     frame=c(-1.20, 1.15, -0.05, 1.2),
                     AxisFM="g", AxisBM="", AxisBI=3, Cgap=0.3, Cstep=1, Csize=1, 
                     Llab="Hombres", Rlab="Mujeres", Clab="edad", GL=F, Cadj=-0.03, 
                     Lcol="Cyan", Rcol="Pink", Ldens=-1, Rdens=-1, main="", ...) {
  #############
  Left <- data[,1]
  Right <- data[,2]
  if (length(data)==2) { Center <- row.names(data) } else { Center <- data[,3] }
  if (is.null(Laxis)) { Laxis <- pretty(c(0,max(c(Left,Right)))) }
  if (is.null(Raxis)) { Raxis <- Laxis }
  # x-y
  BX <- c(-1-Cgap/2,1+Cgap/2)
  BY <- c(-0.05,1.1)
  XC <- function(XB) { (XB-BX[1])*(frame[2]-frame[1])/(2+Cgap)+frame[1] }
  YC <- function(YB) { (YB-BY[1])*(frame[4]-frame[3])/1.15+frame[3] }
  # Factores de escala
  LL <- max(Laxis)
  LR <- min(Laxis)
  LS <- LL-LR
  LI <- length(Laxis)
  RL <- min(Raxis)
  RR <- max(Raxis)
  RS <- RR-RL
  RI <- length(Raxis)
  # ########
  segments(XC(-(Laxis-LR)/LS-Cgap/2),YC(-0.01),XC(-(Laxis-LR)/LS-Cgap/2),YC(0.01))
  segments(XC((Raxis-RL)/RS+Cgap/2),YC(-0.01),XC((Raxis-RL)/RS+Cgap/2),YC(0.01))
  # líneas de cuadrícula verticales
  # if (GL) {
  #   segments(XC(-(Laxis-LR)/LS-Cgap/2),YC(0),XC(-(Laxis-LR)/LS-Cgap/2),YC(1),
  #            lty=4,col="blue")
  #   segments(XC((Raxis-RL)/RS+Cgap/2),YC(0),XC((Raxis-RL)/RS+Cgap/2),YC(1),
  #            lty=4,col="blue")
  # }
  #####
  lines(c(XC(-1-Cgap/2),XC(-Cgap/2)),c(YC(0),YC(0)),lty=1)
  lines(c(XC(-Cgap/2),XC(-Cgap/2)),c(YC(0),YC(1)),lty=1)
  lines(c(XC(1+Cgap/2),XC(Cgap/2)),c(YC(0),YC(0)),lty=1)
  lines(c(XC(Cgap/2),XC(Cgap/2)),c(YC(0),YC(1)),lty=1)
  # etiquetas
  text(XC(-0.5-Cgap/2), YC(1), Llab, pos=3)
  text(XC(0.5+Cgap/2), YC(1), Rlab, pos=3)
  text(XC(0), YC(1), Clab, pos=3)
  Ci <- length(Center)
  for (i in 0:(Ci-1)) { 
    if ((i%%Cstep)==0) { text(XC(0), YC(i/Ci+Cadj), paste(Center[i+1]), cex=Csize ,pos=3) }
  }
  # text(XC(-(Laxis-LR)/LS-Cgap/2),YC(rep(0,LI)),
  #      paste(formatC(Laxis,format=AxisFM,big.mark=AxisBM,big.interval=AxisBI)), pos=1)
  # text(XC((Raxis-RL)/RS+Cgap/2),YC(rep(0,RI)),
  #      paste(formatC(Raxis,format=AxisFM,big.mark=AxisBM,big.interval=AxisBI)), pos=1)
  # texto principal (encima del marco)
  if (length(main)>0) { text(XC(0), YC(1.1), main, pos=3) }
  # dibujar rectángulos
  VB <- 0:(Ci-1)/Ci
  VT <- 1:Ci/Ci
  LeftP <- -(Left-LR)/LS-Cgap/2
  rect(XC(LeftP),YC(VB),XC(rep(-Cgap/2,Ci)),YC(VT),col=Lcol,density=Ldens)
  RightP <- (Right-RL)/RS+Cgap/2
  rect(XC(rep(Cgap/2,Ci)),YC(VB),XC(RightP),YC(VT),col=Rcol,density=Rdens)
}
