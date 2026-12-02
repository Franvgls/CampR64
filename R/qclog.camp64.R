#' Compara los datos de los lances del CAMP con el log de maniobras del PescaWin
#'
#' Control de calidad: contrasta, lance a lance, las posiciones, horas y fecha tecleadas
#' en el CAMP (lanceXXX.dbf) con las que el PescaWin grabó automáticamente en el log de
#' maniobras del barco (LOG_XXX.csv, ver \link{Get.log64}). La pesca se cuenta desde
#' FIRME, así que la largada del CAMP (\code{hora_l}, \code{latitud_l}, \code{longitud_l})
#' se compara con la maniobra FIRME del log y la virada con VIRADA (no con LARGADA, que es
#' el momento en que se echa la red al agua).
#'
#' Detecta sobre todo errores de tecleo en posiciones y horas, que \link{qcdistlan.camp64}
#' no puede ver si el recorrido se calculó con la misma posición equivocada (p.ej. en N26
#' la longitud de virada del lance 113, tecleada 3.0301 en lugar de 3.0360). También avisa
#' de incoherencias del propio log (falta FIRME o VIRADA, horas fuera de orden, maniobras
#' repetidas) y de lances que están en uno y no en el otro.
#'
#' La distancia entre FIRME y VIRADA se calcula igual que el recorrido del CAMP
#' (Haversine con 1' = 1 milla náutica, ver \link{qcdistlan.camp64}). La velocidad y el rumbo
#' del log se calculan a partir de las posiciones y horas de FIRME y VIRADA, no de las
#' lecturas instantáneas del log, que se ven afectadas por las maniobras de largada y
#' virada y por el estado de la mar. Por eso la velocidad se marca solo con diferencias
#' claras (\code{umbral.vel}) y el rumbo se da como referencia, sin marcarlo.
#'
#' @param camp Campaña: Demersales "NXX", Porcupine "PXX"
#' @param zona "cant" Cantábrico o "porc" Porcupine. En el Golfo de Cádiz ("arsa") no hay log de maniobras
#' @param dns Origen de los datos del CAMP y raíz del PescaWin: "local" o "serv"
#' @param FileLog Prefijo(s) del fichero de log, ver \link{Get.log64}
#' @param folder Directorio del fichero de log. Si NA, "c:/gps/mrk/norte/" o "c:/gps/mrk/porc/" (o "z:/gps/..." con `dns="serv"`) según `zona`, ver \link{Get.log64}
#' @param lan Lance o lances a revisar; si NA todos
#' @param todos Si FALSE (por defecto) devuelve solo los lances con algún problema; si TRUE todos
#' @param umbral.pos Distancia en metros entre la posición del CAMP y la del log a partir de la cual se marca el lance (por defecto 100 m)
#' @param umbral.min Diferencia en minutos entre las horas del CAMP y las del log a partir de la cual se marca el lance (por defecto 2; el CAMP guarda la hora sin segundos)
#' @param pc.error Diferencia en % entre el recorrido del CAMP y la distancia FIRME-VIRADA del log a partir de la cual se marca el lance
#' @param umbral.vel Diferencia en nudos entre la velocidad del CAMP y la calculada con el log (distancia/tiempo entre FIRME y VIRADA) a partir de la cual se marca el lance (por defecto 0.2)
#' @return data.frame (con \code{todos=FALSE} solo los lances con problemas) con: lance, validez,
#'   \code{d.pos.l} y \code{d.pos.v} (metros entre la posición de largada del CAMP y FIRME del log, y entre las de virada),
#'   \code{lat.l.log}, \code{long.l.log}, \code{lat.v.log}, \code{long.v.log} (posiciones del log en el formato del CAMP, grados.minutos, para corregir directamente),
#'   \code{d.hora.l} y \code{d.hora.v} (minutos CAMP - log), \code{mins} y \code{mins.log} (duración),
#'   \code{recorrido}, \code{dist.log} y \code{error.dist} (%), \code{velocidad}, \code{vel.log},
#'   \code{rumbo}, \code{rumbo.log}, y \code{problema}, con la descripción de lo detectado
#' @seealso \link{Get.log64}, \link{qcdistlan.camp64}
#' @examples
#' \dontrun{
#' qclog.camp64("N26","cant")
#' qclog.camp64("P25","porc",todos=TRUE)
#' qclog.camp64("N26","cant",folder="d:/campañas/N26/")
#' }
#' @family Control de calidad
#' @export
qclog.camp64<-function(camp,zona="cant",dns=c("local","serv"),FileLog=c("LOG_","log"),folder=NA,lan=NA,
                       todos=FALSE,umbral.pos=100,umbral.min=2,pc.error=2,umbral.vel=0.2) {
  if (length(camp)>1) stop("Seleccionada más de una campaña, sólo se puede pasar una")
  dns<-match.arg(dns)
  log<-Get.log64(camp,zona,dns,FileLog=FileLog,folder=folder)
  lances<-readCampDBF("lance",zona,camp,dns)
  names(lances)<-tolower(names(lances))
  lances$lance<-as.numeric(lances$lance)
  if (!any(is.na(lan))) {
    lances<-lances[lances$lance %in% lan,]
    log<-log[log$lance %in% lan,]
  }
  # Posiciones del CAMP (grados.minutos) a grados decimales con signo
  hemi<-function(x,def) if (is.null(x)) rep(def,nrow(lances)) else ifelse(is.na(x) | trimws(x)=="",def,toupper(trimws(x)))
  sg<-function(x,h) ifelse(h %in% c("S","W"),-1,1)*gradec(x)
  camp.l<-cbind(sg(lances$longitud_l,hemi(lances$ewl,"W")),sg(lances$latitud_l,hemi(lances$nsl,"N")))
  camp.v<-cbind(sg(lances$longitud_v,hemi(lances$ewv,"W")),sg(lances$latitud_v,hemi(lances$nsv,"N")))
  hm2min<-function(h) (trunc(h)+(h-trunc(h))/.6)*60
  # Maniobras del log por lance: primera FIRME y última VIRADA
  man<-toupper(log$maniobra)
  pick<-function(l,mn,last=FALSE) {
    i<-which(log$lance==l & man==mn)
    if (length(i)==0) return(NA_integer_)
    if (last) i[length(i)] else i[1]
  }
  res<-vector("list",nrow(lances))
  for (k in seq_len(nrow(lances))) {
    l<-lances$lance[k]
    prob<-character(0)
    iL<-pick(l,"LARGADA"); iF<-pick(l,"FIRME"); iV<-pick(l,"VIRADA",last=TRUE)
    for (mn in c("LARGADA","FIRME","VIRADA")) {
      n<-sum(log$lance==l & man==mn)
      if (n>1) prob<-c(prob,paste0("log: ",n," ",mn))
    }
    if (!any(log$lance==l)) prob<-c(prob,"no está en el log")
    else {
      if (is.na(iF)) prob<-c(prob,"log: falta FIRME")
      if (is.na(iV)) prob<-c(prob,"log: falta VIRADA")
    }
    if (!is.na(iL) && !is.na(iF) && log$hora[iF]<log$hora[iL]) prob<-c(prob,"log: FIRME antes de LARGADA")
    if (!is.na(iF) && !is.na(iV) && log$hora[iV]<=log$hora[iF]) prob<-c(prob,"log: VIRADA antes de FIRME")
    r<-data.frame(lance=l,validez=lances$validez[k],d.pos.l=NA_real_,d.pos.v=NA_real_,
                  lat.l.log=NA_real_,long.l.log=NA_real_,lat.v.log=NA_real_,long.v.log=NA_real_,
                  d.hora.l=NA_real_,d.hora.v=NA_real_,mins=NA_real_,mins.log=NA_real_,
                  recorrido=lances$recorrido[k],dist.log=NA_real_,error.dist=NA_real_,
                  velocidad=lances$velocidad[k],vel.log=NA_real_,rumbo=lances$rumbo[k],rumbo.log=NA_real_,
                  problema=NA_character_)
    r$mins<-round(hm2min(lances$hora_v[k])-hm2min(lances$hora_l[k]),1)
    hlog<-function(i) as.numeric(format(log$hora[i],"%H"))*60+as.numeric(format(log$hora[i],"%M"))+as.numeric(format(log$hora[i],"%S"))/60
    gm<-function(x) {a<-abs(x); round(trunc(a)+(a-trunc(a))*.6,4)}  # grados decimales -> grados.minutos del CAMP
    if (!is.na(iF)) {
      pF<-c(log$long[iF],log$lat[iF])
      r$d.pos.l<-round(.dist_camp64(camp.l[k,],pF))
      r$lat.l.log<-gm(pF[2]); r$long.l.log<-gm(pF[1])
      r$d.hora.l<-round(hm2min(lances$hora_l[k])-hlog(iF),1)
      if (!is.null(lances$fecha) && !is.na(lances$fecha[k]) && as.Date(lances$fecha[k])!=log$fecha[iF])
        prob<-c(prob,paste0("fecha CAMP ",format(as.Date(lances$fecha[k]),"%d/%m/%Y")," log ",format(log$fecha[iF],"%d/%m/%Y")))
    }
    if (!is.na(iV)) {
      pV<-c(log$long[iV],log$lat[iV])
      r$d.pos.v<-round(.dist_camp64(camp.v[k,],pV))
      r$lat.v.log<-gm(pV[2]); r$long.v.log<-gm(pV[1])
      r$d.hora.v<-round(hm2min(lances$hora_v[k])-hlog(iV),1)
    }
    if (!is.na(iF) && !is.na(iV)) {
      r$dist.log<-round(.dist_camp64(pF,pV))
      r$mins.log<-round(as.numeric(difftime(log$hora[iV],log$hora[iF],units="mins")),1)
      if (r$mins.log>0) r$vel.log<-round(r$dist.log/1852/(r$mins.log/60),2)
      r$rumbo.log<-round(geosphere::bearingRhumb(pF,pV))
      if (!is.na(r$recorrido) && r$recorrido>0) r$error.dist<-round((r$recorrido-r$dist.log)*100/r$dist.log,1)
    }
    if (!is.na(r$d.pos.l) && r$d.pos.l>umbral.pos) prob<-c(prob,paste0("posición largada a ",r$d.pos.l," m de FIRME"))
    if (!is.na(r$d.pos.v) && r$d.pos.v>umbral.pos) prob<-c(prob,paste0("posición virada a ",r$d.pos.v," m de VIRADA"))
    if (!is.na(r$d.hora.l) && abs(r$d.hora.l)>umbral.min) prob<-c(prob,paste0("hora largada ",sprintf("%+.1f",r$d.hora.l)," min respecto a FIRME"))
    if (!is.na(r$d.hora.v) && abs(r$d.hora.v)>umbral.min) prob<-c(prob,paste0("hora virada ",sprintf("%+.1f",r$d.hora.v)," min respecto a VIRADA"))
    if (!is.na(r$error.dist) && abs(r$error.dist)>pc.error) prob<-c(prob,paste0("recorrido ",sprintf("%+.1f",r$error.dist),"% respecto al log"))
    if (!is.na(r$vel.log) && !is.na(r$velocidad) && abs(r$velocidad-r$vel.log)>umbral.vel)
      prob<-c(prob,paste0("velocidad ",r$velocidad," kn, log ",sprintf("%.1f",r$vel.log)," kn"))
    if (length(prob)) r$problema<-paste(prob,collapse="; ")
    res[[k]]<-r
  }
  res<-do.call(rbind,res)
  # Lances del log que no están en el CAMP
  extra<-setdiff(unique(log$lance),lances$lance)
  if (length(extra)) {
    ex<-res[rep(1,length(extra)),]; ex[,]<-NA
    ex$lance<-extra; ex$problema<-"está en el log pero no en el CAMP"
    res<-rbind(res,ex)
  }
  res<-res[order(res$lance),]
  rownames(res)<-NULL
  if (todos) res else res[!is.na(res$problema),]
}
