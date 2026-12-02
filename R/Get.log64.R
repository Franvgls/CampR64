#' Lee el fichero de log de maniobras del PescaWin (LOG_XXX.csv)
#'
#' Función auxiliar para el PescaWin:
#' Lee el log de maniobras que el PescaWin graba en el ordenador del barco durante la
#' campaña, con una fila por maniobra y lance (LARGADA, FIRME, En el fondo, VIRADA,
#' Abandona fondo) y su hora, posición, profundidad, rumbo y velocidad. El fichero no tiene
#' cabecera y a lo largo de una misma campaña puede cambiar de formato (campos con y sin
#' comillas, horas "7:31:00" o "07:31:00", fechas con año de dos o cuatro cifras): la función
#' lo normaliza todo. Solo existe en Porcupine y el Cantábrico; en el Golfo de Cádiz el
#' PescaWin no graba log.
#' @param camp Campaña: Demersales "NXX", Porcupine "PXX"
#' @param zona Elige el directorio de marcas del PescaWin si `folder=NA`: Cantábrico "cant", Porcupine "porc"
#' @param dns Elige la raíz del PescaWin si `folder=NA`: "local" "c:/gps/", "serv" "z:/gps/". Se pueden cambiar con `options(CampR64.gps.local=...)` y `options(CampR64.gps.serv=...)`
#' @param FileLog Prefijo(s) del fichero de log: se lee `paste0(folder,FileLog,camp,".csv")` con el primer prefijo para el que exista el fichero (por defecto "LOG_" y "log", p.ej. LOG_N26.csv o logN26.csv)
#' @param folder Directorio del fichero de log. Si NA la raíz según `dns` más "mrk/norte/" o "mrk/porc/" según `zona`
#' @return data.frame con lance, fecha (Date), maniobra, hora (POSIXct con fecha y hora), lat y long (grados decimales con signo), prof, rumbo y vel tal y como vienen en el log. Las filas que no se pueden interpretar se descartan con un aviso
#' @seealso \link{qclog.camp64}, \link{Get.arte64}
#' @examples
#' \dontrun{
#' Get.log64("N26","cant")
#' Get.log64("N26",folder="d:/campañas/N26/")
#' }
#' @family PescaWin
#' @export
Get.log64<-function(camp,zona="cant",dns=c("local","serv"),FileLog=c("LOG_","log"),folder=NA) {
  if (length(camp)>1) stop("Seleccionada más de una campaña, sólo se puede pasar una")
  if (tolower(substr(zona,1,4))=="arsa") stop("En el Golfo de Cádiz el PescaWin no graba log de maniobras")
  folder<-.gps_folder64(zona,match.arg(dns),folder)
  fichs<-paste0(folder,FileLog,camp,".csv")
  fich<-fichs[file.exists(fichs)][1]
  if (is.na(fich)) stop("No existe el fichero de log: ",paste(fichs,collapse=" ni "))
  .read_log64(fich)
}

#' Interpreta un fichero de log del PescaWin
#' @param fich ruta del fichero
#' @keywords internal
#' @noRd
.read_log64<-function(fich) {
  lin<-readLines(fich,encoding="latin1",warn=FALSE)
  lin<-iconv(lin,"latin1","UTF-8",sub="?")
  lin<-lin[nzchar(trimws(lin))]
  # Campos separados por comas, con o sin comillas; se quitan todas las comillas
  # (alguna línea trae restos de la siguiente pegados, p.ej. 3.0"71")
  campos<-strsplit(gsub("\"","",lin),",",fixed=TRUE)
  ok<-lengths(campos)>=6
  if (any(!ok)) warning(sum(!ok)," líneas de ",basename(fich)," con menos de 6 campos se descartan: ",
                        paste(utils::head(which(!ok),10),collapse=","),call.=FALSE)
  campos<-lapply(campos[ok],function(x) c(x,rep(NA,9))[1:9])
  m<-do.call(rbind,campos)
  num<-function(x) suppressWarnings(as.numeric(trimws(x)))
  # Posición: 42°15.193'N, el símbolo de grado puede llegar como cualquier carácter
  coord<-function(x) {
    r<-regmatches(x,regexec("^\\s*(\\d+)\\D+(\\d+(?:\\.\\d*)?)'?\\s*([NSEW])",x,perl=TRUE))
    vapply(r,function(p) {
      if (length(p)<4) return(NA_real_)
      v<-as.numeric(p[2])+as.numeric(p[3])/60
      if (p[4] %in% c("S","W")) -v else v
    },numeric(1))
  }
  fecha<-as.Date(trimws(m[,2]),format="%d/%m/%Y")
  y<-as.integer(format(fecha,"%Y"))
  corta<-!is.na(y) & y<100   # 13/10/26 leído como año 26
  fecha[corta]<-as.Date(sprintf("%04d-%s",y[corta]+2000L,format(fecha[corta],"%m-%d")))
  hora<-as.POSIXct(paste(fecha,trimws(m[,4])),format="%Y-%m-%d %H:%M:%S",tz="UTC")
  sinseg<-is.na(hora)
  hora[sinseg]<-as.POSIXct(paste(fecha[sinseg],trimws(m[sinseg,4])),format="%Y-%m-%d %H:%M",tz="UTC")
  log<-data.frame(lance=num(m[,1]),fecha=fecha,maniobra=trimws(m[,3]),hora=hora,
                  lat=coord(m[,5]),long=coord(m[,6]),prof=num(m[,7]),rumbo=num(m[,8]),vel=num(m[,9]),
                  stringsAsFactors=FALSE)
  malas<-is.na(log$lance) | is.na(log$hora) | is.na(log$lat) | is.na(log$long)
  if (any(malas)) warning(sum(malas)," filas de ",basename(fich)," sin lance, hora o posición interpretables se descartan (líneas ",
                          paste(utils::head(which(ok)[malas],10),collapse=","),")",call.=FALSE)
  log<-log[!malas,]
  rownames(log)<-NULL
  log
}
