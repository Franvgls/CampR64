#' Directorio de marcas del PescaWin según zona y origen
#'
#' Devuelve el directorio donde el PescaWin guarda los ficheros de la campaña
#' (Arte_XXX.csv, LOG_XXX.csv...): la raíz según \code{dns} ("c:/gps/" en local,
#' "z:/gps/" en el servidor, cambiables con \code{options(CampR64.gps.local=...)} y
#' \code{options(CampR64.gps.serv=...)}) más "mrk/norte/" (Cantábrico), "mrk/porc/"
#' (Porcupine) o "mrk/arsa/" (Golfo de Cádiz). Si se da \code{folder} se usa ese.
#' @param zona "cant", "porc" o "arsa"
#' @param dns "local" o "serv"
#' @param folder directorio explícito; si NA se construye a partir de zona y dns
#' @return ruta del directorio terminada en "/"
#' @keywords internal
#' @noRd
.gps_folder64<-function(zona,dns=c("local","serv"),folder=NA) {
  if (!is.na(folder)) return(paste0(sub("[/\\\\]+$","",folder),"/"))
  dns<-match.arg(dns)
  raiz<-getOption(paste0("CampR64.gps.",dns),ifelse(dns=="local","c:/gps/","z:/gps/"))
  sub<-switch(tolower(substr(zona,1,4)),
              cant="mrk/norte/",
              porc="mrk/porc/",
              arsa="mrk/arsa/",
              stop("zona debe ser 'cant', 'porc' o 'arsa', o indicar folder"))
  paste0(sub("[/\\\\]+$","",raiz),"/",sub)
}
