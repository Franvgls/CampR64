#' Radio de la esfera con la que el CAMP calcula el recorrido de los lances
#'
#' El CAMP calcula el recorrido entre largada y virada sobre una esfera en la que un minuto
#' de arco de círculo máximo mide exactamente una milla náutica (1852 m), es decir, con radio
#' \code{1852*60*180/pi} = 6 366 707 m. Es un radio fijo, igual en todas las zonas
#' (Porcupine, Cantábrico, Golfo de Cádiz), no depende de la latitud de la campaña.
#' Comprobado con la campaña N26: con este radio 113 de 126 lances coinciden al metro con el
#' recorrido del CAMP; los demás son lances con el recorrido desajustado respecto a sus posiciones.
#' @keywords internal
#' @noRd
.R_CAMP64<-1852*60*180/pi

#' Distancia entre largada y virada con el mismo criterio que el CAMP
#'
#' Fórmula de Haversine (\code{geosphere::distHaversine}) sobre la esfera de radio
#' \code{.R_CAMP64} (1' = 1 milla náutica).
#' @param p1,p2 matrices o data.frames de dos columnas (longitud, latitud) en grados decimales
#' @return distancia en metros
#' @keywords internal
#' @noRd
.dist_camp64<-function(p1,p2) {
  geosphere::distHaversine(p1,p2,r=.R_CAMP64)
}
