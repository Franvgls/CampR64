#' Exporta datos de formato CAMP a formato DATRAs HL. Depende de que los códigos Aphia estén correctos en especies.dbf da error si son incompletos
#'
#' Función de Salida de datos a DATRAS:
#' Extrae las características de las capturas por lance para una campaña desde el fichero NTALLxxx.DBF y los transforma en formato DATRAS HL. De momento sólo funciona con peces y en el SPNGFS y SPPORC (Para completar crustáceos y moluscos hay que añadir los AphiaID, y para ARSA añadirlos al especies de ARSA)
#' @param camp Campaña de la que se extraen los datos: año concreto (XX): Demersales "NXX", Porcupine "PXX", Arsa primavera "1XX" y Arsa otoño "2XX"
#' @param zona Elige el origen de las bases de datos: Porcupine "porc", Cantábrico "cant", Golfo de Cádiz "arsa" 
#' @param dns elige datos del ordenador "local" o del servidor "serv" 
#' @param inclSpecie si T incluye el nombre de la especie y el Código, si no sólo el Aphia
#' @param quart si F deja en cada lance el valor del trimestre en que se realizó el lance, si T se deja el que tiene la campaña por defecto, 1 para Arsa 1Q, 3 para Porcupine y 4 para Arsa 4Q y Demersales Northern Shelf
#' @param incl2 Si T (por defecto) incluye los lances especiales (validez 2 y 3), que se envían a DATRAS con HaulVal "A". Si F sólo salen los lances válidos (validez 1). Los lances nulos (validez 0) no salen nunca
#' @param export Si T crea un fichero csv con todos los datos corregidos (APHIAs) en el directorio CAMP donde está el especies.dbf este es importable al especies.dbf con un append from deli with , quitando todos los peces grupo="1"
#' @param SpecVal Código ICES SpecVal de los registros HL. 2 por defecto: información de tallas representativa, todas las especies (se puede hacer subset después). 1 representativa con uso completo en productos, 0 inválida, 3 composición de tallas incompleta, 4 sólo número total, 9 representativa pero no usar en productos DATRAS
#' @param LenMeasType Tipo de medida de talla (1 longitud total, código ICES). -9 si no se informa
#' @param datras Si T devuelve los datos como se descargan de DATRAS con icesDatras: los -9 como NA, para comparar con getDATRAS(). Si F (por defecto) deja los -9 que exige el fichero de envío
#' @return Devuelve un data.table con datos de cada especie en el formato HL de DATRAS. DATRAS requiere que los datos no tengan cabecera y el trimestre sea el que corresponde a la campaña, además de no tener "". Por ello se debe pasar a fichero con la orden: write.table(CAMPtoHH(Xyy,dns),"nombrearchivo.csv",sep=",",quote=F,col.names=F,row.names=F))
#' @examples 
#' \dontrun{
#' CAMPtoHL64("P14","porc","local")
#' }
#' @export
CAMPtoHL64<-function(camp,zona="cant",dns=c("local","serv"),inclSpecie=FALSE,quart=TRUE,incl2=TRUE,export=FALSE,SpecVal=2,LenMeasType=1,datras=FALSE) {
  if (length(camp)>1) {stop("seleccionadas más de una campaña, no se pueden sacar resultados de más de una")}
  DB<-data.table::as.data.table(datlan.camp64(camp,zona,dns,redux=F,incl0 = F,incl2=incl2))
  ntalls <- data.table::as.data.table(readCampDBF("ntall", zona=zona,dns=dns, camp=camp))
  names(ntalls) <- tolower(names(ntalls))  
  # read_dbf_simple() lee los campos de texto del DBF como character: lance y cate
  # llegan como "6", "1"... y formatC(flag="0") rellenaría con espacios ("  6")
  # en vez de ceros ("006"), perdiendo en el cruce con DB todos los lances < 100
  ntalls$lance <- as.integer(ntalls$lance)
  ntalls$cate  <- as.integer(ntalls$cate)
  especies <- data.table::as.data.table(readCampDBF("especies", zona,dns))
  names(especies) <- tolower(names(especies))
  names(especies)<-tolower(names(especies))
  especies<-subset(especies,especies$grupo==1)
  especies<-dplyr::arrange(especies,esp)  
  especies %>% dplyr::mutate_if(is.factor,as.character) -> especies
  especies$especie[1]<-buscaesp64(especies$grupo[1],especies$esp[1],zona,dns)
  if (substr(x=especies$especie[1],start=nchar(especies$especie[1])-3,stop=nchar(especies$especie[1]))==" sp.") {
    especies$especie[1]<-sub(" sp.","",buscaesp64(especies$grupo[1],especies$esp[1],zona,dns),perl=T,useBytes = T)
  }
  if (is.na(especies$aphia[1])) especies$aphia[1]<-worrms::wm_name2id(as.character(especies$especie[1]))
  if (export) {
    for (i1 in 2:nrow(especies)) {
      if (is.na(especies$aphia[i1])) {
        especies$especie[i1]<-buscaesp64(especies$grupo[i1],especies$esp[i1],zona,dns)
        if (substr(x=especies$especie[i1],start=nchar(especies$especie[i1])-3,stop=nchar(especies$especie[i1]))==" sp.") {
          especies$especie[i1]<-sub(" sp.","",buscaesp64(especies$grupo[i1],especies$esp[i1],zona,dns),perl=T,useBytes = T)
        }
        especies$aphia[i1]<-worrms::wm_name2id(especies$especie[i1])
      }
    }
    export_path <- file.path(CampR64_paths[["local"]][[zona]], "peces.csv")
    write.csv(especies, export_path, row.names = FALSE)}
  if (substr(zona,1,4)=="cant") {
    DB$barco=.barco2ices64(DB$barco)
    DB$Survey="SP-NORTH"
    DB$Gear="BAK"
    DB$GearEx=-9
    DB$DoorType=ifelse(DB$barco=="29CD","W","T4")
    if(quart) DB$quarter<-"4"
    DB$lance<-formatC(as.integer(DB$lance),flag="0",width=3)
    ntalls$lance<-formatC(as.integer(ntalls$lance),flag="0",width=3)
    DB$StNo=DB$lance
  }
  if (substr(zona,1,4)=="porc") {
    DB$barco="29VE"
    DB$Survey="SP-PORC"
    DB$Gear="PORB"
    DB$GearEx=-9
    DB$DoorType="P"
    if(quart) DB$quarter<-"3"
    DB$lance<-formatC(as.integer(DB$lance),flag="0",width=2)
    ntalls$lance<-formatC(as.integer(ntalls$lance),flag="0",width=2)
    DB$StNo<-DB$cuadricula
  }
  if (substr(zona,1,4)=="arsa") {
    DB$barco=.barco2ices64(DB$barco)
    DB$Survey="SP-ARSA"
    DB$Gear="BAK"
    DB$GearEx=-9
    DB$DoorType=ifelse(DB$barco=="29CD","W","P")
    if(quart) DB$quarter<-ifelse(substr(camp,1,1)=="1","1","4")
    DB$lance<-formatC(as.integer(DB$lance),flag="0",width=2)
    ntalls$lance<-formatC(as.integer(ntalls$lance),flag="0",width=2)
    DB$StNo=DB$lance
  }
  DB <- as.data.frame(DB)[,c("year","Survey","barco","quarter","Gear","malletas","GearEx","DoorType","lance","StNo")]
  ntalls <- as.data.frame(ntalls)
  fuera <- sort(unique(ntalls$lance[ntalls$grupo == 1 & !ntalls$lance %in% DB$lance]))
  if (length(fuera)>0) {
    lanv <- readCampDBF("lance", zona, camp, dns)
    names(lanv) <- tolower(names(lanv))
    vfuera <- lanv$validez[match(as.integer(fuera), as.integer(lanv$lance))]
    message("Lances con tallas en ntall que no salen en HL (lance:validez): ",
            paste0(as.integer(fuera), ":", vfuera, collapse = ", "),
            if (!incl2 && any(as.integer(vfuera) > 1, na.rm = TRUE)) "\nLos de validez >1 se incluyen con incl2=TRUE; los de validez 0 son lances nulos" else "")
  }
  ntalls <- ntalls[ntalls$lance %in% DB$lance, , drop=FALSE]
  ntalls <- ntalls[ntalls$grupo == 1, , drop=FALSE]
  ntalls$SubFact <- round(ntalls$peso_gr/ntalls$peso_m, 4)
  ntalls <- data.table::as.data.table(ntalls)
  ntalls <- as.data.frame(ntalls)
  dumb <- aggregate(numer ~ lance + esp + sexo + cate, data=ntalls, FUN=sum)
  names(dumb)[names(dumb)=="numer"] <- "NoMeas"
  dumb <- as.data.frame(dumb)[, c("lance","esp","sexo","cate","NoMeas")]
  ntallsdumb<-merge(ntalls,dumb,all.x=TRUE)
  ntallsdumb$SpecCode<-as.character(especies$aphia[match(ntallsdumb$esp,especies$esp)])
  ntallsdumb$Specie<-as.character(especies$especie[match(ntallsdumb$esp,especies$esp)])
  ntallsdumb$med<-as.character(especies$med[match(ntallsdumb$esp,especies$esp)])
  ntallsdumb$incr<-as.character(especies$increm[match(ntallsdumb$esp,especies$esp)])
  ntallsdumb$LngtCode<-NA
  ntallsdumb$LngtCode[ntallsdumb$med==1]<-"1"
  ntallsdumb$LngtCode[ntallsdumb$med==2]<-"."
  ntallsdumb$LngtCode[ntallsdumb$incr==5]<-"0"
  DB1<-merge(ntallsdumb,data.table::as.data.table(DB),all.x=T,by="lance")
  DB1$Sex<-as.character(factor(DB1$sexo,levels=as.character(1:3),labels=c("M","F","U")))
  if (inclSpecie==T) {
    HL_north<-data.table::data.table(RecordType="HL",Survey=DB1$Survey,Quarter=DB1$quarter,Country="ES",Ship=DB1$barco,Gear=DB1$Gear,
                                     SweepLngt=DB1$malletas,GearEx=DB1$GearEx,DoorType=DB1$DoorType,StNo=DB1$StNo,
                                     HaulNo=DB1$lance,Year=DB1$year,SpecCodeType="W",SpecCode=DB1$SpecCode,
                                     specie=DB1$Specie,SpecVal=SpecVal,Sex=DB1$Sex,TotalNo=round(DB1$NoMeas*DB1$SubFact,2),
                                     CatIdentifier=DB1$cate,NoMeas=DB1$NoMeas,SubFactor=DB1$SubFact,SubWgt=DB1$peso_m,
                                     CatCatchWgt=DB1$peso_gr,LngtCode=DB1$LngtCode,LngtClass=DB1$talla,
                                     HLNoAtLngt=DB1$numer,DevStage=-9,LenMeasType=LenMeasType,
                                     DateofCalculation=format(Sys.Date(), "%Y%m%d"),Valid_Aphia=DB1$SpecCode)
  }
  else HL_north<-data.table::data.table(RecordType="HL",Survey=DB1$Survey,Quarter=DB1$quarter,Country="ES",Ship=DB1$barco,Gear=DB1$Gear,
                                        SweepLngt=DB1$malletas,GearEx=DB1$GearEx,DoorType=DB1$DoorType,StNo=DB1$StNo,
                                        HaulNo=DB1$lance,Year=DB1$year,SpecCodeType="W",SpecCode=DB1$SpecCode,SpecVal=SpecVal,
                                        Sex=DB1$Sex,TotalNo=round(DB1$NoMeas*DB1$SubFact,2),CatIdentifier=DB1$cate,
                                        NoMeas=DB1$NoMeas,SubFactor=DB1$SubFact,SubWgt=DB1$peso_m,
                                        CatCatchWgt=DB1$peso_gr,LngtCode=DB1$LngtCode,LngtClass=DB1$talla,
                                        HLNoAtLngt=DB1$numer,DevStage=-9,LenMeasType=LenMeasType,
                                        DateofCalculation=format(Sys.Date(), "%Y%m%d"),Valid_Aphia=DB1$SpecCode)
  if (any(is.na(HL_north$SpecCode))) {
    HL_north[is.na(HL_north$SpecCode),]
    warning("Algunas especies no tienen código AphiaID, conversión incompleta, revise especies.dbf")
  }
  if (any(is.na(HL_north$Ship))) warning("Barco sin código ICES en camp.dbf, revise el campo barco")
  # Tipos como en DATRAS/icesDatras: columnas numéricas como números (HaulNo, StNo,
  # Quarter, SpecCode... dejan de ser texto); LngtCode sigue como texto si hay "."
  HL_north[] <- lapply(HL_north, function(x) if (is.character(x)) utils::type.convert(x, as.is = TRUE) else x)
  if (datras) HL_north[] <- lapply(HL_north, function(x) if (is.numeric(x)) replace(x, x == -9, NA) else x)
  HL_north[order(HL_north$HaulNo,HL_north$SpecCode,HL_north$LngtClass),]               
}

# Convierte el código de barco del camp.dbf al código ICES (DATRAS) del barco
# MOL -> 29MO (Miguel Oliver, desde 2013), CDS/COR -> 29CD (Cornide de Saavedra),
# VIZ/EZA -> 29VE (Vizconde de Eza). Si ya viene en código ICES se respeta.
.barco2ices64 <- function(barco) {
  b <- toupper(trimws(as.character(barco)))
  out <- rep(NA_character_, length(b))
  out[b %in% c("MOL","29MO")] <- "29MO"
  out[substr(b,1,3) %in% c("CDS","COR") | b %in% c("29CD","29CS")] <- "29CD"
  out[b %in% c("VIZ","EZA","VDE","29VE")] <- "29VE"
  out
}
