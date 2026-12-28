if (!require("openxlsx")) {install.packages("openxlsx")}
library(openxlsx)
paquetes <- c("tidyr")
cargar_paquetes(paquetes)

procesar_gs1 <- function(id_archivo,archivo=NULL){
  if(is.null(archivo)){
    archivo <- airtable_getrecordslist("archivos",Sys.getenv("AIRTABLE_RIR_BASE"),paste0("id_archivo='",id_archivo,"'"))[[1]]
  }
  
  if(archivo$fields$tipo=="GS1"){
    data <- read.xlsx(archivo$fields$archivo[[1]]$url)
    data$Código.Interno <- as.character(data$Código.Interno)
    if(length(data)==25){
      for(i in 1:length(data$ID)){
        
        producto <- airtable_getrecordslist("productos",Sys.getenv("AIRTABLE_CES_BASE"),
                                            paste0("sku='",data[i,]$Código.Interno,"'"),c("sku","gs1_code","codigo_completo_gs1"))
        
        if(length(producto)==0){
          print(paste0("No se encontro el producto ", data[i,]$Código.Interno))
          next
        }else{
          producto <- producto[[1]]
        }
        if(!is.null(producto$fields$codigo_completo_gs1)){
          if(producto$fields$codigo_completo_gs1 == data[i,]$Código.Completo){
            next
          }else{
            print(paste0("Se actualizara el codigo gs1 de ",producto$fields$sku," de ",producto$fields$codigo_completo_gs1, " a ", data[i,]$Código.Completo))
          }
        }
        if(data[i,]$Código.Interno != producto$fields$sku){
          print(paste0("Hubo un error:",data[i,]$Código.Interno," se obtuvo ",producto$fields$sku," "))
        }
        #producto <- airtable_getrecordslist("productos",Sys.getenv("AIRTABLE_CES_BASE"),paste0("sku=",data[i,]$Código.Interno),c("sku"))[[1]]
        fields <- list(
          'gs1_code' =paste0(data[i,]$Consecutivo,data[i,]$Dígito.Verificador),
          #'codigo_consecutivo_gs1'=paste0("0",data[i,]$Consecutivo),
          'codigo_completo_gs1'=data[i,]$Código.Completo
        )
        airtable_updatesinglerecord(fields,"productos",Sys.getenv("AIRTABLE_CES_BASE"),producto$id)
        
      }
      airtable_updatesinglerecord(list('Status'="Procesado"),"archivos",Sys.getenv("AIRTABLE_RIR_BASE"),archivo$id)
    }
  }
  
} 

procesar_archivos <- function(){
  archivos_pendientes <- airtable_getrecordslist("archivos",Sys.getenv("AIRTABLE_RIR_BASE"),"Status='Pendiente'")
  if(length(archivos)!=0){
    for(archivo in archivos_pendientes){
      if(archivo$fields$tipo=='GS1'){
        procesar_gs1(archivo$fields$id_archivo,archivo)
      }
    }
  }
}