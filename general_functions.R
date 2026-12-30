paquetes <- c("tidyr")

cargar_paquetes <- function(paquetes) {
  for (pkg in paquetes) {
    if (!pkg %in% loadedNamespaces()) {
      if (!requireNamespace(pkg, quietly = TRUE)) {
        install.packages(pkg)
      }
      library(pkg, character.only = TRUE)
    }
  }
}

cargar_paquetes(paquetes)

siguiente_dia_habil <- function(fecha) {
  while (as.POSIXlt(fecha)$wday %in% c(0, 6)) { # 0 = domingo, 6 = sábado
    fecha <- fecha + 1
  }
  return(fecha)
}

generar_qr_imagen <- function(link_qr,sp,nombre_producto,recordid,instructivo=NULL,link_barras="",sp_padre=''){
  renderform_api_key  <- Sys.getenv("RENDERFORM_API_KEY")
  renderform_template_id <- "faulty-foxes-sting-lazily-1437"
  renderform_url <- "https://api.renderform.io/api/v2/render"
  if(str_detect(sp,"SC")){
    nombre_producto <- paste0(nombre_producto," *")
  }
  body <- list(
    template = renderform_template_id,
    data = list(
      "id_solicitud.text" = sp,
      "descripcion.text"= nombre_producto,
      "codigo_barras.src"= link_qr,
      "instructivo.text"=instructivo
    )
  )
  if(!is.null(instructivo)){
    renderform_template_id <- "silly-dingos-agree-hourly-1531"
    body <- list(
      template = renderform_template_id,
      data = list(
        "id_solicitud.text" = sp,
        "descripcion.text"= nombre_producto,
        "codigo_barras.src"= link_qr,
        "instructivo.text"=instructivo,
        "codigo_128.src"=link_barras,
        "nombre_producto.text"=sp_padre
      )
    )
  }
  response <- request(renderform_url) %>%
    req_headers("Content-Type" = "application/json") %>%
    req_headers("x-api-key" = renderform_api_key) %>%
    req_body_json(body) %>%
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() %>% 
    resp_body_json()
  #airtable_updatesinglerecord(list('qr_image'=list(list('url'=response$href))),"solicitudes_produccion",Sys.getenv("AIRTABLE_CES_BASE"),recordid)
  
  if(last_response()$status_code %in% c(199:299)){
    return(response$href)
  }else{
    print(paste0("Ocurrio un problema al subirla imagen: ",sp))
    return(NULL)
  }
}

header_json <- function(headers) {
  tryCatch(
    jsonlite::toJSON(as.list(headers), auto_unbox = TRUE, null = "null"),
    error = function(e) {
      tryCatch(
        jsonlite::toJSON(unclass(headers), auto_unbox = TRUE, null = "null"),
        error = function(e) {
          jsonlite::toJSON(capture.output(print(headers)),
                           auto_unbox = TRUE)
        }
      )
    }
  )
}

guardar <- function(origen="", resp, req, con, func, tabla){
  tryCatch(expr={
    logs <- tibble(time=format(Sys.time(), "%Y-%m-%d %H:%M:%S"),rspns=toJSON(resp_body_json(resp)),
                   url=resp$url, status=resp$status_code, header =header_json(req),
                   request=toJSON(req$body$data),funcion=func, origenes=origen)
    insertar_fila(con, tabla, logs)
  },
  error=function(er){
    print(er)
    tabla <- tibble(time=format(Sys.time(), "%Y-%m-%d %H:%M:%S"),rspns=toJSON(resp_body_json(resp)),
                    url=resp$url,status=resp$status_code,header =toJSON(req$headers),
                    request=toJSON(req$body$data), funciones=func,origenes=origen)
    saveRDS(tabla,"api_logs.RDS",compress = FALSE)
    print("Ocurrio un error al en la conexion")
  })
}

registrar_producto <- function(producto,venta_producto){
  mensajes_enviar <- list()
  pausar <- list()
  orden_venta <- airtable_getrecorddata_byid(venta_producto$fields$ordenes_venta[[1]],"ordenes_venta",Sys.getenv("AIRTABLE_CES_BASE"))
  fields <- list()
  # Mercado Libre rnd sin fecha de envio: se omite (sin SP ni transaccion) y queda
  # sin vp_revisada para que se intente de nuevo en la siguiente corrida
  if(length(orden_venta$fields$canal_venta)!=0 && orden_venta$fields$canal_venta=="mercadolibrernd"){
    if(ml_sin_fecha_envio(orden_venta$fields$id_origen,get_active_token())){
      print(paste0("-Se omite por no tener fecha de envio en ML: ",orden_venta$fields$id_origen))
      return(0)
    }
  }
  # if(orden_venta$fields$canal_venta == "shprndmx" && str_detect(tolower(producto$fields$id_productos),"escritorio de altura ajustable en escuadra base negro")){
  #   return(0)
  # }
  # if(orden_venta$fields$canal_venta== "amazonrnd"){
  #   no_subir <- c(10115, 10110, 10096, 10112, 10108, 10102, 10098, 10111, 
  #     10114, 10100, 10295, 10099, 10104, 10103, 10095, 10116)
  #   if(producto$fields$id_productos %in% no_subir){
  #     mensaje_advertencia <- paste0(orden_venta$fields$id_ordenes_venta, ": Esta venta se registro con un producto erroneo\n",
  #                                   "Hay que revisar sus solicitudes")
  #     enviar_mensaje_slack(Sys.getenNov("SLACK_STOCK_URL"),mensaje_advertencia)
  #   }
  # }
  if(!str_detect(tolower(producto$fields$id_productos),"10700")  & !str_detect(tolower(producto$fields$id_productos),"10011") & !str_detect(tolower(producto$fields$id_productos),"personalizado")){
    if(length(producto$fields$paquetes) != 0){
      if(length(producto$fields$item_produccion)!=0){
        if(producto$fields$cantidad_disponible_navex93 < venta_producto$fields$cantidad){
          tipo_empaque <- "estándar"
          if(venta_producto$fields$cantidad >= 5){
            if(is.null(producto$fields$no_empaque_ligero)){
              tipo_empaque <- "tarima"
            }
          }
          if(!is.null(orden_venta$fields$entrega_qro) || !is.null(orden_venta$fields$entrega_cdmx)){
            if(is.null(producto$fields$no_empaque_ligero)){
              tipo_empaque <- "ligero"
            }
          }
          ov <- ""
          if(is.null(orden_venta$fields$id_origen)){
            ov <- orden_venta$fields$id_ordenes_venta
          }
          fields <- list(
            "comentarios"= paste0(ov,orden_venta$fields$id_origen," creada mediante R ", orden_venta$field$ml_pack_id),
            "cantidad"=venta_producto$fields$cantidad,
            "producto"=list(producto$id),
            "venta_producto"=list(venta_producto$id),
            "tipo_empaque"=tipo_empaque,
            "origen"="pedido",
            "fecha_solicitud"=Sys.time()-6*3600
          )
          if(str_detect(producto$fields$id_productos,"tablero")&length(producto$fields$archivo_cnc_corte)!=0){
            fields$guias_verificadas <- T
          }
          if(orden_venta$fields$canal_venta=="mercadolibrernd"){
            ml_token <- get_active_token()
            ml_order <- get_mlorder_byid(orden_venta$fields$id_origen,ml_token)
            if(!is.null(ml_order$shipping$id)){
              ml_shipping <- get_dir_mlorder(ml_order,ml_token)
              
              if(ml_shipping$logistic$mode == "me2"){
                envio <- ml_obtener_sla_envio(ml_order$shipping$id,ml_token)
                fecha <- as.POSIXct(envio[["expected_date"]][1], format = "%Y-%m-%dT%H:%M:%S")
                if(is.null(fecha)){
                  fields <- append(fields,list('prioridad'="8 - Antes de las 12"))
                  dia_sp <- calcular_fecha_envio(ml_shipping)
                  fields$comentarios <- paste0("AGENCIA: ",format(dia_sp, "%Y-%m-%d")," ",fields$comentarios)
                }else{
                  fields <- append(fields,list('prioridad'=prioridad_agencia(fecha+6*3600)))
                  fields$comentarios <- paste0("AGENCIA: ",fecha," ",fields$comentarios)
                }
                
              } else{
                fields <- append(fields,list('prioridad'="2 - Media Alta"))
              }
            }else{
              fields <- append(fields,list('prioridad'="2 - Media Alta"))
            }
          }
          if(length(orden_venta$fields$canal_venta)!=0){
            if(orden_venta$fields$canal_venta=="shprndmx"){
              fields <- append(fields,list('prioridad'="1 - Media"))
            }
            if(orden_venta$fields$canal_venta=="amazonrnd" | orden_venta$fields$canal_venta=="amazonasm"){
              if(!is.null(orden_venta$fields$comentarios)){
                if(str_detect(orden_venta$fields$comentarios, "Easy Ship")){
                  fields <- append(fields,list('prioridad'="8 - Antes de las 12"))
                }
                else{
                  fields <- append(fields,list('prioridad'="7 - Extrema"))
                }
              }else{
                fields <- append(fields,list('prioridad'="7 - Extrema"))
              }
            }
            if(orden_venta$fields$canal_venta=="walmartrnd" || orden_venta$fields$canal_venta=="coppel"){
              fields <- append(fields,list('prioridad'="7 - Extrema"))
            }
            if(orden_venta$fields$canal_venta=="drsrnd"){
              fields <- append(fields,list('prioridad'="3 - Alta"))
            }
            if(orden_venta$fields$canal_venta=="directa"){
              fields <- append(fields,list('prioridad'="1 - Media"))
            }
            todas <- c("directa","drsrnd","walmartrnd","mercadolibrernd","amazonrnd","coppel","amazonasm","shprndmx")
            if(!orden_venta$fields$canal_venta %in% todas){
              fields <- append(fields,list('prioridad'="1 - Media"))
            }
          }else{
            fields <- append(fields,list('prioridad'="1 - Media"))
          }
          aux <- airtable_createrecord(fields,"solicitudes_produccion",Sys.getenv("AIRTABLE_CES_BASE"))
          
          print(paste0("-Las solicitudes de la venta producto : ", venta_producto$fields$id_ventas_producto, " se registro exitosamente"))
          if(!is.null(aux)){
            pedir_piezas(aux)
            link_qr <- aux$fields$barcode_link
            if(is.null(link_qr)){
              link_qr <- paste0("https://barcodeapi.org/api/qr/",aux$fields$id_solicitud,"%7C",aux$id)
            }
            link_qr <- sub("#", "%23", link_qr, fixed = TRUE)
            
            sp <- aux$fields$id_solicitud
            nombre_producto <- paste0(aux$fields$producto_solicitado,".")
            url_etiqueta <- generar_qr_imagen(link_qr ,sp,nombre_producto,aux$id)
            airtable_updatesinglerecord(list('qr_image' = list(list('url'= url_etiqueta))),
                                        'solicitudes_produccion',Sys.getenv("AIRTABLE_CES_BASE"),aux$id)
            if(!last_response()$status_code %in% c(199:299)){
              mensaje <- paste0("No se subio la etiqueta: ",sp,
                                "\nlast_response() %>% resp_body_json():\n",
                                toJSON(last_response() %>% resp_body_json()),
                                "last_request()$body:\n",
                                toJSON(last_request()$body) )
              enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje)
            }
            pedir_empaque(aux)
            airtable_updatesinglerecord(list("vp_revisada"=TRUE),"ventas_producto",Sys.getenv("AIRTABLE_CES_BASE"),venta_producto$id)
          }
          
        }else{
          ov <- ""
          if(is.null(orden_venta$fields$id_origen)){
            ov <- orden_venta$fields$id_ordenes_venta
          }
          fields <- list(
            'tipo'='reserva',
            "producto"=list(producto$id),
            "ventas_producto"=list(venta_producto$id),
            "comentarios"= paste0(ov,orden_venta$fields$id_origen," creada mediante R ", orden_venta$field$ml_pack_id),
            "ubicacion"="navex93",
            "cantidad"=venta_producto$fields$cantidad
          )
          aux <- airtable_createrecord(fields,"transacciones_almacen",Sys.getenv("AIRTABLE_CES_BASE"))
          print(paste0("-Se registro exitosamente el proceso necesario para el producto"))
          print(paste0("-",venta_producto$fields$id_ventas_producto))
          if(!is.null(aux)){
            airtable_updatesinglerecord(list("vp_revisada"=TRUE),"ventas_producto",Sys.getenv("AIRTABLE_CES_BASE"),venta_producto$id)
          }else{
            print(paste0("-Revisar la venta producto: ",venta_producto$fields$id_ventas_producto))
            print(154)
            return(1)
          }
        }
        
      }else{
        for(parte in producto$fields$paquetes){
          #print(parte)
          aux_parte <- airtable_getrecorddata_byid(parte,"tblugSFaPSzMDlITS",Sys.getenv("AIRTABLE_CES_BASE")) 
          #aux_parte <- airtable_getrecorddata_byid(parte,"tblugSFaPSzMDlITS",Sys.getenv("AIRTABLE_RIR_BASE"))
          if(!is.null(aux_parte$fields$paquete)){
            
            parte_producto <- airtable_getrecorddata_byid(aux_parte$fields$paquete[[1]],"productos",Sys.getenv("AIRTABLE_CES_BASE"))
            
            # if(parte_producto$fields$sku==10698){
            #   parte_producto <- airtable_getrecordslist("productos",Sys.getenv("AIRTABLE_CES_BASE"),paste0("sku=",10006 ))[[1]]
            # }
            # if(parte_producto$fields$sku==10697){
            #   parte_producto <- airtable_getrecordslist("productos",Sys.getenv("AIRTABLE_CES_BASE"),paste0("sku=",10005 ))[[1]]
            # }
            # if(parte_producto$id == "recaLIRarP543DdI5"){
            #   next
            # }
            #parte_producto <- airtable_getrecorddata_byid(aux_parte$fields$parte[[1]],"productos",Sys.getenv("AIRTABLE_RIR_BASE"))
            if(parte_producto$fields$cantidad_disponible_navex93 < venta_producto$fields$cantidad){
              if(!is.null(parte_producto$fields$item_produccion)){
                tipo_empaque <- "estándar"
                if(venta_producto$fields$cantidad >= 5 ){
                  if(is.null(parte_producto$fields$no_empaque_ligero)){
                    tipo_empaque <- "tarima"
                  }
                }
                if(!is.null(orden_venta$fields$entrega_qro) || !is.null(orden_venta$fields$entrega_cdmx)){
                  if(is.null(parte_producto$fields$no_empaque_ligero)){
                    tipo_empaque <- "ligero"
                  }
                }
                ov <- ""
                if(is.null(orden_venta$fields$id_origen)){
                  ov <- orden_venta$fields$id_ordenes_venta
                }
                if(str_detect(tolower(producto$fields$id_productos),"juego") && !str_detect(tolower(parte_producto$fields$id_productos),"caja bulto")){
                  fields[[length(fields) + 1]] <- list(
                    "tabla"="solicitudes",
                    "comentarios"= paste0(ov,orden_venta$fields$id_origen," creada mediante R ", orden_venta$field$ml_pack_id),
                    "cantidad"=venta_producto$fields$cantidad,
                    "producto"=list(producto$id),
                    "venta_producto"=list(venta_producto$id),
                    "tipo_empaque"=tipo_empaque,
                    "origen"="pedido",
                    "fecha_solicitud"=Sys.time()-6*3600
                  )
                }else{
                  fields[[length(fields) + 1]] <- list(
                    "tabla"="solicitudes",
                    "comentarios"= paste0(ov,orden_venta$fields$id_origen," creada mediante R ", orden_venta$field$ml_pack_id),
                    "cantidad"=venta_producto$fields$cantidad*aux_parte$fields$cantidad,
                    "producto"=list(parte_producto$id),
                    "venta_producto"=list(venta_producto$id),
                    "tipo_empaque"=tipo_empaque,
                    "origen"="pedido",
                    "fecha_solicitud"=Sys.time()-6*3600
                  )
                }
                if(!is.null(parte_producto$fields$categoria)){
                  if(parte_producto$fields$categoria == "Empaque"){
                    fields[[length(fields)]]$origen <- "empaque CNC"
                  }
                }
                if(str_detect(parte_producto$fields$id_productos,"tablero")&length(parte_producto$fields$archivo_cnc_corte)!=0){
                  fields[[length(fields)]]$guias_verificadas <- T
                }
                if(orden_venta$fields$canal_venta=="mercadolibrernd"){
                  ml_token <- get_active_token()
                  ml_order <- get_mlorder_byid(orden_venta$fields$id_origen,ml_token)
                  if(!is.null(ml_order$shipping$id)){
                    ml_shipping <- get_dir_mlorder(ml_order,ml_token)
                    if(ml_shipping$logistic$mode == "me2"){
                      fecha <- ml_shipping$lead_time$buffering$date
                      if(is.null(fecha)){
                        fields[[length(fields)]] <- append(fields[[length(fields)]],list('prioridad'="8 - Antes de las 12"))
                        dia_sp <- calcular_fecha_envio(ml_shipping)
                        fields[[length(fields)]]$comentarios <- paste0("AGENCIA: ",format(dia_sp, "%Y-%m-%d")," ",fields[[length(fields)]]$comentarios)
                      }else{
                        fields[[length(fields)]] <- append(fields[[length(fields)]],list('prioridad'=prioridad_agencia(fecha+6*3600)))
                        fields[[length(fields)]]$comentarios <- paste0("AGENCIA: ",format(as.POSIXct(fecha, tz = "UTC"), "%Y-%m-%d")," ",fields[[length(fields)]]$comentarios)
                      }
                      #fields[[length(fields)]] <- append(fields[[length(fields)]],list('prioridad'="8 - Antes de las 12"))
                    } else{
                      fields[[length(fields)]] <- append(fields[[length(fields)]],list('prioridad'="2 - Media Alta"))
                    }
                  }else{
                    fields[[length(fields)]] <- append(fields[[length(fields)]],list('prioridad'="2 - Media Alta"))
                  }
                }
                if(orden_venta$fields$canal_venta=="shprndmx"){
                  fields[[length(fields)]] <- append(fields[[length(fields)]],list('prioridad'="1 - Media"))
                }
                if(orden_venta$fields$canal_venta=="amazonrnd" | orden_venta$fields$canal_venta=="amazonasm"){
                  if(!is.null(orden_venta$fields$comentarios)){
                    if(str_detect(orden_venta$fields$comentarios, "Easy Ship")){
                      fields[[length(fields)]] <- append(fields[[length(fields)]],list('prioridad'="8 - Antes de las 12"))
                    }
                    else{
                      fields[[length(fields)]] <- append(fields[[length(fields)]],list('prioridad'="7 - Extrema"))
                    }
                  }else{
                    fields[[length(fields)]] <- append(fields[[length(fields)]],list('prioridad'="7 - Extrema"))
                  }
                }
                if(orden_venta$fields$canal_venta=="walmartrnd" || orden_venta$fields$canal_venta=="coppel"){
                  fields[[length(fields)]] <- append(fields[[length(fields)]],list('prioridad'="7 - Extrema"))
                }
                if(orden_venta$fields$canal_venta=="drsrnd"){
                  fields[[length(fields)]] <- append(fields[[length(fields)]],list('prioridad'="3 - Alta"))
                }
                if(orden_venta$fields$canal_venta=="directa"){
                  fields[[length(fields)]] <- append(fields[[length(fields)]],list('prioridad'="1 - Media"))
                }
                
              }
              else{
                print("No se registro la solicitud de produccion porque una parte de stock no esta disponible")
                print(venta_producto$fields$id_ventas_producto)
                break
              }
            }
            else{
              ov <- ""
              if(is.null(orden_venta$fields$id_origen)){
                ov <- orden_venta$fields$id_ordenes_venta
              }
              fields[[length(fields) + 1]] <- list(
                "tabla"="transacciones",
                'tipo'='reserva',
                "producto"=list(parte_producto$id),
                "ventas_producto"=list(venta_producto$id),
                "comentarios"= paste0(ov,orden_venta$fields$id_origen," creada mediante R ", orden_venta$field$ml_pack_id),
                "cantidad"=venta_producto$fields$cantidad*aux_parte$fields$cantidad,
                "ubicacion"="navex93"
              )
              
              if(is.null(parte_producto$fields$item_produccion) ){
                cantidad_restante <- parte_producto$fields$cantidad_disponible_navex93 - venta_producto$fields$cantidad
                if(cantidad_restante<=6){
                  mensaje <- paste0("Advertencia: El producto ", parte_producto$fields$id_productos, " solo cuenta con ", 
                                    cantidad_restante, " unidades en Navex\nRevisa")
                  #enviar_mensaje_slack(Sys.getenv("SLACK_STOCK_URL"),mensaje)
                  
                  mensajes_enviar[[length(mensajes_enviar) + 1]] <- mensaje
                  cantidad_jiroba <- parte_producto$fields$cantidad_inventario_jiroba
                  if(cantidad_restante+cantidad_jiroba==0){
                    pausar[[length(pausar)+1]] <-  parte_producto
                    mensajes_enviar[[length(mensajes_enviar)]] <- paste0(mensajes_enviar[[length(mensajes_enviar)]],
                                                                         "\nNO HAY INVENTARIO EN NAVEX Y JIROBA\n*SE PAUSARON LAS PUBLICACIONES EN MERCADO LIBRE Y AMAZON*")
                  }
                  #enviar_email(mensaje,"mauricio@randu.mx")
                  #enviar_email(mensaje,"yatzel@randu.mx")
                }
              }
            }
            
          }
        }
        if(length(fields) == length(producto$fields$paquetes)){
          for(field in fields){
            if(field$tabla == "transacciones"){
              field$tabla <- NULL
              aux <- airtable_createrecord(field,"transacciones_almacen",Sys.getenv("AIRTABLE_CES_BASE"))
            }else{
              field$tabla <- NULL
              aux <- airtable_createrecord(field,"solicitudes_produccion",Sys.getenv("AIRTABLE_CES_BASE"))
              
              if(!is.null(aux)){
                pedir_piezas(aux)
                #pedir_empaque(aux)
                link_qr <- aux$fields$barcode_link
                if(is.null(link_qr)){
                  link_qr <- paste0("https://barcodeapi.org/api/qr/",aux$fields$id_solicitud,"%7C",aux$id)
                }
                link_qr <- sub("#", "%23", link_qr, fixed = TRUE)
                sp <- aux$fields$id_solicitud
                nombre_producto <- paste0(aux$fields$producto_solicitado,".")
                url_etiqueta <- generar_qr_imagen(link_qr ,sp,nombre_producto,aux$id)
                airtable_updatesinglerecord(list('qr_image' = list(list('url'= url_etiqueta))),
                                            'solicitudes_produccion',Sys.getenv("AIRTABLE_CES_BASE"),aux$id)
                if(!last_response()$status_code %in% c(199:299)){
                  mensaje <- paste0("No se subio la etiqueta: ",sp,
                                    "\nlast_response() %>% resp_body_json():\n",
                                    toJSON(last_response() %>% resp_body_json()),
                                    "last_request()$body:\n",
                                    toJSON(last_request()$body) )
                  enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje)
                }
                pedir_empaque(aux)
              }
              
            }
            if(is.null(aux)){
              break
            }
            print(paste0("-Se registro exitosamente el proceso necesario para el producto"))
            print(paste0(venta_producto$fields$id_ventas_producto))
          }
          if(!is.null(aux)){
            airtable_updatesinglerecord(list("vp_revisada"=TRUE),"ventas_producto",Sys.getenv("AIRTABLE_CES_BASE"),venta_producto$id)
            if(length(mensajes_enviar)!=0){
              for(mensaje_stock in mensajes_enviar){
                enviar_mensaje_slack(Sys.getenv("SLACK_STOCK_URL"),mensaje_stock)
              }
              
            }
            if(length(pausar) != 0){
              for(producto_pausar in pausar){
                pausar_todas_publicaciones(producto_pausar)
              }
            }
          }else{
            print(last_response() %>% resp_body_json())
            print(paste0("Revisar la venta producto: ",venta_producto$fields$id_ventas_producto))
            print(101)
            return(1)
            
          }
        }
        else{print("No se registro")
          print(venta_producto$fields$id_ventas_producto)}
      }
      
    }else{
      if(venta_producto$fields$cantidad > producto$fields$cantidad_disponible_navex93){
        if(!is.null(producto$fields$item_produccion)){
          tipo_empaque <- "estándar"
          if(venta_producto$fields$cantidad >= 5){
            if(is.null(producto$fields$no_empaque_ligero)){
              tipo_empaque <- "tarima"
            }
          }
          if(!is.null(orden_venta$fields$entrega_qro) || !is.null(orden_venta$fields$entrega_cdmx)){
            if(is.null(producto$fields$no_empaque_ligero)){
              tipo_empaque <- "ligero"
            }
          }
          ov <- ""
          if(is.null(orden_venta$fields$id_origen)){
            ov <- orden_venta$fields$id_ordenes_venta
          }
          fields <- list(
            "comentarios"= paste0(ov,orden_venta$fields$id_origen," creada mediante R ", orden_venta$field$ml_pack_id),
            "cantidad"=venta_producto$fields$cantidad,
            "producto"=list(producto$id),
            "venta_producto"=list(venta_producto$id),
            "tipo_empaque"=tipo_empaque,
            "origen"="pedido",
            "fecha_solicitud"=Sys.time()-6*3600
          )
          
          if(orden_venta$fields$canal_venta=="mercadolibrernd"){
            ml_token <- get_active_token()
            ml_order <- get_mlorder_byid(orden_venta$fields$id_origen,ml_token)
            if(!is.null(ml_order$shipping$id)){
              ml_shipping <- get_dir_mlorder(ml_order,ml_token)
              if(ml_shipping$logistic$mode == "me2"){
                envio <- ml_obtener_sla_envio(ml_order$shipping$id,ml_token)
                fecha <- as.POSIXct(envio[["expected_date"]][1], format = "%Y-%m-%dT%H:%M:%S")
                #fecha <- ml_shipping$lead_time$buffering$date
                if(is.null(fecha)){
                  fields <- append(fields,list('prioridad'="8 - Antes de las 12"))
                  dia_sp <- calcular_fecha_envio(ml_shipping)
                  fields$comentarios <- paste0("AGENCIA: ",format(dia_sp, "%Y-%m-%d")," ",fields$comentarios)
                }else{
                  fields <- append(fields,list('prioridad'=prioridad_agencia(fecha+6*3600)))
                  fields$comentarios <- paste0("AGENCIA: ",fecha," ",fields$comentarios)
                }
                #fields <- append(fields,list('prioridad'="8 - Antes de las 12"))
              } else{
                fields <- append(fields,list('prioridad'="2 - Media Alta"))
              }
            }else{
              fields <- append(fields,list('prioridad'="2 - Media Alta"))
            }
          }
          if(orden_venta$fields$canal_venta=="shprndmx"){
            fields <- append(fields,list('prioridad'="1 - Media"))
          }
          if(orden_venta$fields$canal_venta=="amazonrnd" | orden_venta$fields$canal_venta=="amazonasm"){
            if(!is.null(orden_venta$fields$comentarios)){
              if(str_detect(orden_venta$fields$comentarios, "Easy Ship")){
                fields <- append(fields,list('prioridad'="8 - Antes de las 12"))
              }
              else{
                fields <- append(fields,list('prioridad'="7 - Extrema"))
              }
            }else{
              fields <- append(fields,list('prioridad'="7 - Extrema"))
            }
          }
          if(orden_venta$fields$canal_venta=="walmartrnd" || orden_venta$fields$canal_venta=="coppel"){
            fields <- append(fields,list('prioridad'="7 - Extrema"))
          }
          if(orden_venta$fields$canal_venta=="drsrnd"){
            fields <- append(fields,list('prioridad'="3 - Alta"))
          }
          if(orden_venta$fields$canal_venta=="directa"){
            fields <- append(fields,list('prioridad'="1 - Media"))
          }
          if(str_detect(producto$fields$id_productos,"tablero")&length(producto$fields$archivo_cnc_corte)!=0){
            fields$guias_verificadas <- T
          }
          aux <- airtable_createrecord(fields,"solicitudes_produccion",Sys.getenv("AIRTABLE_CES_BASE"))
          
          print(paste0("-Las solicitudes de la venta producto : ", venta_producto$fields$id_ventas_producto, " se registro exitosamente"))
          if(!is.null(aux)){
            pedir_piezas(aux)
            link_qr <- aux$fields$barcode_link
            if(is.null(link_qr)){
              link_qr <- paste0("https://barcodeapi.org/api/qr/",aux$fields$id_solicitud,"%7C",aux$id)
            }
            link_qr <- sub("#", "%23", link_qr, fixed = TRUE)
            sp <- aux$fields$id_solicitud
            nombre_producto <- paste0(aux$fields$producto_solicitado,".")
            url_etiqueta <- generar_qr_imagen(link_qr ,sp,nombre_producto,aux$id)
            airtable_updatesinglerecord(list('qr_image' = list(list('url'= url_etiqueta))),
                                        'solicitudes_produccion',Sys.getenv("AIRTABLE_CES_BASE"),aux$id)
            if(!last_response()$status_code %in% c(199:299)){
              mensaje <- paste0("No se subio la etiqueta: ",sp,
                                "\nlast_response() %>% resp_body_json():\n",
                                toJSON(last_response() %>% resp_body_json()),
                                "last_request()$body:\n",
                                toJSON(last_request()$body) )
              enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje)
            }
            pedir_empaque(aux)
            airtable_updatesinglerecord(list("vp_revisada"=TRUE),"ventas_producto",Sys.getenv("AIRTABLE_CES_BASE"),venta_producto$id)
          }
          
        }
        else{
          print(paste0("No hay stock de producto: ",producto$fields$id_productos))
          print(venta_producto$fields$id_ventas_producto)
        }
      }
      else{
        # if(producto$id=="recaLIRarP543DdI5"){
        #   print(154)
        #   return(1)
        # }
        ov <- ""
        if(is.null(orden_venta$fields$id_origen)){
          ov <- orden_venta$fields$id_ordenes_venta
        }
        fields <- list(
          'tipo'='reserva',
          "producto"=list(producto$id),
          "ventas_producto"=list(venta_producto$id),
          "comentarios"= paste0(ov,orden_venta$fields$id_origen," creada mediante R ", orden_venta$field$ml_pack_id),
          "ubicacion"="navex93",
          "cantidad"=venta_producto$fields$cantidad
        )
        
        if(is.null(producto$fields$item_produccion)){
          cantidad_restante <- producto$fields$cantidad_disponible_navex93 - venta_producto$fields$cantidad
          if(cantidad_restante<=6){
            mensaje <- paste0("Advertencia: El producto ", producto$fields$id_productos, " solo cuenta con ", 
                              cantidad_restante, " unidades en Navex\nRevisa")
            cantidad_jiroba <- producto$fields$cantidad_inventario_jiroba
            if(cantidad_restante+cantidad_jiroba==0){
              pausar_todas_publicaciones(producto)
              mensaje <- paste0(mensaje,"\nNO HAY INVENTARIO EN NAVEX Y JIROBA\n*SE PAUSARON LAS PUBLICACIONES EN MERCADO LIBRE Y AMAZON*")
            }
            enviar_mensaje_slack(Sys.getenv("SLACK_STOCK_URL"),mensaje)
            #enviar_email(mensaje,"mauricio@randu.mx")
            #enviar_email(mensaje,"yatzel@randu.mx")
          }
        }
        aux <- airtable_createrecord(fields,"transacciones_almacen",Sys.getenv("AIRTABLE_CES_BASE"))
        print(paste0("-Se registro exitosamente el proceso necesario para el producto"))
        print(paste0("-",venta_producto$fields$id_ventas_producto))
        if(!is.null(aux)){
          airtable_updatesinglerecord(list("vp_revisada"=TRUE),"ventas_producto",Sys.getenv("AIRTABLE_CES_BASE"),venta_producto$id)
        }else{
          print(paste0("-Revisar la venta producto: ",venta_producto$fields$id_ventas_producto))
          print(154)
          return(1)
        }
      }
    } 
  }
  return(0)
}

es_numero <- function(cadena) {
  return(grepl("^[0-9]+$", cadena))
}

ultimo_dia_mes_anterior <- function(fecha) {
  fecha <- as.Date(fecha)
  primer_dia_mes_actual <- as.Date(format(fecha, "%Y-%m-01"))
  ultimo_dia_mes_anterior <- primer_dia_mes_actual - 1
  hora_actual <- Sys.time()-6*3600
  resultado <- as.POSIXct(paste(ultimo_dia_mes_anterior, format(hora_actual, "%H:%M:%S")), tz = "UTC")
  return(resultado)
}

ejecutar <- function(horas_permitidas){
  hora_actual <- format(Sys.time()-6*3600, "%H:%M")
  return(hora_actual %in% horas_permitidas)
}

quitar_null <- function(lista){
  mi_lista_sin_null <- Filter(Negate(is.null), lista)
  return(mi_lista_sin_null)
}

crear_pdf <- function(html){
  url <-  "https://api.pdfendpoint.com/v1/convert"
  pdf_key <- Sys.getenv("PDF_API_KEY")
  resp <- request(url) %>% 
    req_method("POST") %>% 
    req_headers("Content-Type"= "application/json",
                "Authorization"= paste0("Bearer ",pdf_key)) %>%
    req_body_json(list("html"=html,
                       "margin_top"= "0.5cm",
                       "margin_bottom"= "0.5cm",
                       "margin_right"= "0.5cm",
                       "margin_left"= "0.5cm",
                       "no_backgrounds"= T,
                       "orientation"= "vertical",
                       "no_blank_pages"=T)) %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() %>% 
    resp_body_json()
  if(last_response()$status_code %in% c(199:299)){
    return(resp$data$url)
  }
}

buscar_primera_por_valor <- function(lst, valor_buscado = "SKU") {
  resultado <- NULL
  
  recorrer <- function(x) {
    if (!is.null(resultado)) return()  # ya encontramos
    if (is.list(x)) {
      if (any(map_lgl(x, ~ identical(.x, valor_buscado)))) {
        resultado <<- x
      } else {
        walk(x, recorrer)
      }
    }
  }
  
  recorrer(lst)
  resultado
}

safe_abs_numeric <- function(x) {
  num <- suppressWarnings(as.numeric(x))
  if (is.na(num)) num <- 0
  abs(num)
}

imprimir_etiqueta_pernos <- function(){
  ezeep_at <- ezeep_getactivetoken()
  while(T){
    respuesta <- readline("Escanea la etiqueta que deseas imprimir o escribe terminar: ")
    if(str_detect(respuesta,"\\|") && !str_detect(respuesta,"SP")){
      texto_escaneado <- strsplit(respuesta,"\\|") 
      id_producto <- texto_escaneado[[1]][1]
      record_producto <- detectar_bloq_mayus(texto_escaneado[[1]][2],"rec")
      producto <- airtable_getrecorddata_byid(record_producto,"productos",Sys.getenv("AIRTABLE_CES_BASE"))
      if(length(producto)!=0){
        if(length(producto$fields$qr_image)!=0){
          ezeep_resp <- ezeep_printbyurl(producto$fields$qr_image[[1]]$url,ezeep_at,"impresora_azul",copies=50)
          if(!is.null(ezeep_resp$jobid)){
            print(paste0('Se solicitó correctamente la impresión del producto ', producto$fields$id_productos))
          }
        }
      }
    }else{
      break
    }
  }
}

invertir_may_min <- function(x) {
  # Cambiar mayúsculas a minúsculas y viceversa
  sapply(strsplit(x, NULL), function(chars) {
    paste(sapply(chars, function(char) {
      if (char == tolower(char)) {
        return(toupper(char)) 
      } else {
        return(tolower(char))  
      }
    }), collapse = "")
  })
}

detectar_bloq_mayus <- function(char,patron, inicio=1){
  rec <- substr(char,inicio,nchar(patron)+inicio-1)
  if(rec != patron){
    char<- invertir_may_min(char)
  }
  return(char)
}

first_letter <- function(char){
  first_char <- substr(char, 1, 1)
  is_upper <- grepl("^[A-Z]$", first_char)
  if(!is_upper){
    char <- invertir_may_min(char)
  }
  return(char)
}

actualizar_o_sumar <- function(tabla, nuevo_sku, nueva_cantidad,nombre,record_id='') {
  if (is.na(nuevo_sku)) {
    
    nueva_fila <- data.frame(
      sku = nuevo_sku,
      cantidad = as.numeric(nueva_cantidad),
      nombre = nombre,
      recordid = record_id,
      stringsAsFactors = FALSE
    )
    
    tabla <- rbind(tabla, nueva_fila)
    
  }else{
    if(nuevo_sku == ""){
      nueva_fila <- data.frame(
        sku = nuevo_sku,
        cantidad = as.numeric(nueva_cantidad),
        nombre = nombre,
        recordid = record_id,
        stringsAsFactors = FALSE
      )
      
      tabla <- rbind(tabla, nueva_fila)
      
    }else{
      if (nuevo_sku %in% tabla$sku) {
        if(es_numero(tabla$cantidad[tabla$sku == nuevo_sku]) && es_numero(nueva_cantidad)){
          tabla$cantidad[tabla$sku == nuevo_sku] <- as.numeric(tabla$cantidad[tabla$sku == nuevo_sku]) + as.numeric(nueva_cantidad)
        }
      } else {
        
        nueva_fila <- data.frame(sku = nuevo_sku, cantidad = as.numeric(nueva_cantidad),nombre=nombre,recordid=record_id, stringsAsFactors = FALSE)
        tabla <- rbind(tabla, nueva_fila)
      }
    }
  }
  
  return(tabla)
}

obtener_tabla_resumen <- function(){
  archivo <- "~/resumen_guias.RDS"
  if (file.exists(archivo)) {
    tabla_resumen <- readRDS(archivo)
    if(tabla_resumen$fecha!=Sys.Date()){
      tabla_resumen <- list("fecha"=Sys.Date(),"tabla_resumen"=data.frame(
        sku = character(),
        nombre=character(),
        cantidad = numeric(),
        recordid = character(),
        stringsAsFactors = FALSE
      ))
    }
  } else {
    tabla_resumen <- list("fecha"=Sys.Date(),"tabla_resumen"=data.frame(
      sku = character(),
      nombre=character(),
      cantidad = numeric(),
      recordid = character(),
      stringsAsFactors = FALSE
    ))
    saveRDS(tabla_resumen, archivo)
  }
  return(tabla_resumen)
}

resumen_productos <- function(tabla,lista_paquete){
  for(paquete in lista_paquete){
    sku <- as.numeric(sub("^(\\d+).*", "\\1",paquete$nombre))
    if(!is.null(sku)){
      if(!is.na(sku)){
        tabla <- actualizar_o_sumar(tabla,sku,paquete$cantidad,paquete$nombre)
      }
    }
  }
  return(tabla)
}

resumen_guias <- function(){
  archivo <- "~/resumen_guias.RDS"
  if (file.exists(archivo)) {
    tabla_resumen <- readRDS(archivo)
  }else{
    print("NO SE PUDO CREAR EL ARCHIVO")
  }
  tabla_list <- unname(split(tabla_resumen$tabla_resumen, seq(nrow(tabla_resumen$tabla_resumen))))
  
  # Creamos la lista para el template
  data_template <- list(
    fecha = tabla_resumen$fecha,
    tiene_filas = length(tabla_list) > 0,
    filas = tabla_list
  )
  
  # Template Mustache (whisker)
  template <- "
<!DOCTYPE html>
<html>
<head>
  <meta charset='UTF-8'>
  <title>Resumen de tabla_resumen</title>
  <style>
    body { font-family: Arial, sans-serif; padding: 20px; }
    table { border-collapse: collapse; width: 100%; margin-top: 20px; }
    th, td { border: 1px solid #ddd; padding: 8px; text-align: left; }
    th { background-color: #f2f2f2; }
  </style>
</head>
<body>
  <h1>Resumen de tabla_resumen</h1>
  <p><strong>Fecha:</strong> {{fecha}}</p>
  <h2>Tabla</h2>
  <table>
    <tr>
      <th>sku</th>
      <th>nombre</th>
      <th>cantidad</th>
      <th>recordid</th>
    </tr>
    {{#tiene_filas}}
      {{#filas}}
        <tr>
          <td>{{sku}}</td>
          <td>{{nombre}}</td>
          <td>{{cantidad}}</td>
          <td>{{recordid}}</td>
        </tr>
      {{/filas}}
    {{/tiene_filas}}
    {{^tiene_filas}}
      <tr>
        <td colspan='4' style='text-align:center; color:gray;'>Tabla vacía</td>
      </tr>
    {{/tiene_filas}}
  </table>
</body>
</html>
"
  
  # Renderizar el HTML con whisker
  html_rendered <- whisker.render(template, data_template)
  
  # Guardar en archivo
  writeLines(html_rendered, "~/resumen_tabla.html")
  message("HTML generado correctamente: resumen_tabla_html")
  browseURL(normalizePath("~/resumen_tabla.html"))
}

resumen_guias_shiny <- function() {
  archivo <- "~/resumen_guias.RDS"
  if (!file.exists(archivo)) {
    print("NO SE PUDO CREAR EL ARCHIVO")
    return(NULL)
  }
  
  tabla_resumen <- readRDS(archivo)
  tabla_list <- unname(split(tabla_resumen$tabla_resumen, seq(nrow(tabla_resumen$tabla_resumen))))
  
  data_template <- list(
    fecha = tabla_resumen$fecha,
    tiene_filas = length(tabla_list) > 0,
    filas = tabla_list
  )
  
  template <- "
<!DOCTYPE html>
<html>
<head>
  <meta charset='UTF-8'>
  <title>Resumen de </title>
  <style>
    body { font-family: Arial, sans-serif; padding: 20px; }
    table { border-collapse: collapse; width: 100%; margin-top: 20px; }
    th, td { border: 1px solid #ddd; padding: 8px; text-align: left; }
    th { background-color: #f2f2f2; }
  </style>
</head>
<body>
  <h1>Resumen de tabla_resumen</h1>
  <p><strong>Fecha:</strong> {{fecha}}</p>
  <h2>Tabla</h2>
  <table>
    <tr>
      <th>sku</th>
      <th>nombre</th>
      <th>cantidad</th>
      <th>recordid</th>
    </tr>
    {{#tiene_filas}}
      {{#filas}}
        <tr>
          <td>{{sku}}</td>
          <td>{{nombre}}</td>
          <td>{{cantidad}}</td>
          <td>{{recordid}}</td>
        </tr>
      {{/filas}}
    {{/tiene_filas}}
    {{^tiene_filas}}
      <tr>
        <td colspan='4' style='text-align:center; color:gray;'>Tabla vacía</td>
      </tr>
    {{/tiene_filas}}
  </table>
</body>
</html>
"
  
  html_rendered <- whisker.render(template, data_template)
  output_file <- "~/resumen_tabla.html"
  #dir.create("www", showWarnings = FALSE)
  writeLines(html_rendered, output_file)
  message("✅ HTML generado correctamente: ", normalizePath(output_file))
  
  return(output_file)
}

pausar_todas_publicaciones <- function(producto){
  tryCatch(expr={
    if(length(producto$fields$pertenece_paquetes)!=0){
      producto_partes <- airtable_getrecordslist("tblugSFaPSzMDlITS",Sys.getenv("AIRTABLE_CES_BASE"),paste0("FIND('",producto$fields$id_productos,"',{paquete})"))
      if(length(producto_partes)!=0){
        aux_productos_parte <- sapply(producto_partes,function(x){
          res <- airtable_getrecorddata_byid(x$fields$productos[[1]],"productos",Sys.getenv("AIRTABLE_CES_BASE"))
        },simplify = F) %>% compact()
        
        publicaciones_amazon <- lapply(aux_productos_parte, function(x) {
          res <- airtable_getrecordslist(
            "publicaciones",
            Sys.getenv("AIRTABLE_CES_BASE"),
            paste0("AND(canal='amazon randu',status!='',tipo_envio!='Fulfillment by marketplace',FIND('", 
                   x$fields$id_productos, "',{producto}))")
          )
          if (length(res) == 0 || is.null(res)) return(NULL)
          return(res)
        })
        
        publicaciones_amazon <- Filter(Negate(is.null), publicaciones_amazon)
        
        publicaciones_amazon <- unlist(publicaciones_amazon, recursive = FALSE)
        
        amz_token <- amz_get_active_token()
        for(publi_amz in publicaciones_amazon){
          item_amz <- amz_getitems(amz_token,Sys.getenv("SELLERID_AMZ_RANDU"),publi_amz$fields$product_id)
          if(length(item_amz$fulfillmentAvailability)!=0){
            if(length(item_amz$fulfillmentAvailability[[1]]$quantity)!=0){
              if(item_amz$fulfillmentAvailability[[1]]$quantity>0){
                amazon_update_listing(amz_token,Sys.getenv("SELLERID_AMZ_RANDU"),item_amz$sku,"0")
                if(!last_response()$status_code %in% c(199:299)){
                  mensaje_amz <- paste0("Ocurrio un error al pausar el item: ",item_amz$sku,"\nError: ",
                                        last_response()$status_code,"\n Body: ",last_response() %>% resp_body_string())
                  enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje_amz)
                }
              }
            }
          }
        }
        
        publicaciones_ml <- lapply(aux_productos_parte, function(x) {
          res <- airtable_getrecordslist(
            "publicaciones",
            Sys.getenv("AIRTABLE_CES_BASE"),
            paste0("AND(canal='mercadolibre randu',status!='',tipo_envio!='Fulfillment by marketplace',FIND('", 
                   x$fields$id_productos, "',{producto}))")
          )
          if (length(res) == 0 || is.null(res)) return(NULL)
          return(res)
        })
        
        publicaciones_ml <- Filter(Negate(is.null), publicaciones_ml)
        
        publicaciones_ml <- unlist(publicaciones_ml, recursive = FALSE)
        
        ml_token <- get_active_token()
        for(publi_ml in publicaciones_ml){
          item_ml <- ml_obtener_item(publi_ml$fields$id_canal,ml_token)
          if(!is.null(item_ml$status)){
            if(item_ml$status=="active"){
              ml_status_item(item_ml$id,ml_token,"paused")
              if(!last_response()$status_code %in% c(199:299)){
                mensaje_ml <- paste0("Ocurrio un error al pausar el item: ",item_amz$id,"\nError: ",
                                     last_response()$status_code,"\n Body: ",last_response() %>% resp_body_string())
                enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje_ml)
              }
            }
          }
        }
        
      }
      
    }else{
      publicaciones_amazon <- airtable_getrecordslist(
        "publicaciones",
        Sys.getenv("AIRTABLE_CES_BASE"),
        paste0("AND(canal='amazon randu',status!='',tipo_envio!='Fulfillment by marketplace',FIND('", 
               producto$fields$id_productos, "',{producto}))"))
      if(length(publicaciones_amazon)!=0){
        amz_token <- amz_get_active_token()
        for(publi_amz in publicaciones_amazon){
          item_amz <- amz_getitems(amz_token,Sys.getenv("SELLERID_AMZ_RANDU"),publi_amz$fields$product_id)
          if(length(item_amz$fulfillmentAvailability)!=0){
            if(length(item_amz$fulfillmentAvailability[[1]]$quantity)!=0){
              if(item_amz$fulfillmentAvailability[[1]]$quantity>0){
                amazon_update_listing(amz_token,Sys.getenv("SELLERID_AMZ_RANDU"),item_amz$sku,"0")
                if(!last_response()$status_code %in% c(199:299)){
                  mensaje_amz <- paste0("Ocurrio un error al pausar el item: ",item_amz$sku,"\nError: ",
                                        last_response()$status_code,"\n Body: ",last_response() %>% resp_body_string())
                  enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje_amz)
                }
              }
            }
          }
        }
      }
      
      publicaciones_amazon_am <- airtable_getrecordslist(
        "publicaciones",
        Sys.getenv("AIRTABLE_CES_BASE"),
        paste0(
          "AND(canal='amazon asia mayoreo',",
          "status!='',",
          "tipo_envio!='Fulfillment by marketplace',",
          "FIND('", producto$fields$id_productos, "',{producto}))"
        )
      )
      
      if(length(publicaciones_amazon_am) != 0){
        
        amz_token_am <- amz_get_active_token("recMNZ3uARMZRBMnz")
        
        for(publi_amz in publicaciones_amazon_am){
          
          item_amz <- amz_getitems(
            amz_token_am,
            Sys.getenv("SELLERID_AMZ_AM"),
            publi_amz$fields$product_id
          )
          
          if(length(item_amz$fulfillmentAvailability) != 0){
            
            if(length(item_amz$fulfillmentAvailability[[1]]$quantity) != 0){
              
              if(item_amz$fulfillmentAvailability[[1]]$quantity > 0){
                
                amazon_update_listing(
                  amz_token_am,
                  Sys.getenv("SELLERID_AMZ_AM"),
                  item_amz$sku,
                  "0"
                )
                
                if(!last_response()$status_code %in% c(199:299)){
                  
                  mensaje_amz <- paste0(
                    "Ocurrio un error al pausar el item: ",
                    item_amz$sku,
                    "\nError: ",
                    last_response()$status_code,
                    "\n Body: ",
                    last_response() %>% resp_body_string()
                  )
                  
                  enviar_mensaje_slack(
                    Sys.getenv("SLACK_ERROR_URL"),
                    mensaje_amz
                  )
                }
              }
            }
          }
        }
      }
      
      publicaciones_ml <- airtable_getrecordslist(
        "publicaciones",
        Sys.getenv("AIRTABLE_CES_BASE"),
        paste0("AND(canal='mercadolibre randu',status!='',tipo_envio!='Fulfillment by marketplace',FIND('", 
               producto$fields$id_productos, "',{producto}))"))
      if(length(publicaciones_ml)!=0){
        ml_token <- get_active_token()
        for(publi_ml in publicaciones_ml){
          item_ml <- ml_obtener_item(publi_ml$fields$id_canal,ml_token)
          if(!is.null(item_ml$status)){
            if(item_ml$status=="active"){
              ml_status_item(item_ml$id,ml_token,"paused")
              if(!last_response()$status_code %in% c(199:299)){
                mensaje_ml <- paste0("Ocurrio un error al pausar el item: ",item_amz$id,"\nError: ",
                                     last_response()$status_code,"\n Body: ",last_response() %>% resp_body_string())
                enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje_ml)
              }
            }
          }
        }
      }
      
      
    }

  },error=function(e){
    mensaje_error <- paste0("Ocurrio un error general al intentar pausar las publicaciones de un producto: ",e)
    if(length(producto)!=0){
      mensaje_error <- paste0(producto$fields$id_productos,"\n",mensaje_error)
    }
    enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje_error)
  })
 
}

pedir_piezas <- function(solicitud,supabase=F,sp_supabase=list()){
  producto <- airtable_getrecorddata_byid(solicitud$fields$producto[[1]],"productos",Sys.getenv("AIRTABLE_CES_BASE"))
  
  if(length(producto$fields$piezas_producto)!=0){
    cantidad_piezas <- length(producto$fields$piezas_producto)
    airtable_updatesinglerecord(list("cantidad_piezas"=cantidad_piezas),"solicitudes_produccion",Sys.getenv("AIRTABLE_CES_BASE"),solicitud$id)
    i <- 1
    for(pieza in producto$fields$piezas_producto){
      aux_pieza <- airtable_getrecorddata_byid(pieza,"piezas_producto",Sys.getenv("AIRTABLE_CES_BASE"))
      pz_producto <- airtable_getrecorddata_byid(aux_pieza$fields$pieza[[1]],"productos",Sys.getenv("AIRTABLE_CES_BASE"))
      fields <- list("origen"="pieza",
                     "comentarios"=paste0("Pieza de ",solicitud$fields$id_solicitud," ",solicitud$fields$comentarios),
                     "cantidad"=solicitud$fields$cantidad*aux_pieza$fields$cantidad,
                     "prioridad"=solicitud$fields$prioridad,
                     "producto"=list(pz_producto$id),
                     "indice_pieza"=i,
                     "indice_padre"=solicitud$fields$autonumber_upd+1000,
                     "cantidad_piezas"=cantidad_piezas,
                     "sp_padre"=list(solicitud$id),
                     "fecha_solicitud"=Sys.time()-6*3600
                     )
      pz <- airtable_createrecord(fields,"solicitudes_produccion",Sys.getenv("AIRTABLE_CES_BASE"))
      
      if(!is.null(pz)){
        i <- i+1
        link_qr <- pz$fields$barcode_link
        if(is.null(link_qr)){
          link_qr <- paste0("https://barcodeapi.org/api/qr/",pz$fields$id_solicitud,"%7C",pz$id)
        }
        if(supabase){
          link_qr <- paste0(link_qr,"#",)
        }
        link_qr <- sub("#", "%23", link_qr, fixed = TRUE)
        sp <- paste0(pz$fields$id_solicitud)
        link_barras <- paste0("https://barcodeapi.org/api/128/",pz_producto$fields$sku)
        nombre_producto <- paste0(pz$fields$producto_solicitado,".")
        url_etiqueta <- generar_qr_imagen(link_qr ,sp,nombre_producto,pz$id,pz_producto$fields$nombre_instructivo,link_barras,producto$fields$id_productos)
        airtable_updatesinglerecord(list('qr_image' = list(list('url'= url_etiqueta))),
                                    'solicitudes_produccion',Sys.getenv("AIRTABLE_CES_BASE"),pz$id)
        if(!last_response()$status_code %in% c(199:299)){
          mensaje <- paste0("No se subio la etiqueta: ",sp,
                            "\nlast_response() %>% resp_body_json():\n",
                            toJSON(last_response() %>% resp_body_json()),
                            "last_request()$body:\n",
                            toJSON(last_request()$body) )
          enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje)
        }
        #airtable_updatesinglerecord(list("vp_revisada"=TRUE),"ventas_producto",Sys.getenv("AIRTABLE_CES_BASE"),venta_producto$id)
      }
    }
    return(T)
  }
  else{
    return(F)
  }
}

pedir_empaque <- function(solicitud){
  if(solicitud$fields$origen=="pieza" || solicitud$fields$tipo=="empaque"){
    return(list(skip = TRUE, motivo = "La solicitud es de origen 'pieza' o tipo 'empaque'."))
  }
  if(solicitud$fields$tipo_empaque!="estándar" && solicitud$fields$tipo_empaque!="reforzado"){
    return(list(skip = TRUE, motivo = paste0("tipo_empaque no requiere empaque: '", solicitud$fields$tipo_empaque, "'")))
  }
  if(length(solicitud$fields$image_qr)==0){
    link_qr <- solicitud$fields$barcode_link
    if(is.null(link_qr)){
      link_qr <- paste0("https://barcodeapi.org/api/qr/",solicitud$fields$id_solicitud,"%7C",solicitud$id)
    }
    link_qr <- sub("#", "%23", link_qr, fixed = TRUE)
    sp <- solicitud$fields$id_solicitud
    nombre_producto <- paste0(solicitud$fields$producto_solicitado,".")
    url_etiqueta <- generar_qr_imagen(link_qr ,sp,nombre_producto,solicitud$id)
    airtable_updatesinglerecord(list('qr_image' = list(list('url'= url_etiqueta))),
                                'solicitudes_produccion',Sys.getenv("AIRTABLE_CES_BASE"),solicitud$id)
  }else{
    url_etiqueta <- solicitud$fields$qr_image[[1]]$url
  }
  
  
  fields <- list(
    origen="pedido",
    tipo="empaque",
    sp_padre=list(solicitud$id),
    qr_image=list(list(url=url_etiqueta)),
    prioridad=solicitud$fields$prioridad,
    "cantidad"=solicitud$fields$cantidad,
    comentarios=paste0("Empaque de ",solicitud$fields$id_solicitud),
    "indice_padre"=solicitud$fields$autonumber_upd+1000,
    "fecha_solicitud"=Sys.time()-6*3600
  )
  if(length(solicitud$fields$producto_personalizado)!=0){
    fields$producto_personalizado <- solicitud$fields$producto_personalizado
    fields$producto_sin_registro <- solicitud$fields$producto_sin_registro
  }else{
    fields$producto <- solicitud$fields$producto
  }
  empaque <- airtable_createrecord(fields,"solicitudes_produccion",Sys.getenv("AIRTABLE_CES_BASE"))
  return(empaque)
}

# prioridad_agencia <- function(fecha){
#   fecha_posix <- as.POSIXct(
#     fecha,
#     format = "%Y-%m-%dT%H:%M:%OSZ",
#     tz = "UTC"
#   )
#   
#   fecha_posix <- as.POSIXct(
#     paste0(format(fecha_posix, "%Y-%m-%d"),
#            "14",format(fecha_posix, ":%M:%S")),
#     tz = "UTC"
#   )
#   
#   ahora <- as.POSIXct(Sys.time(), tz = "UTC")
#   
#   dif_horas <- as.numeric(difftime(fecha_posix, ahora,units = "hours"))
#   
#   prioridad <- ifelse(
#     dif_horas <= 24, "8 - Antes de las 12",
#     ifelse(dif_horas <= 36, "6 - Para hoy", "3 - Alta")
#   )
#   return(prioridad)
# }
prioridad_agencia <- function(fecha){
  # 1. Si 'fecha' llega como texto (ej. "2026-11-13T12:45:00-06:00"), lo parseamos respetando su offset
  if (is.character(fecha)) {
    fecha_posix <- as.POSIXct(
      sub(":([0-9]{2})$", "\\1", fecha),
      format = "%Y-%m-%dT%H:%M:%OS%z",
      tz = "UTC"
    )
  } else {
    # Si ya llega como POSIXct (como en tus líneas 118 y 347 donde pasas fecha+6*3600)
    fecha_posix <- as.POSIXct(fecha, tz = "UTC")
  }
  
  ahora <- as.POSIXct(Sys.time(), tz = "UTC")
  
  # Si la hora límite ya pasó o es inmediata
  if (is.na(fecha_posix) || fecha_posix <= ahora) {
    return("8 - Antes de las 12")
  }
  
  # 2. Contar horas hábiles exactas (minuto a minuto o por hora) sin sábados ni domingos
  # Usamos intervalos de 15 minutos (900 seg) para no perder precisión si entrega a las 12:45
  # Secuencia cada 15 min (900 seg) desde ahora hasta la hora exacta de entrega
  intervalos_seq <- seq(from = ahora, to = fecha_posix, by = 900)
  
  # Aplicamos tu mismo - 6*3600 para evaluar qué día de la semana es en hora local
  dias_semana <- as.POSIXlt(intervalos_seq - 6*3600, tz = "UTC")$wday
  # Sumamos solo los bloques que NO caen en domingo (0) ni sábado (6) y pasamos a horas
  dif_horas_habiles <- sum(!dias_semana %in% c(0, 6)) * 0.25
  
  prioridad <- ifelse(
    dif_horas_habiles <= 24, "8 - Antes de las 12",
    ifelse(dif_horas_habiles <= 48, "6 - Para hoy", "3 - Alta")
  )
  
  return(prioridad)
}

generar_recibos_directas <- function(){
  # month_year <- format(Sys.Date(), "%Y/%m")
  # a_year <- format(Sys.Date(), "%Y")
  # a_mes <- as.numeric(format(Sys.Date(), "%m"))
  fecha_mexico <- as.POSIXct(Sys.time(), tz = "America/Mexico_City")
  
  month_year <- format(fecha_mexico, "%Y/%m")
  a_year <- format(fecha_mexico, "%Y")
  a_mes <- as.numeric(format(fecha_mexico, "%m"))
  ov_directas <- airtable_getrecordslist("ordenes_venta",Sys.getenv("AIRTABLE_CES_BASE"),
                                         paste0("AND(canal_venta='directa',mes=",a_mes,","
                                                ,"recibos='',cancelada='',FIND(",a_year,",fecha))"))
  if(length(ov_directas)!=0){
    for(i in seq_along(ov_directas)){
      ov <- ov_directas[[i]]
      print(paste0("Se creo el recibo de la orden ",ov$fields$id_ordenes_venta))
      recibo <- facturapi_crear_recibo(ov,Sys.getenv("FACTURAPI_KEY"),ov$fields$id_ordenes_venta,"directa")
      registrar_recibo(recibo,ov)
    }
  }
}

subir_s3 <- function(id_shipping,response_envio,tipo,carpeta){
  
  bucket_name <- "processmediacesrir"
  object_name <- paste0(carpeta,"/",id_shipping,".",tipo)

  put_object(file  = response_envio,bucket = bucket_name, object = object_name,acl = "public-read")
  print("El archivo se ha subido exitosamente a S3.")
  url <- paste0("https://processmediacesrir.s3.us-west-2.amazonaws.com/",carpeta,"/",id_shipping,".",tipo)
  return(url)
}

crear_etiquetas_producto_slack <- function(sku,cantidad,nueva,impresora=93){
  ezeep_at <- ezeep_getactivetoken()
  productos <- airtable_getrecordslist("productos",Sys.getenv("AIRTABLE_CES_BASE"),paste0("AND(sku='",sku,"')"))
  if(length(productos)!=0 ){
    
    for(aux in productos){
      url_etiqueta <- ""
      if(length(aux$fields$qr_image)==0 || nueva){
        if(!is.null(aux)){
          link_qr <- aux$fields$barcodeapi_link
          if(is.null(link_qr)){
            link_qr <- paste0("https://barcodeapi.org/api/qr/",aux$fields$sku,"%7C",aux$id)
          }
          sp <- aux$fields$sku
          nombre_producto <- paste0(aux$fields$id_productos,".")
          url_etiqueta <- generar_qr_imagen(link_qr ,sp,nombre_producto,aux$id)
          print(url_etiqueta)
          airtable_updatesinglerecord(list('qr_image' = list(list('url'= url_etiqueta))),
                                      'productos',Sys.getenv("AIRTABLE_CES_BASE"),aux$id)
          if(!last_response()$status_code %in% c(199:299)){
            print("Hubo un error:")
            print(last_response() %>% resp_body_json())
            break
          }
        }
      }
      else{
        url_etiqueta <- aux$fields$qr_image[[1]]$url
      }
      if(impresora==93){
        printername <- "impresora_rosa"
      }else{
        printername <- "impresora_verde"
      }
      ezeep_printbyurl(url_etiqueta,ezeep_at,printername,copies = cantidad)
    }
  }
  
}

ordenar_airtable <- function(airtable){
  orden <- sapply(airtable, function(x) {
    if (!is.null(x$fields$autonumber) && !is.na(x$fields$autonumber)) {
      sprintf("%020d", as.numeric(x$fields$autonumber))
    } else {
      x$createdTime
    }
  })
  
  airtable <- airtable[order(orden)]
  return(airtable)
}

actualizar_lista <- function(lista_actual, lista_nueva) {
  
  resultado <- lista_actual
  
  for (campo in names(lista_nueva)) {
    
    nuevo <- lista_nueva[[campo]]
    
    # Si ambos son listas, actualizar recursivamente
    if (
      is.list(nuevo) &&
      is.list(resultado[[campo]]) &&
      !is.null(names(nuevo))
    ) {
      resultado[[campo]] <- actualizar_lista(
        resultado[[campo]],
        nuevo
      )
      
    } else {
      # Si no existe o es un valor nuevo, reemplazar/agregar
      resultado[[campo]] <- nuevo
    }
  }
  
  resultado
}

obtener_cambios <- function(lista_actual, lista_nueva) {
  
  cambios <- list()
  
  for (campo in names(lista_nueva)) {
    
    if (
      campo %in% c(
        "fecha", "neto_recibido", "issued_at",
        "fecha_timbrado", "mes", "cantidad_disponible_navex"
      ) ||
      stringr::str_detect(campo, "file")
    ) {
      next
    }
    
    nuevo <- lista_nueva[[campo]]
    anterior <- lista_actual[[campo]]
    
    if (is.null(anterior)) {
      cambios[[campo]] <- nuevo
      next
    }
    
    # Manejo de listas o vectores (ej. record_ids de Airtable como 'recibos', 'cfdi', etc.)
    if (is.list(anterior) || is.list(nuevo) || length(anterior) > 1 || length(nuevo) > 1) {
      
      vec_ant <- unlist(anterior, use.names = FALSE)
      vec_nue <- unlist(nuevo, use.names = FALSE)
      
      # Si todo lo que viene en 'nuevo' YA está contenido en 'anterior', no hay nada que agregar ni modificar
      if (all(vec_nue %in% vec_ant)) {
        iguales <- TRUE
      } else {
        # Si 'nuevo' trae elementos que 'anterior' no tiene, unimos ambos para no perder los viejos
        iguales <- FALSE
        nuevo <- unique(c(vec_ant, vec_nue))
      }
      
    } else {
      # Comparación escalar simple
      if (es_numero(anterior) && es_numero(nuevo)) {
        iguales <- round(as.numeric(anterior), 2) == round(as.numeric(nuevo), 2)
      } else {
        iguales <- identical(anterior, nuevo)
      }
    }
    
    if (!iguales) {
      cambios[[campo]] <- nuevo
    }
  }
  
  cambios
}
vincular_relaciones_vp_padre <- function(ov_padre_record, lineitems_recordid, base_id = Sys.getenv("AIRTABLE_CES_BASE")) {
  fields_padre <- ov_padre_record$fields
  
  solicitudes <- fields_padre$solicitud_produccion

  # Solo se heredan solicitudes. Las transacciones (reservas) del padre NO se heredan:
  # si el padre solo tenía reserva, la VP hija queda libre (sin vp_revisada) para asignarse normal.
  if (length(solicitudes) == 0) {
    return(NULL)
  }

  # Airtable requiere las relaciones como lista/vector de record IDs en texto
  fields_update <- list(
    solicitudes_produccion = as.list(as.character(unlist(solicitudes))),
    vp_revisada = TRUE
  )
  
  # Recorrer cada ID de ventas_producto creado y actualizarlo
  vp_ids <- unlist(lineitems_recordid)
  resultados <- list()
  
  for (vp_id in vp_ids) {
    res <- airtable_updatesinglerecord(
      fieldslist = fields_update,
      tablename  = "ventas_producto",
      base_id    = base_id,
      recordid   = vp_id
    )
    resultados[[length(resultados) + 1]] <- res
  }
  
  return(resultados)
}

revisar_status_orden <- function(ordenes_venta){
  orden_validas <- list()
  ml_token <- get_active_token()
  shp_token <- Sys.getenv("SHOPIFY-RANDUMX-TK")
  if(length(ordenes_venta) != 0){
    for(orden in ordenes_venta){
      if(orden$fields$canal_venta=="amazonrnd"){
        amz_token <- amz_get_active_token()
        amz_order <- get_amzorder_byid(orden$fields$id_origen,amz_token)
        if(amz_order$payload$OrderStatus != "Canceled"){
          orden_validas[[length(orden_validas) + 1]] <- orden
        }else{
          airtable_updatesinglerecord(list("cancelada"=TRUE),"ordenes_venta",Sys.getenv("AIRTABLE_CES_BASE"),orden$id)
          if(length(orden$fields$transacciones_almacen)!=0){
            for(id in orden$fields$transacciones_almacen){
              transaccion <- airtable_getrecorddata_byid(id,"transacciones_almacen",Sys.getenv("AIRTABLE_CES_BASE"))
              if(length(transaccion)!=0 ){
                if(transaccion$fields$tipo == "reserva"){
                  fields <- list('cantidad'=0,
                                 'producto'=list(),
                                 'ventas_producto'=list(),
                                 'comentarios'=paste0("Cancelada: ",transaccion$fields$comentarios))
                  airtable_updatesinglerecord(fields,"transacciones_almacen",Sys.getenv("AIRTABLE_CES_BASE"),id)
                }
              }
            }
          }
          if(length(orden$fields$solicitudes_produccion)!=0){
            for(id in orden$fields$solicitudes_produccion){
              solicitud <- airtable_getrecorddata_byid(id,"solicitudes_produccion",Sys.getenv("AIRTABLE_CES_BASE"))
              if(length(solicitud)!=0 ){
                if(is.null(solicitud$fileds$empacado)){
                  fields <- list("cancelada"=TRUE)
                  airtable_updatesinglerecord(fields,"solicitudes_produccion",Sys.getenv("AIRTABLE_CES_BASE"),id)
                }
              }
            }
          }
        }
      }
      if(orden$fields$canal_venta=="mercadolibrernd"){
        ml_order <- get_mlorder_byid(orden$fields$id_origen,ml_token)
        if(ml_order$status!="cancelled"){
          ml_shipping <- get_dir_mlorder(ml_order,ml_token)
          if(!is.null(ml_shipping$status)){
            if(ml_shipping$status %in% c("shipped","cancelled")){
              next
            }
            orden_validas[[length(orden_validas) + 1]] <- orden
          }
          
        }else{
          airtable_updatesinglerecord(list("cancelada"=TRUE),"ordenes_venta",Sys.getenv("AIRTABLE_CES_BASE"),orden$id)
          if(length(orden$fields$transacciones_almacen)!=0){
            for(id in orden$fields$transacciones_almacen){
              transaccion <- airtable_getrecorddata_byid(id,"transacciones_almacen",Sys.getenv("AIRTABLE_CES_BASE"))
              if(length(transaccion)!=0 ){
                if(transaccion$fields$tipo == "reserva" && length(transaccion$fields$ventas_producto)==1){
                  fields <- list('cantidad'=0,
                                 'producto'=list(),
                                 'ventas_producto'=list(),
                                 'comentarios'=paste0("Cancelada: ",transaccion$fields$comentarios))
                  airtable_updatesinglerecord(fields,"transacciones_almacen",Sys.getenv("AIRTABLE_CES_BASE"),id)
                }
              }
            }
          }
          if(length(orden$fields$solicitudes_produccion)!=0){
            for(id in orden$fields$solicitudes_produccion){
              solicitud <- airtable_getrecorddata_byid(id,"solicitudes_produccion",Sys.getenv("AIRTABLE_CES_BASE"))
              if(length(solicitud)!=0 ){
                if(is.null(solicitud$fileds$empacado)){
                  fields <- list("cancelada"=TRUE)
                  airtable_updatesinglerecord(fields,"solicitudes_produccion",Sys.getenv("AIRTABLE_CES_BASE"),id)
                }
              }
            }
          }
        }
      }
      if(orden$fields$canal_venta=="shprndmx"){
        print("QUE")
        if(!str_detect(orden$fields$id_origen,"DST")){
          shp_order <- consulta_por_nombre(orden$fields$id_origen,shp_token)
          monto_objetivo <- shp_order$data$orders$edges[[1]]$node$currentTotalPriceSet$shopMoney$amount
          if(is.null(shp_order$data$orders$edges[[1]]$node$cancelledAt)){
            if(length(shp_order$data$orders$edges[[1]]$node$transactions)!=0){
              transacciones <- shp_order$data$orders$edges[[1]]$node$transactions
              total_success <- sum(sapply(transacciones, function(x) {
                if (!is.null(x$status) && x$status == "SUCCESS") {
                  as.numeric(x$amountSet$shopMoney$amount)
                } else {
                  0
                }
              }))
              
              pagado <- total_success >= as.numeric(monto_objetivo)
              # pagado <- any(sapply(transacciones, function(x) {
              #   x$status == "SUCCESS" &&
              #     as.numeric(x$amountSet$shopMoney$amount) >= monto_objetivo
              # }))
              if(pagado){
                orden_validas[[length(orden_validas) + 1]] <- orden
              }
            }else{
              orden_validas[[length(orden_validas) + 1]] <- orden
            }
          }else{
            airtable_updatesinglerecord(list("cancelada"=TRUE),"ordenes_venta",Sys.getenv("AIRTABLE_CES_BASE"),orden$id)
            if(length(orden$fields$transacciones_almacen)!=0){
              for(id in orden$fields$transacciones_almacen){
                transaccion <- airtable_getrecorddata_byid(id,"transacciones_almacen",Sys.getenv("AIRTABLE_CES_BASE"))
                if(length(transaccion)!=0 ){
                  if(transaccion$fields$tipo == "reserva"){
                    fields <- list('cantidad'=0,
                                   'producto'=list(),
                                   'ventas_producto'=list(),
                                   'comentarios'=paste0("Cancelada: ",transaccion$fields$comentarios))
                    airtable_updatesinglerecord(fields,"transacciones_almacen",Sys.getenv("AIRTABLE_CES_BASE"),id)
                  }
                }
              }
            }
            if(length(orden$fields$solicitudes_produccion)!=0){
              for(id in orden$fields$solicitudes_produccion){
                solicitud <- airtable_getrecorddata_byid(id,"solicitudes_produccion",Sys.getenv("AIRTABLE_CES_BASE"))
                if(length(solicitud)!=0 ){
                  if(is.null(solicitud$fileds$empacado)){
                    fields <- list("cancelada"=TRUE)
                    airtable_updatesinglerecord(fields,"solicitudes_produccion",Sys.getenv("AIRTABLE_CES_BASE"),id)
                  }
                }
              }
            }
          }
        }else{
          orden_validas[[length(orden_validas) + 1]] <- orden
        }
      }
      if(!orden$fields$canal_venta %in% c("shprndmx","mercadolibrernd","amazonrnd")){
        orden_validas[[length(orden_validas) + 1]] <- orden
      }
    }
  }
  if(length(orden_validas) > 0){
    orden_validas <- orden_validas[order(sapply(orden_validas, function(x) x$fields$fecha[[1]]))]
  }
  return(orden_validas)
}

actualizar_status_ordenes <- function(){
  ordenes_venta <- airtable_getrecordslist("ordenes_venta",Sys.getenv("AIRTABLE_CES_BASE"),"AND(pendiente_envio>0,cancelada='',guias_vp='')")
  
}

actualizar_prioridades <- function(){
  tryCatch(
    expr = {
      solicitudes <- airtable_getrecordslist("solicitudes_produccion",Sys.getenv("AIRTABLE_CES_BASE"),"AND(tipo='producto',origen!='pieza',empacado='',FIND('AGENCIA',comentarios))")
      ml_token <- get_active_token()
      for(solicitud in solicitudes){
        if(is.null(solicitud[["fields"]][["helper_ov"]])){
          next
        }
        # helper_ov puede traer varias ordenes (separaciones), cada una como
        # "ov# id_origen ml_pack_id". Se prueban todos los numeros largos: los
        # ml_pack_id no son ordenes, la API responde error (sin id) y se descartan.
        # Se usa la primera orden real que no este cancelada.
        helper_ov <- paste(unlist(solicitud[["fields"]][["helper_ov"]]), collapse = " ")
        ids_origen <- unique(regmatches(helper_ov, gregexpr("[0-9]{10,}", helper_ov))[[1]])
        if(length(ids_origen) == 0){
          ids_origen <- strsplit(helper_ov, " ")[[1]][3]
        }
        ml_order <- NULL
        for(id_origen in ids_origen){
          orden <- get_mlorder_byid(id_origen,ml_token)
          es_orden <- !is.null(orden$id) && as.character(orden$id) == id_origen &&
            is.character(orden$status)
          if(es_orden && orden$status != 'cancelled'){
            ml_order <- orden
            break
          }
          Sys.sleep(0.5)
        }
        if(is.null(ml_order)){
          next
        }
        if(length(ml_order$mediations)!=0){
          next
        }
        envio <- ml_obtener_sla_envio(ml_order$shipping$id,ml_token)
        if(!last_response()$status_code %in% c(199:299)){
          msg_Error <- paste0("Ocurrio un error:", last_response() %>% resp_body_string(),"\nRequest: ", toJSON(last_request()$body))
          enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),msg_Error)
          next
        }
        fecha <- as.POSIXct(envio[["expected_date"]][1], format = "%Y-%m-%dT%H:%M:%S")
        prioridad <- prioridad_agencia(fecha+6*3600)
        
        if(solicitud$fields$prioridad != prioridad){
          airtable_updatesinglerecord(list("prioridad"=prioridad),"solicitudes_produccion",
                                      Sys.getenv("AIRTABLE_CES_BASE"),solicitud$id)
          if(last_response()$status_code %in% c(199:299)){
            print(paste0("Se actualizo la prioridad: ",solicitud$fields$id_solicitud," - ", prioridad))
          }else{
            msg_Error <- paste0("Ocurrio un error:", last_response() %>% resp_body_string(),"\nRequest: ", toJSON(last_request()$body))
            enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),msg_Error)
          }
          if(prioridad=="8 - Antes de las 12"){
            empaque <- airtable_getrecordslist("solicitudes_produccion",Sys.getenv("AIRTABLE_CES_BASE"),
                                               paste0("AND(FIND('",solicitud$fields$id_solicitud,"',sp_padre),FIND('SE',id_solicitud))"))
            if(length(empaque )!=0){
              for(i in 1:length(empaque )){
                airtable_updatesinglerecord(list("prioridad"=prioridad),"solicitudes_produccion",
                                            Sys.getenv("AIRTABLE_CES_BASE"),empaque[[i]]$id)
              }
            }
          }
        }
        Sys.sleep(1)
      }
    },error=function(e){
      msg_Error <- paste0("Ocurrio un error:", e)
      enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),msg_Error)
    }
  )
  
}

dividir_entero <- function(x) {
  c(ceiling(x / 2), floor(x / 2))
}

revisar_guia <- function(){
  tryCatch(
    expr={
      ml_token <- get_active_token()
      no_pegar <- list()
      while(T){
        respuesta <- readline("Escanea la guia o escribe terminar:")
        if(tolower(respuesta) == 'terminar'){
          break # <-- Sale del ciclo while
        }
        
        if(respuesta == "") {next} # Ignora si das Enter por accidente
        if(tolower(respuesta)!='terminar'){
          guia <- airtable_getrecordslist("guias",Sys.getenv("AIRTABLE_CES_BASE"),paste0("AND(numero_rastreo='",respuesta,"')"))
          if(length(guia)!=0 && guia[[1]]$fields$plataforma == 'MARKETPLACE'){
            ml_shipping <- get_ml_shipments(respuesta,ml_token)
            if(ml_shipping$status == 'cancelled'){
              print(paste0("Guia ", respuesta," ha sido cancelada y se imprimio ",length(guia), " veces"))
              no_pegar[[respuesta]] <- data.frame(
                guia = respuesta,
                motivo = "Cancelada en ML",
                impresiones = length(guia),
                stringsAsFactors = FALSE
              )
            }else{
              print(paste0("Guia ", respuesta," valida"))
            }
            
          }else if(length(guia) == 0) {
            message(paste0("Guia ", respuesta, " no encontrada en Airtable"))
            no_pegar[[respuesta]] <- data.frame(
              guia = respuesta,
              motivo = "No existe en Airtable",
              impresiones = 0,
              stringsAsFactors = FALSE
            )
          }
        }
        
      }
      resumen <- dplyr::bind_rows(no_pegar)
      
      if(nrow(resumen) == 0){
        message("Todas las guias escaneadas son validas.")
        return(NULL)
      }
      print(resumen)
      return(resumen)
    },error=function(e){
      print(e)
    })
}

# Renglón legible de una impresión: "23/12/2026 11:49 | 2 etiquetas | Impresora azul | Reimpresión"
renglon_impresion <- function(fecha, impresora, copias, origen){
  fecha <- format(as.POSIXct(fecha, tz = "America/Mexico_City"), "%d/%m/%Y %H:%M", tz = "America/Mexico_City")
  etiquetas <- paste0(copias, ifelse(copias == 1, " etiqueta", " etiquetas"))
  impresora <- gsub("_", " ", impresora)
  impresora <- paste0(toupper(substr(impresora, 1, 1)), substring(impresora, 2))
  motivo <- switch(origen,
                   'reimprimir-azul' = "Reimpresión",
                   'imprimir-azul-cant-total' = "Cantidad total",
                   'imprimir_et_piezas' = "Etiquetas de piezas",
                   'imprimir-etiquetas-diagrama' = "Diagrama de corte",
                   'imprimir-etiquetas-diagrama-cantidad' = "Diagrama de corte (por cantidad)",
                   origen)
  paste(fecha, etiquetas, impresora, motivo, sep = " | ")
}

# Pasa a renglones legibles lo que se guardó antes como JSON; cualquier otro texto se queda igual.
historial_impresion_legible <- function(texto){
  if(is.null(texto) || trimws(texto) == ""){
    return(NULL)
  }
  if(!startsWith(trimws(texto), "[")){
    return(texto)
  }
  tryCatch({
    registros <- jsonlite::fromJSON(texto, simplifyVector = FALSE)
    renglones <- vapply(registros, function(x){
      if(!is.null(x$anterior)){
        return(as.character(x$anterior))
      }
      renglon_impresion(x$fecha, x$impresora, x$copias, x$origen)
    }, character(1))
    paste(rev(renglones), collapse = "\n")
  }, error = function(e) texto)
}

# Agrega una impresión al campo fecha_impresion_etpiezas de la SP (un renglón por impresión, lo más reciente arriba).
# Si falla solo avisa: la etiqueta ya se mandó a imprimir y no debe detener las demás.
registrar_impresion_sp <- function(solicitud, impresora, copias, origen){
  tryCatch({
    nuevo <- renglon_impresion(Sys.time(), impresora, copias, origen)
    anterior <- historial_impresion_legible(solicitud$fields$fecha_impresion_etpiezas)
    historial <- paste(c(nuevo, anterior), collapse = "\n")
    actualizado <- airtable_updatesinglerecord(list('fecha_impresion_etpiezas' = historial),
                                               'solicitudes_produccion', 'appofqh5EnlVGAtn2', solicitud$id)
    if(is.null(actualizado)){
      stop("Airtable no aceptó el cambio (revisar que la columna fecha_impresion_etpiezas exista y sea de texto largo)")
    }
  }, error = function(e){
    mensaje <- paste0("La etiqueta de ", solicitud$fields$id_solicitud,
                      " se mandó a imprimir, pero no se guardó en fecha_impresion_etpiezas: ", conditionMessage(e))
    print(mensaje)
    try(enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"), mensaje))
  })
  invisible(NULL)
}
