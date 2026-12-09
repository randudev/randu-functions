library(lubridate)
library(httr2)
cargar_paquetes("purrr")
#source("~/airtable_utils.R")

get_active_token <- function(recordid=""){
  if(recordid==""){
    recordid <- "rec7opQaYsHnpRhgb" 
  }
  
  tkdata <- airtable_getrecorddata_byid(recordid, "tokens", Sys.getenv('AIRTABLE_DEV_BASE'))
  tkdata <- tkdata$fields
  token_expires <- lubridate::as_datetime(tkdata$token_expires)
  refresh_token <- tkdata$refresh_token
  access_token <- tkdata$access_token
  
  if(Sys.time()<token_expires){
    validat <- access_token
  }else{
    resp <- request("https://api.mercadolibre.com/oauth/token") %>% 
      req_method("POST") %>% 
      req_headers(accept= "application/json") %>% 
      req_headers('content-type' = 'application/x-www-form-urlencoded') %>% 
      req_body_json(list('grant_type'='refresh_token',
                         'client_id'=Sys.getenv('ML_APP_CLIENTID'),
                         'client_secret'=Sys.getenv('ML_APP_CLIENTSECRET'),
                         'refresh_token'=refresh_token)) %>% 
      req_error(is_error = function(resp) FALSE) %>%
      req_perform()
    
    newtokendata <- last_response() %>% resp_body_json()
    newaccess_token <- newtokendata$access_token
    newrefreshtoken <- newtokendata$refresh_token
    newexpire <- last_response() %>% resp_date() + 21300 
    if(is.null(newrefreshtoken) || !last_response()$status_code %in% c(199:299)){
      mensaje <- paste0("Tuvimos un error: ",last_response() %>% resp_body_string(), "\n",
                        toJSON(tkdata))
      enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje)
      return(NULL)
    }
    if(dir.exists("~/tokens")){
      saveRDS(resp,paste0("~/tokens/token_ml_",recordid,"_", format(Sys.time(), "%Y-%m-%d_%H%M%S"), ".RDS"))
    }else{
      dir.create("~/tokens")
      saveRDS(resp,paste0("~/tokens/token_ml_",recordid,"_", format(Sys.time(), "%Y-%m-%d_%H%M%S"), ".RDS"))
    }
    usuario <- Sys.info()[["user"]]
    hora <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    ultima_actualizacion <- paste0("Hecha por: ",usuario," Hora: ",hora)
    airtable_updatesinglerecord(fieldslist = list('access_token'=newaccess_token,
                                                  'refresh_token'=newrefreshtoken,
                                                  'token_expires'=newexpire,
                                                  "ultima_actualizacion"=ultima_actualizacion), 
                                tablename = "tokens", base_id = Sys.getenv('AIRTABLE_DEV_BASE'),
                                recordid = recordid)
    validat <- newaccess_token
  }
  validat
}

get_mlorder_byid <- function(orderid, mltoken){
  request(paste0("https://api.mercadolibre.com/orders/",orderid)) %>% 
    req_auth_bearer_token(mltoken) %>% 
    req_headers(accept= "application/json") %>% 
    req_headers('content-type' = 'application/x-www-form-urlencoded') %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() %>% 
    resp_body_json()
}

mlorder_bypackid <- function(orderid, mltoken) {

    # Intentar como order_id
  url_order <- paste0("https://api.mercadolibre.com/orders/", orderid)
  
  resp <- tryCatch({
    request(url_order) %>% 
      req_auth_bearer_token(mltoken) %>% 
      req_error(is_error = function(resp) FALSE) %>%
      req_perform()
  }, error = function(e) NULL)
  
  if (!is.null(resp) && last_response()$status_code %in%  c(199:299)) {
    return(resp_body_json(resp))
  }
  
  # Si falló, intentar como pack_id
  url_pack <- paste0("https://api.mercadolibre.com/packs/", orderid)
  
  resp_pack <- request(url_pack) %>% 
    req_auth_bearer_token(mltoken) %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() %>% 
    resp_body_json()
}

register_mlorder_in_airtable <- function(mlorder, ml_token,canal=NULL){
  lineitems_recordid <- register_lineitems_ml(mlorder, ml_token)
  #client_recordid <- register_client(shopifyorder)
  #shippingaddress_recordid <- register_address(shopifyorder)
  fieldslist <- list(
    'fecha'=mlorder$date_created,
    'canal_venta'='mercadolibrernd',
    'ventas_producto'=lineitems_recordid,
    'id_origen'=as.character(mlorder$id)
  )
  if(!is.null(mlorder$shipping$id)){
    fieldslist <- append(fieldslist,list('ml_id_envio'=paste0(mlorder$shipping$id)))
    ml_shipping <- get_dir_mlorder(mlorder,ml_token)
    if(length(ml_shipping)!=0){
      if(length(ml_shipping$logistic)!=0 && length(ml_shipping$logistic$mode)!=0){
        if(ml_shipping$logistic$mode=="me1"){
          fieldslist$fulfillment <- "M1"
        }
      }
    }
  }
  records <- list()
  for(i in seq_along(mlorder$payments)){
    movimiento_dinero <- airtable_getrecordslist("movimientos_dinero",Sys.getenv("AIRTABLE_CES_BASE"),
                                                 paste0("id_origen='",mlorder$payments[[i]]$id,"'"))
    if(length(movimiento_dinero)!=0){
      records[[length(records)+1]] <- movimiento_dinero[[1]]$id
    }
  }
  if(length(records)!=0){
    fieldslist <- append(fieldslist,list("movimientos_dinero"=records))
  }
  
  
  if("splitted_order" %in% mlorder$tags){
    ov_padre <- airtable_getrecordslist("ordenes_venta",Sys.getenv("AIRTABLE_CES_BASE"),paste0("ml_id_envio='",ml_shipping$sibling$sibling_id,"'"))
    if(length(ov_padre)==1){
      fieldslist <- append(fieldslist,list("ov_padre"=list(ov_padre[[1]]$id)))
      #fieldslist <- append(fieldslist, list("ov_padre" = list(ov_padre[[1]]$id)))
      
      # Copiar solicitud_produccion / transaccion_almacen a las nuevas ventas_producto y marcar vp_revisado
      vincular_relaciones_vp_padre(
        ov_padre_record    = ov_padre[[1]],
        lineitems_recordid = lineitems_recordid,
        base_id            = Sys.getenv("AIRTABLE_CES_BASE")
      )
    }else if(length(ov_padre)>1){
      # Pack: varias OV padre en el mismo envío. Cada VP hija se liga a la
      # solicitud de la VP padre del mismo producto y de ahí sale su OV padre.
      liga <- ml_ligar_hijo_con_padres(
        ovs_padre          = ov_padre,
        lineitems_recordid = lineitems_recordid,
        base_id            = Sys.getenv("AIRTABLE_CES_BASE")
      )
      if(length(liga$ov_padre_ids)!=0){
        fieldslist <- append(fieldslist,list("ov_padre"=as.list(liga$ov_padre_ids)))
      }
    }

  }
  if(!is.null(canal)){
    fieldslist$canal_venta <- 'mercadolibreasm'
  }
  if(!is.null(mlorder$pack_id)){
    fieldslist <- append(fieldslist,list('ml_pack_id'=as.character(mlorder$pack_id)))
  }
  newov_content  <- airtable_createrecord(fieldslist, "ordenes_venta", Sys.getenv('AIRTABLE_CES_BASE'))
  
  if(!is.null(newov_content)){
    if(!is.null(mlorder$shipping$id)){
      dir_id <- register_shippingadd_ml_atb(mlorder, ml_token, newov_content$id)
      register_client_ml(mlorder,ml_token,dir_id,newov_content$id)
    }
  }
  return(newov_content)
}

#get_shipmentdetails
mlorder_checkfullfilment <- function(mlorder, ml_token){
  resp <- "order_without_shippingid"
  shipid <- mlorder$shipping$id
  if(!is.null(shipid)){
    request(paste0("https://api.mercadolibre.com/shipments/",shipid)) %>% 
      req_auth_bearer_token(ml_token) %>% 
      req_headers(accept= "application/json") %>% 
      req_headers('content-type' = 'application/x-www-form-urlencoded') %>% 
      req_perform()
    
    shipment_details <- last_response() %>% resp_body_json()
    resp <- shipment_details$logistic_type 
    if(is.null(resp)){
      resp <- "seller_fulfilled"
    }
  }
  resp
}

get_dir_mlorder <- function(mlorder,mltoken){
  shipmenturl <- paste0("https://api.mercadolibre.com/shipments/",
                        mlorder$shipping$id)
  
  mlshipment <- request(shipmenturl) %>%
    req_auth_bearer_token(mltoken) %>%
    req_headers(accept= "application/json") %>%
    req_headers("x-format-new"=TRUE) %>% 
    req_headers('content-type' = 'application/x-www-form-urlencoded') %>%
    req_perform() %>%
    resp_body_json()
  
  return(mlshipment)
}

get_ml_shipments <- function(id,ml_token){
  shipmenturl <- paste0("https://api.mercadolibre.com/shipments/",
                        id)
  
  mlshipment <- request(shipmenturl) %>%
    req_auth_bearer_token(ml_token) %>%
    req_headers(accept= "application/json") %>%
    req_headers("x-format-new"=TRUE) %>% 
    req_headers('content-type' = 'application/x-www-form-urlencoded') %>%
    req_perform() %>%
    resp_body_json()
  
  return(mlshipment)
}

register_shippingadd_ml_atb <- function(mlorder, mltoken, atb_recid_ovml){
  mlshipment <- get_dir_mlorder(mlorder,mltoken)
  fieldslist <- list(
    'nombre_destinatario'= mlshipment$destination$receiver_name,
    'telefono_destino' = mlshipment$destination$receiver_phone,
    'calle'= mlshipment$destination$shipping_address$address_line,
    'numero_exterior'= mlshipment$destination$shipping_address$street_number,
    'codigo_postal'= mlshipment$destination$shipping_address$zip_code,
    'colonia'= mlshipment$destination$shipping_address$neighborhood$name,
    'ciudad'= mlshipment$destination$shipping_address$city$name,
    'estado'= mlshipment$destination$shipping_address$state$name,
    'referencias'= mlshipment$destination$shipping_address$comment,
    'ordenes_venta'=list(atb_recid_ovml)
  )
  if(!is.null(mlshipment$logistic$type)){
    if(mlshipment$logistic$type != "fulfillment"){
      recordid <- airtable_createrecord(fieldslist,"direcciones",Sys.getenv('AIRTABLE_CES_BASE'))
      return(recordid)
    } 
  }else{
    if(!"splitted_order" %in% mlorder$tags){
      recordid <- airtable_createrecord(fieldslist,"direcciones",Sys.getenv('AIRTABLE_CES_BASE'))
      return(recordid)
    }
  }
}

register_lineitems_ml <- function(mlorder, ml_token){
  vp_recordidlist <- vector(mode="list", 1)
  
  cantidad <- as.double(mlorder$order_items[[1]]$quantity)
  nombre_producto <- mlorder$order_items[[1]]$item$title
  precio <- as.double(mlorder$order_items[[1]]$unit_price)
  sku <- mlorder$order_items[[1]]$item$seller_sku
  if(!is.null(sku)){
    if(sku=="07503059542550"){
      sku <- "11363"
    }
    
    sku <- sub("-.*", "", sku)
  }
  
  # }else{
  #   sku <- "10700"
  # }
  
  comentarios <- ""
  fullfilment_type <- mlorder_checkfullfilment(mlorder, ml_token)
  if(fullfilment_type=="fulfillment" || mlorder$seller$id==Sys.getenv("SELLERID_ML_ASM")){
    fieldslist <- list(
      'cantidad'=cantidad,
      'helper_product_name'=nombre_producto,
      'precio_unitario'=precio,
      'pendiente_envio'=0,
      'vp_revisada'=TRUE,
      'comentarios'=comentarios)
  }else{
    fieldslist <- list(
      'cantidad'=cantidad,
      'helper_product_name'=nombre_producto,
      'precio_unitario'=precio,
      'pendiente_envio'=cantidad,
      'comentarios'=comentarios)
    if("splitted_order" %in% mlorder$tags){
      ml_shipping <- get_dir_mlorder(mlorder,ml_token)
      ov_padre <- airtable_getrecordslist("ordenes_venta",Sys.getenv("AIRTABLE_CES_BASE"),paste0("ml_id_envio='",ml_shipping$sibling$sibling_id,"'"))
      if(length(ov_padre)==1){
        if(length(ov_padre[[1]]$fields$recibos)!=0){
          fieldslist <- list(
            'cantidad'=cantidad,
            'helper_product_name'=nombre_producto,
            'precio_unitario'=0,
            'pendiente_envio'=0,
            'vp_revisada'=TRUE,
            'comentarios'=comentarios)
        }
      }
    }
  }
  
  if(!is.null(sku) && str_detect(sku,"^\\d\\d\\d\\d\\d$") ){
    product_recordid_list <- airtable_getrecordslist("productos",Sys.getenv('AIRTABLE_CES_BASE'), 
                                                     formula=paste0("sku=",sku))
    if(length(product_recordid_list)==0){
      product_recordid_list <- airtable_getrecordslist("productos",Sys.getenv('AIRTABLE_CES_BASE'), 
                                                       formula=paste0("AND(FIND('",sku,"',sku),NOT(FIND('-',sku)))"))
    }
    recordid_producto <- list(producto=list(product_recordid_list[[1]]$id))
    fieldslist <- append(fieldslist, recordid_producto)
  }
  newvp_content  <- airtable_createrecord(fieldslist, "ventas_producto", Sys.getenv('AIRTABLE_CES_BASE'))
  if(!is.null(newvp_content)){
    vp_recordidlist[[1]] <- newvp_content$id[[1]]
  }else{
    print(paste0("hubo un problema al registrar la el line_item 
                   (venta_producto #"))
  }
  vp_recordidlist
}

transaccion_mlfull <- function(ml_order,orden_venta){
  fields <- list()
  if(ml_order$seller$id == Sys.getenv("SELLERID_ML_ASM")){
    ubicacion <- "ml_full_asm"
    return(NULL)
  }else{
    ubicacion <- "ml_full_rnd"
  }
  venta_producto <- airtable_getrecorddata_byid(orden_venta$fields$ventas_producto[[1]],"ventas_producto",
                                                Sys.getenv("AIRTABLE_CES_BASE"))
  fields <- list(
    'tipo'='baja',
    "producto"=venta_producto$fields$producto,
    "ventas_producto"=orden_venta$fields$ventas_producto,
    "comentarios"= paste0(orden_venta$fields$id_origen," creada mediante R ", orden_venta$field$ml_pack_id),
    "cantidad"=venta_producto$fields$cantidad,
    "ubicacion"= ubicacion
  )
  airtable_createrecord(fields, "transacciones_almacen",Sys.getenv("AIRTABLE_CES_BASE"))
}

guia_agencia_pdf <- function(ml_token,id_shipping,ruta=NULL,id_orden){
  url_envio <- paste0("https://api.mercadolibre.com/shipment_labels?shipment_ids=",id_shipping,"&response_type=pdf")
  response_envio <- request(url_envio) %>%
    req_auth_bearer_token(ml_token) %>%
    req_perform()
  if(!is.null(ruta)){
    writeBin(response_envio$body, ruta)
    return(ruta)
  }else{
    return(resp_body_raw(response_envio))
  }
}

register_client_ml <- function(ml_order,ml_token,direccion,id_orden){
  client_id <- ml_order$buyer$id
  cliente <- airtable_getrecordslist("clientes",Sys.getenv("AIRTABLE_CES_BASE"),paste0("id_mercadolibre='",client_id,"'"))
  if(length(cliente)==0){
    fields <- list(
      'telefono_principal' = direccion$fields$telefono_destino,
      'nombre'=direccion$fields$nombre_destinatario,
      'apellido_paterno'=direccion$fields$apellido_destinatario,
      'ordenes_venta'=list(id_orden),
      'nickname_ml'=ml_order$buyer$nickname,
      'fuente_contacto'="ML",
      'id_mercadolibre'=paste0(ml_order$buyer$id),
      'direccion_principal'=list(direccion$id),
      'direcciones'=list(direccion$id)
    )
    airtable_createrecord(fields,"clientes",Sys.getenv("AIRTABLE_CES_BASE"))
  }else{
    fields <- list(
      'ordenes_venta'=append(cliente[[1]]$fields$ordenes_venta,id_orden),
      'direcciones'=append(cliente[[1]]$fields$direcciones,direccion$id),
      'direccion_principal'=list(direccion$id)
    )
    airtable_updatesinglerecord(fields,"clientes",Sys.getenv("AIRTABLE_CES_BASE"),cliente[[1]]$id)
    return(cliente[[1]]$id)
  }
  
}

ml_primer_mensaje <- function(ml_order,ml_token,mensaje){
  if(!is.null(ml_order$pack_id)){
    id <- ml_order$pack_id
  }else{
    id <- ml_order$id
  }
  resp_mensaje <- request(paste0("https://api.mercadolibre.com/messages/action_guide/packs/",id,"/option")) %>%
    req_method("POST") %>%
    req_headers('Authorization'=paste0("Bearer ",ml_token)) %>% 
    req_headers('Content-type'='application/json') %>%
    req_body_json(list('option_id'='SEND_INVOICE_LINK','text'=mensaje)) %>%
    req_error(is_error = function(resp) FALSE) %>%
    req_perform()
}

responder_mensaje <- function(ml_order,ml_token,mensaje){
  if(!is.null(ml_order$pack_id)){
    id <- ml_order$pack_id
  }else{
    id <- ml_order$id
  }
  res_sup <- request(paste0("https://api.mercadolibre.com/messages/packs/",id,"/sellers/",ml_order$seller$id,"?tag=post_sale")) %>%
    req_method("POST") %>%
    req_headers('Authorization'=paste0("Bearer ",ml_token)) %>% 
    req_headers('Content-type'='application/json') %>%
    req_body_json(list('from'= list('user_id'=ml_order$seller$id),'to'=list('user_id'=ml_order$buyer$id),'text'=mensaje)) %>%
    req_error(is_error = function(resp) FALSE) %>%
    req_perform()}

ml_obtener_mensajes <- function(ml_order,ml_token){
  if(!is.null(ml_order$pack_id)){
    id <- ml_order$pack_id
  }else{
    id <- ml_order$id
  }
  res_sup <- request(paste0("https://api.mercadolibre.com/messages/packs/",id,"/sellers/",ml_order$seller$id,"?tag=post_sale")) %>%
    req_method("GET") %>%
    req_headers('Authorization'=paste0("Bearer ",ml_token)) %>% 
    req_headers('Content-type'='application/json') %>%
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() %>% 
    resp_body_json()
}

ml_separar_orden <- function(ml_order,ml_token){
  shipment_id <- ml_order$shipping$id
  cantidad1 <- dividir_entero(ml_order$order_items[[1]]$quantity)[[1]]
  cantidad2 <- dividir_entero(ml_order$order_items[[1]]$quantity)[[2]]
  json <- paste0('{
    "reason": "OTHER_MOTIVE",
    "packs": [
        {
            "orders": [
                {
                    "id": "',ml_order$id,'",
                    "quantity": ', cantidad1 ,'
                }
            ]
        },
        {
            "orders": [
                {
                    "id": "',ml_order$id,'",
                    "quantity": ',cantidad2 ,'
                }
            ]
        }
    ]
}')
  
  
  
  resp <- request(paste0("https://api.mercadolibre.com/shipments/", shipment_id, "/split")) %>%
    req_method("POST") %>% 
    req_headers("Authorization" = paste0("Bearer ", ml_token),
                "x-format-new" = "true") %>% 
    req_body_json(fromJSON(json)) %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() %>% 
    resp_body_json()
} 

ml_preguntas <- function(question_id,ml_token){
  resp <- request(paste0("https://api.mercadolibre.com/questions/", question_id)) %>% 
    req_method("GET") %>% 
    req_headers(Authorization = paste("Bearer", ml_token)) %>% 
    req_url_query(api_version = 4) %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() %>% 
    resp_body_json()
  return(resp)
}

ml_obtener_item <- function(item_id, ml_token) {
  url <- paste0("https://api.mercadolibre.com/items/", item_id)
  resp <- request(url) %>% 
    req_method("GET") %>% 
    req_headers(Authorization = paste("Bearer", ml_token)) %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() %>% 
    resp_body_json()
  # Convertimos la respuesta a JSON
  return(resp)
}

ml_obtener_precio_item <- function(item_id, ml_token) {
  url <- paste0("https://api.mercadolibre.com/users/222059644/shipping_options/free?item_id=", item_id)
  resp <- request(url) %>% 
    req_method("GET") %>% 
    req_headers(Authorization = paste("Bearer", ml_token)) %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() %>% 
    resp_body_json()
  # Convertimos la respuesta a JSON
  return(resp)
}

ml_obtener_variante <- function(user_product,ml_token){
  varianturl <- paste0("https://api.mercadolibre.com/user-products/",user_product)
  mlvariant <- request(varianturl) %>%
    req_auth_bearer_token(ml_token) %>%
    req_headers(accept= "application/json") %>%
    req_headers("x-format-new"=TRUE) %>% 
    req_headers('content-type' = 'application/x-www-form-urlencoded') %>%
    req_perform() %>%
    resp_body_json()
}

ml_obtener_user <- function(user_id, ml_token) {
  url <- paste0("https://api.mercadolibre.com/users/", user_id)
  resp <- request(url) %>% 
    req_method("GET") %>% 
    req_headers(Authorization = paste("Bearer", ml_token)) %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() %>% 
    resp_body_json()
  # Convertimos la respuesta a JSON
  return(resp)
}

ml_responder_pregunta <- function(id,mensaje,ml_token){
  body <- list(
    "question_id" = id,
    "text" = mensaje
  )
  resp <- request("https://api.mercadolibre.com/answers") %>% 
    req_headers(
      "Authorization" = paste0("Bearer ", ml_token),
      "Content-Type" = "application/json") %>% 
    req_body_json(body) %>%
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() %>% 
    resp_body_json()
}

ml_status_item <- function(id_item,ml_token,status){
  url <- paste0("https://api.mercadolibre.com/items/",id_item)
  resp <- request(url) %>% 
    req_method("PUT") %>% 
    req_auth_bearer_token(ml_token) %>% 
    req_headers("accept"= "application/json") %>% 
    req_headers('content-type' = 'application/json') %>% 
    req_body_json(list("status"=status)) %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() %>% 
    resp_body_json()
} 

ml_update_attributes_item <- function(id_item, ml_token, attributes) {
  
  url <- paste0("https://api.mercadolibre.com/items/", id_item)
  
  resp <- request(url) %>% 
    req_method("PUT") %>% 
    req_auth_bearer_token(ml_token) %>% 
    req_headers(
      "accept" = "application/json",
      "content-type" = "application/json"
    ) %>% 
    req_body_json(
      list(
        attributes = attributes
      )
    ) %>% 
    req_error(is_error = function(resp) FALSE) %>% 
    req_perform() %>% 
    resp_body_json()
  
  return(resp)
}

ml_shipping_free <- function(id_item, ml_token) {
  url <- paste0("https://api.mercadolibre.com/items/", id_item)
  
  resp <- request(url) %>% 
    req_method("PUT") %>% 
    req_auth_bearer_token(ml_token) %>% 
    req_headers(
      "accept" = "application/json",
      "content-type" = "application/json"
    ) %>% 
    req_body_json(list(
      shipping = list(
        mode = "not_specified",
        local_pick_up = FALSE,
        free_shipping = TRUE,
        methods = list(),
        costs = list()
      )
    )) %>% 
    req_error(is_error = function(resp) FALSE) %>% 
    req_perform() %>% 
    resp_body_json()
  
  return(resp)
}

ml_eliminar_item <- function(id_item,ml_token){
  url <- paste0("https://api.mercadolibre.com/items/",id_item)
  resp <- request(url) %>% 
    req_method("PUT") %>% 
    req_auth_bearer_token(ml_token) %>% 
    req_headers("accept"= "application/json") %>% 
    req_headers('content-type' = 'application/json') %>% 
    req_body_json(list("deleted"= "true")) %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform()%>% 
    resp_body_json()
}

ml_crear_publicacion <- function(titulo,precio,ml_token){
  # json <- paste0('{
  # "title":"',titulo,'",
  # "category_id":"MLM437179",
  # "price":',precio,',
  # "currency_id":"MXN",
  # "available_quantity":1,  
  # "buying_mode":"buy_it_now",
  # "condition":"new",
  # "listing_type_id":"gold_special",
  # "status":"active",
  # "sale_terms":[
  #    {
  #       "id":"WARRANTY_TYPE",
  #       "value_name":"Garantía del vendedor"
  #    },
  #    {
  #       "id":"WARRANTY_TIME",
  #       "value_name":"60 días"
  #    }
  # ],
  # "pictures":[
  #    {
  #       "source":"https://processmediacesrir.s3.us-west-2.amazonaws.com/media-productos/D_831387-MLM50622789114_072022-O.jpg"
  #    }
  # ],
  # "attributes":[
  #    {
  #       "id":"BRAND",
  #       "value_name":"Randu"
  #    },
  #    {
  #       "id":"MANUFACTURER",
  #       "name":"Fabricante",
  #       "value_name":"Randu"
  #    },{
  #       "id":"SELLER_SKU",
  #       "name":"SKU",
  #       "value_name":"10700"
  #    },{
  #       "id":"MODEL",
  #       "name":"Modelo",
  #       "value_name":"Personalizado"
  #    },{
  #       "id":"HEIGHT",
  #       "name":"Altura",
  #       "value_name":"1 cm"
  #    },{
  #       "id":"LENGTH",
  #       "name":"Largo",
  #       "value_name":"1 cm"
  #    },{
  #       "id":"WIDTH",
  #       "name":"Ancho",
  #       "value_name":"1 cm"
  #    }
  # ]
  # }')
  titulo <- substr(titulo, 1, 60)
  data <- list(
    title = titulo,
    category_id = "MLM437179",
    price = precio,
    currency_id = "MXN",
    available_quantity = 1,
    buying_mode = "buy_it_now",
    condition = "new",
    listing_type_id = "gold_special",
    status = "active",
    sale_terms = list(
      list(id = "WARRANTY_TYPE", value_name = "Garantía del vendedor"),
      list(id = "WARRANTY_TIME", value_name = "60 días")
    ),
    pictures = list(
      list(source = "https://processmediacesrir.s3.us-west-2.amazonaws.com/media-productos/D_831387-MLM50622789114_072022-O.jpg")
    ),
    attributes = list(
      list(id = "BRAND", value_name = "Randu"),
      list(id = "MANUFACTURER", name = "Fabricante", value_name = "Randu"),
      list(id = "SELLER_SKU", name = "SKU", value_name = "10700"),
      list(id = "MODEL", name = "Modelo", value_name = "Personalizado"),
      list(id = "HEIGHT", name = "Altura", value_name = "1 cm"),
      list(id = "LENGTH", name = "Largo", value_name = "1 cm"),
      list(id = "WIDTH", name = "Ancho", value_name = "1 cm"),
      list(id = "INCLUDES_ASSEMBLY_MANUAL",value_name = "Sí"  # o "No", según aplique
      )
    )
  )
  url <- paste0("https://api.mercadolibre.com/items/")
  resp <- request(url) %>% 
    req_method("POST") %>% 
    req_auth_bearer_token(ml_token) %>% 
    req_headers(accept= "application/json") %>% 
    req_body_json(data) %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() %>% 
    resp_body_json()
  return(resp)
}

ml_crear_descripcion <- function(id_item,descripcion,ml_token){
  url <- paste0("https://api.mercadolibre.com/items/",id_item,"/description")
  resp <- request(url) %>% 
    req_method("POST") %>% 
    req_auth_bearer_token(ml_token) %>% 
    req_headers(accept= "application/json") %>% 
    req_body_json(list("plain_text"=paste0("Producto personalizado: ", descripcion))) %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() %>% 
    resp_body_json()
}

ml_cerrar_item <- function(ml_token){
  # Recolectar todas las publicaciones
  items <- c()
  offset <- 0
  limit <- 50
  while(T) {
    fecha_desde <- format(Sys.Date() - 2, "%Y-%m-%dT00:00:00.000Z") 
    fecha_desde <- Sys.Date()-3
    res <- request(paste0("https://api.mercadolibre.com/users/", Sys.getenv("SELLERID_ML_RANDU"), "/items/search")) %>%
      req_auth_bearer_token(ml_token) %>%
      req_url_query(items.date_created.from = fecha_desde, offset = offset, limit = limit) %>%
      req_perform() %>% 
      resp_body_json()
    items <- c(items, res$results)
    if(!last_response()$status_code %in% c(199:299)){
      print(resp_body_json())
      break
    }
   # break
    offset <- offset + limit
    if (length(res$results) < limit) {
      return(res)
      break
    }
    
  print(offset)
  
  }
}

ml_subir_publicaciones_air <- function(item,ml_token){
  subtitle <- ""
  sku <- 0
  if(item$shipping$mode == "me2"){
    if(!is.null(item$shipping$logistic_type)){
      if(item$shipping$logistic_type == "fulfillment"){
        envio <- "Fulfillment by marketplace"
      }else{
        envio <- "Agencia"
      }
    }else{
      envio <- "Agencia"
    }
  }else{
    envio <- "Fulfillment by Randu"
  }
  if(item$status == "paused"){
    status <- "Pausada"
  }else{
    if(item$status == "active"){
      status <- "Activo"
    }else{
      if(item$status == "closed"){
        status <- "Cerrado"
      }else{
        status <- "Inactivo"
      }
    }
  }
  # for(k in 1:length(id_img_var[[j]]$selectedoptions)){
  #   if(k==1){
  #     subtitle <- paste0(id_img_var[[j]]$selectedoptions[[k]]$name,": ",id_img_var[[j]]$selectedoptions[[k]]$value)
  #   }
  #   
  # }
  # 
  if(length(item$variations)!=0){
    for(variante in item$variations){
      subtitle <- ""
      user_product <- ml_obtener_variante(variante$user_product_id,ml_token)
      if(variante$available_quantity == 0){
        status <- "Pausada"
      }
      for(i in seq_along(user_product$attributes)){
        subtitle <- paste0(subtitle,user_product$attributes[[i]]$name,": ",user_product$attributes[[i]]$values[[1]]$name,"/")
        
        if(str_detect(tolower(user_product$attributes[[i]]$name),"sku")){
          sku <- user_product$attributes[[i]]$values[[1]]$name
        }
      }
      producto <- airtable_getrecordslist("productos",Sys.getenv("AIRTABLE_CES_BASE"),paste0("sku=",sku))
      fields <- list(
        "canal"= "mercadolibre randu",
        "id_canal" = item$id,
        "titulo" = item$title,
        "product_id"= variante$user_product_id,
        "subtitulo"=subtitle,
        "status"=status,
        "tipo_envio"=envio,
        "stock_publicacion"=variante$available_quantity
      )
      if(length(producto)!=0){
        fields <- append(fields,list("producto"=list(producto[[1]]$id)))
      }
      if(!is.null(variante$inventory_id)){
        url_etiqueta <- paste0("https://processmediacesrir.s3.us-west-2.amazonaws.com/publicaciones/etiqueta_marketplace/",variante$inventory_id,".pdf")
        fields <- append(fields,list("id_inventario_marketplace"=variante$inventory_id ,"etiqueta_marketplace"=list(list("url"=url_etiqueta))))
      }
      airtable_createrecord(fields,"publicaciones",Sys.getenv("AIRTABLE_CES_BASE"))
      if(!last_response()$status_code %in% c(199:299)){
        mensaje <- paste0("No se pudo subir una nueva publicacion con variantes: ",item$title,"\nlast_response:",
                          toJSON(last_response() %>% resp_body_json()),"\nlast_request:",
                          toJSON(last_request()$body))
        print(mensaje)
        enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje)
      }
    }
  }else{
    subtitle <- ""
    for(i in seq_along(item$attributes)){
      subtitle <- paste0(subtitle,item$attributes[[i]]$name,": ",item$attributes[[i]]$value_name,"/")
      
      if(str_detect(tolower(item$attributes[[i]]$name),"sku")){
        sku <- item$attributes[[i]]$value_name
      }
    }
    producto <- airtable_getrecordslist("productos",Sys.getenv("AIRTABLE_CES_BASE"),paste0("sku=",sku))
    fields <- list(
      "canal"= "mercadolibre randu",
      "id_canal" = item$id,
      "titulo" = item$title,
      "subtitulo"=subtitle,
      "status"=status,
      "tipo_envio"=envio,
      "stock_publicacion"=item$available_quantity
    )
    if(length(producto)!=0){
      fields <- append(fields,list("producto"=list(producto[[1]]$id)))
    }
    if(!is.null(item$inventory_id)){
      #url_etiqueta <- paste0("https://processmediacesrir.s3.us-west-2.amazonaws.com/publicaciones/etiqueta_marketplace/",item$inventory_id,".pdf")
      fields <- append(fields,list("id_inventario_marketplace"=item$inventory_id ))#,"etiqueta_marketplace"=list(list("url"=url_etiqueta))))
    }
    airtable_createrecord(fields,"publicaciones",Sys.getenv("AIRTABLE_CES_BASE"))
    if(!last_response()$status_code %in% c(199:299)){
      mensaje <- paste0("No se pudo subir una nueva publicacion: ",item$title,"\nlast_response:",
                        toJSON(last_response() %>% resp_body_json()),"\nlast_request:",
                        toJSON(last_request()$body))
      print(mensaje)
      enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje)
    }
  }
}

ml_actualizar_publicaciones_air <- function(item,publicacion,ml_token){
  subtitle <- ""
  sku <- 0
  if(item$shipping$mode == "me2"){
    if(!is.null(item$shipping$logistic_type)){
      if(item$shipping$logistic_type == "fulfillment"){
        envio <- "Fulfillment by marketplace"
      }else{
        envio <- "Agencia"
      }
    }else{
      envio <- "Agencia"
    }
  }else{
    envio <- "Fulfillment by Randu"
  }
  
  if(item$status == "paused"){
    status <- "Pausada"
  }else{
    if(item$status == "active"){
      status <- "Activo"
    }else{
      if(item$status == "closed"){
        status <- "Cerrado"
      }else{
        status <- "Inactivo"
      }
    }
  }
  if(length(item$variations)==0){
    precio <- ml_obtener_precio_item(item$id,ml_token)
    publicacion <- publicacion[[1]]
    for(i in seq_along(item$attributes)){
      subtitle <- paste0(subtitle,item$attributes[[i]]$name,": ",item$attributes[[i]]$value_name,"/")
      
      if(str_detect(tolower(item$attributes[[i]]$name),"sku")){
        sku <- item$attributes[[i]]$value_name
      }
    }
    
    producto <- airtable_getrecordslist("productos",Sys.getenv("AIRTABLE_CES_BASE"),paste0("sku=",sku))
    
    fields <- list(
      "titulo" = item$title,
      "subtitulo"=subtitle,
      "status"=status,
      "tipo_envio"=envio,
      "stock_publicacion"=item$available_quantity
    )
    if(!is.null(precio$coverage$all_country$billable_weight)){
      fields$peso_facturable_publicacion <- precio$coverage$all_country$billable_weight
    }
    if(!is.null(precio$coverage$all_country$list_cost)){
      fields$precio_envio <- precio$coverage$all_country$list_cost
    }
    if(length(producto)!=0){
      fields <- append(fields,list("producto"=list(producto[[1]]$id)))
    }
    if(!is.null(item$inventory_id)){
      #url_etiqueta <- paste0("https://processmediacesrir.s3.us-west-2.amazonaws.com/publicaciones/etiqueta_marketplace/",item$inventory_id,".pdf")
      fields <- append(fields,list("id_inventario_marketplace"=item$inventory_id ))
    }
    #airtable_createrecord(fields,"publicaciones",Sys.getenv("AIRTABLE_CES_BASE"))
    airtable_updatesinglerecord(fields,"publicaciones",Sys.getenv("AIRTABLE_CES_BASE"),publicacion$id)
    if(!last_response()$status_code %in% c(199:299)){
      print("Al actualizar")
      print(item$title)
    }
  }else{
    for(variante in item$variations){
      print(item$id)
      subtitle <- ""
      publicacion_variante <- buscar_primera_por_valor(publicacion,variante$user_product_id)
      user_product <- ml_obtener_variante(variante$user_product_id,ml_token)
      if(variante$available_quantity == 0){
        status <- "Pausada"
      }
      for(i in seq_along(user_product$attributes)){
        subtitle <- paste0(subtitle,user_product$attributes[[i]]$name,": ",user_product$attributes[[i]]$values[[1]]$name,"/")
        
        if(str_detect(tolower(user_product$attributes[[i]]$name),"sku")){
          sku <- user_product$attributes[[i]]$values[[1]]$name
        }
      }
      producto <- airtable_getrecordslist("productos",Sys.getenv("AIRTABLE_CES_BASE"),paste0("sku=",sku))
      fields <- list(
        "titulo" = item$title,
        "product_id"= variante$user_product_id,
        "subtitulo"=subtitle,
        "tipo_envio"=envio,
        "status"=status,
        "stock_publicacion"=variante$available_quantity
      )
      if(length(producto)!=0){
        fields <- append(fields,list("producto"=list(producto[[1]]$id)))
      }
      if(!is.null(variante$inventory_id)){
        url_etiqueta <- paste0("https://processmediacesrir.s3.us-west-2.amazonaws.com/publicaciones/etiqueta_marketplace/",variante$inventory_id,".pdf")
        fields <- append(fields,list("id_inventario_marketplace"=variante$inventory_id ,"etiqueta_marketplace"=list(list("url"=url_etiqueta))))
      }
      if(!is.null(publicacion_variante)){
        airtable_updatesinglerecord(fields,"publicaciones",Sys.getenv("AIRTABLE_CES_BASE"),publicacion_variante$record_id)
        if(!last_response()$status_code %in% c(199:299)){
          mensaje <- paste0("No se pudo actualizar una publicacion: ",item$title,"\nlast_response:",
                            toJSON(last_response() %>% resp_body_json()),"\nlast_request:",
                            toJSON(last_request()$body))
          print(mensaje)
          enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje)
        }
      }else{
        
        fields <- append(fields,list("canal"= "mercadolibre randu","id_canal" = item$id))
        airtable_createrecord(fields,"publicaciones",Sys.getenv("AIRTABLE_CES_BASE"))
        if(!last_response()$status_code %in% c(199:299)){
          mensaje <- paste0("No se pudo subir una publicacion: ",item$title,"\nlast_response:",
                            toJSON(last_response() %>% resp_body_json()),"\nlast_request:",
                            toJSON(last_request()$body))
          print(mensaje)
          enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje)
        }
      }
      
      # airtable_createrecord(fields,"publicaciones",Sys.getenv("AIRTABLE_CES_BASE"))
      # if(!last_response()$status_code %in% c(199:299)){
      #   print(item$title)
      # }
    }
  }
}

ml_operaciones_fulfillment <- function(id_operacion,ml_token){
  url <- paste0("https://api.mercadolibre.com/stock/fulfillment/operations/", id_operacion)
  resp <- request(url) %>% 
    req_method("GET") %>% 
    req_headers(Authorization = paste("Bearer", ml_token)) %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() %>% 
    resp_body_json()
  return(resp)
}

ml_stock_item <- function(id_item,ml_token,stock){
  url <- paste0("https://api.mercadolibre.com/items/",id_item)
  resp <- request(url) %>% 
    req_method("PUT") %>% 
    req_auth_bearer_token(ml_token) %>% 
    req_headers(accept= "application/json") %>% 
    req_headers('content-type' = 'application/x-www-form-urlencoded') %>% 
    req_body_json(list("available_quantity" = stock)) %>% 
    req_perform()
}

pausar_publicaciones_ml <- function(){
  productos  <- readRDS("publicaciones_a_pausar.RDS")
  ml_token <- get_active_token()
  if(productos[[1]]=="activo"){
    contar <- airtable_getrecordslist("solicitudes_produccion",Sys.getenv("AIRTABLE_CES_BASE"),
                                      "AND({empacado}='',{prioridad}='8 - Antes de las 12',FIND('2000',{comentarios}),
                                      NOT(FIND('caja',{producto_solicitado})),{origen}!='empaque CNC',{origen}!='pieza')")
    #contar <- airtable_getrecordslist("solicitudes_produccion",Sys.getenv("AIRTABLE_CES_BASE"),"AND(FIND('VP17600 - 10914 - recibidor 100x30 - 25mm negro',{venta_producto}))")
    if(length(contar)!=0){
      contar_productos <- sapply(contar, function(x){
        if(!str_detect(x$fields$producto_solicitado,"caja")){
          x$fields$cantidad
        }else{0}
      },simplify = T)
      contar_cajas <- sapply(contar, function(x){
        if(str_detect(x$fields$producto_solicitado,"caja")){
          x$fields$cantidad
        }else{0}
      },simplify = T)
      contar_productos <- quitar_null(contar_productos)
      if(sum(contar_productos)>10){
        
        ml_status_publicacion_agencia(ml_token,"paused")
        productos[[1]] <- "pausa"
        saveRDS(productos,"publicaciones_a_pausar.RDS")
        #enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),"Se pausaron las publicaciones")
      }
    }
  }
}

ml_agencia_sin_partes <- function(){
  publicaciones_agencia <- airtable_getrecordslist("publicaciones",Sys.getenv("AIRTABLE_CES_BASE"),
                                                   "AND({canal}='mercadolibre randu',{tipo_envio}='Agencia',NOT({status}='Inactivo'),NOT({status}='Cerrado'))")
  productos <- sapply(publicaciones_agencia,function(x){
    producto <- airtable_getrecorddata_byid(x$fields$producto[[1]],"productos",Sys.getenv("AIRTABLE_CES_BASE"))
    if(length(producto$fields$paquetes)<=1 && !is.null(producto$fields$item_produccion)){
      return(x$fields$id_canal)
    }
  })
  if(file.exists("publicaciones_a_pausar.RDS")) {
    publicaciones_a_pausar <- readRDS("publicaciones_a_pausar.RDS")
    status <- publicaciones_a_pausar[[1]]
    productos <- quitar_null(productos)
    if(status == "pausa"){
      ml_token <- get_active_token()
      dar_de_baja <- setdiff(productos,publicaciones_a_pausar[-1])
      dar_de_alta <- setdiff(publicaciones_a_pausar[-1],productos)
      if(length(dar_de_baja) !=0){
        ml_status_conjunto_publicaciones(dar_de_baja,ml_token,"paused")
      }
      if(length(dar_de_alta) !=0){
        ml_status_conjunto_publicaciones(dar_de_alta,ml_token,"active")
      } 
    }
    productos <- append(status,productos)
    productos <- unique(productos)
    saveRDS(productos,"publicaciones_a_pausar.RDS")
    return(productos)
  } else {
    status <- "activo"
    productos <- quitar_null(productos)
    productos <- append(status,productos)
    productos <- unique(productos)
    saveRDS(productos,"publicaciones_a_pausar.RDS")
    return(productos)
  }
  
}

ml_status_conjunto_publicaciones <- function(productos,ml_token,status){
  
  if(length(productos)>=1 ){
    productos <- productos[-1]
    for(i in 1:length(productos)){
      item_no_cambio <- ml_obtener_item(productos[[i]],ml_token)
      if(item_no_cambio$status == "under_review"){
        next
      }
      #item <- ml_status_item(productos[[i]],ml_token,status)
      item <- ml_stock_item(productos[[i]],ml_token,"0")
      if(!last_response()$status_code %in% c(199:299) ){
        causa <- toJSON(last_response() %>% resp_body_json())
        
        if(length(item$cause)!=0){
          no_stock <- F
          for(i in seq_along(item$cause)){
            no_stock <- no_stock || str_detect(item$cause[[i]]$message,"stock") || str_detect(item$cause[[i]]$message,"not possible to activate")
          }
          if(no_stock){
            if(productos[[i]]!="MLM3483951916"){
              aux <- ml_stock_item(productos[[i]],ml_token,10)
              if(!last_response()$status_code %in% c(199:299) ){
                
                mensaje_dar_pausa <- paste0("El item: ",item_no_cambio$id," ",item_no_cambio$title,"\nNo se pudo poner en ",
                                            status," ni cambiar la cantidad\n",toJSON(last_response() %>% resp_body_json()))
                enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje_dar_pausa)
              }
            }
            
          }else{
            mensaje_dar_pausa <- paste0("El item: ",item_no_cambio$id," ",item_no_cambio$title,"\nNo se pudo poner en ",
                                        status,"\n",causa)
            enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje_dar_pausa)
          }
        }else{
          mensaje_dar_pausa <- paste0("El item: ",item_no_cambio$id," ",item_no_cambio$title,"\nNo se pudo poner en ",
                                      status,"\n",causa)
          enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje_dar_pausa)
        }
      }else{
        if(item$status != status){
          mensaje_dar_pausa <- paste0("El item: ",item$id," ",item$title,"\n",
                                      "No se pudo poner en ",status)
          enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje_dar_pausa)
        }
        if(item$available_quantity<2){
          if(item$id !="MLM3483951916"){
            aux <- ml_stock_item(item$id,ml_token,10)
            if(!last_response()$status_code %in% c(199:299) ){
              mensaje_dar_pausa <- paste0("El item: ",item$id," ",item$title,"\nNo se pudo poner cambiar la cantidad\n",
                                          toJSON(last_response() %>% resp_body_json()))
              enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje_dar_pausa)
            }
          }
        }
      }
    }
  }
}

ml_status_publicacion_agencia <- function(ml_token,status,flag_msg=T){
  productos_pausados <- list()
  productos  <- readRDS("publicaciones_a_pausar.RDS")
  if(length(productos)>1 ){
    productos <- productos[-1]
    for(i in 1:length(productos)){
      Sys.sleep(1.5)
      item_no_cambio <- ml_obtener_item(productos[[i]],ml_token)
      if(item_no_cambio$status == "under_review"){
        next
      }
      if(status == "paused" && flag_msg){
        publicacion <- airtable_getrecordslist("publicaciones",Sys.getenv("AIRTABLE_CES_BASE"),
                                               paste0("id_canal='",productos[[i]],"'"))
        if(length(publicacion)!=0){
          produc_air <- airtable_getrecorddata_byid(publicacion[[1]]$fields$producto[[1]],"productos",
                                                    Sys.getenv("AIRTABLE_CES_BASE"))
          if(produc_air$fields$cantidad_disponible_navex93>0){
            next
          }else{
            productos_pausados[[length(productos_pausados) + 1]] <-  produc_air$fields$id_productos
          }
        }else{
          productos_pausados[[length(productos_pausados) + 1]] <-  item_no_cambio$title
        }
      }
      #item <- ml_status_item(productos[[i]],ml_token,status)
      item <- ml_stock_item(productos[[i]],ml_token,"0")
      if(!last_response()$status_code %in% c(199:299) ){
        causa <- toJSON(last_response() %>% resp_body_json())
        
        if(length(item$cause)!=0){
          no_stock <- F
          for(i in seq_along(item$cause)){
            no_stock <- no_stock || str_detect(item$cause[[i]]$message,"stock") || str_detect(item$cause[[i]]$message,"not possible to activate")
          }
          if(no_stock){
            if(productos[[i]] !="MLM3483951916"){
              aux <- ml_stock_item(productos[[i]],ml_token,10)
              if(!last_response()$status_code %in% c(199:299) ){
                
                mensaje_dar_pausa <- paste0("El item: ",item_no_cambio$id," ",item_no_cambio$title,"\nNo se pudo poner en ",
                                            status," ni cambiar la cantidad\n",toJSON(last_response() %>% resp_body_json()))
                enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje_dar_pausa)
              }
            }
          }else{
            mensaje_dar_pausa <- paste0("El item: ",item_no_cambio$id," ",item_no_cambio$title,"\nNo se pudo poner en ",
                                        status,"\n",causa)
            enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje_dar_pausa)
          }
        }else{
          mensaje_dar_pausa <- paste0("El item: ",item_no_cambio$id," ",item_no_cambio$title,"\nNo se pudo poner en ",
                                      status,"\n",causa)
          enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje_dar_pausa)
        }
      }else{
        if(item$status != status){
          mensaje_dar_pausa <- paste0("El item: ",item$id," ",item$title,"\n",
                                      "No se pudo poner en ",status)
          enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje_dar_pausa)
        }
        if(item$available_quantity<2){
          if(item$id !="MLM3483951916"){
            aux <- ml_stock_item(item$id,ml_token,10)
            if(!last_response()$status_code %in% c(199:299) ){
              mensaje_dar_pausa <- paste0("El item: ",item$id," ",item$title,"\nNo se pudo poner cambiar la cantidad\n",
                                          toJSON(last_response() %>% resp_body_json()))
              enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje_dar_pausa)
            }
          }
        }
      }
    }
    if(status=="paused" && flag_msg){
      if(length(productos_pausados)>0){
        mensaje_resumen <- paste0("Se pausaron las publicaciones de agencia de los productos:\n",
                                  paste(productos_pausados,collapse = "\n"))
        enviar_mensaje_slack(Sys.getenv("SLACK_STOCK_URL"),mensaje_resumen)
        #enviar_mensaje_slack(Sys.getenv("SLACK_PRUEBA_URL"),mensaje_resumen)
      }
    }
    
  }
}

ml_items_id <- function(user_id,ml_token){
  base_url <- paste0("https://api.mercadolibre.com/users/", user_id, "/items/search")
  offset <- 0
  limit <- 50
  all_ids <- c()
  
  while(T) {
    url <- paste0(base_url, "?offset=", offset, "&limit=", limit)
    
    resp <- request(url) %>%
      req_auth_bearer_token(ml_token) %>%
      req_perform() %>%
      resp_body_json()
    
    ids <- resp$results
    total <- resp$paging$total
    
    all_ids <- append(all_ids, ids)
    
    offset <- offset + limit
    if (offset >= total){
      break
    }
  }
  
  return(all_ids)
}

ml_enviar_guia <- function(ml_order,ml_token,guia){
  ml_shipping <- get_dir_mlorder(ml_order,ml_token)
  url <- paste0("https://api.mercadolibre.com/shipments/",ml_shipping$id)
  resp <- request(url) %>% 
    req_method("PUT") %>% 
    req_auth_bearer_token(ml_token) %>% 
    req_headers("accept"= "application/json") %>% 
    req_headers('content-type' = 'application/json') %>% 
    req_body_json(list( "tracking_number"= guia[[1]],"status"= "ready_to_ship",
                        "receiver_id"= ml_shipping$destination$receiver_id,
                        "carrier_info" = list(
                          "name"= guia[[2]]
                        )
    )) %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform()%>% 
    resp_body_json()
}

ml_obtener_mensaje <- function(id_mensaje,ml_token){
  url <- paste0("https://api.mercadolibre.com/messages/", id_mensaje)
  response <- request(url) %>% 
    req_headers(
      Authorization = paste("Bearer", ml_token)
    ) %>% 
    req_url_query(tag = "post_sale") %>%   # Agrega el parámetro ?tag=post_sale
    req_perform() %>% 
    resp_body_json()
}

ml_mensaje_slack <- function(mensaje_body){
  tryCatch(
    expr = {
      hilo_enviados <- list()
      id_mensaje <- mensaje_body$id_resource
      for(i in seq_along(id_mensaje)){
        
        cuerpo <- fromJSON(mensaje_body$body[[i]])
        if(!is.null(cuerpo$attempts)){
          if(cuerpo$attempts != 1){
            next
          }
        }
        
        if(cuerpo$user_id == Sys.getenv("SELLERID_ML_ASM")){
          recordid_token <- "recQLtjnMhd4ZCiJq"
          canal <- "mercadolibreasm"
          canal_slack <- ""
          next
        }else{
          recordid_token <- ""
          canal <- NULL
          canal_slack <- "C096XTJ6T25"
        }
        ml_token <- get_active_token(recordid_token)
        slack_user_token <- Sys.getenv("SLACK_USER_TOKEN")
        mensaje_ml <- ml_obtener_mensaje(id_mensaje[[i]],ml_token)
        
        if(mensaje_ml$messages[[1]]$from$user_id != Sys.getenv("SELLERID_ML_RANDU") && mensaje_ml$messages[[1]]$from$user_id != Sys.getenv("SELLERID_ML_ASM")){
          Sys.sleep(5)
          mensajes_slack_aux <- buscar_mensajes_slack(mensaje_ml$messages[[1]]$id,slack_user_token)
          if(length(mensajes_slack_aux)!=0){
            next 
          }
          
          mensajes_slack <- buscar_mensajes_slack(mensaje_ml$messages[[1]]$message_resources[[1]]$id,slack_user_token)
          ml_order <- mlorder_bypackid(mensaje_ml$messages[[1]]$message_resources[[1]]$id,ml_token)
          if(length(ml_order$orders)!=0){
            ml_order <- mlorder_bypackid(paste0(ml_order$orders[[1]]$id),ml_token)
          }
          mensaje_hilo <- paste0(mensaje_ml$messages[[1]]$message_resources[[1]]$id,
                                 ":\nID mensaje:",mensaje_ml$messages[[1]]$id,
                                 "\n",ml_order$order_items[[1]]$item$title,"\n",ml_order$buyer$nickname,
                                 " ",ml_order$buyer$first_name, " ", ml_order$buyer$last_name,"\n",
                                 "Envió un mensaje:\n*",mensaje_ml$messages[[1]]$text,"*")
          if(length(mensajes_slack)!=0){
            mensajes_slack_canal <- subset(mensajes_slack,canal == "mensajes_mercado_libre" & usuario == "procesos") 
            
            if(length(mensajes_slack_canal$canal)!=0){
              #puede fallar por el id del canal
              slack_responder_en_hilo(Sys.getenv("SLACK_BOT_TOKEN"),mensajes_slack_canal$canal[[length(mensajes_slack_canal$ts)]],mensajes_slack_canal$ts[[length(mensajes_slack_canal$ts)]],mensaje_hilo)
            }else{
              ts_mensaje <- purrr::pluck(hilo_enviados,mensaje_ml$messages[[1]]$message_resources[[1]]$id)
              if(is.null(ts_mensaje)){
                msj_hilo <- enviar_a_slack(Sys.getenv("SLACK_BOT_TOKEN"),canal_slack,mensaje_hilo)
                if(msj_hilo$ok){
                  hilo_enviados[[length(hilo_enviados) + 1]] <- list("ts"=msj_hilo$ts,"canal"=msj_hilo$channel)
                  names(hilo_enviados)[[length(hilo_enviados)]] <- mensaje_ml$messages[[1]]$message_resources[[1]]$id
                }
              }else{
                slack_responder_en_hilo(Sys.getenv("SLACK_BOT_TOKEN"),ts_mensaje$canal,ts_mensaje$ts,mensaje_hilo)
                
              }
              #enviar_mensaje_slack(Sys.getenv("SLACK_MENSAJES_ML_URL"),mensaje_hilo)
            }
          }else{
            ts_mensaje <- purrr::pluck(hilo_enviados,mensaje_ml$messages[[1]]$message_resources[[1]]$id)
            if(is.null(ts_mensaje)){
              msj_hilo <- enviar_a_slack(Sys.getenv("SLACK_BOT_TOKEN"),canal_slack,mensaje_hilo)
              if(msj_hilo$ok){
                hilo_enviados[[length(hilo_enviados) + 1]] <- list("ts"=msj_hilo$ts,"canal"=msj_hilo$channel)
                names(hilo_enviados)[[length(hilo_enviados)]] <- mensaje_ml$messages[[1]]$message_resources[[1]]$id
              }
            }else{
              slack_responder_en_hilo(Sys.getenv("SLACK_BOT_TOKEN"),ts_mensaje$canal,ts_mensaje$ts,mensaje_hilo)
            }
          }
        }
      }
    },error=function(e){
      mensaje_error <- paste0("Ocurrio un error al enviar el mensaje de mercado libre a slack", e)
      enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje_error)
    }
  )
}

ml_full_register_op <- function(operaciones){
  tryCatch(
    expr={
      operaciones <- operaciones %>% distinct(id_resource, .keep_all = TRUE)
      operacion_id <- operaciones$id_resource
      for(i in seq_along(operacion_id)){
        fields <- list()
        cuerpo <- fromJSON(operaciones$body[[i]])
        if(cuerpo$user_id == Sys.getenv("SELLERID_ML_ASM")){
          recordid_token <- "recQLtjnMhd4ZCiJq"
          canal <- "mercadolibreasm"
          ubicacion <- "ml_full_asm"
        }else{
          recordid_token <- ""
          canal <- NULL
          ubicacion <- "ml_full_rnd"
        }
        ml_token <- get_active_token(recordid_token)
        operacion <- ml_operaciones_fulfillment(operacion_id[[i]],ml_token)
        
        if(last_response()$status_code %in% c(199:299)){
          # if(!operacion$type %in% c("SALE_CONFIRMATION", "ADJUSTMENT")){
          #   print(paste0(i, ": ",operacion$type))
          # }
          if(operacion$type %in% c("SALE_CANCELATION","INBOUND_RECEPTION","TRANSFER_DELIVERY","SALE_DELIVERY_CANCELATION")){
            publicacion <- airtable_getrecordslist("publicaciones",Sys.getenv("AIRTABLE_CES_BASE"),paste0("id_inventario_marketplace='",operacion$inventory_id,"'"))
            if(length(publicacion)==0){
              print(paste0("No se pudo: ",operacion$inventory_id))
              next
            }
            id_item <- ""
            permalink <- ""
            nombre <- ""
            if(last_response()$status_code %in% c(199:299) && length(publicacion)!=0){
              id_item <- publicacion[[1]]$fields$id_canal
              nombre <- publicacion[[1]]$fields$titulo
              permalink <-   publicacion[[1]]$fields$link_ml$url      
            }
            refs <- operacion$external_references
            
            # Construir texto tipo "type - value" para cada uno
            refs_text <- sapply(refs, function(ref) {
              paste0(ref$type, " - ", ref$value)
            })
            comentarios <- paste0("Tipo: ",operacion$type,": ",paste(refs_text, collapse = ", ")," ID:",operacion$id )
            cantidad <- operacion[["detail"]][["available_quantity"]]
            if(is.null(cantidad)){
              cantidad <- 1
              comentarios <- paste0(comentarios," ",toJSON(operacion[["detail"]]))
            }
            
            fields <- list(
              "tipo"="alta",
              "cantidad"= cantidad,
              "comentarios"=comentarios,
              "ubicacion" = ubicacion,
              "producto" = publicacion[[1]]$fields$producto
              
            )
            
          }
          if(operacion$type %in% c("TRANSFER_RESERVATION","WITHDRAWAL_RESERVATION","SALE_DELIVERY_CANCELATION")){
            publicacion <- airtable_getrecordslist("publicaciones",Sys.getenv("AIRTABLE_CES_BASE"),paste0("id_inventario_marketplace='",operacion$inventory_id,"'"))
            if(length(publicacion)==0){
              next
            }
            id_item <- ""
            permalink <- ""
            nombre <- ""
            if(last_response()$status_code %in% c(199:299) && length(publicacion)!=0){
              id_item <- publicacion[[1]]$fields$id_canal
              nombre <- publicacion[[1]]$fields$titulo
              permalink <-   publicacion[[1]]$fields$link_ml$url      
            }
            refs <- operacion$external_references
            
            # Construir texto tipo "type - value" para cada uno
            refs_text <- sapply(refs, function(ref) {
              paste0(ref$type, " - ", ref$value)
            })
            comentarios <- paste0("Tipo: ",operacion$type,": ",paste(refs_text, collapse = ", ")," ID:",operacion$id )
            cantidad <- operacion[["detail"]][["available_quantity"]]
            if(is.null(cantidad)){
              cantidad <- pluck(operacion, "detail", "not_available_quantity", .default = 0)
              comentarios <- paste0(comentarios," ",toJSON(operacion[["detail"]]))
            }
            
            fields <- list(
              "tipo"="baja",
              "cantidad"= safe_abs_numeric(cantidad),
              "comentarios"=comentarios,
              "ubicacion" = ubicacion,
              "producto" = publicacion[[1]]$fields$producto
            )
          }
          if(operacion$result$available_quantity==0 && operacion$result$total == 0){
            id_item <- ""
            permalink <- ""
            nombre <- ""
            publicacion <- airtable_getrecordslist("publicaciones",Sys.getenv("AIRTABLE_CES_BASE"),paste0("id_inventario_marketplace='",operacion$inventory_id,"'"))
            if(last_response()$status_code %in% c(199:299) && length(publicacion)!=0){
              id_item <- publicacion[[1]]$fields$id_canal
              nombre <- publicacion[[1]]$fields$titulo
              permalink <-   publicacion[[1]]$fields$link_ml$url
            }
            mensaje_operacion <- paste0("El stock de la publicacion: ", id_item, "  ", nombre,"\n",permalink
                                        ,"\nID del inventario de fulfillment: ",operacion$inventory_id,"\n"
                                        ,"Se quedo sin stock en full por la operacion: ",operacion$type," ",operacion$detail$available_quantity)
            if(operacion$type!="ADJUSTMENT"){
              enviar_mensaje_slack(Sys.getenv("SLACK_STOCK_FULL_ML_URL"),mensaje_operacion)
            }
          }
          if(length(fields)!=0){
            fields$comentarios <- paste0(fields$comentarios," FECHA:",Sys.Date())
            airtable_createrecord(fields,"transacciones_almacen",Sys.getenv("AIRTABLE_CES_BASE"))
          }
          
        }else{
          mensaje <- paste0("No se pudo registrar transaccion de almacen de full por:\n ",
                            "ERROR: ",last_response()$status_code,
                            "ID Mercado libre: ",operacion_id[[i]], "ID Supabase: ",
                            operaciones$id[[i]],"\n",last_response() %>% resp_body_string(),
                            "\nRevise y compruebe que sucedio")
          enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje)
        }
      }
    },error=function(e){
      if(!is.null(last_response() %>% resp_body_string())){
        mensaje <- paste0("Ocurrio un error al registrar transaccion de almacen de full:\n ",
                          "ERROR: ",e,"  STATUS:", last_response()$status_code,
                          " ID Mercado libre: ",operacion_id[[i]], " ID Supabase: ",
                          operaciones$id[[i]],"\n",last_response() %>% resp_body_string(),
                          "\nRevise y compruebe que sucedio")
      }else{
        mensaje <- paste0("Ocurrio un error al registrar transaccion de almacen de full:\n ",
                          "ERROR: ",e)
      }
      
      enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje)
    }
  )
  
}

ml_full_saldo_inicial <- function(){
  publicaciones_full <- airtable_getrecordslist("publicaciones",Sys.getenv("AIRTABLE_CES_BASE"),
                                                paste0("AND(canal='mercadolibre randu',tipo_envio='Fulfillment by marketplace')"))
  tabla_publicaciones <- airtable_to_table(publicaciones_full)
  ml_token <- get_active_token()
  skus_repetidos <- list()
  fields_todos <- list() 
  items <- sapply(unique(tabla_publicaciones$id_canal), function(x){
    item <- ml_obtener_item(x,ml_token)
  },simplify = F)
  for(i in 1:length(publicaciones_full)){
    if(i<=5){
      next
    }
    if(length(publicaciones_full[[i]]$fields$product_id)!=0){
      item <- buscar_primera_por_valor(items,publicaciones_full[[i]]$fields$product_id)
      if(is.null(item)){
        next
      }
      cantidad <- item$available_quantity
      sku <- publicaciones_full[[i]]$fields$producto
      if(is.null(sku)){
        print("Tu producto no tiene sku")
        next
      }
      if(sku[[1]] %in% skus_repetidos){
        print("tu producto ya fue registrado anteriormente")
        next
      }
      comentarios <- paste0("Primer registro: ",publicaciones_full[[i]]$fields$id_canal," User_product:",
                            publicaciones_full[[i]]$fields$product_id)
      skus_repetidos[[length(skus_repetidos) + 1]] <- sku[[1]]
      fields <- list("tipo"="saldo inicial",
                     "ubicacion"="ml_full_rnd",
                     "cantidad"=safe_abs_numeric(cantidad),
                     "producto"=sku,
                     "comentarios"=comentarios
                     )
      fields_todos[[length(fields_todos)+1]] <- fields
                    
    }else{
      #item <- buscar_primera_por_valor(items,publicaciones_full[[i]]$fields$id_canal)
      item <- pluck(items,publicaciones_full[[i]]$fields$id_canal)
      cantidad <- item$available_quantity
      sku <- publicaciones_full[[i]]$fields$producto
      if(is.null(sku)){
        print("Tu producto no tiene sku")
        next
      }
      if(sku[[1]] %in% skus_repetidos){
        print("tu producto ya fue registrado anteriormente")
        next
      }
      skus_repetidos[[length(skus_repetidos) + 1]] <- sku[[1]]
      comentarios <- paste0("Segundo Registro : ",publicaciones_full[[i]]$fields$id_canal," ",Sys.Date())
      fields <- list("tipo"="saldo inicial",
                     "ubicacion"="ml_full_rnd",
                     "cantidad"=safe_abs_numeric(cantidad),
                     "producto"=sku,
                     "comentarios"=comentarios)
      fields_todos[[length(fields_todos)+1]] <- fields
    }
    if(safe_abs_numeric(cantidad)==0){
      next
    }
    airtable_createrecord(fields,"transacciones_almacen",Sys.getenv("AIRTABLE_CES_BASE"))
    if(!last_response()$status_code %in% c(199:299)){
      mensaje_ml <- paste0("\nURL:",last_response()$url,"\nStatus:",last_response()$status_code,
                           "\nBody:\n",toJSON(last_response() %>% resp_body_json()),
                           "\nRequest:\n",toJSON(last_request()$body))
      enviar_mensaje_slack(Sys.getenv("SLACK_PRUEBA_URL"),mensaje_ml)
      print(i)
      break
    }
   
    #variante <- buscar_primera_por_valor(items,"MLM2203256173")
  }
  return(list("fields"=fields_todos,"skus"=skus_repetidos))
}

mp_pagos <- function(id_pago,ml_token){
  url_mp <- paste0("https://api.mercadopago.com/v1/payments/",id_pago)
  resp <- request(url_mp) %>% 
    req_method("GET") %>% 
    req_auth_bearer_token(ml_token) %>% 
    req_headers("accept"= "application/json") %>% 
    req_headers('content-type' = 'application/json') %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform()%>% 
    resp_body_json()
}

mp_getorder <- function(id_order,ml_token){
  url_mp <- paste0("https://api.mercadopago.com/v1/orders/",id_order)
  resp <- request(url_mp) %>% 
    req_method("GET") %>% 
    req_auth_bearer_token(ml_token) %>% 
    req_headers("accept"= "application/json") %>% 
    req_headers('content-type' = 'application/json') %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform()%>% 
    resp_body_json()
}

mp_get_merchant_order_byid <- function(order_id, mp_token) {
  request(paste0("https://api.mercadopago.com/merchant_orders/", order_id)) %>% 
    req_auth_bearer_token(mp_token) %>% 
    req_headers(
      Accept = "application/json",
      `Content-Type` = "application/x-www-form-urlencoded"
    ) %>% 
    req_error(is_error = function(resp) FALSE) %>% 
    req_perform() %>% 
    resp_body_json()
}

ml_get_category <- function(category_id, ml_token) {
  url <- paste0("https://api.mercadolibre.com/categories/", category_id)
  
  resp <- request(url) %>% 
    req_method("GET") %>% 
    req_auth_bearer_token(ml_token) %>% 
    req_headers("accept" = "application/json") %>% 
    req_error(is_error = function(resp) FALSE) %>% 
    req_perform() %>% 
    resp_body_json()
  
  return(resp)
}

calcular_fecha_envio <- function(shipping, cutoff_hour = 11) {
  
  now <- Sys.time()
  today <- as.Date(now)
  envio <- ml_obtener_sla_envio(shipping$id,ml_token)
  # buffering_date <- shipping$lead_time$estimated_delivery_time$pay_before
  # buffering_date <- ymd_hms(shipping$lead_time$estimated_delivery_time$pay_before)
  envio_date <- paste0(as.POSIXct(envio[["expected_date"]][1], format = "%Y-%m-%dT%H:%M:%S"))
  return(envio_date)
  if (as.numeric(format(now, "%H")) > cutoff_hour) {
    envio_date <- envio_date + 1
  }
  
  while (weekdays(envio_date) %in% c("sábado", "domingo")) {
    envio_date <- envio_date + 1
  }
  return(envio_date)
}

get_invoice_byid_order <- function(orderid, mltoken,user_id){
  request(paste0("https://api.mercadolibre.com/packs/",orderid,"/fiscal_documents")) %>% 
    req_method("GET") %>% 
    req_auth_bearer_token(mltoken) %>% 
    req_headers(accept= "application/json") %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() %>% 
    resp_body_string() %>% 
    fromJSON()
}
get_billing_info <- function(site_id="MLM", billing_id, mltoken){
  
  request(paste0(
    "https://api.mercadolibre.com/orders/billing-info/",
    site_id, "/", billing_id
  )) %>% 
    req_method("GET") %>% 
    req_auth_bearer_token(mltoken) %>% 
    req_headers(accept = "application/json") %>% 
    req_error(is_error = function(resp) FALSE) %>% 
    req_perform() %>% 
    resp_body_json()
}

get_invoice_byid <- function(id_invoice, mltoken,user_id){
  request(paste0("https://api.mercadolibre.com/users/",user_id,"/invoices/",id_invoice)) %>% 
    req_method("GET") %>% 
    req_auth_bearer_token(mltoken) %>% 
    req_headers(accept= "application/json") %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() %>%
    resp_body_json()
}

get_invoices_byid_xml <- function(seller_id,orderid,ml_token){
  #https://api.mercadolibre.com/invoices/io/documents/stream/order/2000065432198754/xml
  request(paste0("https://api.mercadolibre.com/invoices/io/documents/stream/order/",orderid,"/pdf")) %>% 
    req_method("GET") %>% 
    req_auth_bearer_token(mltoken) %>% 
    req_headers(accept= "application/json") %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() %>%
    resp_body_json()
}

get_invoice_pdf <- function(orderid,mltoken){
  resp <- request(paste0("https://api.mercadolibre.com/invoices/io/documents/stream/order/",orderid,"/pdf")) %>% 
    req_method("GET") %>% 
    req_auth_bearer_token(mltoken) %>% 
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() 
  writeBin(resp_body_raw(resp), paste0("~/facturas/",orderid,".pdf"))
}

ml_registrar_facturas <- function(noti_invoices){
  tryCatch(
    expr={
      if(nrow(noti_invoices)!=0){
        ml_token <- get_active_token()
        ml_token_asm <-  get_active_token("recQLtjnMhd4ZCiJq")
        noti_invoices_all <- noti_invoices
        noti_invoices <- noti_invoices_all %>%
          distinct(id_resource, .keep_all = TRUE)
        procesar <- setdiff(
          noti_invoices_all$id,
          noti_invoices$id
        )
        if (length(procesar) != 0) {
          supabase_updates(procesar,list("procesada"=TRUE))
        }
        
        for(i in seq_len(nrow(noti_invoices))){
          fila <- noti_invoices[i,]
          body <- fromJSON(fila$body)
          id_resource <- fila$id_resource
          if(!is.na(id_resource[[1]])){
            if(id_resource[[1]]=="NA"){
              next
            }
          }else{
            next
          }
          
          if(body$user_id==Sys.getenv("SELLERID_ML_RANDU")){
            seller_id <- Sys.getenv("SELLERID_ML_RANDU")
            ml_token <- get_active_token()
          }else{
            seller_id <- Sys.getenv("SELLERID_ML_ASM")
            ml_token <-  get_active_token("recQLtjnMhd4ZCiJq")
          }
          invoice <- get_invoice_byid(id_resource,ml_token,seller_id)
          if(!last_response()$status_code %in% c(199:299)){
            mensaje_error <- paste0("Ocurrio un error al intentar revisar la factura:\nResponse:\n",
                                    last_response() %>% resp_body_string(),"\nRequest:",last_request()$url,"\n",
                                    toJSON(last_request()$body))
            enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje_error)
            next
          }
          if(length(invoice)==0){
            mensaje_error <- paste0("Ocurrio un error al intentar revisar la factura:\nResponse:\n",
                                    last_response() %>% resp_body_string(),"\nRequest:",last_request()$url,"\n",
                                    
                                    toJSON(last_request()$body))
            enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje_error)
            next
          }
          if(length(invoice$items[[1]]$external_order_id)==0){
            print(paste0("No tiene orden id la factura :",invoice$id))
            print(invoice)
            next
          }
          orden_venta <- airtable_getrecordslist("ordenes_venta",Sys.getenv("AIRTABLE_CES_BASE"),
                                                 paste0("AND(FIND(",invoice$items[[1]]$external_order_id
                                                        ,",id_ordenes_venta))"))
          if(length(orden_venta)!=0){
            uuid_mkp <- invoice[["attributes"]][["receipt"]]
            if(is.null(uuid_mkp)){
              mensaje <- paste0()
              supabase_update(fila$id,list("procesada"=TRUE))
            }
            if(length(orden_venta[[1]]$fields$factura_marketplace)==0){
              
              airtable_updatesinglerecord(list("factura_marketplace"=uuid_mkp),"ordenes_venta",
                                          Sys.getenv("AIRTABLE_CES_BASE"),orden_venta[[1]]$id)
              #print(paste0("Se actualizo la orden: ",orden_venta[[1]]$fields$id_ordenes_venta," ",uuid_mkp))
              supabase_update(fila$id,list("procesada"=TRUE))
            }else{
              if(orden_venta[[1]]$fields$factura_marketplace!=uuid_mkp){
                airtable_updatesinglerecord(list("factura_marketplace"=uuid_mkp),"ordenes_venta",
                                            Sys.getenv("AIRTABLE_CES_BASE"),orden_venta[[1]]$id)
                #print(paste0("Se actualizo la orden: ",orden_venta[[1]]$fields$id_ordenes_venta," ",uuid_mkp))
                #supabase_update(fila$id,list("procesada"=TRUE))
              }
              #print(paste0("Ya habia sido actualizada ", orden_venta[[1]]$fields$id_ordenes_venta))
              supabase_update(fila$id,list("procesada"=TRUE))
            }
          }else{
            print(paste0(invoice$id,"\nNo se encontro la orden: ",invoice$items[[1]]$external_order_id,"\nRevisa"))
          }
          # if(i>2){
          #   break
          # }
        }
      }
    },error=function(e){
      mensaje_error <- paste0("ml_registrar_facturas: Ocurrio un error al intentar registra el UUID de las ordenes:\n",e)
      enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje_error)
    }
  )
  
  
}

ml_actualizar_datos_fiscales <- function(
    access_token,
    sku,
    sat = NULL,
    upc = NULL,
    iva = NULL,
    ieps = NULL,
    description = NULL,
    measureUnit = NULL,
    measureUnitDescription = NULL
){
  
  query <- '
  mutation(
    $where: UpdateFiscalInformationMLMWhere!,
    $input: UpdateFiscalInformationMLMInput!
  ){
    updateFiscalInformationMLM(
      where: $where,
      input: $input
    ){
      sku
      sat
      upc
      iva
      ieps
      description
      measureUnit
      measureUnitDescription
    }
  }'
  
  input <- list()
  
  if(!is.null(sat))
    input$sat <- sat
  
  if(!is.null(upc))
    input$upc <- upc
  
  if(!is.null(iva))
    input$iva <- iva
  
  if(!is.null(ieps))
    input$ieps <- ieps
  
  if(!is.null(description))
    input$description <- description
  
  if(!is.null(measureUnit))
    input$measureUnit <- measureUnit
  
  if(!is.null(measureUnitDescription))
    input$measureUnitDescription <- measureUnitDescription
  
  if(length(input) == 0)
    stop("Debe indicar al menos un campo para actualizar.")
  
  body <- list(
    query = query,
    variables = list(
      where = list(
        sku = sku
      ),
      input = input
    )
  )
  
  resp <-
    request("https://api.mercadolibre.com/fiscal_information/graphql") %>%
    req_headers(
      Authorization = paste("Bearer", access_token),
      `Content-Type` = "application/json"
    ) %>%
    req_body_json(body, auto_unbox = TRUE) %>%
    req_perform()
  
  resp_body_json(resp)
}

ml_crear_datos_fiscales <- function(
    access_token,
    sku,
    sat,
    iva,
    ieps = 0,
    description,
    measureUnit = "H87",
    measureUnitDescription = "UN",
    upc = NULL
){
  
  query <- '
  mutation(
    $input: CreateFiscalInformationMLMInput!
  ){
    createFiscalInformationMLM(
      input: $input
    ){
      sku
      sat
      upc
      iva
      ieps
      description
      measureUnit
      measureUnitDescription
    }
  }'
  
  input <- list(
    sku = as.character(sku),
    sat = as.character(sat),
    iva = as.character(iva),
    ieps = as.numeric(ieps),
    description = as.character(description),
    measureUnit = as.character(measureUnit),
    measureUnitDescription = as.character(measureUnitDescription)
  )
  
  if(!is.null(upc))
    input$upc <- as.character(upc)
  
  body <- list(
    query = query,
    variables = list(
      input = input
    )
  )
  
  resp <-
    request("https://api.mercadolibre.com/fiscal_information/graphql") %>%
    req_headers(
      Authorization = paste("Bearer", access_token),
      `Content-Type` = "application/json"
    ) %>%
    req_body_json(body, auto_unbox = TRUE) %>%
    req_perform()
  
  resp_body_json(resp)
}

dar_baja_agencia <- function(){
  ordenes_agencia <- airtable_getrecordslist("ordenes_venta",Sys.getenv("AIRTABLE_CES_BASE"),
                                            "AND(canal_venta='mercadolibrernd',cancelada='',pendiente_envio>0,prioridad!='')")
  ml_token <- get_active_token()
  for(orden in ordenes_agencia){
    ml_order <-  get_mlorder_byid(orden$fields$id_origen,ml_token)
    ml_shipping <- get_dir_mlorder(ml_order,ml_token)
    if(ml_shipping$status == "cancelled"){
      next
    }
    if(ml_shipping$status != "shipped" && ml_shipping$status != "delivered" ){
      print(paste0("HOLA: ",orden$fields$id_origen," - ", ml_shipping$status, " - ", ml_shipping[["substatus"]]))
      if(ml_shipping[["substatus"]] !="in_hub" && ml_shipping[["substatus"]] !='dropped_off' && ml_shipping[["substatus"]] !='picked_up'){
        next
      }
      
    }
    # transaccion <- airtable_getrecorddata_byid(orden$fields$transacciones_almacen[[1]],"transacciones_almacen",
    #                                            Sys.getenv("AIRTABLE_CES_BASE"))
    transacciones <- airtable_getrecordslist("transacciones_almacen",Sys.getenv("AIRTABLE_CES_BASE"),
                                             paste0("AND(FIND('",orden$fields$id_ordenes_venta,"',orden_venta),tipo='reserva')"))
    if(length(transacciones)!=0){
      for(transaccion in transacciones){
        airtable_updatesinglerecord(list("tipo"="baja"),"transacciones_almacen",Sys.getenv("AIRTABLE_CES_BASE"),transaccion$id)
        airtable_updatesinglerecord(list("pendiente_envio"=0),"ventas_producto",Sys.getenv("AIRTABLE_CES_BASE"),transaccion$fields$ventas_producto[[1]])
      }
    }else{
      for(id_vp in orden$fields$ventas_producto){
        vp <- airtable_getrecorddata_byid(id_vp,"ventas_producto",Sys.getenv("AIRTABLE_CES_BASE"))
        airtable_updatesinglerecord(list("pendiente_envio"=0),"ventas_producto",Sys.getenv("AIRTABLE_CES_BASE"),id_vp)
        print(orden$fields$id_origen)
      }
    }
    
  }
}

ml_status_mensaje <- function(){
  ml_token <- get_active_token()
  lista_pausados <- list()
  lista_activos <- list()
  bandera <- 0
  publicaciones <- airtable_getrecordslist("publicaciones",Sys.getenv("AIRTABLE_CES_BASE"),"AND(canal='mercadolibre randu',tipo_envio!='Fulfillment by marketplace',titulo!='')")
  for(i in seq_along(publicaciones)){
    print(i)
    publi_ml <- publicaciones[[i]]
    if(str_detect(tolower(publi_ml$fields$titulo),"personalizado")){
      next
    }
    if(is.null(publi_ml$fields$producto)){
      next
    }
    producto <- airtable_getrecorddata_byid(publi_ml$fields$producto[[1]],"publicaciones",Sys.getenv("AIRTABLE_CES_BASE"))
    item_ml <- ml_obtener_item(publi_ml$fields$id_canal,ml_token)
    tenemos <- T
    if(length(producto$fields$paquetes)!=0){
      paquetes <- sapply(producto$fields$paquetes,function(x){
        paquete <- airtable_getrecorddata_byid(x,"paquetes_producto",Sys.getenv("AIRTABLE_CES_BASE"))
        producto_paquete <- airtable_getrecorddata_byid(paquete$fields$paquete[[1]],"productos",Sys.getenv("AIRTABLE_CES_BASE"))
        return(producto_paquete)
      },simplify = F)
      for(j in seq_along(paquetes)){
        if(length(paquetes[[j]])!=0){
          if(length(paquetes[[j]]$fields$item_produccion)==0){
            
            tenemos <- paquetes[[j]]$fields$cantidad_disponible_navex93>0
            bandera <- 2
            break
          }
        }else{
          bandera <- 1
        }
        
      }
      if(bandera==1){
        tenemos <- F
      }
    }
    else{
      if(length(producto$fields$item_produccion)==0){
        tenemos <- producto$fields$cantidad_disponible_navex93>0
      }else{
        tenemos <- T
      }
    }
    if(is.null(item_ml$status)){
      print(paste0(item_ml$id," ",item_ml$title))
      next
    }
    if(item_ml$status=="paused"&&tenemos){
      revisar_pausados <- paste0(item_ml$id," ",item_ml$title)
      lista_pausados[[length(lista_pausados)+1]] <- revisar_pausados
    }
    
    if(item_ml$status=="active"&&!tenemos){
      revisar_activos <- paste0(item_ml$id," ",item_ml$title)
      lista_activos[[length(lista_activos)+1]] <- revisar_activos
    }
  }
  return(list("Activos"=lista_activos,"Pausados"=lista_pausados))
}

ml_payment <- function(noti){
  
}

ml_notificar_despacho_v2 <- function(shipment_id,
                                       tracking_number,
                                       service_id = 231876, 
                                       comment = "Envio despachado con Paquetexpress",
                                       ml_token,
                                       tracking_url='') {
  
  url <- paste0("https://api.mercadolibre.com/v2/shipments/", shipment_id, "/seller_notifications")
  
  # URL pública de rastreo de Paquetexpress
  if(tracking_url ==''){
    tracking_url <- paste0("https://www.paquetexpress.com.mx/rastreo?tracking=", tracking_number)
  }
  
  # Fecha actual en formato ISO 8601 UTC
  fecha_utc <- strftime(as.POSIXlt(Sys.time(), tz = "UTC"), "%Y-%m-%dT%H:%M:%OS3Z")
  
  body <- list(
    payload = list(
      service_id = as.integer(service_id),
      comment    = as.character(comment),
      date       = fecha_utc
    ),
    tracking_number = as.character(tracking_number),
    tracking_url    = tracking_url,
    status          = "shipped",
    substatus       = NULL # En httr2, se serializa como null en JSON
  )
  
  request(url) %>% 
    req_method("POST") %>% 
    req_headers(
      "Authorization" = paste("Bearer", ml_token),
      "Content-Type"  = "application/json"
    ) %>% 
    req_body_json(body) %>% 
    req_perform() %>% 
    resp_body_json()
}


ml_actualizar_precio <- function(item_id, nuevo_precio, ml_token, variation_id = NULL) {
  
  # 1. Obtener la información actual del ítem
  item_data <- ml_obtener_item(item_id, ml_token)
  
  if (!is.null(item_data$status) && item_data$status %in% c(400, 404)) {
    return(list(
      actualizado = FALSE,
      mensaje = paste0("Error al obtener el ítem ", item_id, ": ", item_data$message)
    ))
  }
  
  nuevo_precio <- as.numeric(nuevo_precio)
  
  # 2. Manejo cuando SE ESPECIFICA una variante (o si el ítem contiene variantes)
  if (!is.null(variation_id) || length(item_data$variations) > 0) {
    
    if (is.null(variation_id)) {
      return(list(
        actualizado = FALSE,
        mensaje = "El ítem tiene variantes. Debes proporcionar un 'variation_id' específico."
      ))
    }
    
    # Buscar la variante indicada dentro del ítem
    variante_encontrada <- NULL
    for (v in item_data$variations) {
      if (as.character(v$id) == as.character(variation_id)) {
        variante_encontrada <- v
        break
      }
    }
    
    if (is.null(variante_encontrada)) {
      return(list(
        actualizado = FALSE,
        mensaje = paste0("No se encontró la variante ", variation_id, " en el ítem ", item_id)
      ))
    }
    
    precio_actual <- as.numeric(variante_encontrada$price)
    
    # Verificar si ya tiene ese precio
    if (precio_actual == nuevo_precio) {
      return(list(
        actualizado = FALSE,
        cambio_requerido = FALSE,
        mensaje = paste0("La variante ", variation_id, " ya tiene el precio de $", nuevo_precio),
        precio_actual = precio_actual
      ))
    }
    
    # Payload para actualizar el precio de una variante específica
    body_data <- list(
      variations = list(
        list(
          id = as.numeric(variation_id),
          price = nuevo_precio
        )
      )
    )
    
  } else {
    # 3. Manejo para un ítem SIN variantes
    precio_actual <- as.numeric(item_data$price)
    
    if (precio_actual == nuevo_precio) {
      return(list(
        actualizado = FALSE,
        cambio_requerido = FALSE,
        mensaje = paste0("El ítem ", item_id, " ya tiene el precio de $", nuevo_precio),
        precio_actual = precio_actual
      ))
    }
    
    # Payload para actualización simple
    body_data <- list(
      price = nuevo_precio
    )
  }
  
  # 4. Enviar la petición PUT a Mercado Libre
  url <- paste0("https://api.mercadolibre.com/items/", item_id)
  
  resp <- request(url) %>% 
    req_method("PUT") %>% 
    req_auth_bearer_token(ml_token) %>% 
    req_headers(
      "accept" = "application/json",
      "content-type" = "application/json"
    ) %>% 
    req_body_json(body_data) %>% 
    req_error(is_error = function(resp) FALSE) %>% 
    req_perform()
  
  if (resp_status(resp) %in% 200:299) {
    return(list(
      actualizado = TRUE,
      cambio_requerido = TRUE,
      mensaje = paste0("Precio actualizado exitosamente a $", nuevo_precio),
      precio_anterior = precio_actual,
      precio_nuevo = nuevo_precio,
      respuesta_api = resp_body_json(resp)
    ))
  } else {
    return(list(
      actualizado = FALSE,
      error = TRUE,
      status_code = resp_status(resp),
      mensaje = "Error al intentar actualizar el precio en Mercado Libre",
      detalle = resp_body_json(resp)
    ))
  }
}

#' Obtiene las promociones/descuentos activos de un ítem o variante
ml_obtener_promociones_item <- function(item_id, ml_token) {
  url <- paste0("https://api.mercadolibre.com/seller-promotions/items/", item_id,"?app_version=v2")
  
  resp <- request(url) %>% 
    req_method("GET") %>% 
    req_auth_bearer_token(ml_token) %>% 
    req_headers("accept" = "application/json","x-api-version" = "2") %>% 
    req_error(is_error = function(resp) FALSE) %>% 
    req_perform()
  
  if (resp_status(resp) %in% 200:299) {
    return(resp_body_json(resp))
  } else {
    return(list()) # Si da 404 o error, asumimos que no tiene ofertas o no aplica
  }
}

#' Elimina una promoción/descuento activo de un ítem
ml_eliminar_descuento_item <- function(item_id, promotion_id, promotion_type, ml_token) {
  url <- paste0(
    "https://api.mercadolibre.com/seller-promotions/items/", item_id,
    "?promotion_type=", promotion_type,
    "&promotion_id=", promotion_id,"&app_version=v2"
  )
  
  resp <- request(url) %>% 
    req_method("DELETE") %>% 
    req_auth_bearer_token(ml_token) %>% 
    req_headers("accept" = "application/json") %>% 
    req_error(is_error = function(resp) FALSE) %>% 
    req_perform()
  
  return(resp_status(resp) %in% 200:299)
}

#' Revisa si tiene promociones activas y las elimina todas
ml_revisar_y_quitar_descuentos <- function(item_id, ml_token) {
  promos <- ml_obtener_promociones_item(item_id, ml_token)
  
  if (length(promos) > 0) {
    for (p in promos) {
      # Si la promoción está activa o programada, se elimina
      if (ml_promo_esta_activa_hoy(p)) {
        
        # Eliminar la promoción usando los datos dinámicos de 'p' y el 'item_id' recibido
        ml_eliminar_descuento_item(
          item_id = item_id,
          promotion_id = p$id,
          promotion_type = p$type,
          ml_token = ml_token
        )
      }
      
    }
  }
}

ml_promo_esta_activa_hoy <- function(promo) {
  
  # 1. Validar que tenga el estatus 'started'
  if (is.null(promo$status) || promo$status != "started") {
    return(FALSE)
  }
  
  # 2. Parsear fechas de la promoción
  fecha_inicio <- ymd_hms(promo$start_date, tz = "UTC")
  fecha_fin    <- ymd_hms(promo$finish_date, tz = "UTC")
  
  # 3. Obtener momento actual
  ahora <- Sys.time()
  
  # 4. Comprobar si el día de hoy cae dentro del rango [start_date, finish_date]
  esta_en_rango <- ahora >= fecha_inicio && ahora <= fecha_fin
  
  return(esta_en_rango)
}

#' Obtiene TODAS las promociones asociadas a un vendedor (con paginación)
ml_obtener_todas_promociones_usuario <- function(user_id, ml_token) {
  base_url <- paste0("https://api.mercadolibre.com/seller-promotions/users/", user_id)
  
  offset <- 0
  limit <- 50
  todas_las_promociones <- list()
  
  repeat {
    
    resp <- request(base_url) %>% 
      req_method("GET") %>% 
      req_url_query(
        app_version = "v2",
        offset = offset,
        limit = limit
      ) %>% 
      req_auth_bearer_token(ml_token) %>% 
      req_headers(accept = "application/json") %>% 
      req_error(is_error = function(resp) FALSE) %>% 
      req_perform()
    
    if (resp_status(resp) %in% 200:299) {
      datos <- resp_body_json(resp)
      
      if (!is.null(datos$results) && length(datos$results) > 0) {
        todas_las_promociones <- c(todas_las_promociones, datos$results)
      }
      
      total <- datos$paging$total
      
      # Salir del bucle si ya no hay más resultados o si no existe paginación
      if (is.null(total) || length(datos$results) == 0 || (offset + limit) >= total) {
        break
      }
      
      offset <- offset + limit
    } else {
      message("Error obteniendo promociones: ", resp_status(resp))
      break
    }
  }
  
  return(todas_las_promociones)
}

#' Obtiene TODOS los ítems asociados a una promoción (con paginación)
ml_obtener_todos_items_promocion <- function(promotion_id, promotion_type, ml_token, status = NULL) {
  base_url <- paste0("https://api.mercadolibre.com/seller-promotions/promotions/", promotion_id, "/items")
  
  offset <- 0
  limit <- 50
  todos_los_items <- list()
  
  repeat {
    req <- request(base_url) %>% 
      req_method("GET") %>% 
      req_url_query(
        promotion_type = promotion_type,
        app_version = "v2",
        offset = offset,
        limit = limit
      ) %>% 
      req_auth_bearer_token(ml_token) %>% 
      req_headers(accept = "application/json") %>% 
      req_error(is_error = function(resp) FALSE)
    
    if (!is.null(status)) {
      req <- req %>% req_url_query(status = status)
    }
    
    resp <- req %>% req_perform()
    
    if (resp_status(resp) %in% 200:299) {
      datos <- resp_body_json(resp)
      
      if (!is.null(datos$results) && length(datos$results) > 0) {
        todos_los_items <- c(todos_los_items, datos$results)
      }
      
      total <- datos$paging$total
      
      # Límite de seguridad en Mercado Libre para offset + limit
      if (is.null(total) || length(datos$results) == 0 || (offset + limit) >= total || (offset + limit) >= 10000) {
        break
      }
      
      offset <- offset + limit
    } else {
      message("Error obteniendo ítems de promoción: ", resp_status(resp))
      break
    }
  }
  
  return(todos_los_items)
}

#' Revisa TODOS los candidatos y notifica a Slack
ml_revisar_y_notificar_candidatos <- function(promotion_id, promotion_type, ml_token) {
  
  # Extrae la lista completa iterando la paginación
  candidatos <- ml_obtener_todos_items_promocion(promotion_id, promotion_type, ml_token, status = "candidate")
  
  # Como la función ahora devuelve solo la lista de resultados combinados, medimos su longitud
  total_candidatos <- length(candidatos)
  
  mensaje <- paste0(
    "✅ *Búsqueda de candidatos finalizada*\n",
    "Promoción ID: ", promotion_id, " (", promotion_type, ")\n",
    "Total de candidatos disponibles: ", total_candidatos
  )
  
  enviar_mensaje_slack(Sys.getenv("SLACK_STOCK_URL"), mensaje)
  
  return(candidatos)
}

ml_actualizar_base_price <- function(item_id, nuevo_precio_lista, ml_token, variation_id = NULL) {
  
  nuevo_precio_lista <- as.numeric(nuevo_precio_lista)
  
  # 1. Construir el payload JSON
  if (!is.null(variation_id)) {
    body_data <- list(
      variations = list(
        list(
          id = as.numeric(variation_id),
          price = nuevo_precio_lista 
          # original_price = nuevo_precio_lista # Usa este si te refieres al precio tachado
        )
      )
    )
  } else {
    body_data <- list(
      original_price = nuevo_precio_lista
       #price = 1690 # Usa este si te refieres al precio tachado
    )
  }
  
  # 2. Hacer la petición PUT a Mercado Libre
  url <- paste0("https://api.mercadolibre.com/items/", item_id)
  
  resp <- request(url) %>% 
    req_method("PUT") %>% 
    req_auth_bearer_token(ml_token) %>% 
    req_headers(
      "accept" = "application/json",
      "content-type" = "application/json"
    ) %>% 
    req_body_json(body_data) %>% 
    req_error(is_error = function(resp) FALSE) %>% 
    req_perform()
  
  # 3. Retornar respuesta estructurada
  if (resp_status(resp) %in% 200:299) {
    return(list(
      actualizado = TRUE,
      error = FALSE,
      mensaje = paste0("Precio de lista actualizado exitosamente a $", nuevo_precio_lista),
      respuesta_api = resp_body_json(resp)
    ))
  } else {
    return(list(
      actualizado = FALSE,
      error = TRUE,
      mensaje = "Error al intentar actualizar el precio de lista",
      respuesta_api = resp_body_json(resp)
    ))
  }
}

ml_actualizar_solo_regular_amount <- function(item_id, precio_venta_actual, nuevo_regular_amount, ml_token) {
  
  url <- paste0("https://api.mercadolibre.com/items/", item_id, "/prices/standard")
  
  body_data <- list(
    prices = list(
      list(
        conditions = list(
          context_restrictions = list("channel_marketplace")
        ),
        amount = as.numeric(precio_venta_actual),
        regular_amount = as.numeric(nuevo_regular_amount),
        currency_id = "MXN"
      )
    )
  )
  
  resp <- request(url) %>% 
    req_method("PUT") %>% 
    req_auth_bearer_token(ml_token) %>% 
    req_headers(
      "accept" = "application/json",
      "content-type" = "application/json"
    ) %>% 
    req_body_json(body_data, auto_unbox = TRUE) %>% 
    req_error(is_error = function(resp) FALSE) %>% 
    req_perform()
  
  if (resp_status(resp) %in% 200:299) {
    return(list(
      actualizado = TRUE,
      error = FALSE,
      mensaje = paste0("Precio tachado actualizado exitosamente a $", nuevo_regular_amount),
      respuesta_api = resp_body_json(resp)
    ))
  } else {
    return(list(
      actualizado = FALSE,
      error = TRUE,
      mensaje = paste0("Error ", resp_status(resp), " al actualizar regular_amount"),
      respuesta_api = resp_body_json(resp)
    ))
  }
}

ml_obtener_sla_envio <- function(shipment_id, ml_token) {
  url <- paste0("https://api.mercadolibre.com/shipments/", shipment_id, "/sla")

  request(url) %>%
    req_headers(Authorization = paste("Bearer", ml_token)) %>%
    req_error(is_error = function(resp) FALSE) %>% 
    req_perform() %>%
    resp_body_json()
}

# ---------------------------------------------------------------------------
# Stock de Mercado Libre desde cantidad_disponible_navex93
# Airtable: stock del producto y sus publicaciones (id_canal, product_id).
# ML: status, fulfillment, catalogo, variantes y stock actual (en vivo).
#
# Variantes / catalogo:
# - En publicaciones, product_id = user_product_id de la variante (solo se
#   llena si el item tiene variantes). Con product_id se cambia SOLO esa
#   variante; las demas se mandan solo con su id (ML no les mueve el stock).
# - Si el item tiene variantes y el renglon no trae product_id, no se toca
#   (no se sabe cual variante es y no se quiere mover todo el item).
# - En ML el stock vive en el user_product: la publicacion de catalogo y la
#   tradicional que comparten user_product (o item_relations) comparten stock.
#   Se agrupan y cuentan como UNA sola al dividir; se actualiza una vez,
#   de preferencia en la tradicional.
# ---------------------------------------------------------------------------

# Cambia el stock de un item o de una de sus variantes.
# Regresa list(ok, status, mensaje, item) sin tronar; item es la respuesta de ML.
ml_put_stock_publicacion <- function(item, ml_token, stock, variation_id = NULL) {
  if (is.null(variation_id)) {
    body <- list(available_quantity = stock)
  } else {
    # Hay que mandar todas las variantes; si se omite una, ML la borra.
    # Las que no cambian van solo con id para no moverles el stock.
    body <- list(variations = lapply(item$variations, function(v) {
      if (v$id == variation_id) list(id = v$id, available_quantity = stock) else list(id = v$id)
    }))
  }
  resp <- request(paste0("https://api.mercadolibre.com/items/", item$id)) %>%
    req_method("PUT") %>%
    req_auth_bearer_token(ml_token) %>%
    req_headers(accept = "application/json") %>%
    req_body_json(body) %>%
    req_error(is_error = function(resp) FALSE) %>%
    req_perform()
  status <- resp_status(resp)
  ok <- status %in% c(200:299)
  list(ok = ok, status = status,
       mensaje = if (ok) "" else resp_body_string(resp),
       item = if (ok) resp_body_json(resp) else NULL)
}

# skus: vector o lista de SKUs (ej. c(10700, 10914)).
# modo: "dividir" reparte el stock de navex entre las publicaciones que se
#       pueden cambiar (10 con 2 -> 5 y 5; 11 con 2 -> 6 y 5); "una" pone todo
#       en la que mas vende y 0 en las demas.
# simular: TRUE solo muestra lo que haria, sin tocar ML.
# Fulfillment no se toca ni cuenta para dividir; se avisa.
ml_actualizar_stock_navex <- function(skus, modo = "dividir", simular = FALSE, ml_token = NULL) {
  if (!modo %in% c("dividir", "una")) stop("modo debe ser 'dividir' o 'una'")
  base <- Sys.getenv("AIRTABLE_CES_BASE")
  skus <- unique(trimws(as.character(unlist(skus))))
  if (is.null(ml_token)) ml_token <- get_active_token()
  if (is.null(ml_token)) stop("No se pudo obtener el token de Mercado Libre")

  # Publicaciones de ML en Airtable, una sola vez. Se vuelve a filtrar en R
  # porque airtable_getrecordslist no repite la formula al paginar.
  pubs_todas <- airtable_getrecordslist(
    "publicaciones", base,
    "AND({canal}='mercadolibre randu',NOT({status}='Cerrado'))"
  )
  pubs_todas <- Filter(function(x) {
    !is.null(x$fields$canal) && x$fields$canal == "mercadolibre randu" &&
      !is.null(x$fields$id_canal) && length(x$fields$producto) != 0
  }, pubs_todas)

  items_cache <- list()
  obtener_item <- function(id) {
    if (is.null(items_cache[[id]])) {
      Sys.sleep(0.3)
      items_cache[[id]] <<- request(paste0("https://api.mercadolibre.com/items/", id)) %>%
        req_auth_bearer_token(ml_token) %>%
        req_error(is_error = function(resp) FALSE) %>%
        req_perform() %>%
        resp_body_json()
    }
    items_cache[[id]]
  }

  filas <- list()
  avisos <- character()
  fila <- function(sku, navex, u = NULL, nuevo = NA, resultado, id_canal = NA_character_) {
    list(
      sku = sku,
      stock_navex = navex,
      id_canal = if (!is.null(u)) u$item$id else id_canal,
      product_id = if (!is.null(u$product_id)) u$product_id else NA_character_,
      variation_id = if (!is.null(u$variation_id)) as.character(u$variation_id) else NA_character_,
      titulo = if (!is.null(u$item$title)) u$item$title else NA_character_,
      catalogo = if (!is.null(u)) u$catalogo else NA,
      status_ml = if (!is.null(u$item$status)) u$item$status else NA_character_,
      logistic_type = if (!is.null(u$item$shipping$logistic_type)) u$item$shipping$logistic_type else NA_character_,
      grupo_stock = if (!is.null(u)) u$grupo else NA_character_,
      stock_antes = if (!is.null(u$antes)) u$antes else NA,
      stock_nuevo = nuevo,
      resultado = resultado
    )
  }

  for (sku in skus) {
    producto <- airtable_getrecordslist("productos", base, paste0("sku='", sku, "'"),
                                        c("sku", "cantidad_disponible_navex93"))
    if (length(producto) == 0) {
      filas[[length(filas) + 1]] <- fila(sku, NA, resultado = "Producto no encontrado en Airtable")
      next
    }
    producto <- producto[[1]]
    navex <- producto$fields$cantidad_disponible_navex93
    navex <- if (is.null(navex)) 0 else max(0, floor(as.numeric(navex)))

    pubs <- Filter(function(x) producto$id %in% unlist(x$fields$producto), pubs_todas)
    if (length(pubs) == 0) {
      filas[[length(filas) + 1]] <- fila(sku, navex, resultado = "Sin publicaciones de ML en Airtable")
      next
    }

    # --- armar cada publicacion con lo que dice ML ---
    unidades <- list()
    for (pub in pubs) {
      item <- obtener_item(pub$fields$id_canal)
      if (is.null(item$id)) {
        filas[[length(filas) + 1]] <- fila(sku, navex, resultado = "No se pudo leer el item en ML",
                                           id_canal = pub$fields$id_canal)
        next
      }
      product_id <- pub$fields$product_id
      variation_id <- NULL
      antes <- item$available_quantity
      up <- item$user_product_id

      if (length(item$variations) != 0) {
        if (!is.null(product_id)) {
          for (v in item$variations) {
            if (!is.null(v$user_product_id) && v$user_product_id == product_id) {
              variation_id <- v$id
              antes <- v$available_quantity
              up <- v$user_product_id
            }
          }
        } else if (length(item$variations) == 1) {
          variation_id <- item$variations[[1]]$id
          antes <- item$variations[[1]]$available_quantity
          up <- item$variations[[1]]$user_product_id
        }
      }
      catalogo <- !is.null(item$catalog_listing) && item$catalog_listing == TRUE

      # grupo de stock: user_product; si no hay, la relacion catalogo <-> tradicional
      if (!is.null(up)) {
        grupo <- paste0("up_", up)
      } else if (length(item$item_relations) != 0) {
        rel <- item$item_relations[[1]]
        grupo <- paste0("it_", rel$id, "_", if (is.null(rel$variation_id)) "" else rel$variation_id)
      } else {
        grupo <- paste0("it_", item$id, "_", if (is.null(variation_id)) "" else variation_id)
      }

      u <- list(pub = pub, item = item, product_id = product_id, variation_id = variation_id,
                antes = antes, catalogo = catalogo, grupo = grupo,
                full = !is.null(item$shipping$logistic_type) && item$shipping$logistic_type == "fulfillment",
                activa = item$status == "active",
                vendidas = if (is.null(item$sold_quantity)) 0 else item$sold_quantity)

      if (length(item$variations) != 0 && is.null(variation_id)) {
        filas[[length(filas) + 1]] <- fila(sku, navex, u, NA,
          if (is.null(product_id)) "Tiene variantes y el renglon no trae product_id: no se toca"
          else paste0("No existe la variante ", product_id, " en ML: no se toca"))
        next
      }
      if (item$status %in% c("closed", "under_review", "inactive")) {
        filas[[length(filas) + 1]] <- fila(sku, navex, u, NA, paste0("Status ", item$status, ": no se toca"))
        next
      }
      unidades[[length(unidades) + 1]] <- u
    }
    if (length(unidades) == 0) next

    # --- agrupar las que comparten stock ---
    grupos <- split(unidades, sapply(unidades, function(u) u$grupo))
    slots <- list()
    for (g in grupos) {
      if (any(sapply(g, function(u) u$full))) {
        for (u in g) {
          filas[[length(filas) + 1]] <- fila(sku, navex, u, NA, "Fulfillment (o comparte stock con una Full): no se toca")
          avisos <- c(avisos, paste0("SKU ", sku, ": ", u$item$id,
                                     if (!is.null(u$variation_id)) paste0(" var ", u$variation_id) else "",
                                     " (", u$item$title, ") es FULFILLMENT o comparte stock con una. ",
                                     "Stock en ML: ", u$antes, ", navex: ", navex, ". No se toco ni cuenta para dividir."))
        }
        next
      }
      # se actualiza en la tradicional si hay; las demas del grupo se sincronizan solas
      orden_g <- order(sapply(g, function(u) u$catalogo))
      g <- g[orden_g]
      slots[[length(slots) + 1]] <- list(destino = g[[1]], resto = g[-1],
                                         activa = any(sapply(g, function(u) u$activa)),
                                         vendidas = sum(sapply(g, function(u) u$vendidas)))
    }
    if (length(slots) == 0) {
      avisos <- c(avisos, paste0("SKU ", sku, ": ninguna publicacion se puede cambiar (todas Full o bloqueadas)."))
      next
    }

    # --- repartir ---
    orden <- order(-sapply(slots, function(s) s$activa), -sapply(slots, function(s) s$vendidas))
    slots <- slots[orden]
    n <- length(slots)
    if (modo == "una") {
      cantidades <- c(navex, rep(0, n - 1))
    } else {
      cantidades <- navex %/% n + as.numeric(seq_len(n) <= navex %% n)
    }
    if (n >= 2) {
      avisos <- c(avisos, paste0("SKU ", sku, ": ", n, " publicaciones con stock propio, navex ", navex, " -> ",
                                 paste(cantidades, collapse = " / "), " (modo ", modo, ")"))
    }

    for (k in seq_len(n)) {
      s <- slots[[k]]
      u <- s$destino
      nuevo <- cantidades[k]
      if (!is.null(u$antes) && u$antes == nuevo) {
        resultado <- "Sin cambio"
      } else if (simular) {
        resultado <- "Simulado"
      } else {
        Sys.sleep(0.5)
        r <- ml_put_stock_publicacion(u$item, ml_token, nuevo, u$variation_id)
        if (r$ok) {
          resultado <- "Actualizado"
          # revisar que las otras variantes del item no se movieron
          if (!is.null(u$variation_id)) {
            for (v_antes in u$item$variations) {
              if (v_antes$id == u$variation_id) next
              for (v_despues in r$item$variations) {
                if (v_despues$id == v_antes$id && v_despues$available_quantity != v_antes$available_quantity) {
                  avisos <- c(avisos, paste0("REVISAR: en ", u$item$id, " la variante ", v_antes$id,
                                             " paso de ", v_antes$available_quantity, " a ",
                                             v_despues$available_quantity, " sin que se le pidiera."))
                }
              }
            }
          }
        } else if (str_detect(r$mensaje, "fulfillment")) {
          resultado <- "ML lo bloquea por fulfillment"
          avisos <- c(avisos, paste0("SKU ", sku, ": ", u$item$id, " lo bloquea ML por fulfillment; ",
                                     "las ", nuevo, " piezas que le tocaban quedaron sin asignar."))
        } else {
          resultado <- paste0("Error ML ", r$status, ": ", r$mensaje)
        }
        # el item cambio; si otro renglon usa el mismo item hay que releerlo
        items_cache[[u$item$id]] <- NULL
      }
      filas[[length(filas) + 1]] <- fila(sku, navex, u, nuevo, resultado)
      for (otra in s$resto) {
        filas[[length(filas) + 1]] <- fila(sku, navex, otra, nuevo,
                                           paste0("Comparte stock con ", u$item$id, ": se sincroniza solo"))
      }
    }
  }

  if (length(avisos) != 0) {
    cat("\nAVISOS:\n", paste0("- ", avisos, collapse = "\n"), "\n", sep = "")
  }
  dplyr::bind_rows(filas)
}

# Pone stock 0 en ML solo a los SKUs que no tienen stock en navex
# (cantidad_disponible_navex93 <= 0). Los que si tienen no se tocan.
# Usa ml_actualizar_stock_navex, asi que respeta variantes, catalogo y Full.
ml_pausar_sin_stock_navex <- function(skus, simular = FALSE, ml_token = NULL) {
  base <- Sys.getenv("AIRTABLE_CES_BASE")
  skus <- unique(trimws(as.character(unlist(skus))))
  sin_stock <- c()
  con_stock <- c()
  for (sku in skus) {
    producto <- airtable_getrecordslist("productos", base, paste0("{sku}&''='", sku, "'"),
                                        c("sku", "cantidad_disponible_navex93"))
    if (length(producto) == 0) {
      cat("SKU ", sku, ": no se encontro en Airtable\n", sep = "")
      next
    }
    navex <- producto[[1]]$fields$cantidad_disponible_navex93
    navex <- if (is.null(navex)) 0 else as.numeric(navex)
    if (navex <= 0) sin_stock <- c(sin_stock, sku) else con_stock <- c(con_stock, sku)
  }
  if (length(con_stock) != 0) {
    cat("Con stock, no se tocan: ", paste(con_stock, collapse = ", "), "\n", sep = "")
  }
  if (length(sin_stock) == 0) {
    cat("Ningun SKU sin stock.\n")
    return(invisible(NULL))
  }
  cat("Sin stock, se ponen en 0: ", paste(sin_stock, collapse = ", "), "\n", sep = "")
  ml_actualizar_stock_navex(sin_stock, modo = "dividir", simular = simular, ml_token = ml_token)
}
