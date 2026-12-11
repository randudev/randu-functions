
cargar_paquetes(c("stringr"))

get_all_shopifyrandu_orders <- function(){
  shopify_request <- request("https://randumexico.myshopify.com/admin/api/2022-10/orders.json?status=any") %>% 
    req_method("GET") %>% 
    req_headers('X-Shopify-Access-Token'= Sys.getenv('SHOPIFY-RANDUMX-TK')) %>% 
    req_perform()
  
  shopify_response_headers <-resp_headers(shopify_request)
  shopify_responsebody <- resp_body_json(shopify_request)
  shopify_orders <- shopify_responsebody$orders
  
  while(!is.na(str_extract(shopify_response_headers$Link, '<.*>; rel=\"next'))){
    nextpagelink <- str_remove(shopify_response_headers$Link, '<.*>; rel=\"previous\", ') %>% 
      str_extract('<.*>; rel=\"next') %>% 
      str_remove("<") %>% 
      str_remove(">; rel=\"next")
    
    shopify_request <- request(nextpagelink) %>% 
      req_method("GET") %>% 
      req_headers('X-Shopify-Access-Token'= Sys.getenv('SHOPIFY-RANDUMX-TK')) %>% 
      req_perform()
    
    shopify_response_headers <-resp_headers(shopify_request)
    shopify_responsebody <- resp_body_json(shopify_request)
    shopify_orders <- append(shopify_orders, shopify_responsebody$orders)
    
  }
  shopify_orders
}

get_recent_shopifyrandu_orders <- function(){
  shopify_request <- request("https://randumexico.myshopify.com/admin/api/2022-10/orders.json?status=any") %>% 
    req_method("GET") %>% 
    req_headers('X-Shopify-Access-Token'= Sys.getenv('SHOPIFY-RANDUMX-TK')) %>% 
    req_perform()
  
  shopify_responsebody <- resp_body_json(shopify_request)
  shopify_responsebody$orders
}

register_shopifyorder_in_airtable <- function(shopifyorder){
  lineitems_recordid <- register_lineitems(shopifyorder)
  #client_recordid <- register_client(shopifyorder)
  shippingaddress_resp <- register_address(shopifyorder)
  shippingaddress_id <- shippingaddress_resp$id
  fieldslist <- list(
    'fecha'=shopifyorder$created_at,
    'canal_venta'='shprndmx',
    'ventas_producto'=lineitems_recordid,
    'id_origen'=shopifyorder$name,
    'direccion_envio'=list(shippingaddress_id)
  )
  newov_content  <- airtable_createrecord(fieldslist, "ordenes_venta", Sys.getenv('AIRTABLE_CES_BASE'))
}

register_lineitems <- function(shopifyorder){
  lineitems <- shopifyorder$line_items
  vp_recordids <- vector(mode="list", length(lineitems))
  for(i in 1:length(lineitems)){
    cantidad <- lineitems[[i]]$quantity
    nombre_producto <- lineitems[[i]]$name
    variant_id <- lineitems[[i]]$variant_id
    precio <- as.double(lineitems[[i]]$price)
    sku <- lineitems[[i]]$sku
    id_lineitem <- as.character(lineitems[[i]]$id)
    li_properties <- lineitems[[i]]$properties
    comentarios <- ""
    if(length(li_properties)>0 ){
      for(j in 1:length(li_properties)){
        comentarios <- paste0(comentarios,li_properties[[j]]$name,": ",
                              li_properties[[j]]$value," \n")
      }
    }
    fieldslist <- list(
      'cantidad'=cantidad,
      'helper_product_name'=nombre_producto,
      'precio_unitario'=precio,
      'shopify_variant_id'=variant_id,
      'pendiente_envio'=cantidad,
      'id_lineitem'=id_lineitem,
      'comentarios'=comentarios
    )
    
    if(!is.null(sku) && str_detect(sku,"^\\d\\d\\d\\d\\d$") ){
      product_recordid_list <- airtable_getrecordslist("productos",Sys.getenv('AIRTABLE_CES_BASE'), 
                                                       formula=paste0("sku=",sku))
      
      recordid_producto <- list(producto=list(product_recordid_list[[1]]$id))
      fieldslist <- append(fieldslist, recordid_producto)
    }
    newvp_content  <- airtable_createrecord(fieldslist, "ventas_producto", Sys.getenv('AIRTABLE_CES_BASE'))
    if(!is.null(newvp_content)){
      vp_recordids[[i]] <- newvp_content$id[[1]]
    }else{
      print(paste0("hubo un problema al registrar la el line_item 
                   (venta_producto #",i))
    }
  }
  vp_recordids
}

register_client <- function(shopifyorder){
  client_data <- vector(mode="list", length(lineitems))
  client_data['email_principal'] <- shopifyorder$email
  client_data['telefono_principal'] <- shopifyorder$shipping_address$phone
  client_data['nombre'] <- shopifyorder$customer$first_name
  client_data['apellido_paterno'] <- shopifyorder$customer$last_name
  #client_data['direccion_principal'] <- ''
}

register_address <- function(shopifyorder){
  address_data <- shopify_datos_direccion(shopifyorder)
  airtable_createrecord(address_data, "direcciones", Sys.getenv("AIRTABLE_CES_BASE"))
}

# Arma los campos de la tabla direcciones a partir del shipping_address de la orden
shopify_datos_direccion <- function(shopifyorder){
  dir <- shopifyorder$shipping_address
  address_data <- list(
    'nombre_destinatario'=dir$first_name,
    'apellido_destinatario'= dir$last_name,
    'telefono_destino'= dir$phone,
    'calle'= dir$address1,
    'codigo_postal'=dir$zip,
    'ciudad'=dir$city,
    'estado'=dir$province,
    'colonia'=dir$address2,
    'referencias'=dir$address2
  )
  if(!is.null(dir$address1) && str_detect(dir$address1,"\\d+")){
    address_data$numero_exterior<- str_extract(dir$address1, "\\d+")
  }
  address_data
}

# Normaliza un valor para comparar direcciones (NULL = "", sin ceros a la izquierda en numeros)
shopify_normalizar_valor <- function(x){
  if(is.null(x) || length(x) == 0 || is.na(x[[1]])){
    return("")
  }
  x <- toupper(trimws(as.character(x[[1]])))
  if(str_detect(x, "^\\d+$")){
    x <- sub("^0+", "", x)
  }
  x
}

# Campos que vienen directo de Shopify y se comparan contra Airtable.
# referencias y numero_exterior no se comparan porque se derivan o se corrigen a mano.
SHOPIFY_CAMPOS_DIRECCION <- c('nombre_destinatario','apellido_destinatario','telefono_destino',
                              'calle','codigo_postal','ciudad','estado','colonia')

# Compara la direccion de envio de la orden de Shopify contra la de Airtable. No escribe nada.
# Regresa NULL si son iguales (o no hay con que comparar); si no, una lista con
# direccion_id, cambios (campos), antes, despues y los campos a escribir (nueva).
shopify_comparar_direccion <- function(shopifyorder, direccion_id){
  if(is.null(shopifyorder$shipping_address) || is.null(direccion_id)){
    return(NULL)
  }
  actual <- airtable_getrecorddata_byid(direccion_id,"direcciones",Sys.getenv("AIRTABLE_CES_BASE"))
  if(is.null(actual)){
    stop(paste0("No se pudo leer la direccion ",direccion_id," de ",shopifyorder$name))
  }
  nueva <- shopify_datos_direccion(shopifyorder)
  cambios <- c()
  for(campo in SHOPIFY_CAMPOS_DIRECCION){
    if(shopify_normalizar_valor(nueva[[campo]]) != shopify_normalizar_valor(actual$fields[[campo]])){
      cambios <- c(cambios, campo)
    }
  }
  if(length(cambios) == 0){
    return(NULL)
  }
  escribir <- cambios
  if('calle' %in% cambios && !is.null(nueva$numero_exterior)){
    escribir <- c(escribir, 'numero_exterior')
  }
  list(orden=shopifyorder$name, direccion_id=direccion_id, cambios=cambios,
       antes=lapply(actual$fields[cambios], function(x) if(is.null(x)) "" else as.character(x[[1]])),
       despues=lapply(nueva[cambios], function(x) if(is.null(x)) "" else as.character(x[[1]])),
       nueva=nueva[escribir])
}

# Escribe en Airtable la direccion que regreso shopify_comparar_direccion
shopify_aplicar_direccion <- function(diferencia){
  airtable_updatesinglerecord(diferencia$nueva,"direcciones",Sys.getenv("AIRTABLE_CES_BASE"),
                              diferencia$direccion_id)
  if(!last_response()$status_code %in% c(199:299)){
    stop(paste0("No se pudo actualizar la direccion de ",diferencia$orden,": ",
                last_response() %>% resp_body_string()))
  }
  invisible(TRUE)
}

# Texto legible de las diferencias ("campo: antes -> despues", una por linea)
shopify_texto_diferencias <- function(diferencia){
  paste0(diferencia$cambios,": ",unlist(diferencia$antes)," -> ",unlist(diferencia$despues),
         collapse = "\n")
}

# Para el flujo de guias: consulta la orden en Shopify y la compara contra la direccion
# de Airtable. id_origen es el SHP; canal_venta decide la tienda (drsrnd = tienda directo).
# Regresa NULL si no es de Shopify, no se encontro o no hay diferencias.
shopify_revisar_direccion_ov <- function(id_origen, direccion_id, canal_venta=""){
  id_origen <- as.character(unlist(id_origen))[1]
  direccion_id <- as.character(unlist(direccion_id))[1]
  canal_venta <- as.character(unlist(canal_venta))[1]
  if(is.na(id_origen) || is.na(direccion_id) || nchar(direccion_id) == 0){
    return(NULL)
  }
  if(!is.na(canal_venta) && canal_venta == "drsrnd"){
    dominio <- "b0c91d-4"
    token <- Sys.getenv("SHOPIFY-RANDUDIRECTO-TK")
  }else if(str_detect(toupper(id_origen),"^SHP") || (!is.na(canal_venta) && canal_venta == "shprndmx")){
    dominio <- "randumexico"
    token <- Sys.getenv("SHOPIFY-RANDUMX-TK")
  }else{
    return(NULL)
  }
  resp <- consulta_por_nombre(id_origen, token, dominio = dominio)
  nodos <- lapply(resp$data$orders$edges, function(e) e$node)
  nodos <- Filter(function(n) identical(n$name, id_origen), nodos)
  if(length(nodos) == 0){
    return(NULL)
  }
  sa <- nodos[[1]]$shippingAddress
  if(is.null(sa)){
    return(NULL)
  }
  # Se pasa al formato del webhook (REST) para reusar shopify_datos_direccion
  orden_rest <- list(
    name = id_origen,
    shipping_address = list(first_name=sa$firstName, last_name=sa$lastName, phone=sa$phone,
                            address1=sa$address1, address2=sa$address2, city=sa$city,
                            province=sa$province, zip=sa$zip)
  )
  shopify_comparar_direccion(orden_rest, direccion_id)
}

get_all_shopifyrandu_products <- function(){
  
  shopify_request <- request("https://randumexico.myshopify.com/admin/api/2022-10/products.json") %>% 
    req_method("GET") %>% 
    req_headers('X-Shopify-Access-Token'= Sys.getenv('SHOPIFY-RANDUMX-TK')) %>% 
    req_perform()
  
  shopify_response_headers <-resp_headers(shopify_request)
  
  shopify_responsebody <- resp_body_json(shopify_request)
  
  shopify_products <- shopify_responsebody$products
  if(length(str_extract(shopify_response_headers$Link, '<.*>; rel=\"next')) > 0 ){
    while(!is.na(str_extract(shopify_response_headers$Link, '<.*>; rel=\"next'))){
      nextpagelink <- str_remove(shopify_response_headers$Link, '<.*>; rel=\"previous\", ') %>% 
        str_extract('<.*>; rel=\"next') %>% 
        str_remove("<") %>% 
        str_remove(">; rel=\"next")
      
      shopify_request <- request(nextpagelink) %>% 
        req_method("GET") %>% 
        req_headers('X-Shopify-Access-Token'= Sys.getenv('SHOPIFY-RANDUMX-TK')) %>% 
        req_perform()
      shopify_response_headers <-resp_headers(shopify_request)
      shopify_responsebody <- resp_body_json(shopify_request)
      shopify_products <- append(shopify_products, shopify_responsebody$products)
      
    }
  }
  shopify_products
}

allshopifyvariants <- function(shopifyprods){
  variantidvec <- c()
  skuvec <- c()
  k <- 1
  for(i in 1:length(shopifyprods)){
    for(j in 1:length(shopifyprods[[i]]$variants)){
      if(!is.null(shopifyprods[[i]]$variants[[j]]$sku)){
        variantidvec[k] <- as.character(shopifyprods[[i]]$variants[[j]]$id)
        skuvec[k] <- as.integer(shopifyprods[[i]]$variants[[j]]$sku)
        k <- k+1 
      }
    }
  }
  return(tibble(variantid=variantidvec,sku=skuvec))
}

get_partes_producto <- function(sku){
  product_recordid_list <- airtable_getrecordslist("productos",Sys.getenv('AIRTABLE_CES_BASE'), 
                                                   formula=paste0("sku=",sku))
  
  recordid_producto <- list(producto=list(product_recordid_list[[1]]$id))
}

register_lineitemsv2 <- function(shopifyorder){
  lineitems <- shopifyorder$line_items
  vp_recordids <- vector(mode="list", length(lineitems))
  for(i in 1:length(lineitems)){
    cantidad <- lineitems[[i]]$quantity
    nombre_producto <- lineitems[[i]]$name
    variant_id <- lineitems[[i]]$variant_id
    precio <- as.double(lineitems[[i]]$price)
    sku <- lineitems[[i]]$sku
    id_lineitem <- as.character(lineitems[[i]]$id)
    li_properties <- lineitems[[i]]$properties
    comentarios <- ""
    if(length(li_properties)>0 ){
      for(j in 1:length(li_properties)){
        comentarios <- paste0(comentarios,li_properties[[j]]$name,": ",
                              li_properties[[j]]$value," \n")
      }
    }
    fieldslist <- list(
      'cantidad'=cantidad,
      'helper_product_name'=nombre_producto,
      'precio_unitario'=precio,
      'shopify_variant_id'=variant_id,
      'pendiente_envio'=cantidad,
      'id_lineitem'=id_lineitem,
      'comentarios'=comentarios
    )
    
    if(!is.null(sku) && str_detect(sku,"^\\d\\d\\d\\d\\d$") ){
      product_recordid_list <- airtable_getrecordslist("productos",Sys.getenv('AIRTABLE_RIR_BASE'), 
                                                       formula=paste0("sku=",sku))
      
      recordid_producto <- list(producto=list(product_recordid_list[[1]]$id))
      partes_producto <- product_recordid_list[[1]]$fields$partes_producto
      if(length(partes_producto)>1){
        for(i in 1:length(partes_producto)){
          recordid_parte <- airtable_getrecordslist("productos",Sys.getenv('AIRTABLE_RIR_BASE'), 
                                                    formula=paste0("sku=",sku))
          recordid_parte <- list(producto=list(product_recordid_list[[1]]$id))
        }
        
      }
      fieldslist <- append(fieldslist, recordid_producto)
    }
    newvp_content  <- airtable_createrecord(fieldslist, "ventas_producto", Sys.getenv('AIRTABLE_CES_BASE'))
    if(!is.null(newvp_content)){
      vp_recordids[[i]] <- newvp_content$id[[1]]
    }else{
      print(paste0("hubo un problema al registrar la el line_item 
                   (venta_producto #",i))
    }
  }
  vp_recordids
}

register_lineitemsv4 <- function(shopifyorder){
  lineitems <- shopifyorder$data$orders$edges[[1]]$node$lineItems$edges
  orden_venta <- airtable_getrecordslist("ordenes_venta",Sys.getenv("AIRTABLE_CES_BASE"),
                                         paste0("FIND('",shopifyorder$data$orders$edges[[1]]$node$name,"',{id_ordenes_venta})"))[[1]]
  vp_recordids <- vector(mode="list", length(lineitems))
  actualizaciones <- list()
  for(i in 1:length(lineitems)){
    cantidad <- lineitems[[i]]$node$currentQuantity
    nombre_producto <- lineitems[[i]]$node$name
    variant_id <- lineitems[[i]]$node$variant_id
    precio <- as.double(lineitems[[i]]$node$originalUnitPriceSet$shopMoney$amount)
    sku <- lineitems[[i]]$node$sku
    id_lineitem <- as.character(lineitems[[i]]$node$id)
    li_properties <- lineitems[[i]]$node$customAttributes
    comentarios <- ""
    if(length(li_properties)>0 ){
      for(j in 1:length(li_properties)){
        comentarios <- paste0(comentarios,li_properties[[j]]$key,": ",
                              li_properties[[j]]$value," \n")
      }
    }
    if(!is.null(sku)){
      vp <- airtable_getrecordslist("ventas_producto",Sys.getenv("AIRTABLE_CES_BASE"),
                                    paste0("AND(vp_cancelled='',FIND('",sku,"',producto),id_origen_ov='",
                                           shopifyorder$data$orders$edges[[1]]$node$name,"')"))
    }else{
      vp <- airtable_getrecordslist("ventas_producto",Sys.getenv("AIRTABLE_CES_BASE"),
                                    paste0("AND(vp_cancelled='',FIND('","10700","',producto),id_origen_ov='",
                                           shopifyorder$data$orders$edges[[1]]$node$name,"',helper_product_name='",
                                           nombre_producto,"')"))
    }
    
    if(cantidad==0){
      if(length(vp)!=0){
        
        fields <- list(
          "vp_cancelled"=T,
          "comentarios"=trimws(paste(vp[[1]]$fields$comentarios,"Se cancelo la venta_producto el dia",Sys.Date()))
        )
        airtable_updatesinglerecord(fields,"ventas_producto",Sys.getenv("AIRTABLE_CES_BASE"),vp[[1]]$id)

        actualizaciones$cancelado <- append(actualizaciones$cancelado,vp[[1]]$fields$id_ventas_producto)
      }
      next
    }
  
    if(length(vp)!=0){
      if(vp[[1]]$fields$cantidad==cantidad){
        next
      }else{
        fields <-list("cantidad"=cantidad,
                      "comentarios"=trimws(paste(vp[[1]]$fields$comentarios,"Se actualizo la venta_producto el dia",Sys.Date()))) 
        airtable_updatesinglerecord(fields,"ventas_producto",Sys.getenv("AIRTABLE_CES_BASE"),vp[[1]]$id)
        actualizaciones$actualizados <- append(actualizaciones$actualizados,list(vp[[1]]$fields$id_ventas_producto,"cantidad"=cantidad))
        # ya se actualizo la venta_producto existente; no se debe crear otra
        next
      }
    }
    fieldslist <- list(
      'cantidad'=cantidad,
      'helper_product_name'=nombre_producto,
      'precio_unitario'=precio,
      'shopify_variant_id'=variant_id,
      'pendiente_envio'=cantidad,
      'id_lineitem'=id_lineitem,
      'comentarios'=comentarios,
      'ordenes_venta'=list(orden_venta$id)
    )
    
    if(!is.null(variant_id)){
      if(!is.na(variant_id)){
        fieldslist <- append(fieldslist, list('shopify_variant_id'=variant_id))
      }
    }
    if(!is.null(sku)){
      if(!is.na(sku) && str_detect(sku,"^\\d\\d\\d\\d\\d$") ){
        product_recordid_list <- airtable_getrecordslist("productos",Sys.getenv('AIRTABLE_CES_BASE'), 
                                                         formula=paste0("sku=",sku))
        
        recordid_producto <- list(producto=list(product_recordid_list[[1]]$id))
      }else{
        sku <- "10700"
        product_recordid_list <- airtable_getrecordslist("productos",Sys.getenv('AIRTABLE_CES_BASE'), 
                                                         formula=paste0("sku=",sku))
        
        recordid_producto <- list(producto=list(product_recordid_list[[1]]$id))
      }
    }else{
      sku <- "10700"
      product_recordid_list <- airtable_getrecordslist("productos",Sys.getenv('AIRTABLE_CES_BASE'), 
                                                       formula=paste0("sku=",sku))
      
      recordid_producto <- list(producto=list(product_recordid_list[[1]]$id))
      
    }
    fieldslist <- append(fieldslist, recordid_producto)
    newvp_content  <- airtable_createrecord(fieldslist, "ventas_producto", Sys.getenv('AIRTABLE_CES_BASE'))
    if(!is.null(newvp_content)){
      vp_recordids[[i]] <- newvp_content$id[[1]]
      actualizaciones$creados <- append(actualizaciones$creados,newvp_content$fields$id_ventas_producto)
    }else{
      print(paste0("hubo un problema al registrar la el line_item 
                   (venta_producto #",i))
    }
  }
  return(list(vp_recordids,actualizaciones))
}
register_lineitemsv3 <- function(shopifyorder){
  #Esta version esta adaptada para la api de shopify graphql
  fieldslist1 <- list()
  #lineitems <- shopifyorder$line_items
  lineitems <- split(shopifyorder$line_items, seq(nrow(shopifyorder$line_items)))
  vp_recordids <- vector(mode="list", length(lineitems))
  for(i in 1:length(lineitems)){
    cantidad <- lineitems[[i]]$quantity
    nombre_producto <- lineitems[[i]]$name
    variant_id <- lineitems[[i]]$variant_id
    precio <- as.double(lineitems[[i]]$price)
    sku <- lineitems[[i]]$sku
    id_lineitem <- as.character(lineitems[[i]]$id)
    li_properties <- lineitems[[i]]$properties
    comentarios <- ""
    if(length(li_properties[[1]])>0 ){
      for(j in 1:length(li_properties[[1]]$name)){
        comentarios <- paste0(comentarios,li_properties[[1]]$name[[j]],": ",
                              li_properties[[1]]$value[[j]]," \n")
      }
      }
    fieldslist <- list(
      'cantidad'=cantidad,
      'helper_product_name'=nombre_producto,
      'precio_unitario'=precio,
      'pendiente_envio'=cantidad,
      'id_lineitem'=id_lineitem,
      'comentarios'=comentarios
    )
    if(!is.null(variant_id)){
      if(!is.na(variant_id)){
        fieldslist <- append(fieldslist, list('shopify_variant_id'=variant_id))
      }
    }
    if(!is.null(sku)){
      if(!is.na(sku) && str_detect(sku,"^\\d\\d\\d\\d\\d$") ){
        product_recordid_list <- airtable_getrecordslist("productos",Sys.getenv('AIRTABLE_CES_BASE'), 
                                                       formula=paste0("sku=",sku))
      
        recordid_producto <- list(producto=list(product_recordid_list[[1]]$id))
      }else{
        sku <- "10700"
        product_recordid_list <- airtable_getrecordslist("productos",Sys.getenv('AIRTABLE_CES_BASE'), 
                                                         formula=paste0("sku=",sku))
        
        recordid_producto <- list(producto=list(product_recordid_list[[1]]$id))
      }
    }else{
      sku <- "10700"
      product_recordid_list <- airtable_getrecordslist("productos",Sys.getenv('AIRTABLE_CES_BASE'), 
                                                       formula=paste0("sku=",sku))
      
      recordid_producto <- list(producto=list(product_recordid_list[[1]]$id))
      
    }
    fieldslist <- append(fieldslist, recordid_producto)
    newvp_content  <- airtable_createrecord(fieldslist, "ventas_producto", Sys.getenv('AIRTABLE_CES_BASE'))
    if(!is.null(newvp_content)){
      vp_recordids[[i]] <- newvp_content$id[[1]]
    }else{
      mensaje <- paste0("Hubo un problema al registrar la el line_item venta_producto #",i," de la orden ",shopifyorder$name,
                        "\nSe subio la orden pero no completa falto:",nombre_producto)
      print(mensaje)
      enviar_mensaje_slack(Sys.getenv("SLACK_ERROR_URL"),mensaje)
    }
    #fieldslist1[[i]] <- fieldslist
  }
  vp_recordids <- Filter(Negate(is.null), vp_recordids)
  return(vp_recordids)
  #fieldslist1
}

register_shopifyorder_in_airtablev2 <- function(shopifyorder,dominio='randumexico'){
  lineitems_recordid <- register_lineitemsv3(shopifyorder)
  
  shippingaddress_resp <- register_address(shopifyorder)
  shippingaddress_id <- shippingaddress_resp$id
  client_recordid <- register_client_shopify(shopifyorder,shippingaddress_resp$id)
  if(dominio=="randumexico"){
    shopi_token <- Sys.getenv("SHOPIFY-RANDUMX-TK")
    access_token <- Sys.getenv("SHOPIFY-RANDUMX-TK")
    canal <- 'shprndmx'
  }else{
    shopi_token <- Sys.getenv("SHOPIFY-RANDUDIRECTO-TK")
    access_token <- Sys.getenv("SHOPIFY-RANDUDIRECTO-TK")
    canal <- "drsrnd"
  }
  fieldslist <- list(
    'fecha'=shopifyorder$created_at,
    'canal_venta'=canal,
    'ventas_producto'=lineitems_recordid,
    'id_origen'=shopifyorder$name,
    'direccion_envio'=list(shippingaddress_id),
    'descuento_total_mxn'=as.numeric(shopifyorder$total_discounts)
  )
  if(!is.null(client_recordid)){
    fieldslist <- append(fieldslist,list("cliente"=list(client_recordid$id)))
  }
  
  codigospostalesQRO <- readRDS("~/codigospostalesQRO.RDS")
  if(!is.null(shopifyorder$shipping_address$zip)){
    if(shopifyorder$shipping_address$zip %in% codigospostalesQRO){
      mensaje_envio <- paste0(shopifyorder$name,"\nLa orden de venta se envia en el área cercana: \n",
                              "CP: ",shopifyorder$shipping_address$zip, " Calle: ",shopifyorder$shipping_address$address1,
                              " Colonia: ",shopifyorder$shipping_address$address2," Ciudad: ",shopifyorder$shipping_address$city,
                              "\n¿Deseas cambiar el tipo de envio a paqueteria?")
      enviar_mensaje_slack(Sys.getenv("SLACK_ENVIOS_LOCALES_URL"),mensaje_envio)
      fieldslist <- append(fieldslist,list("entrega_qro"=TRUE,"cobertura_instalacion"=TRUE,"estatus_instalacion"="por_ofrecer"))
      notas <- toupper(paste0("CP: ",shopifyorder$shipping_address$zip,
                              "\nLa orden entra dentro de la cobertura de envío local en Querétaro"))
      nota <- enviar_nota(shopifyorder$admin_graphql_api_id,NULL,NULL,access_token,notas,dominio = dominio)
    }else{
      codigospostalesCDMX <- readRDS("~/codigospostalesCDMX.RDS")
      if(shopifyorder$shipping_address$zip %in% codigospostalesCDMX){
        mensaje_envio <- paste0(shopifyorder$name,"\nLa orden de venta se envia en el área cercana: \n",
                                "CP: ",shopifyorder$shipping_address$zip, " Calle: ",shopifyorder$shipping_address$address1,
                                " Colonia: ",shopifyorder$shipping_address$address2," Ciudad: ",shopifyorder$shipping_address$city,
                                "\n¿Deseas cambiar el tipo de envio a paqueteria?")
        #enviar_mensaje_slack(Sys.getenv("SLACK_PRUEBA_URL"),mensaje_envio)
        fieldslist <- append(fieldslist,list("entrega_cdmx"=TRUE,"cobertura_instalacion"=TRUE,"estatus_instalacion"="por_ofrecer"))
        notas <- toupper(paste0("CP: ",shopifyorder$shipping_address$zip,
                                "\nLa orden entra dentro de la cobertura de envío local e instalación en CDMX"))
        nota <- enviar_nota(shopifyorder$admin_graphql_api_id,NULL,NULL,access_token,notas,dominio = dominio)
      }else{
        codigospostalesInstalacion <- readRDS("~/codigospostalesInstalacion.RDS")
        if(shopifyorder$shipping_address$zip %in% codigospostalesInstalacion){
          mensaje_envio <- paste0(shopifyorder$name,"\nLa orden de venta se envia en el área cercana: \n",
                                  "CP: ",shopifyorder$shipping_address$zip, " Calle: ",shopifyorder$shipping_address$address1,
                                  " Colonia: ",shopifyorder$shipping_address$address2," Ciudad: ",shopifyorder$shipping_address$city,
                                  "\n¿Deseas cambiar el tipo de envio a paqueteria?")
          #enviar_mensaje_slack(Sys.getenv("SLACK_PRUEBA_URL"),mensaje_envio)
          fieldslist <- append(fieldslist,list("cobertura_instalacion"=TRUE,"estatus_instalacion"="por_ofrecer"))
          notas <- toupper(paste0("CP: ",shopifyorder$shipping_address$zip,
                                  "\nLa orden entra dentro de la cobertura de instalación en CDMX y alrededores"))
          nota <- enviar_nota(shopifyorder$admin_graphql_api_id,NULL,NULL,access_token,notas,dominio = dominio)
        }
      }
    }
  }
  
  shp_order<- consulta_por_nombre(shopifyorder$name,shopi_token,dominio = dominio)
  records <- list()
  for(i in seq_along(shp_order$data$orders$edges[[1]]$node$transactions)){
    payment_id <- shp_order$data$orders$edges[[1]]$node$transactions[[i]]$paymentId
    movimiento_dinero <- airtable_getrecordslist("movimientos_dinero",Sys.getenv("AIRTABLE_CES_BASE"),
                                                 paste0("external_reference='",payment_id,"'"))
    if(length(movimiento_dinero)!=0){
      records[[length(records)+1]] <- movimiento_dinero[[1]]$id
    }
  }
  if(length(records)!=0){
    fieldslist <- append(fieldslist,list("movimientos_dinero"=records))
  }
  newov_content  <- airtable_createrecord(fieldslist, "ordenes_venta", Sys.getenv('AIRTABLE_CES_BASE'))
  return(newov_content)
}

register_client_shopify <- function(shopifyorder,direccion_id){
  cliente <- airtable_getrecordslist("clientes",Sys.getenv("AIRTABLE_CES_BASE"),paste0("AND({nombre}='",shopifyorder$shipping_address$first_name,"',{apellido_paterno}='",shopifyorder$shipping_address$last_name,"')"))
  if(length(cliente)==0){
    fields <- list(
      "telefono_principal"=shopifyorder$shipping_address$phone,
      "nombre"=shopifyorder$shipping_address$first_name,
      "apellido_paterno"=shopifyorder$shipping_address$last_name,
      "email_principal"=shopifyorder$email,
      "direcciones"=list(direccion_id),
      "direccion_principal"=list(direccion_id)
    )
    cliente <- airtable_createrecord(fields,"clientes",Sys.getenv("AIRTABLE_CES_BASE"))
    return(cliente)
  }else{
    fields <- list(
      "telefono_principal"=shopifyorder$shipping_address$phone,
      "email_principal"=shopifyorder$email,
      "direcciones"=unique(append(cliente[[1]]$fields$direcciones,direccion_id)),
      "direccion_principal"=list(direccion_id)
    )
    cliente <- airtable_updatesinglerecord(fields,"clientes",Sys.getenv("AIRTABLE_CES_BASE"),cliente[[1]]$id)
    return(cliente)
  }
  
}

consulta_por_nombre <- function(order_name,access_token,dominio='randumexico') {
  shopify_url <- paste0("https://",dominio,".myshopify.com/admin/api/2025-01/graphql.json")
  # Consulta GraphQL para obtener los detalles de la orden por nombre usando paste0
  
#   query <- paste0('
# {
#   orders(first: 10, query: "name:', order_name, '") {
#     edges {
#       node {
#         id
#         name
#         note
#         customAttributes {
#           key
#           value
#         }
#         email
#         phone
#         createdAt
#         confirmed
#         cancelledAt
#         currencyCode
#         currentSubtotalPriceSet {
#           shopMoney { amount currencyCode }
#           presentmentMoney { amount currencyCode }
#         }
#         currentTotalPriceSet {
#           shopMoney { amount currencyCode }
#           presentmentMoney { amount currencyCode }
#         }
#         currentTotalTaxSet {
#           shopMoney { amount currencyCode }
#           presentmentMoney { amount currencyCode }
#         }
#         tags
#         customer {
#           id
#           email
#           firstName
#           lastName
#           phone
#           createdAt
#           defaultAddress {
#             firstName
#             lastName
#             address1
#             address2
#             city
#             province
#             country
#             zip
#             phone
#           }
#         }
#         billingAddress {
#           firstName
#           lastName
#           address1
#           address2
#           city
#           province
#           country
#           zip
#           phone
#         }
#         shippingAddress {
#           firstName
#           lastName
#           address1
#           address2
#           city
#           province
#           country
#           zip
#           phone
#         }
#         lineItems(first: 10) {
#           edges {
#             node {
#               id
#               name
#               sku
#               quantity
#               variantTitle
#               vendor
#               discountedTotalSet {
#                 shopMoney { amount currencyCode }
#               }
#               originalTotalSet {
#                 shopMoney { amount currencyCode }
#               }
#             }
#           }
#         }
#         shippingLines(first: 10) {
#           edges {
#             node {
#               title
#               originalPriceSet {
#                 shopMoney { amount currencyCode }
#               }
#               discountedPriceSet {
#                 shopMoney { amount currencyCode }
#               }
#             }
#           }
#         }
#         transactions {
#           kind
#           gateway
#           status
#           amountSet {
#             shopMoney { amount currencyCode }
#           }
#         }
#         fulfillmentOrders(first: 10) {
#           edges {
#             node {
#               id
#               status
#               lineItems(first: 10) {
#                 edges {
#                   node {
#                     id
#                     lineItem {
#                       name
#                       quantity
#                     }
#                   }
#                 }
#               }
#             }
#           }
#         }
#       }
#     }
#   }
# }
# ')
  query <- paste0('
{
  orders(first: 10, query: "name:', order_name, '") {
    edges {
      node {
        id
        name
        edited
        note
        app {
  id
  name
}
        metafields(first: 50) {
  edges {
    node {
      namespace
      key
      value
    }
  }
}
        events(first: 50) {
          edges {
            node {
              createdAt
              message
            }
          }
        }
        merchantOfRecordApp{
          id
          name
        }
        customAttributes {
          key
          value
        }
        email
        phone
        totalPriceSet {
            shopMoney{
              amount
          }
        }
        createdAt
        confirmed
        cancelledAt
        currencyCode
        currentSubtotalPriceSet {
          shopMoney { amount currencyCode }
          presentmentMoney { amount currencyCode }
        }
        currentTotalPriceSet {
          shopMoney { amount currencyCode }
          presentmentMoney { amount currencyCode }
        }
        currentTotalTaxSet {
          shopMoney { amount currencyCode }
          presentmentMoney { amount currencyCode }
        }
        tags
        customer {
          id
          email
          firstName
          lastName
          phone
          createdAt
          defaultAddress {
            firstName
            lastName
            address1
            address2
            city
            province
            country
            zip
            phone
          }
        }
        billingAddress {
          firstName
          lastName
          address1
          address2
          city
          province
          country
          zip
          phone
        }
        shippingAddress {
          firstName
          lastName
          address1
          address2
          city
          province
          country
          zip
          phone
        }
        lineItems(first: 10) {
          edges {
            node {
              id
              name
              sku
              originalUnitPriceSet {
                shopMoney { amount currencyCode }
                presentmentMoney { amount currencyCode }
              }
              customAttributes {
        key
        value
      }
              quantity
              currentQuantity
              variantTitle
              vendor
              originalTotalSet {
                shopMoney { amount currencyCode }
              }
              discountedTotalSet {
                shopMoney { amount currencyCode }
              }
              discountAllocations {
                allocatedAmountSet {
                  shopMoney { amount currencyCode }
                  presentmentMoney { amount currencyCode }
                }
                discountApplication {
                  targetSelection
                  targetType
                  allocationMethod
                  ... on DiscountCodeApplication {
                    code
                  }
                  ... on AutomaticDiscountApplication {
                    title
                  }
                  ... on ManualDiscountApplication {
                    title
                  }
                }
              }
              unfulfilledQuantity
            }
          }
          
        }
        shippingLines(first: 10) {
          edges {
            node {
              title
              originalPriceSet {
                shopMoney { amount currencyCode }
              }
              discountedPriceSet {
                shopMoney { amount currencyCode }
              }
            }
          }
        }
        refunds {
          id
          createdAt
          note
          totalRefundedSet {
            shopMoney { amount currencyCode }
          }
        }
        transactions {
          kind
          id
          gateway
          status
          processedAt
          paymentId
          receiptJson
          amountSet {
            shopMoney { amount currencyCode }
          }
          paymentDetails {
            ... on CardPaymentDetails {
              company
              paymentMethodName
              # otros campos específicos de tarjeta
            }
            # puedes agregar otros tipos si usas diferentes métodos de pago
          }
        }
        fulfillmentOrders(first: 10) {
          edges {
            node {
              id
              status
              lineItems(first: 10) {
                edges {
                  node {
                    id
                    lineItem {
                      name
                      quantity
                    }
                  }
                }
              }
            }
          }
        }
      }
    }
  }
}
')
  

  
  # Realizar la solicitud GraphQL
  response <- request(shopify_url) %>%
    req_headers('X-Shopify-Access-Token' =access_token,
                "Content-Type" = "application/json") %>%
    req_body_json(list(query = query)) %>%
    req_perform()
  
  # Parsear la respuesta JSON
  respuesta <- resp_body_json(response)
  
  return(respuesta)
}

mandar_numero_rastreo <- function(numeros_rastreo,paqueteria,fulfill_id,access_token,dominio='randumexico'){
  #shopify_url <- 
  shopify_url <- paste0("https://",dominio,".myshopify.com/admin/api/2025-01/graphql.json")
  if(paqueteria=="PAQUETEXPRESS"){
    url <- "https://www.paquetexpress.com.mx/"
    paqueteria <- "Other"
  }else{
    url <- NULL
  }
  fulfillment_data <- list(
    lineItemsByFulfillmentOrder = list(
      list(
        fulfillmentOrderId = fulfill_id
      )
    ),
    #orderId=order_id,
    notifyCustomer = TRUE,
    trackingInfo = list(
      company = paqueteria,
      number = numeros_rastreo[[1]]
    )
  )
  if(!is.null(url)){
    fulfillment_data$trackingInfo$url <- url
  }
  if(length(numeros_rastreo)>1){
    fulfillment_data$trackingInfo$numbers <- numeros_rastreo[-1]
  }
  
  variables <- list(
    fulfillment = fulfillment_data,
    message = "RanduMx"
  )
  
  mutation <- '
  mutation fulfillmentCreate($fulfillment: FulfillmentInput!, $message: String) {
  fulfillmentCreate(fulfillment: $fulfillment, message: $message) {
    fulfillment {
      id
    }
    userErrors {
      field
      message
    }
  }
  }'
  
  response <- request(shopify_url) %>%
    req_method("POST") %>% 
    req_headers('X-Shopify-Access-Token' =access_token,
                "Content-Type" = "application/json") %>%
    req_body_json(list(query = mutation,variables = variables)) %>%
    req_perform() %>% 
    resp_body_json()
  return(response)
}

enviar_nota <- function(order_id,numeros_rastreo=NULL,paqueteria=NULL,access_token,notes=NULL,dominio='randumexico'){
  if(is.null(notes)){
    if(paqueteria[[2]]=="PQX"){
      notes <- paste("Paqueteria:",paqueteria[[1]],"\nMulti-guia:\n", paste(numeros_rastreo, collapse = "\n"))
    }else{
      if(paqueteria[[2]]=="Interna"){
        notes <- paste("Paqueteria:","intera","\nNúmeros de rastreo adicionales:\n", paste(numeros_rastreo, collapse = "\n"))
      }else{
        notes <- paste("Paqueteria:",paqueteria[[1]],"\nNúmeros de rastreo adicionales:\n", paste(numeros_rastreo, collapse = "\n"))
      }
    }
  }
  
  shopify_url <- paste0("https://",dominio,".myshopify.com/admin/api/2025-01/graphql.json")
  query_get_notes <- paste0('
      query {
      order(id: "', order_id, '") {
         note
      }
      }')
  
  nota <- shopify_api_resquest(shopify_url,access_token,query_get_notes)
  nota <- nota$data$order$note
  notes <- paste0(nota,"\n",notes)
  print(nota)
  notes <- gsub("\n{2,}", "\n", notes)
  notes <- gsub("\\\\", "\\\\\\\\", notes)  # \
  notes <- gsub("\"", "\\\\\"", notes)      # "
  notes <- gsub("\r", "", notes)            # quitar CR
  notes <- gsub("\n", "\\\\n", notes)       
  print(notes)
  
  notes_mutation <- paste0('
    mutation {
      orderUpdate(input: {
        id: "', order_id, '",
        note: "', notes, '"
      }) {
        order {
          id
        }
      }
    }
    ')

  response_notes <- shopify_api_resquest(shopify_url,access_token,notes_mutation)
  return(response_notes)
}

shopify_marcar_enviado <- function(fulfill_id,access_token,dominio='randumexico'){
  query <- paste0('mutation {
  fulfillmentCreateV2(
    fulfillment: {
      lineItemsByFulfillmentOrder: [
        {
          fulfillmentOrderId: "',fulfill_id,'"
        }
      ],
      notifyCustomer: true
    }
  ) {
    fulfillment {
      id
      status
    }
    userErrors {
      field
      message
    }
  }
}')
  shopify_url <- paste0("https://",dominio,".myshopify.com/admin/api/2025-01/graphql.json")
  ayuda <- shopify_api_resquest(shopify_url,access_token,query)
}

shopify_api_resquest <- function(shop_url,shopi_token, graphql_query,variables=NULL){
  response <- request(shop_url) %>%
    req_method("POST") %>%
    req_headers(
      "X-Shopify-Access-Token" = shopi_token,
      "Content-Type" = "application/json"
    ) %>%
    #req_body_json(list(query = graphql_query)) %>%
    req_body_json(list(query = graphql_query, variables = variables)) %>%
    req_error(is_error = function(resp) FALSE) %>%
    req_perform() %>% 
    resp_body_json()
  return(response)
}

shopify_doc_api <- function(shop_url,shopi_token,nombre){
  graphql_query <- paste0('{
  __type(name: "',nombre,'") {
    name
    fields {
      name
      type {
        name
        kind
        ofType {
          name
        }
      }
    }
  }
}')
  res <- shopify_api(shop_url,shopi_token,graphql_query)
} 

consultar_por_fecha <- function(
    access_token,
    fecha_inicio = Sys.Date()-58,
    fecha_fin    = Sys.Date(),
    dominio='randumexico'
) {
  
  shopify_url <- paste0("https://",dominio,".myshopify.com/admin/api/2025-01/graphql.json")
  
  # Convertir fechas a character
  fecha_inicio <- as.character(fecha_inicio)
  fecha_fin    <- as.character(fecha_fin)
  
  todas_las_ordenes <- list()
  cursor <- NULL
  has_next_page <- TRUE
  
  while (has_next_page) {
    
    after_cursor <- if (!is.null(cursor)) {
      paste0(', after: "', cursor, '"')
    } else {
      ""
    }
    
    query <- paste0('
{
  orders(
    first: 50',
  after_cursor,
  ',
    query: "created_at:>=', fecha_inicio, ' created_at:<=', fecha_fin, '"
  ) {
    pageInfo {
      hasNextPage
    }
    edges {
      cursor
      node {
        id
        name
        createdAt
        email
        totalPriceSet {
          shopMoney {
            amount
            currencyCode
          }
        }
        cancelledAt
        currentSubtotalPriceSet {
          shopMoney { amount currencyCode }
          presentmentMoney { amount currencyCode }
        }
        currentTotalPriceSet {
          shopMoney { amount currencyCode }
          presentmentMoney { amount currencyCode }
        }
        currentTotalTaxSet {
          shopMoney { amount currencyCode }
          presentmentMoney { amount currencyCode }
        }
        refunds {
          id
          createdAt
          note
          totalRefundedSet {
            shopMoney { amount currencyCode }
          }
        }
        transactions {
          kind
          id
          gateway
          status
          processedAt
          paymentId
          receiptJson
          amountSet {
            shopMoney { amount currencyCode }
          }
          paymentDetails {
            ... on CardPaymentDetails {
              company
              paymentMethodName
              # otros campos específicos de tarjeta
            }
            # puedes agregar otros tipos si usas diferentes métodos de pago
          }
        }
        currencyCode
        tags
        note
        customer {
          firstName
          lastName
          email
        }
      }
    }
  }
}
')
    
    response <- request(shopify_url) %>%
      req_headers(
        "X-Shopify-Access-Token" = access_token,
        "Content-Type" = "application/json"
      ) %>%
      req_body_json(list(query = query)) %>%
      req_perform()
    
    body <- resp_body_json(response)
    
    orders <- body$data$orders$edges
    todas_las_ordenes <- c(todas_las_ordenes, orders)
    
    has_next_page <- body$data$orders$pageInfo$hasNextPage
    
    if (has_next_page) {
      cursor <- orders[[length(orders)]]$cursor
    }
  }
  
  return(todas_las_ordenes)
}

consultar_pendientes_preparacion <- function(access_token,dominio='randumexico') {
  
  shopify_url <- paste0("https://",dominio,".myshopify.com/admin/api/2025-01/graphql.json")
  
  todas_las_ordenes <- list()
  cursor <- NULL
  has_next_page <- TRUE
  
  while (has_next_page) {
    
    after_cursor <- if (!is.null(cursor)) {
      paste0(', after: "', cursor, '"')
    } else {
      ""
    }
    
    query <- paste0('
{
  orders(
    first: 50',
  after_cursor,
  ',
    query: "fulfillment_status:unfulfilled -status:cancelled"
  ) {
    pageInfo {
      hasNextPage
    }
    edges {
      cursor
      node {
        id
        name
        createdAt
        displayFulfillmentStatus
        email

        lineItems(first:100){
          edges{
            node{
              id
              name
              quantity
              unfulfilledQuantity
            }
          }
        }

        customer{
          firstName
          lastName
          email
        }
      }
    }
  }
}
')
    
    response <- request(shopify_url) %>%
      req_headers(
        "X-Shopify-Access-Token" = access_token,
        "Content-Type" = "application/json"
      ) %>%
      req_body_json(list(query = query)) %>%
      req_perform()
    
    body <- resp_body_json(response)
    
    orders <- body$data$orders$edges
    
    todas_las_ordenes <- c(todas_las_ordenes, orders)
    
    has_next_page <- body$data$orders$pageInfo$hasNextPage
    
    if (has_next_page)
      cursor <- tail(orders, 1)[[1]]$cursor
  }
  
  todas_las_ordenes
}

get_product_by_sku <- function(sku, shop_name, access_token, api_version = "2024-04") {
  url <- sprintf("https://%s.myshopify.com/admin/api/%s/graphql.json", shop_name, api_version)
  
  # GraphQL query buscando en variantes
  graphql_query <- "query GetProductBySku($skuQuery: String!) {
  productVariants(first: 1, query: $skuQuery) {
    edges {
      node {
        id
        sku
        title
        price
        compareAtPrice
        unitPrice {
          amount
          currencyCode
        }
        unitPriceMeasurement {
          measuredType
          quantityUnit
          quantityValue
          referenceUnit
          referenceValue
        }
        inventoryItem {
          unitCost {
            amount
            currencyCode
          }
        }
        product {
          id
          title
          handle
          status
          vendor
          priceRangeV2 {
            minVariantPrice {
              amount
              currencyCode
            }
            maxVariantPrice {
              amount
              currencyCode
            }
          }
          compareAtPriceRange {
            minVariantCompareAtPrice {
              amount
              currencyCode
            }
            maxVariantCompareAtPrice {
              amount
              currencyCode
            }
          }
        }
      }
    }
  }
}"
  # Si el SKU contiene espacios o guiones, conviene entrecomillarlo en la sintaxis de búsqueda
  sku_filter <- sprintf('sku:"%s"', sku)
  
  body <- list(
    query = graphql_query,
    variables = list(skuQuery = sku_filter)
  )
  
  # Petición HTTP
  resp <- request(url) %>% 
    req_headers(
      "X-Shopify-Access-Token" = access_token,
      "Content-Type" = "application/json"
    ) %>% 
    req_body_json(body) %>% 
    req_perform()
  
  data <- resp_body_json(resp)
  
  # Manejo de errores de GraphQL
  if (!is.null(data$errors)) {
    stop("Error en la consulta GraphQL: ", jsonlite::toJSON(data$errors, auto_unbox = TRUE))
  }
  
  variants <- data$data$productVariants$edges
  
  if (length(variants) == 0) {
    message("No se encontró ningún producto con el SKU: ", sku)
    return(NULL)
  }
  
  # Devuelve la información de la variante y su producto padre
  return(variants[[1]]$node)
}

actualizar_producto_shopify <- function(shop_name,
                                        access_token,
                                        product_id,
                                        variant_id,
                                        price,
                                        api_version = "2026-07") {
  
  endpoint <- sprintf(
    "https://%s.myshopify.com/admin/api/%s/graphql.json",
    shop_name,
    api_version
  )
  
  mutation <- "
    mutation UpdateProductVariant(
      $productId: ID!,
      $variants: [ProductVariantsBulkInput!]!
    ) {
      productVariantsBulkUpdate(
        productId: $productId,
        variants: $variants
      ) {
        productVariants {
          id
          title
          price
          inventoryItem {
            sku
          }
        }
        userErrors {
          field
          message
        }
      }
    }
  "
  
  resp <- request(endpoint) %>% 
    req_headers(
      `Content-Type` = "application/json",
      `X-Shopify-Access-Token` = access_token
    ) %>% 
    req_body_json(list(
      query = mutation,
      variables = list(
        productId = product_id,
        variants = list(
          list(
            id = variant_id,
            price = as.character(price)
          )
        )
      )
    )) %>% 
    req_perform()
  
  resultado <- resp_body_json(resp)
  
  if (!is.null(resultado$errors)) {
    warning(
      sprintf(
        "Error GraphQL actualizando precio: %s",
        resultado$errors[[1]]$message
      )
    )
    return(NULL)
  }
  
  errores <- resultado$data$productVariantsBulkUpdate$userErrors
  
  if (length(errores) > 0) {
    warning(
      sprintf(
        "Error Shopify actualizando precio: %s",
        errores[[1]]$message
      )
    )
    return(NULL)
  }
  
  resultado$data$productVariantsBulkUpdate$productVariants[[1]]
}

crear_producto_shopify <- function(shop_name,
                                    access_token,
                                    title,
                                    sku,
                                    image_url = NULL,
                                    price = "0.00",
                                    api_version = "2026-07") {
  
  endpoint <- sprintf(
    "https://%s.myshopify.com/admin/api/%s/graphql.json",
    shop_name,
    api_version
  )
  
  # ============================================================
  # 1. CREAR PRODUCTO + VARIANTE INICIAL
  # ============================================================
  
  mutation_create <- "
    mutation CreateProduct(
      $product: ProductCreateInput!,
      $media: [CreateMediaInput!]
    ) {
      productCreate(
        product: $product,
        media: $media
      ) {
        product {
          id
          title
          variants(first: 1) {
            nodes {
              id
              title
            }
          }
        }
        userErrors {
          field
          message
        }
      }
    }
  "
  
  # Imagen opcional
  media_payload <- NULL
  
  if (!is.null(image_url) && nzchar(image_url)) {
    media_payload <- list(
      list(
        originalSource = image_url,
        mediaContentType = "IMAGE"
      )
    )
  }
  
  # Request creación
  resp_create <- request(endpoint) %>% 
    req_headers(
      "X-Shopify-Access-Token" = access_token,
      "Content-Type" = "application/json"
    ) %>% 
    req_body_json(list(
      query = mutation_create,
      variables = list(
        product = list(
          title = title
        ),
        media = media_payload
      )
    )) %>% 
    req_perform()
  
  res_create <- resp_body_json(resp_create)
  
  # Error GraphQL
  if (!is.null(res_create$errors)) {
    warning(
      sprintf(
        "Error GraphQL al crear '%s': %s",
        title,
        res_create$errors[[1]]$message
      )
    )
    
    return(NULL)
  }
  
  # Error Shopify
  errs_create <- res_create$data$productCreate$userErrors
  
  if (length(errs_create) > 0) {
    warning(
      sprintf(
        "Error Shopify al crear '%s': %s",
        title,
        errs_create[[1]]$message
      )
    )
    
    return(NULL)
  }
  
  # Producto creado
  prod_data <- res_create$data$productCreate$product
  
  product_id <- prod_data$id
  
  # Variante inicial creada automáticamente por Shopify
  variant_id <- prod_data$variants$nodes[[1]]$id
  
  
  # ============================================================
  # 2. ACTUALIZAR LA VARIANTE INICIAL
  # ============================================================
  
  mutation_variant <- "
    mutation UpdateProductVariant(
      $productId: ID!,
      $variants: [ProductVariantsBulkInput!]!
    ) {
      productVariantsBulkUpdate(
        productId: $productId,
        variants: $variants
      ) {
        productVariants {
          id
          title
          price
          inventoryItem {
            id
            sku
          }
        }
        userErrors {
          field
          message
        }
      }
    }
  "
  
  resp_variant <- request(endpoint) %>% 
    req_headers(
      "X-Shopify-Access-Token" = access_token,
      "Content-Type" = "application/json"
    ) %>% 
    req_body_json(list(
      query = mutation_variant,
      variables = list(
        productId = product_id,
        variants = list(
          list(
            id = variant_id,
            price = as.character(price),
            inventoryItem = list(
              sku = as.character(sku)
            )
          )
        )
      )
    )) %>% 
    req_perform()
  
  res_variant <- resp_body_json(resp_variant)
  
  # Error GraphQL
  if (!is.null(res_variant$errors)) {
    warning(
      sprintf(
        "Error GraphQL actualizando SKU %s: %s",
        sku,
        res_variant$errors[[1]]$message
      )
    )
    
    # Regresamos el producto aunque haya fallado la actualización
    return(prod_data)
  }
  
  # Error Shopify
  errs_variant <- res_variant$data$productVariantsBulkUpdate$userErrors
  
  if (length(errs_variant) > 0) {
    warning(
      sprintf(
        "Error Shopify actualizando SKU %s: %s",
        sku,
        errs_variant[[1]]$message
      )
    )
    
    return(prod_data)
  }
  
  
  # ============================================================
  # 3. REGRESAR PRODUCTO
  # ============================================================
  
  producto_final <- res_variant$data$productVariantsBulkUpdate$productVariants[[1]]
  
  # Agregamos los datos del producto
  prod_data$variant <- producto_final
  
  return(prod_data)
}

crear_actualizar_producto_shopify <- function(shop_name,access_token,api_version = "2026-07"){
  productos <- airtable_getrecordslist("productos",Sys.getenv("AIRTABLE_CES_BASE"),"NOT({precio_lista} = '')")
  actualizadas <- list()
  creadas <- list()
  for (i in seq_along(productos)) {
    registro <- productos[[i]]
    f <- registro$fields
    nombre_prod <- sub("^[^-]+ - ", "", f$id_productos)
    imagen_url <- if (
      !is.null(f$permalink_imagen_principal) &&
      length(f$permalink_imagen_principal) > 0
    ) {
      f$permalink_imagen_principal[[1]]
    } else {
      NULL
    }
    
    sku <- as.character(f$sku %||% "")
    precio_lista <- as.numeric(f$precio_lista)
    
    # message(sprintf(
    #   "[%d/%d] SKU: %s",
    #   i,
    #   length(productos),
    #   sku
    # ))

    publicacion <- get_product_by_sku(
      sku,
      shop_name,
      access_token
    )
    if (length(publicacion) == 0) {
      resultado <- crear_producto_shopify(
        shop_name    = shop_name,
        access_token = access_token,
        title        = nombre_prod,
        sku          = sku,
        image_url    = imagen_url,
        price        = as.character(precio_lista)
      )
      
      if (!is.null(resultado)) {
        # message(sprintf(
        #   "  ✓ Creado ID: %s",
        #   resultado$id
        # ))
       
        creadas[[length(creadas)+1]] <- f$id_productos
      }
      
    } else {
      precio_shopify <- as.numeric(
        publicacion$price
      )
      
      if (!is.na(precio_shopify) &&
          !is.na(precio_lista) &&
          precio_shopify != precio_lista) {
        
        # message(sprintf(
        #   "  → Actualizando precio: %.2f → %.2f",
        #   precio_shopify,
        #   precio_lista
        # ))
        
        actualizado <- actualizar_producto_shopify(
          shop_name    = shop_name,
          access_token = access_token,
          product_id   = publicacion$product$id,
          variant_id   = publicacion$id,
          price        = as.character(precio_lista)
        )
        
        if (!is.null(actualizado)) {
          print("Precio actualizado")
          actualizadas[[length(actualizadas)+1]] <- f$id_productos
        }
        
      } 
      
    }
    
    Sys.sleep(0.3)
  }
  return(list("actualizadas"=actualizadas,"creadas"=creadas))
}
