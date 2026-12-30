# =====================================================================
# Funciones auxiliares de Mercado Libre.
# Por ahora: separación de envíos ML (orden sola o pack) y ligado de hijos.
# ml_ligar_hijo_con_padres se usa en register_mlorder_in_airtable (ml_functions.R).
# =====================================================================

# IDs de ML vienen como double (2.00002e+15): siempre mandarlos como texto
ml_id_texto <- function(id) {
  sprintf("%.0f", as.numeric(id))
}

# TRUE si la orden es me2 y ML no devuelve fecha de envío (expected_date del SLA).
# Sin envío o con otro modo (me1) regresa FALSE: esas no usan esta fecha.
ml_sin_fecha_envio <- function(id_origen, ml_token) {
  ml_order <- get_mlorder_byid(id_origen, ml_token)
  if (is.null(ml_order$shipping$id)) {
    return(FALSE)
  }
  ml_shipping <- get_dir_mlorder(ml_order, ml_token)
  if (is.null(ml_shipping$logistic$mode) || ml_shipping$logistic$mode != "me2") {
    return(FALSE)
  }
  fecha <- ml_obtener_sla_envio(ml_order$shipping$id, ml_token)[["expected_date"]]
  if (length(fecha) == 0) {
    return(TRUE)
  }
  is.na(as.POSIXct(as.character(fecha[[1]]), format = "%Y-%m-%dT%H:%M:%S"))
}

# GET /packs/{pack_id}; regresa NULL si falla
ml_obtener_pack <- function(pack_id, ml_token) {
  resp <- request(paste0("https://api.mercadolibre.com/packs/", ml_id_texto(pack_id))) %>%
    req_auth_bearer_token(ml_token) %>%
    req_error(is_error = function(resp) FALSE) %>%
    req_perform()
  if (!resp$status_code %in% c(199:299)) {
    return(NULL)
  }
  resp_body_json(resp)
}

# Todas las órdenes que viajan en el mismo envío (1 si no hay pack)
ml_ordenes_del_envio <- function(ml_order, ml_token) {
  if (is.null(ml_order$pack_id)) {
    return(list(pack = NULL, ordenes = list(ml_order)))
  }
  pack <- ml_obtener_pack(ml_order$pack_id, ml_token)
  if (is.null(pack)) {
    return(NULL)
  }
  ordenes <- lapply(pack$orders, function(o) get_mlorder_byid(ml_id_texto(o$id), ml_token))
  list(pack = pack, ordenes = ordenes)
}

# Reparte las unidades en 2 packs: mitad entera hacia arriba / abajo
# ordenes: data.frame con id (texto) y cantidad
#   una orden de 3      -> 2 y 1
#   una orden de 4      -> 2 y 2
#   orden de 2 + orden de 1 -> [orden de 2] y [orden de 1]
#   orden de 1 + orden de 1 -> [orden A] y [orden B]
ml_armar_packs_split <- function(ordenes) {
  ordenes <- ordenes[order(-ordenes$cantidad), ]  # grandes primero: casi nunca parte una orden
  restante <- ceiling(sum(ordenes$cantidad) / 2)
  pack_a <- list()
  pack_b <- list()
  for (k in seq_len(nrow(ordenes))) {
    en_a <- min(ordenes$cantidad[k], restante)
    en_b <- ordenes$cantidad[k] - en_a
    restante <- restante - en_a
    if (en_a > 0) pack_a[[length(pack_a) + 1]] <- list(id = ordenes$id[k], quantity = en_a)
    if (en_b > 0) pack_b[[length(pack_b) + 1]] <- list(id = ordenes$id[k], quantity = en_b)
  }
  list(list(orders = pack_a), list(orders = pack_b))
}

# Versión generalizada de ml_separar_orden.
# - Misma firma de antes: ml_separar_orden(ml_order, ml_token) sigue funcionando
#   (ahora parte a la mitad en vez de 1 y el resto).
# - Si se le pasa `packs` (salida de ml_armar_packs_split) manda eso tal cual.
# - Ya no truena: regresa la respuesta para revisar status y mensaje de ML.
ml_separar_orden <- function(ml_order, ml_token, packs = NULL) {
  if (is.null(packs)) {
    packs <- ml_armar_packs_split(data.frame(
      id = ml_id_texto(ml_order$id),
      cantidad = as.numeric(ml_order$order_items[[1]]$quantity),
      stringsAsFactors = FALSE
    ))
  }
  resp <- request(paste0("https://api.mercadolibre.com/shipments/",
                         ml_id_texto(ml_order$shipping$id), "/split")) %>%
    req_method("POST") %>%
    req_headers("Authorization" = paste0("Bearer ", ml_token),
                "x-format-new" = "true") %>%
    req_body_json(list(reason = "OTHER_MOTIVE", packs = packs)) %>%
    req_error(is_error = function(resp) FALSE) %>%
    req_perform()
  list(
    ok     = resp$status_code %in% c(199:299),
    status = resp$status_code,
    body   = tryCatch(resp_body_json(resp), error = function(e) resp_body_string(resp))
  )
}

# ---------------------------------------------------------------------
# Revisa pack/envío y separa si toca.
# Separa solo si:
#   - el pack (si hay) no está ya separado/cancelado
#   - todas las órdenes están pagadas, sin tag splitted_order y en el mismo envío
#   - el envío es me2, no fulfillment, y no se ha impreso ni enviado
#   - total de unidades entre min_unidades y max_unidades (2 a 4)
#     más de max_unidades -> "manual"
# Regresa list(estado, motivo, ordenes_ids, respuesta)
#   estado: "separado" | "ya_separado" | "manual" | "no_aplica" | "error"
#   Con "separado" o "ya_separado" el que llama debe hacer next
#   (no crear recibo: lo harán las órdenes hijas).
# ---------------------------------------------------------------------
ml_revisar_y_separar_envio <- function(ml_order, ml_token, min_unidades = 2, max_unidades = 4) {
  guia_cancelada <- NULL
  resultado <- function(estado, motivo, ids = NULL, respuesta = NULL) {
    list(estado = estado, motivo = motivo, ordenes_ids = ids, respuesta = respuesta,
         guia_cancelada = guia_cancelada)
  }

  if (is.null(ml_order$shipping$id)) {
    return(resultado("no_aplica", "orden sin envío"))
  }
  envio_id <- ml_id_texto(ml_order$shipping$id)

  datos <- ml_ordenes_del_envio(ml_order, ml_token)
  if (is.null(datos)) {
    return(resultado("error", paste0("no se pudo leer el pack ", ml_id_texto(ml_order$pack_id))))
  }
  ids <- sapply(datos$ordenes, function(o) ml_id_texto(o$id))

  # 1. Status del pack
  if (!is.null(datos$pack)) {
    if (identical(datos$pack$status_detail, "splitted") || identical(datos$pack$status, "cancelled")) {
      return(resultado("ya_separado", "el pack ya está separado o cancelado", ids))
    }
  }

  # 2. Status de cada orden
  for (o in datos$ordenes) {
    if (is.null(o$id)) {
      return(resultado("error", "no se pudo leer una orden del pack", ids))
    }
    if ("splitted_order" %in% o$tags) {
      return(resultado("ya_separado", paste0("la orden ", ml_id_texto(o$id), " ya es hija de una separación"), ids))
    }
    if (!identical(o$status, "paid")) {
      return(resultado("no_aplica", paste0("la orden ", ml_id_texto(o$id), " está en status ", o$status), ids))
    }
    if (is.null(o$shipping$id) || ml_id_texto(o$shipping$id) != envio_id) {
      return(resultado("no_aplica", paste0("la orden ", ml_id_texto(o$id), " no comparte el envío ", envio_id), ids))
    }
  }

  # 3. Status del envío
  envio <- get_ml_shipments(envio_id, ml_token)
  if (is.null(envio$logistic$mode) || envio$logistic$mode != "me2") {
    return(resultado("no_aplica", "el envío no es me2", ids))
  }
  if (identical(envio$logistic$type, "fulfillment")) {
    return(resultado("no_aplica", "el envío es fulfillment", ids))
  }
  if (!is.null(envio$status) && envio$status %in% c("shipped", "delivered", "cancelled", "not_delivered")) {
    return(resultado("no_aplica", paste0("el envío está en status ", envio$status), ids))
  }
  # Guía impresa: se separa igual (ML cancela esa guía); solo se avisa el número
  if (identical(envio$substatus, "printed")) {
    guia_cancelada <- if (!is.null(envio$tracking_number)) as.character(envio$tracking_number) else envio_id
  }

  # 4. Unidades
  tabla <- data.frame(
    id = ids,
    cantidad = sapply(datos$ordenes, function(o) sum(sapply(o$order_items, function(it) as.numeric(it$quantity)))),
    stringsAsFactors = FALSE
  )
  total <- sum(tabla$cantidad)
  if (total < min_unidades) {
    return(resultado("no_aplica", paste0("solo ", total, " unidad(es)"), ids))
  }
  if (total > max_unidades) {
    return(resultado("manual", paste0(total, " unidades: separar a mano"), ids))
  }

  # 5. Separar
  packs <- ml_armar_packs_split(tabla)
  resp <- ml_separar_orden(ml_order, ml_token, packs)
  if (!resp$ok) {
    return(resultado("error", paste0("ML respondió ", resp$status), ids, resp$body))
  }
  motivo <- paste0(total, " unidades en ", length(ids), " orden(es)")
  if (!is.null(guia_cancelada)) {
    motivo <- paste0(motivo, "; guía impresa cancelada: ", guia_cancelada)
  }
  resultado("separado", motivo, ids, resp$body)
}

# ---------------------------------------------------------------------
# Para una orden HIJA (tag splitted_order) ya registrada:
# busca las OV padre (pueden ser varias si era pack) y liga la VP hija
# (en su propio campo solicitudes_produccion) a las solicitudes que tenía
# la VP padre del MISMO producto. Las transacciones no se copian.
#   solicitudes de VP padre 10003 -> VP hija 10003
#   solicitudes de VP padre 10004 -> VP hija 10004
# Regresa list(ov_padre_ids, ligadas, sin_padre) para que el que llama
# ponga ov_padre en la OV hija y decida precio 0 si el padre tenía recibo.
# ---------------------------------------------------------------------
ml_ligar_hijo_split <- function(ml_order_hijo, ml_token, lineitems_recordid,
                                base_id = Sys.getenv("AIRTABLE_CES_BASE")) {
  if (!"splitted_order" %in% ml_order_hijo$tags) {
    return(NULL)
  }
  ml_shipping <- get_dir_mlorder(ml_order_hijo, ml_token)
  sibling_id <- ml_shipping$sibling$sibling_id
  if (is.null(sibling_id)) {
    return(NULL)
  }

  ovs_padre <- airtable_getrecordslist("ordenes_venta", base_id,
                                       paste0("ml_id_envio='", ml_id_texto(sibling_id), "'"))
  ml_ligar_hijo_con_padres(ovs_padre, lineitems_recordid, base_id)
}

# Igual que ml_ligar_hijo_split, pero con las OV padre ya consultadas
# (las que tienen ml_id_envio = sibling_id del envío hijo). Sirve cuando
# el envío padre era un pack con varias OV: cada VP hija se liga a la VP
# padre del mismo producto y ov_padre_ids dice a qué OV padre pertenece.
ml_ligar_hijo_con_padres <- function(ovs_padre, lineitems_recordid,
                                     base_id = Sys.getenv("AIRTABLE_CES_BASE")) {
  if (length(ovs_padre) == 0) {
    return(NULL)
  }

  # Todas las VP de todas las OV padre, con su producto
  vps_padre <- list()
  for (ov in ovs_padre) {
    for (vp_id in unlist(ov$fields$ventas_producto)) {
      vp <- airtable_getrecorddata_byid(vp_id, "ventas_producto", base_id)
      if (length(vp) != 0) {
        vps_padre[[length(vps_padre) + 1]] <- list(
          vp_id         = vp$id,
          ov_id         = ov$id,
          producto      = unlist(vp$fields$producto),
          nombre        = vp$fields$helper_product_name,
          solicitudes   = unlist(vp$fields$solicitudes_produccion)
        )
      }
    }
  }

  ov_padre_ids <- c()
  ligadas <- c()
  sin_padre <- c()

  for (vp_hija_id in unlist(lineitems_recordid)) {
    vp_hija <- airtable_getrecorddata_byid(vp_hija_id, "ventas_producto", base_id)
    producto_hija <- unlist(vp_hija$fields$producto)

    # Mismo producto; si la VP no tiene producto ligado, por nombre
    iguales <- Filter(function(p) {
      if (length(producto_hija) != 0 && length(p$producto) != 0) {
        any(producto_hija %in% p$producto)
      } else {
        identical(p$nombre, vp_hija$fields$helper_product_name)
      }
    }, vps_padre)

    if (length(iguales) == 0) {
      sin_padre <- c(sin_padre, vp_hija_id)
      next
    }

    ov_padre_ids <- unique(c(ov_padre_ids, sapply(iguales, function(p) p$ov_id)))
    solicitudes  <- unique(unlist(lapply(iguales, function(p) p$solicitudes)))

    # Solo solicitudes. Las transacciones no se tocan (ni en la hija ni en el padre).
    if (length(solicitudes) == 0) {
      next  # sin solicitud: la VP hija queda libre (sin vp_revisada) para asignarse normal
    }
    fields <- list(solicitudes_produccion = as.list(solicitudes), vp_revisada = TRUE)
    airtable_updatesinglerecord(fields, "ventas_producto", base_id, vp_hija_id)
    ligadas <- c(ligadas, vp_hija_id)
  }

  list(ov_padre_ids = ov_padre_ids, ligadas = ligadas, sin_padre = sin_padre)
}
