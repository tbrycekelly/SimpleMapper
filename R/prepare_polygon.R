# Internal helper used to prepare polygons for different projection domains.
prepare_polygon = function(lon,
                           lat,
                           basemap,
                           closed = T,
                           n.arc = 64,
                           tol = 1e-9) {
  
  if (length(lon) != length(lat)) {
    stop('prepare_polygon: lon and lat must be the same length.')
  }
  
  keep = !is.na(lon) & !is.na(lat)
  lon = as.numeric(lon[keep])
  lat = as.numeric(lat[keep])
  
  if (length(lon) < 3) {
    return(list())
  }
  
  if (identical(basemap$projection, projectionOrthographic) |
      identical(basemap$projection, projectionStereographic)) {
    return(clip.polygon.hemisphere(lon = lon,
                                   lat = lat,
                                   lon0 = basemap$lon,
                                   lat0 = basemap$lat,
                                   closed = closed,
                                   n.arc = n.arc,
                                   tol = tol))
  }
  
  if (identical(basemap$projection, projectionMercator) |
      identical(basemap$projection, projectionXY)) {
    return(split.polygon.seam(lon = lon,
                              lat = lat,
                              lon0 = basemap$lon,
                              closed = closed,
                              tol = tol))
  }
  
  poly = cbind(standardize.longitude(lon), lat)
  poly = clean.polygon(poly, closed = closed, tol = tol)
  
  if (is.null(poly) || nrow(poly) < 4) {
    return(list())
  }
  
  list(data.frame(longitude = poly[,1],
                  latitude = poly[,2]))
}


clip.polygon.hemisphere = function(lon, lat, lon0, lat0, closed = T, n.arc = 64, tol = 1e-9) {
  poly = cbind(lon, lat)
  poly = clean.polygon(poly, closed = F, tol = tol)
  
  if (is.null(poly) || nrow(poly) < 3) {
    return(list())
  }
  
  verts = lonlat.to.cart(poly[,1], poly[,2])
  normal = as.numeric(lonlat.to.cart(lon0, lat0))
  
  clipped = clip.cartesian.hemisphere(verts, normal = normal, tol = tol)
  
  if (is.null(clipped) || nrow(clipped) < 3) {
    return(list())
  }
  
  clipped = expand.horizon.edges(clipped, normal = normal, n.arc = n.arc, tol = tol)
  clipped = clean.cartesian.polygon(clipped, tol = tol)
  
  if (is.null(clipped) || nrow(clipped) < 3) {
    return(list())
  }
  
  ll = cart.to.lonlat(clipped)
  poly = cbind(ll$longitude, ll$latitude)
  poly = clean.polygon(poly, closed = closed, tol = tol)
  
  if (is.null(poly) || nrow(poly) < 4) {
    return(list())
  }
  
  list(data.frame(longitude = poly[,1],
                  latitude = poly[,2]))
}


split.polygon.seam = function(lon, lat, lon0, closed = T, tol = 1e-9) {
  poly = cbind(lon, lat)
  poly = clean.polygon(poly, closed = F, tol = tol)
  
  if (is.null(poly) || nrow(poly) < 3) {
    return(list())
  }
  
  left = lon0 - 180
  right = lon0 + 180
  
  centered = lon0 + standardize.longitude(poly[,1] - lon0)
  unwrapped = centered
  
  for (i in 2:length(unwrapped)) {
    delta = unwrapped[i] - unwrapped[i - 1]
    if (delta > 180) {
      unwrapped[i:length(unwrapped)] = unwrapped[i:length(unwrapped)] - 360
    } else if (delta < -180) {
      unwrapped[i:length(unwrapped)] = unwrapped[i:length(unwrapped)] + 360
    }
  }
  
  polys = list()
  key = character(0)
  
  for (shift in c(-360, 0, 360)) {
    test.poly = cbind(unwrapped + shift, poly[,2])
    test.poly = clip.polygon.bound(test.poly, bound = left, keep.greater = T, tol = tol)
    test.poly = clip.polygon.bound(test.poly, bound = right, keep.greater = F, tol = tol)
    test.poly = clean.polygon(test.poly, closed = closed, tol = tol)
    
    if (is.null(test.poly) || nrow(test.poly) < 4) {
      next
    }
    
    poly.key = paste(round(test.poly[,1], 8), round(test.poly[,2], 8), collapse = ':')
    if (!poly.key %in% key) {
      key = c(key, poly.key)
      polys[[length(polys) + 1]] = data.frame(longitude = test.poly[,1],
                                              latitude = test.poly[,2])
    }
  }
  
  polys
}


clip.cartesian.hemisphere = function(verts, normal, tol = 1e-9) {
  if (nrow(verts) < 3) {
    return(NULL)
  }
  
  output = matrix(numeric(0), ncol = 3)
  start = verts[nrow(verts),]
  h.start = sum(start * normal)
  
  for (i in 1:nrow(verts)) {
    end = verts[i,]
    h.end = sum(end * normal)
    
    inside.start = h.start >= -tol
    inside.end = h.end >= -tol
    
    if (inside.end) {
      if (!inside.start) {
        output = rbind(output, cartesian.intersection(start, end, normal))
      }
      output = rbind(output, end)
    } else if (inside.start) {
      output = rbind(output, cartesian.intersection(start, end, normal))
    }
    
    start = end
    h.start = h.end
  }
  
  clean.cartesian.polygon(output, tol = tol)
}


expand.horizon.edges = function(verts, normal, n.arc = 64, tol = 1e-9) {
  verts = clean.cartesian.polygon(verts, tol = tol)
  
  if (is.null(verts) || nrow(verts) < 3) {
    return(verts)
  }
  
  expanded = verts[1,,drop = F]
  
  for (i in 2:nrow(verts)) {
    prev = expanded[nrow(expanded),]
    next.vert = verts[i,]
    
    if (abs(sum(prev * normal)) <= sqrt(tol) &&
        abs(sum(next.vert * normal)) <= sqrt(tol)) {
      arc = sample.horizon.arc(prev, next.vert, n = n.arc)
      if (!is.null(arc) && nrow(arc) > 1) {
        expanded = rbind(expanded, arc[-1,,drop = F])
        next
      }
    }
    
    expanded = rbind(expanded, next.vert)
  }
  
  expanded
}


clip.polygon.bound = function(poly, bound, keep.greater = T, tol = 1e-9) {
  if (is.null(poly) || nrow(poly) < 3) {
    return(NULL)
  }
  
  output = matrix(numeric(0), ncol = 2)
  start = poly[nrow(poly),]
  
  for (i in 1:nrow(poly)) {
    end = poly[i,]
    
    inside.start = if (keep.greater) start[1] >= bound - tol else start[1] <= bound + tol
    inside.end = if (keep.greater) end[1] >= bound - tol else end[1] <= bound + tol
    
    if (inside.end) {
      if (!inside.start) {
        output = rbind(output, lon.bound.intersection(start, end, bound))
      }
      output = rbind(output, end)
    } else if (inside.start) {
      output = rbind(output, lon.bound.intersection(start, end, bound))
    }
    
    start = end
  }
  
  clean.polygon(output, closed = F, tol = tol)
}


lonlat.to.cart = function(lon, lat) {
  lon = lon * pi / 180
  lat = lat * pi / 180
  
  cbind(cos(lat) * cos(lon),
        cos(lat) * sin(lon),
        sin(lat))
}


cart.to.lonlat = function(xyz) {
  xyz = xyz / sqrt(rowSums(xyz^2))
  
  lon = atan2(xyz[,2], xyz[,1]) * 180 / pi
  lat = asin(xyz[,3]) * 180 / pi
  
  data.frame(longitude = standardize.longitude(lon),
             latitude = lat)
}


cartesian.intersection = function(a, b, normal) {
  h.a = sum(a * normal)
  h.b = sum(b * normal)
  t = h.a / (h.a - h.b)
  
  p = (1 - t) * a + t * b
  p / sqrt(sum(p^2))
}


lon.bound.intersection = function(a, b, bound) {
  if (a[1] == b[1]) {
    return(c(bound, mean(c(a[2], b[2]))))
  }
  
  t = (bound - a[1]) / (b[1] - a[1])
  
  c(bound,
    a[2] + t * (b[2] - a[2]))
}


sample.horizon.arc = function(a, b, n = 64) {
  if (sum((a + b)^2) < 1e-12) {
    return(rbind(a, b))
  }
  
  t = seq(0, 1, length.out = max(2, n))
  arc = t(sapply(t,
                 function(x) {
                   p = (1 - x) * a + x * b
                   p / sqrt(sum(p^2))
                 }))
  
  arc
}


clean.polygon = function(poly, closed = T, tol = 1e-9) {
  if (is.null(poly) || length(poly) == 0 || nrow(poly) == 0) {
    return(NULL)
  }
  
  poly = as.matrix(poly)
  
  keep = c(T, rowSums((poly[-1,,drop = F] - poly[-nrow(poly),,drop = F])^2) > tol)
  poly = poly[keep,,drop = F]
  
  if (nrow(poly) == 0) {
    return(NULL)
  }
  
  if (closed) {
    if (sum((poly[1,] - poly[nrow(poly),])^2) > tol) {
      poly = rbind(poly, poly[1,])
    }
  } else if (nrow(poly) > 1) {
    while (nrow(poly) > 1 && sum((poly[1,] - poly[nrow(poly),])^2) <= tol) {
      poly = poly[-nrow(poly),,drop = F]
    }
  }
  
  poly
}


clean.cartesian.polygon = function(poly, tol = 1e-9) {
  poly = clean.polygon(poly, closed = F, tol = tol)
  
  if (is.null(poly)) {
    return(NULL)
  }
  
  poly / sqrt(rowSums(poly^2))
}
