inc.fixanames <- function(oareas.df, rareas.df, rmap.sf, rareaname, max.dist = 0.10, use = "both", gengine = "osm", gkey = NA){

  use <- match.arg(use, c("both", "fuzzy", "geocode"))
  gengine <- match.arg(gengine, c("osm", "google"))

  # Drop leading and trailing white space from each column:
  oareas.df <- as.data.frame(oareas.df)
  rareas.df <- as.data.frame(rareas.df)
  oareas.df[] <- lapply(oareas.df, trimws)
  rareas.df[] <- lapply(rareas.df, trimws)

  # Number of location variables:
  nlocv <- ncol(oareas.df)

  # Area name strings for observed and reference data:
  ostr <- apply(oareas.df, 1, paste, collapse = " ")
  rstr <- apply(rareas.df[, 1:nlocv, drop = FALSE], 1, paste, collapse = " ")

  # Rows that exactly match a reference area need no correction:
  exact <- match(ostr, rstr)
  correct <- !is.na(exact)

  fmatch.fun <- function(id){
    # Returns the fuzzy matched reference name for each row in id (NA if no match):
    sapply(ostr[id], function(pattern_str){
      matches <- agrep(pattern = pattern_str, x = rstr, max.distance = max.dist,
                       ignore.case = TRUE, fixed = FALSE)
      if(length(matches) > 0) rareas.df[matches[1], 1] else NA_character_
    }, USE.NAMES = FALSE)
  }

  geocode.fun <- function(areas.df){
    # Returns the geocoded area name for each row of areas.df (NA if not found):
    n <- nrow(areas.df)
    result <- rep(NA_character_, n)
    if(n == 0) return(result)

    str <- apply(areas.df, 1, paste, collapse = ", ")
    lon <- lat <- rep(NA_real_, n)

    for(i in seq_len(n)){
      if(gengine == "google"){
        df <- googleway::google_geocode(address = str[i], key = gkey, simplify = TRUE)
        if(df$status == "OK"){
          lat[i] <- df$results$geometry$location[1, 1]
          lon[i] <- df$results$geometry$location[1, 2]
        }
      } else {
        df <- data.frame(nominatimlite::geo_lite(address = str[i], lat = "lat", long = "lon"))
        if(nrow(df) > 0){
          lat[i] <- df$lat[1]
          lon[i] <- df$lon[1]
        }
      }
      message("Geocoding (", gengine, ") area name ", i, " of ", n)
    }

    found <- !is.na(lon) & !is.na(lat)
    if(!any(found)) return(result)

    pts.sf <- sf::st_as_sf(data.frame(rowid = which(found), lon = lon[found], lat = lat[found]),
                           coords = c("lon", "lat"), crs = 4326)

    # Make sure the geometry of rmap.sf is OK:
    sf::sf_use_s2(FALSE)
    rmap.sf <- sf::st_make_valid(rmap.sf)
    sf::sf_use_s2(TRUE)
    sf::st_crs(rmap.sf) <- 4326

    # Look up the rmap.sf area that each point falls within:
    join.df <- sf::st_drop_geometry(sf::st_join(pts.sf, rmap.sf, join = sf::st_within))

    # Column 1 is rowid, column 2 is the first attribute of rmap.sf:
    result[join.df$rowid[!duplicated(join.df$rowid)]] <-
      as.character(join.df[!duplicated(join.df$rowid), 2])
    return(result)
  }

  rval.df <- oareas.df
  method <- ifelse(correct, "correct", NA_character_)
  aname <- names(oareas.df)[1]

  # Fuzzy matching:
  if(use %in% c("fuzzy", "both")){
    message("Using fuzzy matching to check ", nrow(oareas.df), " area names ...")
    fname <- ifelse(correct, rareas.df[exact, 1], NA_character_)
    fname[!correct] <- fmatch.fun(which(!correct))
    method[!correct & !is.na(fname)] <- "fuzzy"
    rval.df[[paste0(aname, ".f")]] <- fname
  }

  # Geocoding:
  if(use %in% c("geocode", "both")){
    todo <- which(is.na(method))
    message("Geocoding ", length(todo), " area names ...")
    gname <- rep(NA_character_, nrow(oareas.df))
    if(use == "geocode") gname[correct] <- rareas.df[exact[correct], 1]
    gname[todo] <- geocode.fun(oareas.df[todo, , drop = FALSE])
    method[todo[!is.na(gname[todo])]] <- "osm-google"
    rval.df[[paste0(aname, ".g")]] <- gname
  }

  # Correction method (NA means no correction could be found):
  rval.df$method <- method

  return(rval.df)
}
