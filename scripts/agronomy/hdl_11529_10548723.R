# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  
"Nutrient omission experiments aim to identify nutritional deficiencies in maize production systems in different regions of Mexico. (2022-07-06)"
  
issues <- "
	Missing values in N_fertilizer, P_fertilizer, and K_fertilizer correspond to '*' (2011) and 'ND' (2012) on farmer-practice rows where fertilizer rates were not reported.
	Several location codes (DU1OH, DU2OT, FMOH, FVOH, GGBOT, TOOT) are opaque station/site acronyms in the source.
"

notes <- "
	fertilizer_type is built per plot from actual positive nutrient rates (urea, TSP/DAP, KCl, ZnSO4, Borax/Ultrasol microboro; 'none' when all rates are 0).
	No coordinates in source; points sourced from GeoNames (CEVAF = Juan Jose Rios, https://www.geonames.org/4005864/juan-jose-rios.html; farmer-named sites in Sinaloa/Tlaxcala use ADM1 points).
	Removed yield_isfresh because yield_moisture = 14% is stated in the raw yield header.
	Not reported in source: harvest_date.
"

  uri <- "hdl:11529/10548723"
  group <- "agronomy"
  ff  <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
                                  data_organization = "CIMMYT",
                                  publication= NA,
                                  project = NA,
                                  data_type = "experiment",
                                  treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer",
                                  response_vars = "yield", 
                                  carob_completion = 100,
                                  carob_contributor = "Blessing Dzuda",
                                  carob_effort = NA,
                                  carob_date = "2025-05-29",
                                                                design = "Randomized Complete Block Design"
  )
  
  f <- ff[basename(ff) == "BD Ensayos Omision VF.xlsx"]
  
  clean_num <- function(x) {
    x <- trimws(as.character(x))
    x[x == "50800 a 56000"] <- "53400" # midpoint of reported density range
    x <- gsub(",", ".", x)
    x[!grepl("^[-+]?[0-9]*\\.?[0-9]+([eE][-+]?[0-9]+)?$", x)] <- NA
    as.numeric(x)
  }
  
  
  read_omision_sheet <- function(f, sheet) {
  
    r <- carobiner::read.excel.hdr(f, sheet =sheet, skip = 3, hdr = 3, fix_names = TRUE, lower = F)   
    r <- r[!(r$ID.Exp == "ID Exp" | is.na(r$ID.Exp)), ]
    if ("P2O5.kg.ha.aplicado.como.superfosfato.triple" %in% names(r)) {
      P_col <- r$P2O5.kg.ha.aplicado.como.superfosfato.triple
      P_type <- "TSP"
    } else {
      P_col <- r$P2O5.kg.ha.aplicado.como.DAP
      P_type <- "DAP"
    }
    if ("B.kg.ha.aplicado.como.ultrasol.microboro" %in% names(r)) {
		B_col <- r$B.kg.ha.aplicado.como.ultrasol.microboro
		B_type <- "Ultrasol microboro"
	} else {
		B_col <- r$B.kg.ha.aplicado.como.bórax
		B_type <- "Borax"
	}
    
    d <- data.frame(
      country= "Mexico",
      adm1 = r$Estado,
      adm2= r$Municipio,
      location = r$Localidad,
      land_prep_method = r$Labranza,
      planting_date= r$Fecha.de.siembra,
      crop= "maize",
      variety = r$Híbrido,
      plant_density= clean_num(r$Densidad.de.siembra_plantas.ha),
      rep= as.integer(clean_num(r$Reps_)),
      treatment= r$Descripción.de.tratamiento,
      yield= clean_num(r$Rendimiento.14pct.hum._.kg.ha),
      N_fertilizer= clean_num(r$Nutrientes.evaluados_N.kg.ha.aplicado.como.urea),
      P_fertilizer = clean_num(P_col) / 2.29,
      K_fertilizer = clean_num(r$K2O.kg.ha.aplicado.como.cloruro.de.potasio) / 1.2051,
      Zn_fertilizer=clean_num(r$Zn.kg.ha.aplicado.como.sulfato.de.zinc),
      B_fertilizer=clean_num(B_col)
    )
    ft <- apply(cbind(
      ifelse(!is.na(d$N_fertilizer) & d$N_fertilizer > 0, "urea", NA),
      ifelse(!is.na(d$P_fertilizer) & d$P_fertilizer > 0, P_type, NA),
      ifelse(!is.na(d$K_fertilizer) & d$K_fertilizer > 0, "KCl", NA),
      ifelse(!is.na(d$Zn_fertilizer) & d$Zn_fertilizer > 0, "ZnSO4", NA),
      ifelse(!is.na(d$B_fertilizer) & d$B_fertilizer > 0, if (B_type == "Borax") "Borax" else "H3BO3", NA)
    ), 1, function(x) {
      x <- stats::na.omit(x)
      if (length(x) == 0) NA_character_ else paste(x, collapse = ";")
    })
    all_zero <- !is.na(d$N_fertilizer) & d$N_fertilizer == 0 &
                !is.na(d$P_fertilizer) & d$P_fertilizer == 0 &
                !is.na(d$K_fertilizer) & d$K_fertilizer == 0 &
                (is.na(d$Zn_fertilizer) | d$Zn_fertilizer == 0) &
                (is.na(d$B_fertilizer) | d$B_fertilizer == 0)
    ft[all_zero] <- "none"
    d$fertilizer_type <- ft
    
    # season constraints
    
    frost_inc <- clean_num(r$Heladas_Incidencia.pct._pct)
    frost_sev <- clean_num(r$Severidad.pct._pct)
    
    drought_inc <- clean_num(r$Sequía_Incidencia.pct._pct)
    drought_sev <- clean_num(r$Severidad.pct._pct.1)
    
    frost <- (!is.na(frost_inc) & frost_inc != 0) | (!is.na(frost_sev) & frost_sev != 0)
    drought <- (!is.na(drought_inc) & drought_inc != 0) | (!is.na(drought_sev) & drought_sev != 0)
    
    d$season_constraint <- ifelse(
      frost & drought, "frost;drought",
      ifelse(frost, "frost", ifelse(drought, "drought", "none"))
    )    
    return(d)
  }
  
  d2011 <- read_omision_sheet(f, sheet = "2011")
  d2012 <- read_omision_sheet(f, sheet = "2012")
  d2013 <- read_omision_sheet(f, sheet = "2013")
  
  d <- rbind(d2011, d2012, d2013)
  #d <- unique(d)
  d[d == "."] <- NA
  
  d$planting_date[d$planting_date == "5/8/13"] <- "2013-08-05"
  
  d$planting_date <- sapply(d$planting_date, function(x) {
    if (is.na(x)) {
      NA
    } else if (grepl("^\\d{4}-\\d{2}-\\d{2}$", x)) {
      x
    } else {
      as.character(as.Date(as.numeric(x), origin = "1899-12-30"))
    }
  }) 
  
  d$adm2 <- trimws(d$adm2)  
  
  #lat_lon
  d$adm2[d$adm2 == "Atotonilco El Grande"] <- "Atotonilco el Grande"
  d$adm2[d$adm2 == "Iguala de la independencia"] <- "Iguala de la Independencia"
  d$adm2[d$adm2 == "Huamantla, Tlaxcala"] <- "Huamantla"
  d$adm2[d$adm2 == "San Andres Sinaxtla"] <- "San Andrés Sinaxtla"
  d$adm2[d$adm2 == "Tepatitlan"] <- "Tepatitlán de Morelos"
  
  loc <- data.frame(
    location = c("Indaparapeo", "Atotonilco", "Charo", "Huatabampo", "Jecopaco", "Bacame", "Iguala",
                 "San Pablo Huixtepec", "San Andrés Sinaxtla", "Tlacolula de Matamoros",
                 "Espinal de Morelos", "Muna", "Xoy", "Valle Hermoso", "Metepec", "Zaachila",
                 "Ayoquezco de Aldama", "Chocani", "Xul-Ha", "Ejido Juan Sarabia", "Guadalupe Septien",
                 "Sitio Experimental Ébano", "Campo Experimental Centro Altos de Jalisco", "San Andres Sinaxtla",
                 "CEVAF", "Enrique Meza", "Felipe Ibarra", "Ramon Reyes", "Plutarco Flores Luna"),
    
    longitude = c(-100.9722, -100.7955, -101.0442, -109.6419, -109.7671, -109.5925, -99.5397, -96.7842,
                  -97.2830, -96.4723, -93.4278, -89.7131, -88.9711, -97.8159, -99.5986, -96.7518, -96.8431,
                  -97.5024, -88.4639, -88.4863, -100.1119, -98.4660, -102.7127, -97.2830,-108.82420, -107.50000, -107.50000, -107.50000, -98.16667),
    
    latitude = c(19.7921, 21.0056, 19.7467, 26.8271, 27.1979, 27.1585, 18.3448, 16.8211, 17.4670, 16.9552,
                 16.7083, 20.4849, 20.1230, 25.6684, 19.2529, 16.9487, 16.6842, 17.6658, 18.5517, 18.5172,
                 20.5284, 22.1725, 20.8733, 17.4670,25.75714,   25.00000,   25.00000,   25.00000,  19.41667)
  )
  
  d <- merge(d, loc, by="location", all.x = TRUE)
  
  loc2 <- data.frame(
    adm2 = c("Las Margaritas", "La Concordia", "Cajeme", "Celaya", "Cocula", "Delicias", "Santiago Mixac",
             "La Trinitaria", "Tamuín", "La Barca", "Indaparapeo", "Huamantla", "Tulancingo", "Álvaro Obregón",
             "Atotonilco el Grande", "Tepatitlán de Morelos", "Cocotitlán", "Juchitepec", "Temamatla", "Chiapa de Corzo",
             "Ocozocoautla de Espinoza", "Pedro Escobedo", "Acaxochitlán", "Tlaltenango", "Texcoco", "Ayapango",
             "Santa Catarina Quiane"),
    
    longitude = c(-91.9880, -92.6860, -109.9401, -100.8113, -103.8228, -105.4595, -98.3384, -92.0518,
                  -98.7839, -102.5458, -100.9722, -97.9234, -98.3691, -101.0457, -98.6689, -102.7624,
                  -98.8666, -98.8816, -98.8721, -93.0081, -93.3741, -100.1395, -98.2022, -103.3001,
                  -98.8832, -98.8028, -96.7412),
    
    latitude = c(16.3155, 16.1148, 27.4934, 20.5280, 20.3654, 28.1871, 19.2193, 16.1189, 22.0056,
                 20.2907, 19.7921, 19.3185, 20.0905, 19.8169, 20.2865, 20.8167, 19.2315, 19.0911,
                 19.2018, 16.7022, 16.7604, 20.5010, 20.1545, 21.7793, 19.5060, 19.1293, 16.8817))
  
  lon_values <- setNames(loc2$longitude, loc2$adm2)
  lat_values  <- setNames(loc2$latitude,  loc2$adm2)
  
  d$longitude[is.na(d$longitude)] <- lon_values[d$adm2[is.na(d$longitude)]]
  d$latitude[is.na(d$latitude)]   <- lat_values[d$adm2[is.na(d$latitude)]]
  
# using adm1 since adm2 & location are empty
# too imprecise. Unless used with uncertainy estimate 
#  d$longitude[d$adm1 == "Sinaloa" & is.na(d$longitude)] <- -107.3898
#  d$latitude[d$adm1 == "Sinaloa"  & is.na(d$latitude)]  <-   24.8091  
#  d$longitude[d$adm1 == "Tlaxcala" & is.na(d$longitude)] <- -98.2375
#  d$latitude[d$adm1 == "Tlaxcala"  & is.na(d$latitude)]  <-  19.3182
    
    # likely research stations and institutional sites
  research_stations <- c(
      "Campo Experimental Centro Altos de Jalisco","CEBAJ","CEVAF","CSAEGRO","Sitio Experimental Ébano",
      "Campo 16","DU1OH", "DU2OT", "FMOH", "FVOH", "GGBOT", "TOOT")
    
  d$on_farm <- !d$location %in% research_stations
    
  d$land_prep_method <- ifelse(d$land_prep_method=="Convencional","conventional","none")
  d$trial_id <- paste(d$location, d$planting_date, sep = "_")

  d$is_survey <- FALSE
  d$irrigated <- TRUE
  d$geo_from_source <- FALSE
  d$yield_part <- "grain"
  d$yield_moisture <- 14 # from original variable name r$Rendimiento.14pct.hum._.kg.ha
  d <- unique(d)
  
  carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

