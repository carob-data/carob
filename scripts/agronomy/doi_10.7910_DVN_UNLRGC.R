# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# season: summer (Sudan irrigated Nile summer/Seifi season)
# season: winter (Sudan irrigated Nile winter/Shitwi season)
# season: autumn (Sudan Nile flood/Demira fall season)

carob_script <- function(path) {

"Kihara, J., Huising, J., Nziguheba, G. et al. Maize response to macronutrients and potential for profitability in sub-Saharan Africa. Nutr Cycl Agroecosyst 105, 171–181 (2016).

Abstract: The objective of this study was to determine the attainable maize grain response to and potential of profitability of N, P and K application in SSA using boundary line approaches. Data from experiments conducted in SSA under AfSIS project (2009–2012) and from FAO trials database (1969–1996) in 15 countries and constituting over 375 different experimental locations and 6600 data points are used. 

There are two datasets, AFSIS and FAO. 

AFSIS has more detail than the public AFSIS data so we used these. 
AFSIS has data for five countries, each with one or two sites. Sites have subsites, referred to as 'cluster' . "


issues <- "
	26 FAO trials with whole-degree source coordinates could not be verified (geo_uncertainty = 111000 m).
"

notes <- "
	duplicate_of: the 1419 AfSIS records are also in doi:10.7910/DVN/C6DIIC. Here they are the means of the replicates.
	duplicate_of: the 134 records of Kasungu are also in doi:10.25502/20180814/0923/HJ; some of them are not in C6DIIC.
	Re-geocoded misplaced Botswana sites (Pelotshetla was in South Africa; Ditlharapa) and 7 Tanzania whole-degree sites; Bokkos and Buba were confirmed correct.
	Standardized FAO season codes (1ST RAIN/A -> first, 2ND RAIN/B -> second, L/LONG/LRS -> long rains, RAIN/RAINY -> wet).
	Missing: yield_moisture and K_fertilizer (for unreported trials) are left omitted or NA.
"

	uri <- "doi:10.7910/DVN/UNLRGC"
	group <- "agronomy"

	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		publication="doi:10.1007/s10705-015-9717-2",
		carob_contributor="Camila Bonilla",
		carob_effort = NA,
		carob_date="2021-05-31",
		data_type="compilation",
		project=NA,
		data_organization="CIAT",
		response_vars = "yield",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer",
		related_to = "overlaps:doi_10.7910_DVN_C6DIIC;overlaps:doi_10.25502_20180814_0923_HJ"
	)

	## AfSIS data. A replicate of 1.5 is the mean of two plots
	f <- ff[basename(ff) == "Kihara et al.2015_AFSIS_Data.xlsx"]
	r <- carobiner::read.excel(f, col_types="text")
	r[r == "NA"] <- NA
	site <- trimws(r$Site)
	countries <- c(Finkolo="Mali", Kasungu="Malawi", Kiberashi="Tanzania", Mbinga="Tanzania", `Nkhata Bay`="Malawi",
		Pampaida="Nigeria", Sidindi="Kenya", Thuchila="Malawi")
	afsis <- data.frame(
		country = unname(countries[site]),
		location = site,
		season = ifelse(r$Season == "1", "first", "second"),
		trial_id = trimws(r$FieldID),
		treatment = r$TrtDesc,
		crop = tolower(r$TCrop),
		yield = as.numeric(r$TGrainYld_Uncorr) * 1000,
		N_fertilizer = ifelse(grepl("N", r$TrtDesc), 100, 0),
		P_fertilizer = ifelse(grepl("P", r$TrtDesc), 30, 0),
		K_fertilizer = ifelse(grepl("K", r$TrtDesc), 60, 0),
		latitude = as.numeric(r$FLat),
		longitude = as.numeric(r$FLong),
		planting_date = sub("^10.R$", "2010", substr(trimws(r$FieldID), 5, 8)),
		on_farm = TRUE,
		is_survey = FALSE,
		irrigated = FALSE,
		yield_part = "grain",
		geo_from_source = TRUE,
		geo_uncertainty = NA,
		yield_isfresh = NA,
		# found by field, treatment and yield
		duplicate_of = "doi_10.7910_DVN_C6DIIC"
	)
	# the coordinates of Finkolo have no decimal point, and some are missing; use the centroid of the site, as in C6DIIC
	bad <- is.na(afsis$latitude) | (afsis$latitude == 0) | (afsis$location == "Finkolo")
	geo <- data.frame(
		location = c("Finkolo", "Nkhata Bay", "Sidindi", "Thuchila", "Kasungu"),
		lat = c(11.229, -11.608, 0.154, -15.888, -12.813),
		lon = c(-5.511, 34.230, 34.389, 35.355, 33.347)
	)
	i <- match(afsis$location[bad], geo$location)
	afsis$latitude[bad] <- geo$lat[i]
	afsis$longitude[bad] <- geo$lon[i]
	afsis$geo_from_source[bad] <- FALSE

###############################
	## FAO data 

	f <- ff[basename(ff) == "Kihara et al.2015_All_Sites.xlsx"]
	crds <- as.data.frame(readxl::read_excel(f))
	crds <- crds[crds$Dataset=="FAO", c("TrialID", "Lat", "Long", "SoilType")]
	
	f <- ff[basename(ff) == "Kihara et al.2015_FAO_Data.xlsx"]
	z <- as.data.frame(readxl::read_excel(f))
	z <- merge(z, crds, by="TrialID")
	
	names(z) <- tolower(names(z))
	z$soiltype <- carobiner::fix_name(z$soiltype, "title")
	z$zone <- carobiner::fix_name(z$zone, "title")
	z$year[z$year=="87B"] <- "1987"
	z$year[z$year=="88A"] <- "1988"

	z$planting_date <- substr(z$year, 1, 4)

	z$harvest_date <- paste0("19", substr(z$year, 6, 8))
	z$harvest_date[z$harvest_date==19] <- NA
	
# 'trialid', 'country', 'zone', 'site', 'year', 'season', 'trial', 'nid', 'ycontrol_abs', 'yield', 'pcontrol', 'n control', 'n', 'p2o5', 'p', 'nae', 'pae', 'k2o', 'design', 'fym', 'classes', 'lat', 'long', 'soiltype', 'planting_date', 'harvest_date'

	z$k <- z$k2o * 0.8301

	d <- data.frame(
		country = z$country,
		adm1 = z$zone,
		location = z$site,
		year = z$year,
		season = z$season,
		trial_id = z$nid,
		yield = z$yield,
		N_fertilizer = z$n,
		P_fertilizer = z$p,
		K_fertilizer = z$k,
		OM_used = z$fym,
		latitude = z$lat,
		longitude = z$long,
		soil_type = z$soiltype,
		planting_date = z$planting_date,
		harvest_date = z$harvest_date
	)
	d <- d[!is.na(d$yield), ]

	ctr <- unique(data.frame(
		country = z$country,
		adm1 = z$zone,
		location = z$site,
		year = z$year,
		season = z$season,
		trial_id = z$nid,
		yield = z$ycontrol_abs,
		N_fertilizer = 0,
		P_fertilizer = 0,
		K_fertilizer = 0,
		OM_used = z$fym,
		latitude = z$lat,
		longitude = z$long,
		soil_type = z$soiltype,
		planting_date = z$planting_date,
		harvest_date = z$harvest_date
	))

	pctr <- unique(data.frame(
		country = z$country,
		adm1 = z$zone,
		location = z$site,
		year = z$year,
		season = z$season,
		trial_id = z$nid,
		yield = z$pcontrol,
		N_fertilizer = z$n,
		P_fertilizer = 0,
		K_fertilizer = z$k,
		OM_used = z$fym,
		latitude = z$lat,
		longitude = z$long,
		soil_type = z$soiltype,
		planting_date = z$planting_date,
		harvest_date = z$harvest_date
	))

	nctr <- unique(data.frame(
		country = z$country,
		adm1 = z$zone,
		location = z$site,
		year = z$year,
		season = z$season,
		trial_id = z$nid,
		yield = z[["n control"]],
		N_fertilizer = 0,
		P_fertilizer = z$p,
		K_fertilizer = z$k,
		OM_used = z$fym,
		latitude = z$lat,
		longitude = z$long,
		soil_type = z$soiltype,
		planting_date = z$planting_date,
		harvest_date = z$harvest_date
	))
	nctr <- nctr[!is.na(nctr$yield), ]

	zctr <- unique(rbind(ctr, nctr, pctr))

	zz <- unique(rbind(d, zctr))
	zz <- zz[order(zz$trial_id, zz$N_fertilizer, zz$P_fertilizer, zz$K_fertilizer), ]
	zz$year <- NULL
	zz$yield_part <- "grain"

#	dataset_id <- paste0(cleanuri, "-fao")
#	meta$dataset_id <- dataset_id

	zz$on_farm <- NA
	zz$is_survey <- FALSE
	zz$crop <- "maize"
	zz$country[zz$country == "Guinea Biassu"] <- "Guinea-Bissau"
	zz$country[zz$country == "DR Congo"] <- "Democratic Republic of the Congo"

	zz$geo_from_source <- TRUE
	zz$longitude <- as.numeric(gsub(",", ".", zz$longitude))

	i <- zz$country=="Guinea-Bissau" & zz$longitude > 0
	zz$longitude[i] <- -zz$longitude[i]

	i <- zz$country=="Guinea-Bissau" & zz$adm1=="Cacheu" & zz$location=="PASSANGUE" 
	zz$longitude[i] <- -16.1670
	zz$latitude[i] <- 12.2596 
	zz$geo_from_source[i] <- FALSE

	i <- zz$country=="Botswana" & zz$adm1=="Southern Region" & zz$location=="DITLHARAPA" 
	zz$longitude[i] <- 25.287
	zz$latitude[i] <- -25.750
	zz$geo_from_source[i] <- FALSE

	# Pelotshetla source coords (-25.67, 24.10) fell in South Africa; re-geocoded to Pelotshetlha, Southern District, Botswana
	i <- zz$country=="Botswana" & zz$adm1=="Southern Region" & zz$location=="PELOTSHETLA"
	zz$longitude[i] <- 25.3305
	zz$latitude[i] <- -25.2002
	zz$geo_from_source[i] <- FALSE

	# standardize FAO season codes
	zz$season <- carobiner::replace_values(
		zz$season,
		c("1ST RAIN", "2ND RAIN", "A", "B", "L", "LONG", "LRS", "RAIN", "RAINY", "SUMMER", "WINTER", "FALL"),
		c("first", "second", "first", "second", "long rains", "long rains", "long rains", "wet", "wet", "summer", "winter", "autumn")
	)
	
	zz$location <- carobiner::fix_name(zz$location, "title")
  
	# whole-degree coordinates in source are truncated or rounded; keep them but record the precision loss (1 degree ~ 111 km)
	zz$geo_uncertainty <- as.numeric(NA)
	i <- which(zz$geo_from_source & ((zz$latitude %% 1 == 0) | (zz$longitude %% 1 == 0)))
	zz$geo_uncertainty[i] <- 111000
	
	# re-geocoded FAO sites with whole-degree source coordinates
	# Songea:     https://www.geodatos.net/en/coordinates/tanzania/songea
	# Mtwara:     https://www.geodatos.net/en/coordinates/tanzania/mtwara
	# Sumbawanga: https://www.geodatos.net/en/coordinates/tanzania/sumbawanga
	# Namtumb:    https://www.geonames.org/7648510 (Namtumbo)
	# Milundikwa: https://bamwor.com/en/countries/tanzania/cities/milundikwa
	# Kate:       https://bamwor.com/en/countries/tanzania/cities/kate
	geo <- data.frame(
	  location = c("Songea", "Mtwara", "Sumbawanga", "Namtumb", "Milundikwa", "Kate"),
	  latitude = c(-10.68333, -10.26667, -7.96667, -10.46642, -7.70, -7.85),
	  longitude = c(35.65, 40.18333, 31.61667, 36.13008, 31.35, 31.1667)
	)
	i <- match(zz$location, geo$location)
	j <- which(!is.na(i) & zz$country == "Tanzania")
	zz$latitude[j] <- geo$latitude[i[j]]
	zz$longitude[j] <- geo$longitude[i[j]]
	zz$geo_from_source[j] <- FALSE
	zz$geo_uncertainty[j] <- NA
	
	# source coordinates confirmed correct for these two
	# https://bamwor.com/en/countries/nigeria/cities/bokkos ; https://www.geodatos.net/en/coordinates/guinea-bissau/buba
	i <- (zz$country == "Nigeria" & zz$location == "Bokkos") | (zz$country == "Guinea-Bissau" & zz$location == "Buba")
	zz$geo_uncertainty[i] <- NA
	
	zz$irrigated <- NA
	zz <- unique(zz)
	
	zz$yield_isfresh <- NA

	# some plots of Kasungu are not in C6DIIC
	afsis$duplicate_of[afsis$location == "Kasungu"] <- "doi_10.7910_DVN_C6DIIC;doi_10.25502_20180814_0923_HJ"

	d <- carobiner::bindr(zz, afsis)

	carobiner::write_files(meta, d, path=path, issues=issues, notes=notes)
}


