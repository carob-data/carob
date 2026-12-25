# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# agrochemicals_used: logical, was a pesticide or fertilizer applied? The survey does not distinguish these
# community_member: logical, is the head of the household a registered member of the community (comunero)?
# harvest_use: main planned use of the harvest (consumption;sale)
# harvest_use_other: other planned uses of the harvest, e.g. seed, chuno and moraya (freeze-dried potato), or exchange
# has_offfarm_income: logical, does the household have income from outside the farm?
# labour_source: source of farm labour: family, hired, and/or exchange (ayni or minka)
# slope_class: flat, gentle slope, or steep slope

## NEW VALUES
# animal: llama, alpaca
# crop: mashua (Andean tuber crops)
# planting_method: chiwi (local name of an Andean tillage and planting method)

carob_script <- function(path) {

"
Dataset for: Participatory mapping for long-term monitoring and red listing of cultivated potato populations in Pasco, Peru

Biodiversity sustains a wide variety of genetic traits that are very valuable for the potato's adaption to changing environments and successful cultivation in the future. It is assumed that several factors are threatening biodiversity in the Andes. Without robust baselines and indicators used for reliable time lines, it is impossible to assess diversity loss or increase. Long-term studies in situ are necessary to distinguish short term fluctuation from general tendencies caused by environmental and socio-cultural shifts and to understand ongoing evolutionary principles within the potato genepool. Powerful tools are needed that facilitate the management, evolution and exchange of mainly oral transmitted traditional knowledge. Participatory mapping is such a tool where cognitive spatial knowledge is transformed into maps at grassroots level by trained community members. Local knowledge can be documented in context with social, political, biotic and abiotic factors and if accompanied with comprehensive capacity building and the application of robust indicators will strengthen the cross-generation knowledge exchange and sensitization towards land use shifts, resource dynamics affected by climate and societal related factors and pressure.
Most local farmers practice traditional small scale agriculture with focus on potato production, partly organized in sectoral fellow systems. Because of the high biological diversity, coexistence of wild potato species and the extensive local knowledge owned by the potato farmers, communities of this study site contribute to generate knowledge on dynamics of potato diversity in situ and complement the diversity hotspot network ‘Chirapaq Ñan’ for long-term in situ monitoring of cultivated potato. This dataset contributes to i) elaborate robust baseline to assess spatial and temporal dynamics and distribution ranges of potato diversity within and among fields, families and altitudinal belts, ii) elaborate on the application of utilized diversity indexes for red listing of potato landraces and cultivar types. The dataset contains parcel and community maps, geographic distribution of cultivated potato populations, red listing of potato landraces and cultivar types and supplementary files (surveys, protocols) used for this study.
"

	issues <- "
		The district is not given. Verify if the communities are in Paucartambo or Huachon.
		Five fields have a crop duration of more than a year (373 to 589 days; the longest is CH-23-01); kept.
	"

	notes <- "
		One record per potato field of the 2012-2013 season, with the survey data of the household.
		MISSING: yield. The survey has no harvest quantity.
		Coordinates were measured in the field (UTM 18S) and are transformed to longitude/latitude.
		4 fields without coordinates get the median of the fields in the same community.
		elevation is the midpoint of the reported 100 m elevation class.
		The district (adm3) is from GADM 4.1; it is not in the data.
		age, sex and education are of the head of the household.
		years_fallow is a minimum if all years with data were fallow (back to 2004).
		crop_rotation goes from the oldest known year to the current potato crop. 'none' is fallow.
		Livestock numbers are in the long table (hhid, animal, heads).
		Obvious typing errors in dates are corrected, and impossible dates removed; see the code.
		NOT PROCESSED
		Household_Dataset: number of plots of each planting type and neighborhood of the house.
		FrecuencyOfVarietiesByArea: total area by variety and community, not linked to fields or households.
		CommunityBoundaries shapefiles.
		The field, variety and distribution files of this dataset are restricted.
	"

	uri <- "doi:10.21223/P3/VRAXFD"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=4,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "RotationRatio_Pasco.xlsx"]
	f2 <- ff[basename(ff) == "Household_Dataset_Pasco.xlsx"]

	# potato fields, with the land use in previous years
	r1 <- carobiner::read.excel(f1, sheet="data", na=c("", "NA", "No data", "No Data", "no data"))
	# households
	r2 <- carobiner::read.excel(f2, skip=2, na=c("", "NA", "No data", "No Data", "no data"))

	d1 <- data.frame(
		plot_id = r1$"Code...8",
		# the last part of the field code is the number of the field
		hhid = sub("-[0-9]+$", "", r1$"Code...8"),
		adm1 = "Pasco",
		adm2 = "Pasco",
		adm3 = "Paucartambo",
		location = r1$Community,
		site = r1$"Zone Name",
		x = r1$longitud,
		y = r1$latitud,
		elevation = as.numeric(sub("-.*", "", r1$R_Alt_100m)) + 50,
		field_size = r1$Area / 10000,
		variety_type = tolower(r1$CategoriaFinal),
		season = c("Big planting"="major", "Small plantings"="minor")[r1$"type of planting"],
		planting_method = c("Chiwi"="chiwi")[r1$"Planting method"],
		land_tenure = gsub(" and ", ";", tolower(r1$Property)),
		agrochemicals_used = r1$"Apply pesticide or fertilizer" == "Yes",
		slope_class = c("Flat"="flat", "Slightly inclined"="gentle slope", "Strongly inclined"="steep slope")[r1$Slope],
		seed_source = c("Own seed"="own", "Purchased seed"="purchased", "Exchanged seed"="exchanged",
			"Own seed and seed purchased"="own;purchased")[r1$"Seed source"],
		harvest_use = gsub(" and ", ";", tolower(trimws(r1$"Main destination planned production", whitespace="[\\h\\v]"))),
		harvest_use_other = tolower(trimws(r1$"further use", whitespace="[\\h\\v]"))
	)

	# "Mixto" are fields with more than one variety group
	d1$variety_type[d1$variety_type == "mixto"] <- "mixture"
	# not classified; use the groups that the farmer reported for the current crop
	i <- is.na(d1$variety_type)
	d1$variety_type[i] <- gsub("-", " ", r1$"2013"[i])
	d1$variety_type[grepl(" and ", d1$variety_type)] <- "mixture"
	# e.g. "Seed, chuño and moraya" to "seed;chuno;moraya"
	d1$harvest_use_other <- gsub(" and |, *", ";", gsub("ñ", "n", d1$harvest_use_other))
	# chancho is Spanish for pig
	d1$harvest_use_other <- gsub("chancho", "pig", d1$harvest_use_other)

	d1$planting_date <- carobiner::parse_dates(r1$"Planting date")
	# planted in July 2013, after the harvest; all other fields were planted in 2012
	d1$planting_date[d1$plot_id == "BE-54-04"] <- "2012-07-02"

	# dates are Excel serial numbers, except for a few that are written as text
	hdate <- carobiner::replace_values(r1$"Harvest date", c(
		"15 de January 2013" = "2013-01-15",
		"30 de January 2013" = "2013-01-30",
		"30 February 2013" = "2013-02"
	))
	d1$harvest_date <- carobiner::parse_dates(hdate, partial=TRUE)

	# land use in the years before the current potato crop, from the most recent to the oldest
	crops <- c(
		"fallow" = "none",
		"improved" = "potato",
		"native-floury" = "potato",
		"native-floury and improved" = "potato",
		"peas" = "pea",
		"Mashua" = "mashua"
	)
	hist <- sapply(r1[as.character(2012:2004)], function(x) crops[x])
	d1$previous_crop <- gsub("_", ";", hist[, 1])
	# consecutive years of fallow directly before the current crop
	d1$years_fallow <- apply(hist, 1, function(x) sum(cumprod(x %in% "none")))
	d1$years_fallow[is.na(d1$previous_crop)] <- NA
	# oldest to current. Start after the most recent year that is unknown
	d1$crop_rotation <- apply(hist, 1, function(x) {
		n <- match(NA, x, nomatch=length(x) + 1) - 1
		paste(c(rev(x[seq_len(n)]), "potato"), collapse=";")
	})
	d1$crop_rotation[is.na(d1$previous_crop)] <- NA

	xy <- terra::vect(d1[!is.na(d1$x), ], geom=c("x", "y"), crs="EPSG:32718")
	xy <- terra::crds(terra::project(xy, "EPSG:4326"))
	i <- !is.na(d1$x)
	d1$longitude[i] <- round(xy[, 1], 6)
	d1$latitude[i] <- round(xy[, 2], 6)
	d1$x <- d1$y <- NULL
	d1$geo_from_source <- i
	d1$geo_source[i] <- "GPS"
	d1$geo_uncertainty[i] <- 10
	# fields without coordinates: use the median of the fields in the same community
	geo <- data.frame(
		location = c("Bellavista", "Chupaca"),
		lon = c(-75.8702, -75.8586),
		lat = c(-10.8197, -10.7259),
		unc = c(2500, 5000)
	)
	d1 <- merge(d1, geo, by="location")
	i <- is.na(d1$longitude)
	d1$longitude[i] <- d1$lon[i]
	d1$latitude[i] <- d1$lat[i]
	d1$geo_uncertainty[i] <- d1$unc[i]
	d1$lon <- d1$lat <- d1$unc <- NULL
	d1$geo_source[is.na(d1$geo_source)] <- "median of the fields in the same community"

	# "Emp_Com" is "comunero empadronado": registered member of the community
	d2 <- data.frame(
		hhid = r2$Code,
		age = as.numeric(r2$AgeHousHead),
		sex = tolower(r2$GenHousHead),
		education = c("No Formal Education"="none", "Incomplete primary"="primary incomplete", "Complete primary"="primary",
			"Incomplete secondary"="secondary incomplete", "Completed secondary"="secondary", "higher education"="higher")[r2$EducHousHead],
		hh_size = as.numeric(r2$"# Adult_Hous") + as.numeric(r2$"# Chil_Hous"),
		hh_child_18 = as.numeric(r2$"# Chil_Hous"),
		n_fields = as.integer(r2$"Total Plots"),
		community_member = c("No"=FALSE, "Si"=TRUE)[r2$Emp_Com],
		labour_source = r2$"Farm labor",
		has_offfarm_income = r2$"off-farm income" == "Yes"
	)
	d2$hired_labour <- grepl("Contratada", d2$labour_source)
	d2$hired_labour[is.na(d2$labour_source)] <- NA
	d2$labour_source <- gsub("Familia", "family", gsub("Contratada", "hired", gsub("Ayni [oó] minka", "exchange", d2$labour_source)))
	d2$labour_source <- gsub(" y |, ", ";", d2$labour_source)

	d <- merge(d1, d2, by="hhid", all.x=TRUE)
	d$country <- "Peru"
	d$crop <- "potato"
	# one survey of all potato fields in the communities
	d$trial_id <- "1"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	animals <- c(Horses="horse", Cows="cattle", Bulls="cattle", Sheep="sheep", Llamas="llama", Alpacas="alpaca",
		Pigs="pig", Cuyes="guinea pig", Rabbits="rabbit", Chicken="chicken", Donkeys="donkey")
	dlong <- lapply(names(animals), function(i) data.frame(hhid=r2$Code, animal=animals[[i]], heads=as.numeric(r2[[i]])))
	dlong <- do.call(rbind, dlong)
	# "Other" animals are written as text
	other <- data.frame(
		Other = c("1 pato"),
		animal = c("duck"),
		heads = c(1)
	)
	other <- merge(data.frame(hhid = r2$Code, Other = r2$Other), other, by="Other")
	dlong <- rbind(dlong, other[c("hhid", "animal", "heads")])
	# cows and bulls are combined
	dlong <- aggregate(heads ~ hhid + animal, data=dlong, FUN=sum)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
