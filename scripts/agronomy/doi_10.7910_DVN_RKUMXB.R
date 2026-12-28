# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"This is a comprehensive dataset specifically on crop response to fertilizers and is obtained from published journal articles, thesis and proceedings spanning at least 5 decades. It represents all the agriculturally productive regions of Ethiopia. The data contains information on region, crop type and soil type under which experiments were conducted, as well as application rates of nutrients (N, P, K, and other nutrients) as well as yields of the control and fertilized treatment on which crop response ratios are derived.

Towards understanding fertilizer responses in Ethiopia. These is a data extracted from 98 other sources It has an odd database design with control treatments in separate columns; as in FAOs FERTIBASE. This is practical to compute fertilizer use efficiency, but it is not good for data storage/distribution.

The control is where fertilizer application of a particular element of interest is zero. The absolute control is where there is no fertilizer application. Some of the sources included 

Amare Aleminew and Adane Legas. 2015. Grain quality and yield response of malt barley varieties to nitrogen fertilizer on brown soils of Amhara region Ethiopia. World Journal of Agricultural Sciences, 11 (3): 135–143.

Minale Liben, Alemayehu Assefa and Tilahun Tadesse. 2011. Grain yield and malting quality of barley inrelation to nitrogen application at mid- andhigh altitude in Northwest Ethiopia. Journal of Science and Development 1 (1) 

K. Habtegebrial & B. R. Singh (2009) Response of Wheat Cultivars to Nitrogen and Sulfur for Crop Yield, Nitrogen Use Efficiency, and Protein Quality in the Semiarid Region, Journal of Plant Nutrition, 32:10, 1768-1787, DOI: 10.1080/01904160903152616
"

issues <- "
	Control yields appear unreliable in some compiled studies (occasionally high or constant across treatments).
	Basal N, P, K, and S fertilizer rates are unreported in a subset of compiled studies (kept as NA).
	West Wellega longitude (37E, zone-level, geo_uncertainty = 111000 m) appears east of the zone.
	Seasons are recorded as labels rather than calendar months.
	Yohannes et al.2013 is Desta et al.2015 in doi:10.7910/DVN/8AJQJJ.
"

notes <- "
	Compilation of 98 fertilizer-response studies across Ethiopia; extracted separate control and absolute-control rows from wide control yield columns.
	Fixed verified raw-data errors: Selamyihun et al. 1999 Excel drag in pH/clay (reset to 6.6 and 70.8%); swapped pH (<3.5) and SOC (>=5) in 5 sites; Getachew et al. 2016 N_organic 100x error (/100); Nesgea et al. 2012 soil_P 650 -> 65 mg/kg.
	Mapped tillage terms ('CT'/'Flat planting' -> 'conventional'; 'tie-ridge' -> 'tied ridges') and preserved OrgR_type in OM_type mapped to terminag values.
	Re-geocoded whole-degree coordinates for Haramaya (42, 9.5 -> Haramaya University) and Sinana (40, 7 -> Sinana woreda); kept Robe (40, 7.12) and zone-level Kellem/West Wellega (geo_uncertainty = 111000 m).
	Missing: yield_moisture.
	NOT PROCESSED
	01. Dictonary.xls: data dictionary only.
	duplicate_in: 295 records of five papers are in doi:10.7910/DVN/8AJQJJ, that has 134 records of these papers.
"

	uri <- "doi:10.7910/DVN/RKUMXB"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)
	

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
	   publication=NA,
	   related_to = "overlaps:doi_10.7910_DVN_8AJQJJ",
	   carob_contributor="Camila Bonilla",
	   carob_effort = NA,
	   carob_date="2021-06-01",
	   data_type="compilation",
	   data_organization="CIAT",
	   project=NA,
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer;Zn_fertilizer;S_fertilizer",
		response_vars = "yield"
 	)


	f <- ff[basename(ff) == "02. ET_data_June2017.csv"]
	r <- read.csv(f, encoding="latin1")

	d <- data.frame(
		reference = r$DATASOURCE,
		location = r$SITE,
		adm1 = r$ADMIN_REGION,
		trial_id = r$CODE,
		longitude = r$Y,
		latitude = r$X,
		crop = r$CROPTYPE,
		variety = r$VARIETY,
		variety_type = r$VARIETYTYPE,
		trial_type = r$TRIALTYPE,
		soil_type = r$SOILTYPE,
		soil_sand = r$Sand,
		soil_clay = r$Clay,
		soil_SOC = r$SOC,
		soil_pH = r$pH,
		soil_P = r$Avail_P,
		OM_used = r$Organicresource,
		inoculated = r$Inoculation,
		OM_type = r$OrgR_type,
		OM_amount = r$OrgR_Amount,
		N_organic = r$OrganicN,
		K_organic = r$OrganicK,
		P_organic = r$OrganicP,
		previous_crop = r$Prev_crop,
		year = r$YEAR,
		season = r$Season,
		treatment = r$Response,
		N_fertilizer = r$N,
		N_splits = r$N_splits,
		P_fertilizer = r$P,
		fertilizer_type_1 = r$P_Source,
		K_fertilizer = r$K,
		Other_Nutrient = r$Other_Nutrient,
		fertilizer_type_2 = r$NutrientSource,
		Nutrientamount = r$Nutrientamount,
		yield = r$Treatment_yld,
		Control_Yld = r$Control_Yld,
		Absolute_Ctrl_Yld = r$Absolute_Ctrl_Yld,
		uncertainty = r$Error,
		uncertainty_type = r$ErrorType,
		irrigated = r$WateringRegime,
		land_prep_method = r$Tillage,
		comments = r$COMMENTS
	)

	d <- data.frame(lapply(d, function(i) if (is.character(i)) trimws(i) else i))
	
# remove trailing empty rows
	d <- d[!is.na(d$yield), ]

## add some columns
	d$country <- "Ethiopia"
	
	
	d$on_farm <- FALSE	
	i <- d$trial_type == "Farmer managed"
	d$on_farm[i] <- TRUE
	
	d$is_survey <- FALSE

	# "Unknown" and "Yes" record that K was not given as a rate.
	d$K_fertilizer[!is.na(d$K_fertilizer) & !grepl("^-?\\d+(\\.\\d+)?$", d$K_fertilizer)] <- NA
	d$K_fertilizer <- as.numeric(d$K_fertilizer)

	d$Other_Nutrient[is.na(d$Other_Nutrient)] <- 0

	## Add Zn and S columns and extract from "Other_Nutrient"
	d$Zn_fertilizer <- 0
	d$S_fertilizer <- 0
	d$Zn_fertilizer[d$Other_Nutrient == "Zn"] <- d$Nutrientamount[d$Other_Nutrient == "Zn"]
	d$S_fertilizer[d$Other_Nutrient == "S"] <- d$Nutrientamount[d$Other_Nutrient == "S"]
	d$Other_Nutrient <- NULL
	d$Nutrientamount <- NULL

	## extract data from control treatments
	dd <- d
	for (e in intersect(unique(d$treatment), c("N", "P", "K", "Zn", "S"))) {
		dd[dd$treatment == e, paste0(e, "_fertilizer")] <- 0
	}
	dd$yield <- dd$Control_Yld
	dd$Absolute_Ctrl_Yld <- 0
	ud <- unique(dd)
	ud <- ud[!is.na(ud$yield), ]

	ddd <- d
	ddd$N_fertilizer <- ddd$P_fertilizer <- ddd$K_fertilizer <- ddd$S_fertilizer <- ddd$Zn_fertilizer <- 0
	ddd$yield <- ddd$Absolute_Ctrl_Yld
	ddd$Control_Yld <- 0
	udd <- unique(ddd)
	udd <- udd[!is.na(udd$yield), ]

	d <- rbind(d, ud, udd)

	d$Control_Yld <- NULL
	d$Absolute_Ctrl_Yld <- NULL

	## ton to kg per ha
	d$yield <- d$yield * 1000
	d$OM_amount <- d$OM_amount * 1000

	## irrigated to true/false
	d$irrigated <- tolower(d$irrigated)
	d$irrigated[d$irrigated == ""] <- NA
	d$irrigated <- d$irrigated == "irrigated"

	## year to start year / end year
	d$planting_date <- NA
	d$harvest_date <- NA
	i <- nchar(d$year) == 4
	d$planting_date[i] <- d$year[i]
	d$harvest_date[i] <- d$year[i]

	i <- nchar(d$year) == 9
	d$planting_date[i] <- substr(d$year[i], 1, 4)
	d$harvest_date[i] <- substr(d$year[i], 6, 9)

	i <- d$year == "2007-8"
	d$planting_date[i] <- 2007
	d$harvest_date[i] <- 2008

	i <- d$year == "2008-09"
	d$planting_date[i] <- 2008
	d$harvest_date[i] <- 2009
	
	d$year <- NULL

	## Georeferencing --- more to be done
	d <- d[order(d[,1]), ]
	d[d$location == "Laie-Gaient Woreda", "adm1"] <- "Laie-Gaient Woreda"
	d$longitude[d$location=="Nejo"] <- 35.5
	d$longitude[d$location=="Nedjo, West Wollega"] <- 35.5

#	d$sub_source_id <- as.integer(as.factor(d$reference))
	d$crop <- tolower(d$crop)
	d$crop[d$crop == "haricot bean"] <- "common bean"
	d$crop[d$crop == "field pea"] <- "pea"

	f1 <- carobiner::fix_name(d$fertilizer_type_1)
	f1 <- gsub(" \\+ ", "; ", f1)
	f1 <- gsub(" & ", "; ", f1)
	f1 <- gsub(" and ", "; ", f1)
	f1 <- gsub("Ethiopian rock phosphate \\(ERP)", "ERP", f1)
	f1 <- gsub("Gafsa rock Phosphate \\(GRP)", "GRP", f1)
	f1 <- gsub("GRP mixture \\(1:4)", "GRP", f1)
	f1 <- gsub("Basic slag", "basic slag", f1)
	f1 <- gsub("Bone meal", "bone meal", f1)
	f1 <- gsub("Bone meal", "bone meal", f1)
	f1 <- gsub("Organic P", "bone meal", f1) # assigning "Organic P" as "bone meal"
	
	f2 <- carobiner::fix_name(d$fertilizer_type_2)
	f2 <- gsub("Ammonium sulphate and Potassium sulphate", "DAS; SOP", f2)	
	f2 <- gsub("Ammonium sulphate", "DAS", f2)
	f2 <- gsub("Potassium Sulphate", "SOP", f2)

	i = !is.na(f2)
	f1[i] <- paste0(f1[i], "; ", f2[i])
	
	d$fertilizer_type <- f1
	d$fertilizer_type_2 <- NULL
	d$fertilizer_type_1 <- NULL

	om <- tolower(trimws(d$OM_type))
	om[om == ""] <- NA_character_
	om <- carobiner::replace_values(om,
		c("biochar", "co-composted biochar-compost", "compost", "compost+biochar",
		  "faba bean residues", "fym", "manure", "orga-p from animal leftovers", "residues"),
		c("biochar", "biochar; compost", "compost", "biochar; compost",
		  "crop residue", "farmyard manure", "farmyard manure", "bone meal", "crop residue")
	)
	i <- !is.na(d$fertilizer_type) & d$fertilizer_type == "bone meal"
	om[i] <- ifelse(is.na(om[i]), "bone meal", paste0(om[i], "; bone meal"))
	d$OM_type <- om
	d$fertilizer_type[i] <- "none"

	d$trial_type <- NULL

	p <- carobiner::fix_name(d$previous_crop, "lower")
	p <- gsub("/", "; ", p)
	p <- gsub("tef$", "teff", p)
	p <- gsub("tef;", "teff;", p)
	p <- gsub("soybean\\(scs-1)", "soybean", p)
	p <- gsub("oats-vetch mixture", "oats; vetch", p)
	p <- gsub("dolichos", "lablab", p)
	p <- gsub("barely", "barley", p)
	
	d$previous_crop <- p

	i <- grep("loam", d$comments)
	d$soil_type[i] <- d$comments[i]
	d$comments[i] <- ""

	i <- grep("Source", d$comments)
	src <- gsub("Source:", "", d$comments[i])
	src <- gsub("Review : ", "", src)
	src <- trimws(src)
	d$reference[i] <- paste0(d$reference[i], "; ", src)
	d$comments[i] <- ""

	i <- grep("\\(19", d$comments)
	d$reference[i] <- paste0(d$reference[i], "; ", d$comments[i])
	d$comments[i] <- ""
	
	i <- d$comments %in% c("Alemayehu et al 2006 ARARI Proc", "Mesfin: T.: G.B. Tesfahunegn: C.S. Wortmann: M. Mamo: and O. Nikus. 2010. Skip-row planting and tie-ridging for sorghum production in semi-arid areas of Ethiopia. Agron J. 102:745-750.", "Tilahun: et al.: ARARI Proc 2007", "Alemayehu Assefa et al.: ARARI Proc 2006")
	d$reference[i] <- d$comments[i]
	d$comments[i] <- ""
	
	i <- (d$comments == "Minale Liben et al.: ARARI Proc 2006") & (d$reference != "Tilahun Tadesse")
	d$reference[i] <- d$comments[i]
	i <- d$comments == "Minale Liben et al.: ARARI Proc 2006"
	d$comments[i] <- ""

	i <- d$comments == "Anon. 1998–2000. Progress Reports of BARC. Bako: Ethiopia." 
	d$reference[i] <- paste0(d$reference[i], "; ", d$comments[i])
	d$comments[i] <- ""
	
	i <- d$comments == "The control also received some N (about 18 kgs) through the DAP" & d$P_fertilizer > 0 & d$N_fertilizer == 0
	d$N_fertilizer[i] <- 18
	i <- d$comments == "The control also received some N (about 18 kgs) through the DAP"
	d$comments[i] <- ""
	
	d$plant_spacing <- ""
	i <- grep("Plant density", d$comments)
	d$plant_spacing[i] <- d$comments[i]
	d$comments[i] <- ""
	i <- grep("spacing", d$comments)
	d$plant_spacing[i] <- d$comments[i]
	d$comments[i] <- ""

	# unique(d$comments)
	d$comments <- NULL

	d$OM_used <- d$OM_used == "Yes"
	d$inoculated <- d$inoculated == "Yes"

	vv = c("adm1", "trial_id", "variety", "variety_type", "soil_type", "OM_type", "season", "land_prep_method", "uncertainty_type", "uncertainty")
	for (v in vv) d[[v]] <- carobiner::fix_name(d[[v]])

	d$uncertainty[d$uncertainty=="NS"] <- NA
	d$uncertainty <- as.numeric(d$uncertainty)
	
	ps <- d$plant_spacing
	d$plant_spacing <- NULL
	i <- ps == "Inter-row spacing (55cm)"
	d$row_spacing[i] <- 55
	i <- ps == "Inter-row spacing (65cm)"
	d$row_spacing[i] <- 65
	i <- ps == "Inter-row spacing (75cm)"
	d$row_spacing[i] <- 75

	i <- grep("Plant density \\(n perha)", ps)
	d$plant_density <- NA
	d$plant_density[i] <- as.numeric(gsub("Plant density \\(n perha)", "", ps[i]))
	
	d$N_splits <- as.integer(d$N_splits)


## georeferencing 

	# 1) find missing lon.lat that are available in other records
	d <- carobiner::geocode_duplicates(d, c("country", "location") )
	
	# 2) look up new coords
	uxy <- unique(d[,c("country", "adm1", "location", "longitude", "latitude")])
	xy <- uxy[is.na(uxy$longitude),]

	#g <- carobiner::geocode(xy$country, xy$location, adm1=xy$adm1)
	#g$put
	pts <- data.frame(country = "Ethiopia", 
			location = c("Bule", "Hosanna", "Menagesha", "Tatek", "Waka"), 
			lon = c(38.4102886, 37.8578477, 38.568749925286, 38.6382559, 37.1791421), 
			lat = c(6.3024217, 7.5578434, 9.05509080403642, 9.0338169, 7.0600736))

	# all adm1 were NA
	pts$adm1 <- NULL
	
	d <- merge(d, pts, by=c("country", "location"), all.x=TRUE)
	d$geo_from_source <- FALSE
	d$geo_from_source[!is.na(d$longitude)] <- TRUE
	d$longitude[is.na(d$longitude)] <- d$lon[is.na(d$longitude)]
	d$latitude[is.na(d$latitude)] <- d$lat[is.na(d$latitude)]
	d$lon <- d$lat <- NULL
		
	#3) manual georeferencing
	
	#eth <- geodata::gadm("ETH", level=3, path=tempdir())
	#"Anno-Kere" and "Gende-Sheno" are in Degem Woreda
	#centroids(eth[eth$NAME_3=="Degem", ]) |> crds()
	i <- which(d$location %in% c("Annokere", "Gendesheno"))
	d$longitude[i] <- 38.621
	d$latitude[i] <- 9.808
	d$geo_from_source[i] <- FALSE

	#centroids(eth[eth$NAME_3=="Hulet Ej Enese", ]) |> crds()
	i <- which(d$location == "Huleteju-Enebssie")
	d$longitude[i] <- 37.903
	d$latitude[i] <- 10.981
	d$geo_from_source[i] <- FALSE

	#centroids(eth[eth$NAME_3=="Godere", ]) |> crds()
	i <- which(d$location == "Godere")
	d$longitude[i] <- 35.258
	d$latitude[i] <- 7.2424
	d$geo_from_source[i] <- FALSE

	i <- d$location == "Metema"
	d$longitude[i] <- 36.160
	d$latitude[i] <- 12.965
	d$geo_from_source[i] <- FALSE

	#centroids(eth[eth$NAME_3=="Lay Gayint", ]) |> crds()
	i <- which(d$location == "Laie-Gaient Woreda")
	d$longitude[i] <- 38.4315
	d$latitude[i] <- 11.846
	d$geo_from_source[i] <- FALSE

	i <- which(d$location == "Estayesh, North Wollo")
	d$longitude[i] <- 39.154
	d$latitude[i] <- 11.835
	d$geo_from_source[i] <- FALSE

	#4) the last two
	#Garadella = Garadella State Farm
	#https://en.wikipedia.org/wiki/Gedeb_Asasa
	# Garadela, Arda Uta aka Aradayita and Temela are the three state farms in this woreda.
	i <- which(d$location == "Garadella")
	d$longitude[i] <- 39.2
	d$latitude[i] <- 7.19
	d$geo_from_source[i] <- FALSE

	i <- which(d$location == "Fereze Guraghe Zone")
	d$longitude[i] <- 38.08
	d$latitude[i] <- 8.19
	d$geo_from_source[i] <- FALSE

	d$location <- gsub("La’elay", "La'elay", d$location) 
  
	# whole-degree source coordinates; may be rounded (up to ~1 degree ~ 111 km)
	d$geo_uncertainty <- as.numeric(NA)
	i <- which(d$geo_from_source & (d$latitude %% 1 == 0 | d$longitude %% 1 == 0))
	d$geo_uncertainty[i] <- 111000
	
	# Haramaya 42.00, 9.50 -> Haramaya University: https://en.wikipedia.org/wiki/Haramaya_University
	i <- which(d$location == "Haramaya" & d$longitude == 42 & d$latitude == 9.5)
	d$longitude[i] <- 42.0372
	d$latitude[i] <- 9.4233
	d$geo_from_source[i] <- FALSE
	d$geo_uncertainty[i] <- 3000
	
	# Sinana 40.00, 7.00 -> Sinana woreda point, as in the other Sinana records (40.2, 7.08)
	# https://strauss.tacc.utexas.edu/ccaps/armedConflictLocation/show/5594147
	i <- which(d$location == "Sinana" & d$longitude == 40 & d$latitude == 7)
	d$longitude[i] <- 40.2
	d$latitude[i] <- 7.08333
	d$geo_from_source[i] <- FALSE
	d$geo_uncertainty[i] <- 10000 # woreda-level
	
	# Robe 40.00, 7.12 is correct (Bale Robe 7.117N 40.000E): https://en.wikipedia.org/wiki/Bale_Robe
	i <- which(d$location == "Robe" & d$longitude == 40)
	d$geo_uncertainty[i] <- NA
	
#	uxy <- unique(d[,c("country", "adm1", "location", "longitude", "latitude")])
#	xy <- uxy[is.na(uxy$longitude),]

	d$yield_part <- "grain"
	d$yield_part[d$crop %in% c("pea", "common bean", "chickpea", "faba bean", "rapeseed")] <- "seed" 
	d$yield_part[d$crop == "gomenzer"] <- "leaves" 
	d$yield_part[d$crop == "potato"] <- "tubers" 

	# Fix season and land_prep_method to accepted terminag values
	d$season[d$season == "Long rainy season"] <- "long rains"
	lp <- tolower(d$land_prep_method)
	lp[lp == "tie-ridge"] <- "tied ridges"
	lp[lp %in% c("ct", "flat planting")] <- "conventional"
	d$land_prep_method <- lp

	# Fix Excel auto-fill drag (+1/row) in Selamyihun et al.1999 (base row: pH 6.6, clay 70.8%)
	i <- grepl("^Selamyihun et al\\.1999", d$reference)
	d$soil_pH[i] <- 6.6
	d$soil_clay[i] <- 70.8

	# Fix swapped soil_pH (< 3.5) and soil_SOC (>= 5) in 5 sites
	i <- !is.na(d$soil_pH) & !is.na(d$soil_SOC) & d$soil_pH < 3.5 & d$soil_SOC >= 5
	tmp <- d$soil_pH[i]
	d$soil_pH[i] <- d$soil_SOC[i]
	d$soil_SOC[i] <- tmp

	# Fix 100x unit error in Getachew et al.2016 N_organic (5600-13600 -> 56-136 kg/ha)
	i <- !is.na(d$N_organic) & d$N_organic > 1000
	d$N_organic[i] <- d$N_organic[i] / 100

	# Fix missing decimal in Nesgea et al. 2012 (Imla) soil_P: 650 -> 65.0 mg/kg
	d$soil_P[grepl("Nesgea", d$reference) & !is.na(d$soil_P) & d$soil_P == 650] <- 65

	d$yield_isfresh <- NA

	d <- unique(d)

	# five papers that are also in the compilation 8AJQJJ; found by paper and yield
	papers <- c("Habtegebrial and Singh 2009", "Habtegebriel et al.2013", "Admas et al. 2015", "Desta 2015", "Yohannes et al.2013")
	d$duplicate_in <- ifelse(d$reference %in% papers, "doi_10.7910_DVN_8AJQJJ", NA)

	carobiner::write_files(meta, d, path=path, issues=issues, notes=notes)
}

