# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Title: Non-responsiveness of crops to fertilizers under some soils in sub-Saharan Africa
 
Low productivity of agriculture observed in different parts of sub-Saharan Africa is threatening food security in the region. Decades of production with mostly application of small amounts of inorganic fertilizers (mostly macronutrients) and scarce organic resources in the context of integrated soil fertility management (ISFM) result in nutrient mining of secondary and micronutrients in majority of smallholder farms. With the last decade, crop non-responsiveness to nutrient application has become an important issue requiring scientific understanding. We provide data focused on identifying the extent of non-responsiveness of crops to nutrient application and the associated factors. Data contains crop yield response to secondary and micronutrient (SMN), manure and lime application relative to yields of only NP/K application. (2020-02-25)"

issues <- "
	The compilation mixes farmer fields and research stations, so on_farm is not set.
	Some Kihara_et al. 2017 records lack K (67 rows) or N/P (4 rows) rates on fertilized treatments; kept as NA.
	Lime, secondary/micronutrient, and manure application rates are not given in the file (set NA where applied, 0 elsewhere).
	28 rows (4 fields) have soil_P above 200 mg/kg (up to 650 mg/kg); kept as reported.
"

notes <- "
	Reshaped 8 wide treatment yield columns to long rows and dropped absent treatment slots (NA yield).
	Fixed swapped lat/lon, DMS coordinates, and geocoded missing sites including Rhodes and Kpaka, 1982 (geo_from_source = FALSE).
	Mapped soil P (P...28, ppm) to soil_P and ECEC (cmol/kg) to soil_ECEC; kept variety_type only for hybrid/improved/opv.
	MISSING: planting_date, harvest_date, yield moisture, and irrigation status.
	NOT PROCESSED
	ISRIC gridded soil columns (*_ISRIC), derived response ratios (NPK_RR, NPK+_RR), BCR/BCR_Class, Abs_Class, and SD.
	duplicate_of: the 2011 records of TAMASA are also in hdl:11529/10548310. 1941 have the same yield.
	duplicate_of: the 2279 records of AfSIS are means of the replicates of the plots in doi:10.7910/DVN/C6DIIC.
	duplicate_of: 693 records of the micronutrient dataset are also in doi:10.7910/DVN/8AJQJJ.
	duplicate_in: 1121 records from Kenya are also in doi:10.7910/DVN/OTFXKE, a compilation that took 1121 records from this dataset.
"

	uri <- "doi:10.7910/DVN/GXUNAZ"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		related_to = "overlaps:hdl_11529_10548310;overlaps:doi_10.7910_DVN_C6DIIC;overlaps:doi_10.7910_DVN_8AJQJJ;overlaps:doi_10.7910_DVN_OTFXKE",
		project = NA,
		publication = NA,
		data_organization = "CIAT; ICIPE",
		carob_contributor = "Rachel Mukami",
		carob_effort = NA,
		carob_date = "2023-05-29",
		data_type = "compilation",
		response_vars = "yield",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer"
	)

	f <- ff[basename(ff) == "Non responsiveness of crop to fertiliser dat V2.xlsx"]
	r <- unique(carobiner::read.excel(f))

	vt <- tolower(r$Var_Type)
	d <- data.frame(
		location = carobiner::fix_name(r$Site, "title"),
		crop = tolower(r$Crop_Type),
		variety_type = ifelse(vt %in% c("hybrid", "improved", "opv"), vt, NA_character_),
		trial_id = r$`Field ID`,
		rep = as.integer(r$Replications),
		N_fertilizer = r$N,
		P_fertilizer = r$P...9,
		K_fertilizer = r$K,
		soil_pH = r$pH,
		soil_SOC = r$SOC,
		soil_P = r$P...28, # extractable soil P (ppm)
		soil_clay = r$Clay,
		soil_ECEC = r$ECEC, # cmol/kg (codebook mislabels as EC)
		soil_type = r$SoilType,
		rain = r$Rainfall,
		reference = r$Dataset,
		SiteID = trimws(carobiner::fix_name(r$`Site ID`, "title"))
	)
	d <- cbind(d, r[, c("Abs_Control", "NK", "NP", "NPK", "NPK+S+Ca+Mg+Zn+B", "PK", "NPK+Lime", "NPK+Manure")])

	# Country sites based on publication and coordinates
	cntrlocs <- rbind(
		data.frame(country="Nigeria",
			location=c("Bakori", "Bunkure", "Dandume", "Doguwa", "Faskari", "Funtua", "Giwa", "Ikara", "Kauru", "Lere", "Makarfi", "Soba", "T/wada", "Tofa", "Tudun Wada", "Bauchi", "Calabar", "Ibadan", "Ikenne", "Ikole", "Ikoyi", "Ilora", "Iwo", "Kishi", "Mokwa", "Ogbomosho", "Oyo", "Pamp", "Yola", "Sepeteri", "Samaru", "Ilorin", "Kafin-Maiyaki", "Yandev", "Dengi", "Tumu")),
		data.frame(country="Kenya",
			location=c("Kand", "Sidi", "Nai Farm", "Strong", "Cox", "Davidson", "Hulme", "Kiminini", "Leys", "Russell", "Sabwani", "Menengai")),
		data.frame(country="Malawi",
			location=c("Kasu", "Nkha", "Thuc", "Balaka", "Bembeke", "Chitedze", "Kanyama", "Lilongwe", "Mlomba", "Mzuzu", "Manjawira", "Tsangano", "Salima")),
		data.frame(country="Mali", location=c("Kolo", "Kont", "Sourou Valley")),
		data.frame(country="Tanzania", location=c("Kibe", "Mbin", "Mpangala")),
		data.frame(country="Ghana", location=c("Kade", "Kpong", "Nyankpala")),
		data.frame(country="Mozambique", location=c("Nampula", "Sussundenga")),
		data.frame(country="Benin", location=c("Niaouli", "Cana", "Warda")),
		data.frame(country="Togo", location=c("Affem", "Sessaro")),
		data.frame(country="Côte d'Ivoire", location=c("Bouake", "Dabou", "Guessihio")),
		data.frame(country="Ethiopia", location=c("Aykel", "Gewane College of Agriculture of the Afar Region", "Tigray", "Chilga (wujiraba)", "Mekelle University", "Imla")),
		data.frame(country="Zimbabwe", location=c("Dendenyore", "Hwedza")),
		data.frame(country=c("Sudan", "Zambia", "Cameroon"),
			location=c("Gezira Research Station Farm", "Lusaka", "Minna"))
	)

	i <- match(d$location, cntrlocs$location)
	d$country <- cntrlocs$country[i]
	j <- is.na(d$country)
	d$country[j] <- r$COUNTRY[j]
	d$country[d$country == "Cote d'Ivoire"] <- "Côte d'Ivoire"

	# Swapping back coordinates that are wrongly swapped in the source
	swapped_coords <- c(
		"Affem", "Balaka", "Bembeke", "Bouake", "Cana", "Chitedze", "Dabou", "Ibadan",
		"Gewane College of Agriculture of the Afar Region", "Gezira Research Station Farm",
		"Kanyama", "Ikenne", "Ikoyi", "Ilora", "Kade", "Kishi", "Kpong", "Lilongwe",
		"Lusaka", "Mlomba", "Mpangala", "Mzuzu", "Nai Farm", "Nampula", "Niaouli",
		"Nyankpala", "Ogbomosho", "Oyo", "Tigray", "Warda", "Tsangano", "Sussundenga",
		"Strong", "Cox", "Davidson", "Hulme", "Kiminini", "Leys", "Sessaro",
		"Sourou Valley", "Sepeteri", "Salima", "Russell", "Sabwani", "Hwedza",
		"Dendenyore", "Imla"
	)

	d$latitude <- ifelse(d$location %in% swapped_coords, r$Lon, r$Lat)
	d$longitude <- ifelse(d$location %in% swapped_coords, r$Lat, r$Lon)
	d$geo_from_source <- !(d$location %in% swapped_coords)
	d$geo_from_source[is.na(d$latitude)] <- FALSE

	i <- grep("N", r$Lat)
	latlon <- t(sapply(strsplit(r$Lat[i], " "), \(x)
		c(as.numeric(x[1]) + as.numeric(x[2]) / 60, as.numeric(x[4]) + as.numeric(x[5]) / 60)))
	d[i, c("latitude", "longitude")] <- latlon
	d$latitude <- as.numeric(d$latitude)
	d$longitude[grep(" and ", d$longitude)] <- NA
	d$longitude <- as.numeric(d$longitude)

	# Manual geocodes for missing or erroneous site coordinates
	fix_geo <- function(idx, lon, lat) {
		d$longitude[idx] <<- lon
		d$latitude[idx] <<- lat
		d$geo_from_source[idx] <<- FALSE
	}
	fix_geo(which(d$location == "Calabar"), 8.3373597, 4.9795999)
	fix_geo(which(d$location == "Affem"), 1.5, 9.15)
	fix_geo(which(d$location == "Manjawira"), 34.8533877, -14.9994263)
	fix_geo(which(d$location == "Sessaro"), 1.16700, 8.63300)
	fix_geo(which(d$location == "Samaru"), 7.63300, 11.183)
	fix_geo(which(d$location == "Dengi"), 9.9627315, 9.3674857)
	fix_geo(which(d$location == "Ilorin"), 4.007165, 10.8818885)
	fix_geo(which(d$location == "Kafin-Maiyaki"), 8.2022946, 11.4585101)
	fix_geo(which(d$location == "Menengai"), 36.0787746, -0.517362)
	fix_geo(which(d$location == "Tumu"), 11.1076295, 10.1121061)
	fix_geo(which(d$location == "Yandev"), 9.04235, 7.36308)
	fix_geo(which(d$SiteID == "Rhodes and Kpaka, 1982"), -11.8400269, 8.64003498)
	fix_geo(which(d$reference == "Kihara_Wkenya"), 34.5698326, 0.4994716)
	fix_geo(which(d$location == "Guessihio"), -6.0018931, 6.1090571)
	fix_geo(which(d$location == "Sidi" & is.na(d$latitude)), 34.44384, -0.17265)
	fix_geo(which(d$location == "Kand" & is.na(d$latitude)), 37.0055, -0.9227613)
	fix_geo(which(d$location == "Thuc" & is.na(d$latitude)), 35.29974, -15.90298)
	fix_geo(which(d$country == "Nigeria" & d$location == "Mokwa"), 5.0548, 9.2979)
	d$longitude[d$location == "Ibadan" & !is.na(d$longitude) & d$longitude == 34.960000] <- 3.867000
	d$longitude[d$location == "Ojeniyi and Kayode"] <- 3.867

	d$id <- seq_len(nrow(d))
	d <- reshape(d, direction="long",
		varying = c("Abs_Control", "NK", "NP", "NPK", "NPK+S+Ca+Mg+Zn+B", "PK", "NPK+Lime", "NPK+Manure"),
		v.names = "yield",
		times = c("Abs_Control", "NK", "NP", "NPK", "NPK+S+Ca+Mg+Zn+B", "PK", "NPK+Lime", "NPK+Manure"),
		idvar = "id"
	)
	rownames(d) <- NULL
	colnames(d)[colnames(d) == "time"] <- "treatment"
	d$id <- NULL

	# Drop absent treatment slots that had no observation at a given site
	d <- d[!is.na(d$yield), ]

	d$N_fertilizer[!grepl("N", d$treatment)] <- 0
	d$P_fertilizer[!grepl("P", d$treatment)] <- 0
	d$K_fertilizer[!grepl("K", d$treatment)] <- 0

	d$lime <- 0
	d$lime[d$treatment == "NPK+Lime"] <- NA
	d$lime_used <- d$treatment == "NPK+Lime"
	d$OM_used <- d$treatment == "NPK+Manure"

	d$S_fertilizer <- 0
	d$Ca_fertilizer <- 0
	d$Mg_fertilizer <- 0
	d$Zn_fertilizer <- 0
	d$B_fertilizer <- 0
	i <- d$treatment == "NPK+S+Ca+Mg+Zn+B"
	d$S_fertilizer[i] <- NA
	d$Ca_fertilizer[i] <- NA
	d$Mg_fertilizer[i] <- NA
	d$Zn_fertilizer[i] <- NA
	d$B_fertilizer[i] <- NA

	d$yield_part <- "grain"
	d$yield_part[d$crop %in% c("cowpea", "faba bean", "soybean")] <- "seed"
	d$yield_isfresh <- NA
	d$SiteID <- NULL
	d$is_survey <- FALSE
	d <- unique(d)

	# AfSIS_DT has the means of the replicates of the plots in C6DIIC; found by site, field, treatment and yield
	d$duplicate_of <- NA
	d$duplicate_of[d$reference %in% "AfSIS_DT"] <- "doi_10.7910_DVN_C6DIIC"
	d$duplicate_of[d$reference %in% "TAMASA"] <- "hdl_11529_10548310"
	# six locations are not in 8AJQJJ
	i <- grepl("Micronutrients", d$reference) & !(d$location %in% c("Menengai", "Ilorin", "Dengi", "Kafin-Maiyaki", "Tumu", "Yandev"))
	d$duplicate_of[i] <- "doi_10.7910_DVN_8AJQJJ"
	# the records from Kenya are also in the compilation OTFXKE, that was partly made from Carob
	d$duplicate_in <- ifelse(d$country %in% "Kenya", "doi_10.7910_DVN_OTFXKE", NA)

	carobiner::write_files(meta, d, path=path, issues=issues, notes=notes)
}
