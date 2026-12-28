# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Secondary and micronutrients are important in enhancing crop productivity; yet, they are hardly studied in sub-Sahara Africa. In this region, the main focus has been on macronutrients but there is emerging though scattered evidence of crop productivity limitations by the secondary and micronutrients. Elsewhere, widespread deficiencies of these nutrients are associated with stagnation of yields. In total, 530 rows of yield data were extracted from the 40 papers of which 49.4% were on sulfur (S) response, 23.0% on Zn, 7.4% on Cu, 3.0% on Mo, 4.5% on Fe, 1.1% on boron (B), and 11.5% involved two or more, i.e., S and micronutrient combinations. Here, we undertake a meta-analysis using 40 articles reporting crop response to secondary and micronutrients to (1) determine the productivity increase of crops and nutrient use efficiency associated with these nutrients, and (2) provide synthesis of responses to secondary nutrients and micronutrients in sub-Sahara Africa. This study used 757 yield data rows (530 from publications and 227 from Africa Soil Information Service) from field trials carried out in SSA between 1969 and 2013 in 14 countries. Data from publications constituted response to S (49.4%), Zn (23.0%), S and micronutrient combinations (11.5%), and <10% each for Cu, Mo, Fe, and B. Data from Africa Soil Information Service were all for S and micronutrient combinations. Of the two sources, most yield data are for maize (73.6%), followed by sorghum (6.7%) and wheat (6.1%) while rice, cowpea, faba bean, tef, and soybean each accounted for less than 5%. The major points are the following: (1) application of S and micronutrients increased maize yield by 0.84 t ha−1 (i.e., 25%) over macronutrient only treatment and achieved agronomic efficiencies (kilograms of grain increase per kilogram of micronutrient added) between 38 and 432 and (2) response ratios were >1 for S and all micronutrients, i.e., the probability of response ratio exceeding 1 was 0.77 for S and 0.83 for Zn, 0.95 for Cu, and 0.92 for Fe, and indicates positive crop response for a majority of farmers. We conclude that S and micronutrients are holding back crop productivity especially on soils where response to macronutrients is low and that more research is needed to unravel conditions under which application of S and micronutrients may pose financial risks.

"

notes <- "
	Excluded Haileselassie et al. 2011 (recording errors in source).
	duplicate_of: the 681 AfSIS records are also in doi:10.7910/DVN/C6DIIC. Here they are the means of the replicates.
	duplicate_of: the 84 AfSIS records of Kasungu are also in doi:10.25502/20180814/0923/HJ; some of them are not in C6DIIC.
	duplicate_of: 134 records of five papers on wheat and barley in Ethiopia are also in doi:10.7910/DVN/RKUMXB.
	duplicate_of: 28 records of Abunyewa and MercerQuarshie 2004 and Lisuma et al. 2006 are also in doi:10.25502/w6w2-6p25/d.
	duplicate_in: most of the other records (not from AfSIS) are also in the compilation doi:10.7910/DVN/GXUNAZ.
	duplicate_in: records from Kenya are also in the compilation doi:10.7910/DVN/OTFXKE.
	For reshaped Control_Yld (macro_nutrient) rows, micronutrient/S fertilizer rates are set to 0; for Absolute_Ctrl (zero_nutrient) rows, all N/P/K and micronutrient rates are set to 0 and fertilizer_type to none. Repeated shared Control_Yld and Absolute_Ctrl records within a trial are deduplicated with unique().
	Missing N, P, and K rates on fertilized treatments are kept as NA rather than imputed to 0, and inoculated is omitted because it is unreported across compiled studies.
	Nesgea et al. 2012 soil_P = 650 mg/kg corrected to 65 mg/kg (missing decimal); Chilimba and Chirwa 2011 Kanyama soil_P = 242.9 mg/kg is kept as reported.
	Coordinates for 7 sites without source coordinates and coordinate swaps/sign fixes are applied (geo_from_source = FALSE for corrected rows).
"

	uri <- "doi:10.7910/DVN/8AJQJJ"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		project=NA,
		publication= "doi:10.1007/s13593-017-0431-0",
		data_organization = "CIAT;IITA;KEU;IPNI",
		carob_contributor="Cedric Ngakou",
		carob_effort = NA,
		carob_date="2023-04-06",
		data_type="compilation",
		response_vars = "yield",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer;S_fertilizer;Zn_fertilizer",
		related_to = "overlaps:doi_10.7910_DVN_C6DIIC;overlaps:doi_10.25502_20180814_0923_HJ;overlaps:doi_10.7910_DVN_RKUMXB;overlaps:doi_10.25502_w6w2-6p25_d;overlaps:doi_10.7910_DVN_GXUNAZ;overlaps:doi_10.7910_DVN_OTFXKE"
	)

	f <- ff[basename(ff) == "02. Micronutrients_SSA_Publication data.xlsx"]
	r <- carobiner::read.excel(f)
	# Remove Haileselassie et al. 2011 (not properly recorded from original source doi:10.1080/00380768.2011.593482)
	r <- r[r[["DATA SOURCE"]] != "Haileselassie et al. 2011", ]

	# Wide to long: Mn_yld (all_nutrient), Control_Yld (macro_nutrient), Absolute_Ctrl (zero_nutrient)
	rr <- reshape(r, direction = "long",
		varying = c("Mn_yld", "Control_Yld", "Absolute_Ctrl"),
		timevar = "treatment_type",
		times = c("all_nutrient", "macro_nutrient", "zero_nutrient"),
		v.names = "yield",
		idvar = "observation"
	)
	rr <- rr[!is.na(rr$yield), ]
	# for AfSIS, X has the latitude, and column "Error" has the field id
	afsis <- rr$`DATA SOURCE` == "AfSIS"
	rr[afsis, c("X", "Y")] <- rr[afsis, c("Y", "X")]

	is_macro <- rr$treatment_type == "macro_nutrient"
	is_zero <- rr$treatment_type == "zero_nutrient"
	mn_amt <- as.numeric(rr$`MicroN amount`)
	mn_col <- trimws(as.character(rr$Micronutrient))

	d <- data.frame(
		trial_id = NA,
		irrigated = rr$`Watering Regime` == "Irrigated",
		is_survey = FALSE,
		country = ifelse(rr$COUNTRY %in% c("Cote dIvoire", "Cote d'Ivoire"), "Côte d'Ivoire", rr$COUNTRY),
		location = trimws(as.character(rr$SITE)),
		longitude = as.numeric(ifelse(rr$X == "NA", NA, rr$X)),
		latitude = as.numeric(ifelse(rr$Y == "NA" | grepl(" and ", rr$Y), NA, rr$Y)),
		crop = tolower(rr$CROPTYPE),
		variety_type = tolower(rr$VARIETY),
		planting_date = as.character(format(as.Date(substr(rr$YEAR, 1, 4), "%Y"), "%Y")),
		harvest_date = as.character(format(as.Date(substr(rr$YEAR, nchar(rr$YEAR) - 3, nchar(rr$YEAR)), "%Y"), "%Y")),
		N_fertilizer = ifelse(is_zero, 0, as.numeric(rr$N)),
		P_fertilizer = ifelse(is_zero, 0, as.numeric(rr$P)),
		K_fertilizer = ifelse(is_zero, 0, as.numeric(rr$K)),
		Zn_fertilizer = ifelse(is_macro | is_zero, 0, ifelse(mn_col == "Zn", mn_amt, 0)),
		S_fertilizer = ifelse(is_macro | is_zero, 0, ifelse(mn_col == "S", mn_amt, 0)),
		B_fertilizer = ifelse(is_macro | is_zero, 0, ifelse(mn_col == "B", mn_amt, 0)),
		Cu_fertilizer = ifelse(is_macro | is_zero, 0, ifelse(mn_col == "Cu", mn_amt, 0)),
		Fe_fertilizer = ifelse(is_macro | is_zero, 0, ifelse(mn_col == "Fe", mn_amt, 0)),
		Mo_fertilizer = ifelse(is_macro | is_zero, 0, ifelse(mn_col == "Mo", mn_amt, 0)),
		OM_used = ifelse(rr$`Organic resource` == "Yes", TRUE,
			ifelse(rr$`Organic resource` == "None", FALSE, NA)),
		fertilizer_type = ifelse(is_zero, "none", as.character(rr$P_Source)),
		yield = as.numeric(rr$yield) * 1000, # t/ha -> kg/ha
		soil_type = rr$`WRB Soiltype`,
		soil_pH = as.numeric(rr$`SOIL pH`),
		soil_SOC = as.numeric(rr$SOC),
		soil_sand = as.numeric(rr$Sand),
		soil_clay = as.numeric(rr$Clay),
		soil_P = rr$`Avail P`,
		rain = as.integer(rr$Rainfall)
	)

	d$treatment <- ifelse(is_zero, "zero_nutrient",
		ifelse(is_macro,
			paste0("N", ifelse(is.na(d$N_fertilizer), "NA", round(d$N_fertilizer)),
				"_P", ifelse(is.na(d$P_fertilizer), "NA", round(d$P_fertilizer)),
				"_K", ifelse(is.na(d$K_fertilizer), "NA", round(d$K_fertilizer))),
			paste0("N", ifelse(is.na(d$N_fertilizer), "NA", round(d$N_fertilizer)),
				"_P", ifelse(is.na(d$P_fertilizer), "NA", round(d$P_fertilizer)),
				"_K", ifelse(is.na(d$K_fertilizer), "NA", round(d$K_fertilizer)),
				"_", mn_col, ifelse(is.na(mn_amt), "", paste0("_", mn_amt)))))

	d$trial_id[!afsis] <- as.character(as.integer(as.factor(paste(rr$`DATA SOURCE`, rr$SITE, rr$YEAR)[!afsis])))
	d$trial_id[afsis] <- rr$Error[afsis]

	d$variety_type[d$variety_type == "indigenous"] <- "landrace"
	d$fertilizer_type <- carobiner::replace_values(d$fertilizer_type,
		c("Compound D", "23:21:0+4S", "PKS Blend", "composite"),
		c("D-compound", "NPS", "PKS", "unknown"))

	# Nesgea et al. 2012 (Imla, Gambella): 650 is a missing-decimal typo for 65.00 mg/kg
	d$soil_P[rr$`DATA SOURCE` == "Nesgea et al. 2012" & !is.na(d$soil_P) & d$soil_P == 650] <- 65

	# Some Error cells are study codes rather than a numeric error
	err <- trimws(as.character(rr$Error))
	err[!is.na(err) & !grepl("^-?\\d+(\\.\\d+)?$", err)] <- NA
	d$uncertainty <- as.numeric(err)
	d$uncertainty_type <- as.character(rr$`Error Type`)

	d$yield_part <- "grain"
	d$yield_part[d$crop %in% c("soybean", "faba bean", "cowpea")] <- "seed"

	crds <- data.frame(
		location = c("Affem", "Sidindi", "Thuchila", "Calabar", "Manjawira", "Amoutchou", "Sarakawa"),
		lon = c(1.5, 34.38, 35.57, 8.33, 34.85, 1.08, 1.01),
		lat = c(9.15, 0.15, -15.86, 4.97, -14.99, 7.46, 9.63)
	)
	m <- na.omit(cbind(seq_len(nrow(d)), match(d$location, crds$location)))
	d$longitude[m[, 1]] <- crds[m[, 2], 2]
	d$latitude[m[, 1]] <- crds[m[, 2], 3]
	d$geo_from_source <- TRUE
	d$geo_from_source[m[, 1]] <- FALSE

	i <- which(d$latitude > 30)
	tmp <- d$latitude[i]; d$latitude[i] <- d$longitude[i]; d$longitude[i] <- tmp
	d$geo_from_source[i] <- FALSE

	i <- which(d$country == "Mali" & d$latitude < 0)
	tmp <- d$latitude[i]; d$latitude[i] <- d$longitude[i]; d$longitude[i] <- tmp
	d$geo_from_source[i] <- FALSE

	i <- which(d$country == "Burkina Faso" & d$location == "Sourou Valley")
	d$latitude[i] <- 13.1
	d$geo_from_source[i] <- FALSE

	i <- which(d$country == "Côte d'Ivoire" & d$location == "Guessihio")
	d$longitude[i] <- -6
	d$geo_from_source[i] <- FALSE

	i <- which(d$country == "Nigeria" & d$location == "Ibadan")
	d$longitude[i] <- 3.9
	d$geo_from_source[i] <- FALSE

	i <- which(d$country == "Nigeria" & d$location %in% c("Calabar", "Iwo"))
	tmp <- d$latitude[i]; d$latitude[i] <- d$longitude[i]; d$longitude[i] <- tmp
	d$geo_from_source[i] <- FALSE

	i <- which(d$country == "Ghana" & d$longitude > 0.1)
	d$longitude[i] <- -d$longitude[i]
	d$geo_from_source[i] <- FALSE

	# records that are also in other datasets; found by paper (or field) and yield
	d$duplicate_of <- NA
	d$duplicate_of[afsis] <- "doi_10.7910_DVN_C6DIIC"
	d$duplicate_of[afsis & (d$location == "Kasungu")] <- "doi_10.7910_DVN_C6DIIC;doi_10.25502_20180814_0923_HJ"
	in_RKUMXB <- c("Habtegebrial and singh 2009", "Habtegebrial et al.2013", "Admas et al. 2015", "Desta, 2015", "Desta et al.2015")
	d$duplicate_of[rr$`DATA SOURCE` %in% in_RKUMXB] <- "doi_10.7910_DVN_RKUMXB"
	d$duplicate_of[rr$`DATA SOURCE` %in% c("Abunyewa and MercerQuarshie 2004", "Lisuma et al. 2006")] <- "doi_10.25502_w6w2-6p25_d"
	d$duplicate_in <- ifelse(afsis, NA, "doi_10.7910_DVN_GXUNAZ")
	i <- d$country == "Kenya"
	d$duplicate_in[i] <- ifelse(afsis[i], "doi_10.7910_DVN_OTFXKE", "doi_10.7910_DVN_GXUNAZ;doi_10.7910_DVN_OTFXKE")

	# Deduplicate repeated shared Control_Yld and Absolute_Ctrl rows within the same trial
	d <- unique(d)

	carobiner::write_files(path, meta, d, notes=notes)
}

