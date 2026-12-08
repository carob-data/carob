# R script for "carob"
# license: GPL (>=3)

## ISSUES
# No yield, fertilizer or irrigation information.
# Soil P in Aco (299 mg/kg) is above the normal range; kept as recorded.
# Guano (La Victoria) and manure (Acco) were analysed with the soil, but the amount applied is not reported.
# Daily tmin and tmax are the lowest and highest 15-minute mean temperature.

## NEW VARIABLES
# selection_cycle: recurrent-selection cycle of each clone (Cycle_0, Cycle_I, Cycle_2, Cycle_3).

## NOT PROCESSED
# Weather_data: wind, PAR, soil temperature and soil water content (no units); first and last days (incomplete).
# Thiocyclam (Evisect) and propineb (Fitoraz) are not in the Carob vocabulary.
# Adjuvant sprays (La Victoria) and hilling date (Acco).
# Soluble ions in Soil_analysis (mEq/L).

carob_script <- function(path) {
	
"
Dataset for: Genetic gains in the content of \"Fe\" and \"Zn” in diploid potato for three cycles recurrent selection (Minerals)

The purpose of this study was to estimate the genetic gains of three cycles of recurrent selection for the Zn and Fe content in diploid potatoes, and to determine the heritability and relationships with variables of agronomical importance (minerals). The field evaluation was conducted in La Victoria, Huancayo, Junin, Peru in a Randomized Complete Block Design, with four repetitions, evaluating 61 genotypes (16=cycle0, 2=cycle1, 21=cycle2, 22=cycle3). And in Acco, Paucartambo, Pasco, Peru in a Randomized Complete Block Design, with four repetitions, evaluating 55 genotypes (15=cycle0, 0=cycle1, 20=cycle2, 20=cycle3).
"
	
	uri <- "doi:10.21223/P3/BJBYNJ"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)
	
	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP",
		publication = NA,
		project = "Advancing Achievements in Breeding for Early, Resilient and Nutritious Potato and Sweetpotato; Bio-fortified potato varieties to help overcome micronutrient malnutrition in East Africa",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield_moisture;tuber_Fe;tuber_Zn",
		notes = NA,
		carob_contributor = "Maryam Yahya",
		carob_date = "2026-12-02",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.5",
		carob_completion = 90,
		carob_effort = 2
	)
	
	proc <- carobiner::get_function("process_cip_lbvars", path, group)
	
	one <- function(f) {
		d <- proc(f)
		r1 <- carobiner::read.excel(f, sheet="Material_List")
		r3 <- carobiner::read.excel(f, sheet="Soil_analysis")
		r4 <- carobiner::read.excel(f, sheet="Crop_management")
		
		cyc <- setNames(trimws(as.character(r1$Cycle)), trimws(as.character(r1$Accession_Number)))
		cyc[!nzchar(cyc)] <- NA_character_
		tex <- trimws(gsub("[[:space:]]+", " ", gsub("\u00a0", " ", as.character(r3$Data1[r3$Abbreviature == "Soil texture"][1]))))
		tex <- unname(c("CLAY-SILT" = "silty clay", "Loamy sand soil" = "loamy sand")[tex])
		
		d$treatment <- d$variety
		d$selection_cycle <- unname(cyc[d$variety_code])
		d$adm1 <- carobiner::fix_name(d$adm1, "title")
		d$adm2 <- carobiner::fix_name(d$adm2, "title")
		d$adm3 <- carobiner::fix_name(d$adm3, "title")
		d$location <- carobiner::fix_name(d$location, "title")
		d$planting_date <- as.character(as.Date(r4$Date[r4$Intervention_type == "Planting"][1]))
		d$harvest_date <- as.character(as.Date(r4$Date[r4$Intervention_type == "Harvest"][1]))
		d$soil_texture <- tex
		d$on_farm <- FALSE
		d$irrigated <- NA
		# soil: mean of the 4 soil samples (Data5 is the guano or manure sample)
		sv <- function(nm) {
			x <- as.numeric(unlist(r3[trimws(r3$Abbreviature) == nm, paste0("Data", 1:4)]))
			if (all(is.na(x))) NA else mean(x, na.rm=TRUE)
		}
		d$soil_pH <- sv("Soil PH")
		d$soil_SOM <- sv("Organic matter")
		d$soil_P <- sv("Phosphorus")
		d$soil_K <- sv("Potassium")
		d$soil_sand <- sv("Sand")
		d$soil_silt <- sv("Silt")
		d$soil_clay <- sv("Clay")
		d$soil_N_total <- sv("Nitrogen total") * 10000
		d$soil_EC <- sv("Soil Electrical conductivity")
		d$soil_CaCO3 <- sv("CaCO3") * 10
		d$soil_CEC <- sv("Efective Cation Exchange Capacity")
		d$soil_BS <- sv("Base saturation")
		d$soil_Ca_exch <- sv("Exchangeable Calcium")
		d$soil_Mg_exch <- sv("Exchangeable Magnesium")
		d$soil_K_exch <- sv("Exchangeable Potassium")
		d$soil_Na_exch <- sv("Exchangeable Sodium")
		d$soil_ex_acidity <- sv("Aluminium + hidrogenum")
		d$soil_B <- sv("Boron")
		d$soil_Cu <- sv("Copper")
		d$soil_Zn <- sv("Zinc")
		d$soil_Mn <- sv("Manganese")
		d$soil_Fe <- sv("Iron")
		# sprays: product (trade) names mapped to active ingredients
		cm <- r4[r4$Intervention_category == "Crop_management" & !is.na(r4$Date), ]
		prod <- tolower(trimws(cm$Active_Ingredient))
		ins <- c(deltaplus="deltamethrin", evisect=NA, cipermetrina="cypermethrin", abamectina="abamectin", dimetoato="dimethoate")
		fun <- c(dithane="mancozeb", fitoraz="cymoxanil", acrobat="dimethomorph;mancozeb", benomyl="benomyl", clorotalonil="chlorothalonil", "fluopicolide - propamocarb"="fluopicolide;propamocarb")
		i <- prod %in% names(ins)
		j <- prod %in% names(fun)
		d$insecticide_used <- TRUE
		d$insecticide_product <- paste(sort(unique(na.omit(ins[prod[i]]))), collapse=";")
		d$insecticide_times <- length(unique(cm$Date[i]))
		d$fungicide_used <- TRUE
		d$fungicide_product <- paste(sort(unique(unlist(strsplit(fun[prod[j]], ";")))), collapse=";")
		d$fungicide_times <- length(unique(cm$Date[j]))
		d$foliar_fertilizer_used <- any(prod %in% "bayfolan")
		d
	}
	
	f1 <- ff[basename(ff) == "PTMinerals012016_LAVICT.xls"]
	f2 <- ff[basename(ff) == "PTMinerals052015_ACO.xls"]
	d1 <- one(f1)
	d2 <- one(f2)
	d <- carobiner::bindr(d1, d2)
	rownames(d) <- NULL
	
	# daily weather from the 15-minute HOBO records (rain in mm, 0.2 mm steps); complete days only
	wth_one <- function(f, x) {
		w <- carobiner::read.excel(f, sheet="Weather_data")
		dd <- as.character(as.Date(paste(w$YEAR, w$MONTH, w$DAY, sep="-")))
		wth <- data.frame(
			country = x$country[1],
			location = x$location[1],
			latitude = x$latitude[1],
			longitude = x$longitude[1],
			date = sort(unique(dd)),
			prec = as.vector(tapply(as.numeric(w$RAIN), dd, sum)),
			temp = as.vector(tapply(as.numeric(w$TMEAN), dd, mean)),
			tmin = as.vector(tapply(as.numeric(w$TMEAN), dd, min)),
			tmax = as.vector(tapply(as.numeric(w$TMEAN), dd, max)),
			rhum = as.vector(tapply(as.numeric(w$RHMEAN), dd, mean)),
			dewp = if ("DEWPT" %in% names(w)) as.vector(tapply(as.numeric(w$DEWPT), dd, mean)) else NA,
			n = as.vector(table(dd))
		)
		wth <- wth[wth$n == 96, ]
		wth$n <- NULL
		wth
	}
	wth <- rbind(wth_one(f1, d1), wth_one(f2, d2))
	
	carobiner::write_files(path, meta, d, wth=wth)
}