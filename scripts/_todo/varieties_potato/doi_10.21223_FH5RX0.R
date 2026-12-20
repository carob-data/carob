# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# lab_sample_: laboratory analytical replicate number (1-4) for the same plot.
# tuber_phenolics_dw_: total phenolic compounds (CFT, mg/100 g dry weight).
# tuber_anthocyanin_dw_: total anthocyanins (AT, mg/100 g dry weight).
# tuber_chlorogenic_dw_: chlorogenic acid (mg/100 g dry weight).
# tuber_caffeic_dw_: caffeic acid (mg/100 g dry weight).
# tuber_tryptophan_dw_: tryptophan (mg/100 g dry weight).
# tuber_antioxidant_capacity_dw_: antioxidant capacity (Ant. Cap, mg/100 g dry weight).

carob_script <- function(path) {

"
Dataset for: Stability analysis for nutritional contents (phenolics) on 40 native potato cultivars -2009

'The analysis of phenolic content in potato cultivars aims to evaluate their nutritional quality and potential as a source of bioactive compounds, known for their health benefits such as antioxidant activity. This study focuses on identifying variations in phenolic content among different genotypes and their interaction with environmental conditions to select varieties with high stability and consistent phenolic concentrations.

Forty native potato cultivars were evaluated to analyze the magnitude and nature of Genotype (G), Environment (E), and GxE interaction effects on phenolic compound concentrations in the tropical highlands of Peru, as well as to study the contribution of soil fertility to the phenolic content in potato tubers. The cultivars were grown in randomized complete block designs with three replications of one hill per plot in six sites in the central Peruvian Andes in 2010: Ccasapata (3765 masl), Sotopampa (3754 masl), Ccollpaccasa (4067 masl), Conayca (4178 masl), La Victoria (3265 masl), and Rangra (3323 masl). Fully matured tubers were harvested at 150 and 180 days and analyzed via spectrophotometry to determine their phenolic content. This analysis explored the effects of genetic and environmental factors on tuber quality.

Statistical analyses included ANOVA to assess differences between genotypes and environments, as well as the AMMI model (Additive Main Effects and Multiplicative Interaction) to study genotype stability and adaptability. This comprehensive approach provides critical information for breeding programs, strategies to conserve native varieties, and the development of cultivars with outstanding nutritional characteristics that meet market demands and contribute to agricultural biodiversity.'
"

	issues <- "
	Only 5 of the 6 sites named in the abstract (Rangra is absent) and 8 of the 40 cultivars are present in Results all; only Conayca and Sotopampa have Soil_analysis, dates, and source coordinates.
	No yield, fertilizer, or irrigation reported; Conayca exchangeable K (4.87 meq/100g) equals total bases (does not match cation sum) and is left as recorded.
	"

	notes <- "
	Uses sheet \"Results all\" (8 native potato cultivars x 5 locations x 3 field reps x 2 lab samples = 238 rows) rather than only the 2 Fieldbook sheets (Conayca/Mariscal Caceres and Sotopampa), which match Results all identically.
	Source coordinates, planting/harvest dates, plot layout, and 24 Soil_analysis variables from the two site workbooks are joined to Conayca and Sotopampa; the other 3 sites (La Victoria, Ccasapata, Ccollpaccasa) use abstract elevations and gazetteer coordinates (geo_from_source = FALSE).
	Results all defines CFT = total phenolics, AT = total anthocyanins, Chlo acid = chlorogenic acid, Trip = tryptophan, Ac. Caf. = caffeic acid, and Ant. Cap = antioxidant capacity (all mg/100 g DW).
	Soil_analysis: NITR (blank unit cell) is % (0.60% at 10.28% SOM, 0.13% at 2.28% SOM; C:N ~10), converted to mg/kg (* 10000) for soil_N_total; CaCO3 (%) * 10 = g/kg; \"Lime\" is silt.
	Not processed: Fieldbook *_FW columns (redundant DW * DM / 100; Sotopampa Trip_FW also has a formula error referencing CH_FW), Summary by clone, empty Weather_data, Var List, Data_dictionary, Crop_management (vine killing without product), soil soluble ions (blank units), soil admin codes.
	"

	uri <- "doi:10.21223/FH5RX0"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP; Yanapai",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield_moisture;tuber_phenolics_dw_;tuber_anthocyanin_dw_;tuber_chlorogenic_dw_;tuber_tryptophan_dw_;tuber_caffeic_dw_;tuber_antioxidant_capacity_dw_",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	num <- function(x) {
		z <- trimws(as.character(x))
		# "n.d" (not detected, e.g. anthocyanin in yellow-fleshed Runtu) set to 0
		z[tolower(z) == "n.d"] <- "0"
		z[!nzchar(z) | z == "NA"] <- NA_character_
		as.numeric(z)
	}
	one <- function(sheet, name) {
		hit <- sheet$Value[trimws(as.character(sheet$Factor)) == name]
		if (length(hit) == 0) return(NA_character_)
		x <- hit[1]
		if (inherits(x, "POSIXt") || inherits(x, "Date")) return(format(x, "%Y-%m-%d"))
		trimws(as.character(x))
	}
	soil_val <- function(soil, abbrev) {
		hit <- soil$Data1[trimws(as.character(soil$Abbreviture)) == abbrev]
		if (length(hit) == 0) return(NA_real_)
		num(hit[1])
	}

	f_mrs <- ff[basename(ff) == "TPHE200911_MRSCAC_Stability_Field.xls"]
	f_sot <- ff[basename(ff) == "TPHE200912_SOTOP_Stability_Field.xls"]

	# Read full 5-site phenolic dataset from sheet "Results all"
	ra <- as.data.frame(carobiner::read.excel(f_mrs, sheet="Results all", col_names=FALSE, col_types="text"))
	ra <- ra[5:nrow(ra), ]
	clean <- function(x) {
		x <- gsub("\u00a0", " ", as.character(x), fixed=TRUE)
		x <- trimws(x)
		x[!nzchar(x) | x == "NA"] <- NA_character_
		x
	}
	fill_down <- function(v) {
		v <- clean(v)
		for (i in seq_along(v)) {
			if (is.na(v[i]) && i > 1L) v[i] <- v[i - 1L]
		}
		v
	}
	cip_num <- fill_down(ra[[3]])
	vname <- fill_down(ra[[4]])
	vname <- gsub("\\s+-\\s*", "-", vname)
	loc_raw <- clean(ra[[5]])
	lab_code <- num(ra[[6]])
	# Field rep is encoded in the tenth digit of Lab-code (e.g. 4171.1 -> 1, 4171.2 -> 2, 4171.3 -> 3)
	field_rep <- as.integer(round((lab_code - floor(lab_code)) * 10))
	field_rep[field_rep < 1L | field_rep > 3L] <- NA_integer_

	d <- data.frame(
		site_key_ = loc_raw,
		variety_code = paste0("CIP", cip_num),
		variety = vname,
		treatment = vname,
		rep = field_rep,
		lab_sample_ = as.integer(num(ra[[8]])),
		yield_moisture = 100 - num(ra[[15]]),
		tuber_phenolics_dw_ = num(ra[[9]]),
		tuber_anthocyanin_dw_ = num(ra[[10]]),
		tuber_chlorogenic_dw_ = num(ra[[11]]),
		tuber_tryptophan_dw_ = num(ra[[12]]),
		tuber_caffeic_dw_ = num(ra[[13]]),
		tuber_antioxidant_capacity_dw_ = num(ra[[14]])
	)
	d <- d[!is.na(d$site_key_), ]

	# Extract site metadata, plot design, and Soil_analysis from the two detailed site workbooks
	site_meta <- function(f, site_key) {
		r1 <- carobiner::read.excel(f, sheet="Minimal")
		r2 <- carobiner::read.excel(f, sheet="Installation")
		r5 <- carobiner::read.excel(f, sheet="Soil_analysis")
		tex <- trimws(as.character(r5$Data1[trimws(as.character(r5$Abbreviture)) == "STEX"]))
		texture <- c("Franco arenoso"="sandy loam", "Franco"="loam")
		if (!tex %in% names(texture)) stop("unexpected soil texture: ", tex)
		sdate_raw <- r5$Data1[trimws(as.character(r5$Abbreviture)) == "SDATE"]
		sdate <- if (length(sdate_raw) > 0 && !is.na(sdate_raw[1])) {
			if (inherits(sdate_raw[1], "POSIXt") || inherits(sdate_raw[1], "Date")) {
				format(sdate_raw[1], "%Y-%m-%d")
			} else {
				trimws(as.character(sdate_raw[1]))
			}
		} else {
			NA_character_
		}
		data.frame(
			site_key_ = site_key,
			country = one(r1, "Country"),
			adm1 = one(r1, "Admin1"),
			adm2 = one(r1, "Admin2"),
			adm3 = one(r1, "Admin3"),
			location = one(r1, "Locality"),
			elevation = num(one(r1, "Elevation")),
			latitude = num(one(r1, "Latitude")),
			longitude = num(one(r1, "Longitude")),
			geo_from_source = TRUE,
			geo_uncertainty = NA_real_,
			geo_source = NA_character_,
			planting_date = one(r1, "Begin date"),
			harvest_date = one(r1, "End date"),
			trial_id = paste(one(r1, "Site short name"), substr(one(r1, "Begin date"), 1, 4), sep="_"),
			plot_area = num(one(r2, "Plot size (m2)")),
			plant_spacing = num(one(r2, "Distance between plants (m)")) * 100,
			row_spacing = num(one(r2, "Distance between rows (m)")) * 100,
			seed_density = num(one(r2, "Planting density (plants/Ha)")),
			soil_sample_date = sdate,
			soil_pH = soil_val(r5, "SOILPH"),
			soil_EC = soil_val(r5, "SOILEC"),
			soil_CaCO3 = soil_val(r5, "CACO3") * 10,
			soil_SOM = soil_val(r5, "ORGM"),
			soil_N_total = soil_val(r5, "NITR") * 10000,
			soil_P = soil_val(r5, "PHOS"),
			soil_K = soil_val(r5, "POT"),
			soil_sand = soil_val(r5, "SAND"),
			soil_silt = soil_val(r5, "LIME"),
			soil_clay = soil_val(r5, "CLAY"),
			soil_texture = unname(texture[tex]),
			soil_CEC = soil_val(r5, "SCEC"),
			soil_Ca_exch = soil_val(r5, "EXCA2"),
			soil_Mg_exch = soil_val(r5, "EXMG2"),
			soil_K_exch = soil_val(r5, "EXK"),
			soil_Na_exch = soil_val(r5, "EXNA"),
			soil_ex_acidity = soil_val(r5, "AL3H"),
			soil_BS = soil_val(r5, "BSAT"),
			soil_Fe = soil_val(r5, "SOILFE"),
			soil_Cu = soil_val(r5, "SOILCU"),
			soil_Zn = soil_val(r5, "SOILZN"),
			soil_B = soil_val(r5, "SOILB"),
			soil_Mn = soil_val(r5, "SOILMN")
		)
	}
	sm1 <- site_meta(f_mrs, "Conayca")
	sm2 <- site_meta(f_sot, "Sotopampa")
	# Other 3 sites from Results all: elevations from abstract, coordinates from gazetteer/CIP literature
	# Ccasapata (12d43'26.5"S, 74d45'6.8"W) and Ccollpaccasa (Yauli district, Huancavelica); La Victoria (CIP Huancayo)
	sm_other <- data.frame(
		site_key_ = c("La Victoria", "Cassapata", "Collpacassa"),
		country = "Peru",
		adm1 = c("Junín", "Huancavelica", "Huancavelica"),
		adm2 = c("Huancayo", "Huancavelica", "Huancavelica"),
		adm3 = c("El Tambo", "Yauli", "Yauli"),
		location = c("La Victoria", "Ccasapata", "Ccollpaccasa"),
		elevation = c(3265, 3765, 4067),
		latitude = c(-12.0264, -12.7240, -12.7712),
		longitude = c(-75.2449, -74.7519, -74.8514),
		geo_from_source = FALSE,
		geo_uncertainty = c(2000, 5000, 10000),
		geo_source = "gazetteer",
		planting_date = "2009",
		harvest_date = "2010",
		trial_id = c("LAVIC_2009", "CCASA_2009", "CCOLL_2009")
	)
	for (cn in setdiff(names(sm1), names(sm_other))) sm_other[[cn]] <- NA
	sm_other <- sm_other[, names(sm1)]
	sm <- rbind(sm1, sm2, sm_other)

	d <- merge(d, sm, by="site_key_", all.x=TRUE, sort=FALSE)
	d$site_key_ <- NULL
	d$crop <- "potato"
	d$is_survey <- FALSE
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
