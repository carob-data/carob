# R script for "carob"
# license: GPL (>=3)

## NOTES
# ASC_DW is omitted as redundant (equals ASC_FW * 100 / DM identically across all six sites).
# Installation sheet specifies 10 plants / 2.7 m2 per plot (abstract states one hill per plot); soil "Lime" (Spanish limo) sums to 100% with sand and clay and is mapped to soil_silt.
# Ccollpaccasa longitude -14.75289 in Minimal is a 1-digit typo (Atlantic Ocean), corrected to -74.75289 (geo_from_source = FALSE).

## ISSUES
# No tuber yield, fertilizer rate, or irrigation statement.
# Abstract states 2010 trials, but Crop_management planting dates are Nov-Dec 2009 (harvest 2010).
# La Victoria has no field history; Mariscal Caceres locality is named Conayca in the abstract.
# Rangra elevation is 4105 m in the Minimal sheet but 3323 m in the abstract; the Minimal value is kept.

## NOT PROCESSED
# Weather_data (empty) and original 30-minute temperature/humidity sheets (no rainfall).
# Summary by clone, laboratory layout sheets, Code Laboratory, and Dictionary_VitaminC.xls.
# Soluble cations/anions (Ca, Mg, K, Na, Cl, carbonate, bicarbonate, nitrate, sulfate, phosphate) in Soil_analysis.


carob_script <- function(path) {

"
Dataset for: Stability analysis for nutritional contents (Vitamin C) on 40 native potato cultivars

Breeding efforts for enriching potato tubers with more Zn and Fe are in progress at the International Potato Center (CIP). Knowledge of genotype by environment interaction effects on the micronutrient concentrations of different genotypes is needed to identify cultivars that show high and stable concentrations and to inform breeding and selection schemes. Stability analysis for micronutrient content has been applied to biofortification and varietal dissemination strategies. Forty native potato cultivars were evaluated to: assess the magnitude and nature of Genotype (G), Environment (E), and GxE interaction effects for Vitamin C (Ascorbic Acid) in the tropical highlands of Peru and study the contribution of soil fertility to the micronutrient content of potato tubers. Tubers were taken from plots grown in randomized complete block designs with three replications of one hill per plot in each of 6 sites of the central Peruvian Andes in 2010: Ccasapata (3765 m.a.s.l); Sotopampa (3754 m.a.s.l); Ccollpaccasa (4067 m.a.s.l); Conayca (4178 m.a.s.l), la Victoria (3265 m.a.s.l) and Rangra (3323 m.a.s.l). Well-matured tubers were harvested at 150 and 180 days. Samples were prepared and analysed for ascorbic acid concentrations (AA) by the spectrophotometric method of Egoville (Burgos et al., 2009). Statistical analyses were performed using SAS software (SAS. 2003). ANOVA was performed using combined data for all environments. The Additive Main Effects and Multiplicative Interaction model (AMMI) was used for studying Genotype X Enviroment interaction, examining genotypic yield stability and adaptation (Crossa et al., 2002).
"

notes <- "
	The tubers are from the same plots as in doi:10.21223/P3/FHUVF9, that has the yields.
"

	uri <- "doi:10.21223/P3/NIZ8AG"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=6,
		data_organization = "CIP",
		publication = NA,
		related_to = "agronomy:doi_10.21223_P3_FHUVF9",
		project = NA,
		design = "Randomized Complete Block Design (RCBD)",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "vitamin_C;yield_moisture",
		notes = NA,
		carob_contributor = "Maryam Yahya",
		carob_date = "2026-12-07",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 95,
		carob_effort = 1
	)

	clean <- function(x) {
		x <- gsub("\u00a0", " ", as.character(x), fixed=TRUE)
		x <- trimws(x)
		x[!nzchar(x)] <- NA_character_
		x
	}
	crop_name <- function(x) {
		x <- tolower(trimws(x))
		m <- c(cebada="barley", cabada="barley", haba="faba bean", papa="potato", descanso="none")
		if (x %in% names(m)) unname(m[[x]]) else x
	}

	one <- function(f) {
		r <- carobiner::read.excel(f, sheet="Fieldbook")
		r1 <- carobiner::read.excel(f, sheet="Minimal")
		r2 <- carobiner::read.excel(f, sheet="Installation")
		r3 <- carobiner::read.excel(f, sheet="Crop_management")
		bn <- basename(f)
		mat_sheet <- if (grepl("RANGR", bn)) "Material-list" else "Material List"
		soil_sheet <- if (grepl("RANGR", bn)) "Soil-analysis" else "Soil_analysis"
		r4 <- carobiner::read.excel(f, sheet=mat_sheet)
		r5 <- carobiner::read.excel(f, sheet=soil_sheet)
		v <- setNames(trimws(as.character(r1$Value)), trimws(r1$Factor))
		w <- setNames(trimws(as.character(r2$Value)), trimws(r2$Factor))
		soil <- function(code) {
			hit <- which(trimws(as.character(r5$Abbreviture)) == code)
			as.numeric(r5$Data1[hit[1]])
		}
		sdate <- clean(r5$Data1[trimws(as.character(r5$Abbreviture)) == "SDATE"][1])
		tex <- trimws(as.character(r5$Data1[trimws(as.character(r5$Abbreviture)) == "STEX"][1]))
		tex <- c(
			"Franco arcillosos"="clay loam",
			"Franco arcillosa"="clay loam",
			"Franco arenoso"="sandy loam",
			"Franco"="loam"
		)[tex]
		key <- clean(r4[["Institutional number"]])
		nm <- clean(r4[["Clone or variety name"]])
		instn <- clean(r$INSTN)
		i <- match(instn, key)
		variety <- nm[i]
		variety[is.na(variety)] <- instn[is.na(variety)]
		seasons <- c(
			"Field history cropping season t-5",
			"Field history cropping season t-4",
			"Field history cropping season t-3",
			"Field history cropping season t-2",
			"Field history cropping season t-1"
		)
		hist <- vapply(seasons, function(s) {
			val <- w[[s]]
			if (is.null(val) || is.na(val) || !nzchar(val)) NA_character_ else crop_name(val)
		}, "")
		rotation <- if (all(is.na(hist))) NA_character_ else paste(unname(hist[!is.na(hist)]), collapse=";")
		adm1 <- carobiner::fix_name(v[["Admin1"]], "title")
		if (adm1 == "Junin") adm1 <- "Junín"
		data.frame(
			trial_id = v[["Short name or Title"]],
			crop = "potato",
			variety = variety,
			variety_code = instn,
			treatment = variety,
			rep = as.integer(r$REP),
			plot_id = as.character(r$PLOT),
			vitamin_C = as.numeric(r$ASC_FW),
			yield_moisture = 100 - as.numeric(r$DM),
			plot_area = as.numeric(w[["Plot size (m2)"]]),
			plant_spacing = as.numeric(w[["Distance between plants (m)"]]) * 100,
			row_spacing = as.numeric(w[["Distance between rows (m)"]]) * 100,
			seed_density = 37037,
			previous_crop = unname(hist[5]),
			crop_rotation = rotation,
			country = v[["Country"]],
			adm1 = adm1,
			adm2 = carobiner::fix_name(v[["Admin2"]], "title"),
			adm3 = carobiner::fix_name(v[["Admin3"]], "title"),
			location = carobiner::fix_name(v[["Locality"]], "title"),
			elevation = as.numeric(v[["Elevation"]]),
			latitude = as.numeric(v[["Latitude"]]),
			longitude = as.numeric(v[["Longitude"]]),
			planting_date = as.character(as.Date(r3$Date[r3[["Intervention type"]] == "Planting"][1])),
			harvest_date = as.character(as.Date(r3$Date[r3[["Intervention type"]] == "Harvest"][1])),
			soil_sample_date = sdate,
			soil_pH = soil("SOILPH"),
			soil_SOM = soil("ORGM"),
			soil_N_total = soil("NITR") * 10000,
			soil_P = soil("PHOS"),
			soil_K = soil("POT"),
			soil_sand = soil("SAND"),
			soil_silt = soil("LIME"),
			soil_clay = soil("CLAY"),
			soil_texture = as.character(unname(tex)),
			soil_EC = soil("SOILEC"),
			soil_CaCO3 = soil("CACO3") * 10,
			soil_CEC = soil("SCEC"),
			soil_Ca_exch = soil("EXCA2"),
			soil_Mg_exch = soil("EXMG2"),
			soil_K_exch = soil("EXK"),
			soil_Na_exch = soil("EXNA"),
			soil_BS = soil("BSAT"),
			soil_Fe = soil("SOILFE"),
			soil_Cu = soil("SOILCU"),
			soil_Zn = soil("SOILZN"),
			soil_B = soil("SOILB"),
			soil_Mn = soil("SOILMN"),
			on_farm = FALSE,
			is_survey = FALSE,
			yield_part = "tubers",
			irrigated = NA,
			N_fertilizer = as.numeric(NA),
			P_fertilizer = as.numeric(NA),
			K_fertilizer = as.numeric(NA),
			geo_from_source = TRUE
		)
	}

	files <- c(
		"TVIT200911_CCASAP_Stability_Field.xls",
		"TVIT200911_CCOLL_Stability_Field.xls",
		"TVIT200911_LAVICT_Stability_Field.xls",
		"TVIT200911_MRSCAC_Stability_Field.xls",
		"TVIT200911_RANGR_Stability_Field.xls",
		"TVIT200912_SOTOP_Stability_Field.xls"
	)
	d <- do.call(rbind, lapply(files, function(bn) one(ff[basename(ff) == bn])))
	# Fix workbook typo: Ccollpaccasa longitude -14.75289 (Atlantic) -> -74.75289
	i_cc <- !is.na(d$longitude) & abs(d$longitude - (-14.75289)) < 0.01
	d$longitude[i_cc] <- -74.75289
	d$geo_from_source[i_cc] <- FALSE
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d, notes=notes)
}
