# R script for "carob"
# license: GPL (>=3)

## NOTES
# Only 2 of the 6 sites named in the abstract (Mariscal Caceres/Conayca and Sotopampa) are in the raw files; Sotopampa workbook elevation (3730 m) is used over the abstract (3754 m).
# All *_FW columns are omitted as DW * DM / 100 (Sotopampa Trip_FW also has a formula error referencing CH_FW); AntCap_DW (400-1060) is kept separate from dictionary's antheraxanthin (ug/100g, max 100).
# Soil_analysis: NITR (blank unit cell) is % (0.60% at 10.28% SOM, 0.13% at 2.28% SOM; C:N ~10), converted to mg/kg (* 10000) for soil_N_total; CaCO3 (%) * 10 = g/kg; "Lime" is silt.

## ISSUES
# Four of the six sites named in the abstract are absent from raw files; no yield, fertilizer, or irrigation reported.
# Conayca exchangeable K (4.87 meq/100g) equals total bases (does not match cation sum), and some CH_DW/TP_DW values exceed dictionary's 100 mg/100g limit; left as recorded.

## NEW VARIABLES
# lab_sample_: laboratory sample number (1 or 2) for the same plot.
# tuber_chlorogenic_dw_: chlorogenic acid, mg/100 g dry weight.
# tuber_caffeic_dw_: caffeic acid, mg/100 g dry weight.
# tuber_tryptophan_dw_: tryptophan, mg/100 g dry weight.
# tuber_TP_dw_: total phenolics on a chlorogenic-acid basis (dry weight; unit unstated on dictionary scale row).
# tuber_TA_dw_: TA column (dry weight; unnamed in dictionary).
# antcap_dw_: AntCap column (dry weight; see NOTES for antheraxanthin conflict).

## NOT PROCESSED
# Summary by clone, Results all, empty Weather_data, Var List, Data_dictionary, Crop_management (vine killing without product), soil soluble ions (blank units), soil admin codes.


carob_script <- function(path) {

"
Dataset for: Stability analysis for nutritional contents (phenolics) on 40 native potato cultivars -2009

'The analysis of phenolic content in potato cultivars aims to evaluate their nutritional quality and potential as a source of bioactive compounds, known for their health benefits such as antioxidant activity. This study focuses on identifying variations in phenolic content among different genotypes and their interaction with environmental conditions to select varieties with high stability and consistent phenolic concentrations.

Forty native potato cultivars were evaluated to analyze the magnitude and nature of Genotype (G), Environment (E), and GxE interaction effects on phenolic compound concentrations in the tropical highlands of Peru, as well as to study the contribution of soil fertility to the phenolic content in potato tubers. The cultivars were grown in randomized complete block designs with three replications of one hill per plot in six sites in the central Peruvian Andes in 2010: Ccasapata (3765 masl), Sotopampa (3754 masl), Ccollpaccasa (4067 masl), Conayca (4178 masl), La Victoria (3265 masl), and Rangra (3323 masl). Fully matured tubers were harvested at 150 and 180 days and analyzed via spectrophotometry to determine their phenolic content. This analysis explored the effects of genetic and environmental factors on tuber quality.

Statistical analyses included ANOVA to assess differences between genotypes and environments, as well as the AMMI model (Additive Main Effects and Multiplicative Interaction) to study genotype stability and adaptability. This comprehensive approach provides critical information for breeding programs, strategies to conserve native varieties, and the development of cultivars with outstanding nutritional characteristics that meet market demands and contribute to agricultural biodiversity.'
"

	uri <- "doi:10.21223/FH5RX0"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield_moisture;tuber_chlorogenic_dw_;tuber_caffeic_dw_;tuber_tryptophan_dw_;tuber_TP_dw_",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 72,
		carob_effort = 0
	)

	num <- function(x) as.numeric(as.character(x))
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

	f1 <- ff[basename(ff) %in% c("TPHE200911_MRSCAC_Stability_Field.xls", "TPHE200912_SOTOP_Stability_Field.xls")]
	parts <- lapply(f1, function(f) {
		r1 <- carobiner::read.excel(f, sheet="Minimal")
		r2 <- carobiner::read.excel(f, sheet="Installation")
		r3 <- carobiner::read.excel(f, sheet="Material List")
		r4 <- carobiner::read.excel(f, sheet="Fieldbook")
		r5 <- carobiner::read.excel(f, sheet="Soil_analysis")

		code <- trimws(as.character(r3[["Institutional number"]]))
		vname <- gsub("\u00a0", " ", as.character(r3[["Clone or variety name"]]), fixed=TRUE)
		vname <- trimws(vname)
		vname[!nzchar(vname)] <- NA_character_
		alias <- data.frame(variety_code=code, variety=vname)
		alias <- alias[!duplicated(alias$variety_code), ]

		r4$variety_code <- trimws(as.character(r4$INSTN))
		r4 <- merge(r4, alias, by="variety_code", all.x=TRUE)
		r4$variety[is.na(r4$variety)] <- r4$variety_code[is.na(r4$variety)]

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
			variety_code = r4$variety_code,
			variety = r4$variety,
			treatment = r4$variety,
			rep = as.integer(r4$REP),
			plot_id = as.character(r4$PLOT),
			lab_sample_ = as.integer(r4$Sample),
			country = one(r1, "Country"),
			adm1 = one(r1, "Admin1"),
			adm2 = one(r1, "Admin2"),
			adm3 = one(r1, "Admin3"),
			location = one(r1, "Locality"),
			elevation = num(one(r1, "Elevation")),
			latitude = num(one(r1, "Latitude")),
			longitude = num(one(r1, "Longitude")),
			planting_date = one(r1, "Begin date"),
			harvest_date = one(r1, "End date"),
			trial_id = paste(one(r1, "Site short name"), substr(one(r1, "Begin date"), 1, 4), sep="_"),
			plot_area = num(one(r2, "Plot size (m2)")),
			plant_spacing = num(one(r2, "Distance between plants (m)")) * 100,
			row_spacing = num(one(r2, "Distance between rows (m)")) * 100,
			seed_density = num(one(r2, "Planting density (plants/Ha)")),
			yield_moisture = 100 - num(r4$DM),
			tuber_TP_dw_ = num(r4$TP_DW),
			tuber_TA_dw_ = num(r4$TA_DW),
			tuber_chlorogenic_dw_ = num(r4$CH_DW),
			tuber_tryptophan_dw_ = num(r4$Trip_DW),
			tuber_caffeic_dw_ = num(r4$CafAc_DW),
			antcap_dw_ = num(r4$AntCap_DW),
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
	})

	d <- do.call(rbind, parts)
	d$crop <- "potato"
	d$geo_from_source <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d)
}
