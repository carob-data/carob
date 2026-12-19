# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# protein_yield: harvested crop grain/seed protein yield (kg/ha)

carob_script <- function(path) {

"
Sustainability, productivity, profitability and nutritional diversity of six cropping systems under conservation agriculture: a long term study in eastern India.

Intensive rice-wheat under conventional tillage is the main system of the Eastern Gangetic Plains. This workbook reports kharif, rabi, and whole-system maize-equivalent yield, rainfall, labour, costs, returns, water, and protein for six cropping systems and three tillage methods.
"

	issues <- "
	In 2018-19, the workbook's maize-equivalent yield and gross return (crop_value) columns retain 2017-18 MSPs for maize (14.25 vs 17.0 INR/kg), soybean (30.0 vs 34.0), brown mustard (40.0 vs 42.0), chickpea (44.0 vs 46.2), and MW wheat (17.35 vs 18.4), and 2017-18 soybean used 30.0 vs 30.5 INR/kg; reported maize_equivalent_yield, crop_value, and net_benefit are kept verbatim while crop yield is recovered via protein_yield / protein_fraction (Table 2), which matches MEY * MSP_maize / MSP_crop identically in 2013-14 to 2017-18 and matches published grain yields in Table 3 and Supplementary Table 3 across all 6 years (except ZT chickpea 2013-14 and 2014-15: 1.40 t/ha from both workbook MEY and protein vs 1.29 and 1.31 t/ha in Supplementary Table 3).
	Table 1 lists BAU recommended NPK doses (e.g. 120:60:40, 150:90:60 kg/ha) with footnote 'NPK: nitrogen, phosphorus, potassium' without explicitly stating oxide form; P2O5/2.29 and K2O/1.2051 conversion was applied per Indian BAU RDF convention (verify whether elemental or oxide rates were intended).
	Table 1 and Section 2.3 disagree on whether pre-emergence herbicides were applied in CT plots; herbicide products and rates are omitted.
	"

	notes <- "
	Long-term conservation-agriculture cropping-system trial (2013-14 to 2018-19, 6 years x 2 seasons) at Bihar Agricultural University, Sabour, Bhagalpur, Bihar, India (Dutta et al. 2023, Agricultural Systems 207:103641).
	Site, coordinates (25d15'40\"N, 87d2'42\"E), 37 m elevation, RCBD, 48 m2 plots, clay loam soil (0-30 cm), crop varieties, seed rates, flat-plot row/plant spacings (NA on permanent raised beds with 67.5 cm furrow-to-furrow beds), fertilizer rates/products, residue retention (30% in ZT and PB from 2013-14 rabi onwards; 0% in CT and initial 2013-14 kharif after uniform ploughing), yield moisture contents (14% maize/rice, 12% wheat/chickpea, 10% soybean/brown mustard), and Government of India MSPs (Supplementary Table 1; 1 USD = 74 INR) come from the bundled PDF and supplementary Word document.
	Single-crop grain/seed yield (kg/ha) is recovered from protein_yield / grain_protein_fraction (Eq. 2, Table 2 / Longvah et al. 2017: maize 8.80%, paddy rice 7.02% = 0.8*7.9 + 0.2*3.5, wheat 10.59%, brown mustard 19.51%, chickpea 18.77%, soybean 35.58%), avoiding the 2018-19 MSP formula error in the workbook's MEY column; verified to 0.00-0.01 t/ha against all 21 cells of Table 3 and Supplementary Table 3.
	irrigation_amount (mm) computed as Input water (R + I) minus Rainfall received (Eq. 3); irrigated set to irrigation_amount > 0.
	Cost, gross return, and net return headers say Rs/ha, but Table 5 of the bundled paper confirms values are in USD/ha (1 USD = 74 INR); mapped to variable_cost, crop_value, and net_benefit, with crop_price = MSP_INR / 74 (USD/kg).
	ZnSO4 (25 kg/ha basally in cereal crops during 2013-14 to 2015-16) is noted in fertilizer_type; Zn_fertilizer omitted because hydrate form is unstated.
	MISSING: harvest_date (not reported in workbook), plot-level total biomass (only 6-year pooled means reported in Table 3).
	NOT PROCESSED: redundant derived columns (Input water = rain + irrigation_amount; B:C Ratio = crop_value / variable_cost; Iwp = MEY-based water productivity for non-rice crops and grain-based for rice; annual System columns = exact sums of kharif + rabi), Year index (Year1 stored in trial_id and planting_date), empty Sheet3, bundled paper PDF and supplementary Word file.
	"

	uri <- "hdl:11529/10548911"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT; BAUB; CSIRO",
		publication = "doi:10.1016/j.agsy.2023.103641",
		project = "SRFSI",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "land_prep_method;crop_rotation",
		response_vars = "yield;maize_equivalent_yield;protein_yield;crop_value;net_benefit",
		carob_contributor = "Blessing Dzuda",
		carob_date = "2026-12-15",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 95,
		carob_effort = 7
	)

	f <- ff[basename(ff) == "Cropping systems_CA data_Dutta.xlsx"]
	r <- carobiner::read.excel(f, sheet = "Data", fix_names = TRUE)

	# Lookup maps from paper (Table 1, Table 2, Section 2.1-2.4)
	lp_map <- c(ZT = "none", PB = "permanent beds", CT = "conventional")
	rot_map <- c(
		RW = "rice;wheat",
		MW = "maize;wheat",
		MM = "maize;maize",
		MMus = "maize;brown mustard",
		MC = "maize;chickpea",
		SM = "soybean;maize"
	)
	kh_crop <- c(RW = "rice", MW = "maize", MM = "maize", MMus = "maize", MC = "maize", SM = "soybean")
	ra_crop <- c(RW = "wheat", MW = "wheat", MM = "maize", MMus = "brown mustard", MC = "chickpea", SM = "maize")

	# Kharif season (June-Oct)
	d1 <- data.frame(
		year1 = trimws(r$Year1),
		cs = trimws(r$CS),
		tillage = trimws(r$Tillage),
		season = "kharif",
		crop = unname(kh_crop[trimws(r$CS)]),
		rep = as.integer(r$Replication),
		#maize_equivalent_yield = r$Kharif.Maize.Equivalent.yld.t.ha * 1000,
		protein_yield = r$Kharif.Protein.content.t.ha * 1000,
		rain = r$Rainfall.received.Kharif,
		irrigation_amount = r$Input.water.mm.R.I.Kharif - r$Rainfall.received.Kharif,
		labour = r$Kharif.labour.MD,
		variable_cost = r$Kharif.Cost.of.Production.Rs.ha,
		crop_value = r$Kharif.Gross.Return.Rs.ha,
		net_benefit = r$Kharif.Net.Return.Rs.ha
	)

	# Rabi season (Nov-April)
	d2 <- data.frame(
		year1 = trimws(r$Year1),
		cs = trimws(r$CS),
		tillage = trimws(r$Tillage),
		season = "rabi",
		crop = unname(ra_crop[trimws(r$CS)]),
		rep = as.integer(r$Replication),
		#maize_equivalent_yield = r$Rabi.Maize.Equivalent.yld.t.ha * 1000,
		protein_yield = r$Rabi.Protein.content.t.ha * 1000,
		rain = r$Rainfall.received.Rabi,
		irrigation_amount = r$Input.water.mm.R.I.Rabi - r$Rainfall.received.Rabi,
		labour = r$Rabi.labour.MD,
		variable_cost = r$Rabi.Cost.of.Production.Rs.ha,
		crop_value = r$Rabi.Gross.Return.Rs.ha,
		net_benefit = r$Rabi.Net.Return.Rs.ha
	)

	d <- rbind(d1, d2)
	d <- d[!is.na(d$tillage) & !is.na(d$cs), ]

	# Recover plot-level grain/seed yield (kg/ha) via Eq. 2 & Table 2 (Longvah et al. 2017)
	# Paddy rice protein = 0.8 * 7.9% (milled rice) + 0.2 * 3.5% (husk) = 7.02%
	prot_frac <- c(
		maize = 0.0880,
		rice = 0.0702,
		wheat = 0.1059,
		"brown mustard" = 0.1951,
		chickpea = 0.1877,
		soybean = 0.3558
	)
	d$yield <- round(d$protein_yield / unname(prot_frac[d$crop]), 1)
	d$yield_part <- ifelse(d$crop %in% c("rice", "maize", "wheat"), "grain", "seed")
	moist_map <- c(maize = 14, rice = 14, wheat = 12, chickpea = 12, soybean = 10, "brown mustard" = 10)
	d$yield_moisture <- unname(moist_map[d$crop])

	# Government of India MSPs (INR/kg) from Supplementary Table 1 -> USD/kg (1 USD = 74 INR)
	msp <- data.frame(
		year1 = rep(c("2013-14", "2014-15", "2015-16", "2016-17", "2017-18", "2018-19"), 6),
		crop = rep(c("rice", "wheat", "maize", "brown mustard", "chickpea", "soybean"), each = 6),
		msp_inr = c(
			13.0, 13.6, 14.1, 14.7, 15.5, 17.45,
			14.0, 14.5, 15.25, 16.25, 17.35, 18.4,
			13.0, 13.0, 13.25, 13.65, 14.25, 17.0,
			30.5, 31.0, 33.5, 37.0, 40.0, 42.0,
			31.0, 31.75, 34.25, 40.0, 44.0, 46.2,
			25.0, 25.0, 26.0, 27.75, 30.5, 34.0
		)
	)
	msp$crop_price <- round(msp$msp_inr / 74, 4)
	d <- merge(d, msp[, c("year1", "crop", "crop_price")], by = c("year1", "crop"), all.x = TRUE)
	d$currency <- "USD"

	# Trial, plot, site, and treatment metadata (Methods Section 2.1-2.2)
	d$country <- "India"
	d$adm1 <- "Bihar"
	d$adm2 <- "Bhagalpur"
	d$location <- "Sabour"
	d$site <- "Bihar Agricultural University"
	d$latitude <- 25.2611
	d$longitude <- 87.0450
	d$elevation <- 37
	d$geo_from_source <- TRUE
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$soil_texture <- "clay loam"
	d$plot_area <- 48

	d$trial_id <- paste(d$year1, d$season, sep = "_")
	d$plot_id <- paste(d$rep, d$tillage, d$cs, sep = "_")
	d$planting_date <- substr(d$year1, 1, 4)
	d$land_prep_method <- unname(lp_map[d$tillage])
	d$crop_rotation <- unname(rot_map[d$cs])

	# Prior to 2013 kharif the field was under conventional rice-wheat (Section 2.2)
	d$previous_crop <- ifelse(
		d$season == "rabi",
		unname(kh_crop[d$cs]),
		ifelse(d$year1 == "2013-14", "wheat", unname(ra_crop[d$cs]))
	)

	# ~30% anchored residue retained in ZT & PB after each crop; 0% in CT and initial 2013 kharif (Table 1)
	d$residue_prevcrop_used <- d$tillage %in% c("ZT", "PB") & !(d$year1 == "2013-14" & d$season == "kharif")
	d$previous_crop_residue_perc <- ifelse(d$residue_prevcrop_used, 30, 0)

	# Varieties, seed rates, spacing, and planting method (Table 1)
	early_yrs <- d$year1 %in% c("2013-14", "2014-15")
	d$variety <- NA_character_
	d$variety[d$crop == "rice"] <- "Susk Samrat"
	d$variety[d$crop == "maize" & d$season == "kharif"] <- "DHM 117"
	d$variety[d$crop == "maize" & d$season == "rabi" & early_yrs] <- "Pioneer 3396"
	d$variety[d$crop == "maize" & d$season == "rabi" & !early_yrs] <- "Pioneer 3522"
	d$variety[d$crop == "soybean"] <- "Birsa Soybean-1"
	d$variety[d$crop == "wheat" & early_yrs] <- "HD 2733"
	d$variety[d$crop == "wheat" & !early_yrs] <- "HD 2967"
	d$variety[d$crop == "brown mustard"] <- "Rajendra Suphalam"
	d$variety[d$crop == "chickpea"] <- "JG 14"

	sr_map <- c(rice = 25, maize = 20, soybean = 75, wheat = 100, "brown mustard" = 4, chickpea = 60)
	d$seed_rate <- unname(sr_map[d$crop])

	# Flat-plot row and plant spacings (cm); NA for PB raised beds (Table 1 footnote 1)
	rs_map <- c(rice = 20, maize = 60, soybean = 30, wheat = 20, "brown mustard" = 30, chickpea = 30)
	ps_map <- c(rice = NA, maize = 20, soybean = 10, wheat = NA, "brown mustard" = 10, chickpea = 10)
	d$row_spacing <- ifelse(d$tillage == "PB", NA_real_, unname(rs_map[d$crop]))
	d$plant_spacing <- ifelse(d$tillage == "PB", NA_real_, unname(ps_map[d$crop]))
	d$plant_spacing[d$crop == "rice" & d$tillage == "CT"] <- 15

	d$planting_method <- ifelse(d$crop == "rice" & d$tillage == "CT", "transplanting", "direct seeding")
	d$irrigated <- d$irrigation_amount > 0

	# BAU recommended fertilizer doses (Table 1; P2O5 / 2.29 and K2O / 1.2051 -> elemental kg/ha)
	fert <- data.frame(
		season = c("kharif", "kharif", "kharif", "rabi", "rabi", "rabi", "rabi"),
		crop = c("rice", "maize", "soybean", "wheat", "maize", "brown mustard", "chickpea"),
		N_fertilizer = c(120, 120, 20, 120, 150, 80, 20),
		P_fertilizer = round(c(60, 60, 80, 60, 90, 40, 50) / 2.29, 1),
		K_fertilizer = round(c(40, 40, 40, 40, 60, 40, 0) / 1.2051, 1)
	)
	d <- merge(d, fert, by = c("season", "crop"), all.x = TRUE)

	# Cereal fertilizer products from Section 2.3 (ZnSO4 applied basally in years 1-3)
	is_cereal <- d$crop %in% c("rice", "maize", "wheat")
	yr1_3 <- d$year1 %in% c("2013-14", "2014-15", "2015-16")
	d$fertilizer_type <- ifelse(is_cereal, ifelse(yr1_3, "urea; DAP; KCl; ZnSO4", "urea; DAP; KCl"), NA_character_)

	# One manual weeding in all crops (Section 2.3)
	d$weeding_times <- 1L
	d$weeding_method <- "manual"

	d$year1 <- d$cs <- d$tillage <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
