# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# disease: eyespot (foot rot of wheat, Oculimacula spp.)
# pest_species: slug

carob_script <- function(path) {

"Data of on-farm assessment of cropping practices in a 'one health' perspective, Winter wheat, France

Data measured in 44 farms covering a range of cropping practices, soil and production parameters under contrasted types of crop management: conventional and conservation agriculture. Eighty-six winter wheat fields located in Northwestern France were monitored for two growing seasons (2021/2022 and 2022/2023). The dataset encompasses data about cropping practices (tillage, soil cover, rotation, pesticides use, nutrition), soils (chemical, biological and physical parameters, including texture), and grain production (nutritional, technological and sanitary indicators)."

	issues <- "
	Grain moisture (ExpHumid_n) is not described in the codebook. It was assumed that it is for the measured yield.
	The measured yield is on average 23% higher than the yield reported by the farmers, but they are well correlated.
	The depth of the soil samples is not given in the codebook.
	For the control zones, only the absence of fungicides is certain. Insecticides were omitted in some of them.
	Variety has all varieties of the farm for that year, and it is not always clear if they were mixed in the field.
	Field 11_CA_2022_P has only 0.7 kg/ha of mineral N, but this agrees with its N efficiency and low emissions.
	Slugs and leaf beetles were scored together. The severity is for both.
	"

	notes <- "
	Records are for fields (zone P), and for zones without fungicides (zone C) in 25 of the fields of 2023.
	The control zones have the coordinates and size of the field that they are in.
	Yield and seed weight of two control zones (1_CA and 20_CA) are copies of those of the field and were set to NA.
	Yield is measured with a ring at three points in the field. The yield reported by the farmer is in yield_farmer.
	Land preparation: 0=ploughing, 1=conventional (heavy), 2=reduced (light) tillage, and 3=none (direct seeding).
	Disease incidence is the percentage of leaves (of 60), or of ears or plants (of 20), that are affected.
	Disease and pest severity is the average percentage of the affected leaves that is damaged.
	NOT PROCESSED
	Practices during the five years before the study (rotation, average inputs, cover crops, tillage intensity).
	Costs and margin, fuel use, working time, treatment frequency and regeneration indices.
	Soil biology other than microbial and permanganate oxidizable carbon, soil structure, conductivity and fractions of C and N.
	Extractable S, because the unit in the codebook (% of raw soil) can't be correct.
	Grain polyphenols, antioxidants, vitamin B9, cellulose, ergothioneine and mycotoxins, and flour and bread quality.
	The number of leaves with pest damage.
	dataABC_V2.xlsx has the three points in each field, and planthealth_V2.xlsx has individual plants. The averages were used.
	"

	uri <- "doi:10.18167/DVN1/SI026U"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIRAD; PUADV; ENSAT",
		publication = "doi:10.1016/j.dib.2024.111140",
		project = NA,
		design = "Monitoring of fields of 22 pairs of farms, one with conventional and one with conservation agriculture",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2025-11-17",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100,
		carob_effort = NA
	)

	f <- ff[basename(ff) == "data_field_clean_V2.xlsx"]
	r <- carobiner::read.excel(f, na="NA")

	# the field (zone P) that a control zone (C) is in
	p <- match(gsub("_C$", "_P", r$Id), r$Id)
	control <- r$Zone == "C"

	d <- data.frame(
		record_id = 1:nrow(r),
		trial_id = r$Id,
		hhid = paste(r$Pair, r$Type, sep="_"),
		treatment = ifelse(control, "no fungicide", "farmer practice"),
		country = "France",
		location = r$Location,
		longitude = r$GPS_X[p],
		latitude = r$GPS_Y[p],
		geo_from_source = TRUE,
		is_survey = TRUE,
		on_farm = TRUE,
		farmland = as.numeric(r$FarmSize),
		field_size = r$FieldSize[p],
		crop = "wheat",
		variety = gsub(", ", ";", r$Wheatvar),
		planting_date = as.character(as.Date(r$date_seeding)),
		harvest_date = as.character(as.Date(r$date_harvest)),
		harvest_days = r$d.growth,
		land_prep_method = c("ploughing", "conventional", "reduced tillage", "none")[r$Tillage_n + 1],
		residue_prevcrop_used = r$RestitRes_n == 1,

		N_fertilizer = r$minN_n,
		P_fertilizer = r$minP2O5_n / 2.29,
		K_fertilizer = r$minK2O_n / 1.2051,
		S_fertilizer = r$minSO3_n / 2.497,
		OM_used = (r$orgN_n + r$orgP2O5_n + r$orgK2O_n) > 0,
		N_organic = r$orgN_n,
		P_organic = r$orgP2O5_n / 2.29,
		K_organic = r$orgK2O_n / 1.2051,

		herbicide_used = r$nbHerbi_n > 0,
		herbicide_times = as.integer(r$nbHerbi_n),
		fungicide_used = ifelse(control, FALSE, r$nbFungi_n > 0),
		fungicide_times = ifelse(control, 0L, as.integer(r$nbFungi_n)),
		insecticide_used = r$nbIns_n > 0,
		insecticide_times = as.integer(r$nbIns_n),
		molluscicide_used = r$nbMoll_n > 0,
		molluscicide_times = as.integer(r$nbMoll_n),

		yield = r$ExpYield_n * 100, # from q/ha
		yield_farmer = r$farmerYield_n * 100,
		yield_part = "grain",
		yield_moisture = r$ExpHumid_n,
		seed_weight = r$TKW,
		grains_per_spike = r$Grain_ear_n,
		plant_height = r$Height,
		emission_GHG = r$GHGtotEmiss,

		grain_protein = r$Prot,
		grain_starch = r$Starch,
		grain_N = r$g.TN * 10, # from % to mg/g
		grain_P = r$g.P / 100, # from mg/100g to mg/g
		grain_K = r$g.K / 100,
		grain_Fe = r$g.Fe / 1000, # from mg/kg to mg/g
		grain_Mn = r$g.Mn / 1000,
		grain_Zn = r$g.Zn / 1000,

		soil_texture = gsub("silt loam", "silty loam", gsub("_", " ", r$Texture_USDA)),
		soil_clay = r$Clay,
		soil_silt = r$Silt,
		soil_sand = r$Sand,
		soil_gravel = r$Coarse_elements,
		soil_pH = r$pH,
		soil_CEC = r$CEC,
		soil_CaCO3 = r$CaCO3 * 10, # from % to g/kg
		soil_SOM = r$OM,
		soil_SOC = r$OC,
		soil_MBC = r$TMC,
		soil_POXC = r$s.TPOXC,
		soil_P = r$s.AP / 2.29, # from P2O5
		soil_K = r$s.AK2O / 1.2051, # from K2O
		soil_Mg = r$s.AMg * 0.603, # from MgO
		soil_Na = r$s.ANa2O * 0.742, # from Na2O
		soil_Zn = r$s.AZn,
		soil_Mn = r$s.AMn,
		soil_Cu = r$s.ACu,
		soil_Fe = r$s.AFe,
		soil_B = r$s.AB,
		soil_Mo = r$s.AMo,
		soil_N_total = r$s.TN * 10000, # from % to mg/kg
		soil_K_total = r$s.TK2O / 1.2051,
		soil_Mg_total = r$s.TMg * 0.603,
		soil_Na_total = r$s.TNa2O * 0.742,
		soil_S_total = r$s.TS,
		soil_Fe_total = r$s.TFe,
		soil_Mn_total = r$s.TMn,
		soil_Cu_total = r$s.TCu,
		soil_Zn_total = r$s.TZn,
		soil_Mo_total = r$s.TMo,
		soil_B_total = r$s.TB
	)

	# copies of the values for the field
	i <- d$trial_id %in% c("1_CA_2023_C", "20_CA_2023_C")
	d$yield[i] <- NA
	d$seed_weight[i] <- NA

	adm <- data.frame(
		code = c("16", "17", "37", "49", "79", "86"),
		adm1 = c("Nouvelle-Aquitaine", "Nouvelle-Aquitaine", "Centre-Val de Loire", "Pays de la Loire", "Nouvelle-Aquitaine", "Nouvelle-Aquitaine"),
		adm2 = c("Charente", "Charente-Maritime", "Indre-et-Loire", "Maine-et-Loire", "Deux-Sèvres", "Vienne")
	)
	# the first two digits of the location are the department
	i <- match(substr(d$location, 1, 2), adm$code)
	d$adm1 <- adm$adm1[i]
	d$adm2 <- adm$adm2[i]

	crops <- c("Alfalfa"="lucerne", "Buckwheat"="buckwheat", "Grain maize"="maize", "Grain sorghum"="sorghum",
		"Lentil"="lentil", "Meslin dominated by legumes"="unknown", "Oilseed flax"="linseed", "Pea"="pea",
		"Rapeseed"="rapeseed", "Rapeseed + legumes"="rapeseed", "Seed maize"="maize", "Silage maize"="silage maize",
		"Sunflower"="sunflower", "Winter barley"="barley", "Winter wheat"="wheat")
	d$previous_crop <- unname(crops[r$Prec_crop_n])

	# plant health
	get_disease <- function(disease, date, affected, n, severity=NA) {
		data.frame(
			record_id = d$record_id,
			date = as.character(as.Date(date)),
			disease = disease,
			disease_incidence = as.character(round(100 * affected / n, 1)),
			disease_severity = as.character(severity)
		)[!is.na(affected), ]
	}

	long <- rbind(
		get_disease("septoria", r$SD_2, r$fqSept, 60, r$intSept),
		get_disease("powdery mildew", r$SD_2, r$fqMil, 60, r$intMil),
		get_disease("rust", r$SD_2, r$fqRust, 60, r$intRust),
		get_disease("fusarium", r$SD_3, r$fqFusa, 20),
		get_disease("eyespot", r$SD_3, r$fqEyespot, 20)
	)

	get_pest <- function(pest, severity) {
		data.frame(
			record_id = d$record_id,
			date = as.character(as.Date(r$SD_2)),
			pest_species = pest,
			pest_severity = as.character(severity)
		)[!is.na(severity), ]
	}
	pests <- rbind(
		get_pest("slug;leaf beetle", r$intslugs_lbeetles),
		get_pest("leafminer", r$intlminers)
	)

	long <- carobiner::bindr(long, pests)
	i <- !(is.na(long$disease_severity) & is.na(long$pest_severity))
	long$severity_scale <- NA
	long$severity_scale[i] <- "0-100 (%)"

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
