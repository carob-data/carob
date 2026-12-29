# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# marketable_root_density: number of marketable storage roots at harvest (/ha)
# emerged_density: number of emerged plants (/ha)
# weed_control: effectiveness of the weed control as scored in the field (%)
# weed_biomass_dry: dry weight of the weeds (kg/ha)

carob_script <- function(path) {

"
Cassava Weed Management Data - On farm trials 2017

The 'Sustainable Weed Management Technologies for Nigeria' was a 5-year project that was developed and assessed with smallholder farmer participation modern, relevant and appropriate cassava weed management technologies suitable for sustainable intensification in major agro-ecological (humid rainforest, forest transition savanna and southern Guinea savanna) and socio-economic conditions of Nigeria. An important goal of the project was to help smallholder cassava growers achieve sustainable increases in their productivity and incomes through the development and adoption of improved weed control methods. The project evaluated enhanced cassava agronomy, including judicious, safe use of herbicides, toward improved weed management, across 4 states in Nigeria where cassava is central to food security and livelihoods of 4.5 million farm families.

Though Nigeria is still the global leader in the overall production of cassava with about 50 million tons on 3.8 million hectares, average yields in Nigeria are only about half of those in leading countries in Asia, and less than half of those typical from researcher-run trials in Nigeria. Diverse factors are responsible for low productivity on about 4.5 million cassava farms, but poor weed management is generally among the principal factors. Weed control in the humid tropics is always a challenge, but compared to most other field crops, weed control in cassava systems is much more demanding. The crop is in the field for a long time (12 to 18 months), and is sown at wide spacing, resulting in ample opportunity for weeds to occupy space under the cassava canopy and reduce productivity. Although weeds are one of the most important constraints to improving cassava productivity; for high yields, good weed control needs to be coupled with improved varieties sown in the right densities at the right time. Adequate plant nutrition and pest control are also important; however, such inputs will not result in better yields if weeds are not controlled.

Hand weeding is the predominant weed control practice on smallholder cassava farms. Conventionally, farmers weed cassava three times, but in cassava farms where perennial weeds, such as Imperata, are predominant, extra hoe weeding may be required. Weeding takes 50 to 80% of the total labor budget. Up to 200-500 hours of labor for mostly women and children per ha are needed to prevent economic cassava root losses in Nigeria. IITA and its partners are therefore, through this project conducted research that developed innovative weed management practices, combining improved varieties, proper planting dates, plant populations, and plant nutrition, all coupled to intercropping and tillage options, through well-focused trials in the three agro-ecologies where cassava dominates in Nigeria. Herbicides, meeting globally accepted conventions and safety thresholds appropriate for smallholders, were tested for efficacy and economic merit. Multi-location on-station/off-station trials were followed with participatory farmer evaluations. Extension manuals and other tools for farmer and applicator learning were developed.

Results from this project showed that with appropriate weed management couple with best cassava agronomy cassava growers in can more than double the national yield average in Nigeria.
"

issues <- "
	In 174 plots the post-emergence treatment was not applied (PostApplWAT is 0); the reason is not given.
	The fertilizer of the intercropped plots is not known.
	The variety is not in the dataset; the paper on the sole crop trials has TME 419.
	Cassava stem fresh weight exceeds 21 t/ha in 32 plots (up to 45.7 t/ha); kept as reported.
	Five weed names do not exist (Bracharia longiseta, Croton linctus, Kylinga hyssopifolia, Passiflora nodiflora, Poulzozia cayanensis); only the genus was used.
"

notes <- "
	Missing: irrigated
	Intercropped plots have a record for cassava and a record for maize, with the same plot_id.
	The long table has the weeds (linked to the cassava record) and the emergence of the crops.
	Variety, spacing and fertilizer of the sole cassava plots are from doi:10.1016/j.cropro.2021.105810 (same trials).
	Latitude and longitude were swapped for the 405 plots in Abia and Benue; this was corrected.
	The planting year of GwerEast_Mbada_7 was changed from 2018 to 2017; it was harvested in June 2018.
	The harvest year of cassava in Isiukwuato_Ovim_16 was changed from 2015 to 2018.
	The harvest date of cassava is missing for RemoNorth_Eyinwa_9 (#NUM! in the file).
	Zero yields are from plots where the crop was lost to weeds, nearly all of them without weed control.
	Post-emergence herbicides and hoe weeding are only included if they were applied.
	Cyprosulfamide in MaisTer Power is a safener; it is not included in herbicide_product.
	DAP is the number of weeks after planting times 7.
	Soil N (%) is mapped to soil_N_total: values of 0.02-0.29% match total, not extractable, N.
	Not processed: CasSprt_pct and MzGerm_pct, the emergence as percentage of the number of plants per ha.
	Not processed: SpeciesCode, the code of the weed species.
"

	uri <- "doi:10.25502/7k15-wy47/d"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = "doi:10.1016/j.cropro.2021.105810",
		project = "Sustainable Weed Management Technologies for Cassava Systems in Nigeria",
		design = "on-farm trials with one replicate per farm; pre- and post-emergence herbicides, hoe weeding, farmers' practice and no weeding; sole cassava and cassava with maize",
		data_type = "on-farm experiment",
		treatment_vars = "herbicide_product;weeding_done;intercrops",
		response_vars = "yield;weed_density;weed_biomass_dry;weed_control",
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-29",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90,
		carob_effort = 0.5
	)

	f1 <- ff[basename(ff) == "onfarm2017_all_locations_datafile_rft.csv"]
	f2 <- ff[basename(ff) == "onfarm2017_all_locations_weedspecies_rft.csv"]
	r1 <- read.csv(f1)
	r2 <- read.csv(f2)

	pre <- c("Lagon" = "isoxaflutole;aclonifene", "Fierce" = "flumioxazin;pyroxasulfone",
		"Primextra" = "atrazine;s-metolachlor", "Gardoprim" = "s-metolachlor;terbuthylazine",
		"SencorPlus" = "indaziflam;metribuzin", "MerlinTotal" = "isoxaflutole;indaziflam",
		"Movon" = "flufenacet;diflufenican;flurtamone", "Untreated" = "", "FarmerPractise" = "")
	post <- c("MaisterPower" = "foramsulfuron;iodosulfuron-methyl-sodium;thiencarbazone-methyl",
		"Maister61WG" = "foramsulfuron;iodosulfuron-methyl-sodium", "Fusilade+Cobra" = "fluazifop-p-butyl;lactofen",
		"SelectMax+Cobra" = "clethodim;lactofen", "Roundup" = "glyphosate",
		"Shorthandledhoe" = "", "Untreated" = "", "FarmerPractise" = "")

	pre <- pre[trimws(r1$Pretreat)]
	post <- post[trimws(r1$Posttreat)]
	applied <- r1$PostApplWAT > 0
	post[!applied] <- ""
	product <- gsub("^;|;$", "", paste(pre, post, sep = ";"))
	timing <- ifelse(pre == "", NA, "0")
	timing[post != ""] <- paste(timing, 7 * r1$PostApplWAT, sep = ";")[post != ""]

	farmer <- r1$Pretreat == "FarmerPractise"
	hoe <- r1$Posttreat == "Shorthandledhoe" & applied

	swapped <- r1$Location %in% c("Abia", "Benue")
	area <- sub("_.*", "", r1$Site)

	base <- data.frame(
		country = "Nigeria",
		adm1 = r1$Location,
		adm2 = gsub("([a-z])([A-Z])", "\\1 \\2", area),
		location = gsub("^[^_]*_|_[0-9]*$", "", r1$Site),
		site = r1$Site,
		latitude = ifelse(swapped, r1$Longitude, r1$Latitude),
		longitude = ifelse(swapped, r1$Latitude, r1$Longitude),
		geo_from_source = TRUE,
		trial_id = r1$Site,
		plot_id = r1$UniqueID,
		treatment = toupper(r1$Treatment),
		herbicide_used = product != "",
		herbicide_product = ifelse(product == "", "none", product),
		herbicide_times = as.integer((pre != "") + (post != "")),
		herbicide_timing = timing,
		weeding_done = farmer | hoe,
		weeding_method = ifelse(farmer | hoe, "manual", "none"),
		soil_pH_KCl = r1$pH_KCl,
		soil_SOC = r1$OC_pct,
		# from % to mg/kg
		soil_N_total = r1$N_pct * 10000,
		soil_P = r1$Meh_P_ppm,
		soil_Ca_exch = r1$CMOL_perKg,
		soil_sand = r1$SAND_pct,
		soil_silt = r1$SILT_pct,
		soil_clay = r1$CLAY_pct,
		on_farm = TRUE,
		is_survey = FALSE,
		stress = "weeds"
	)
	inter <- r1$Cropsystem == "Intercrop"

	d1 <- data.frame(base,
		crop = "cassava",
		intercrops = ifelse(inter, "maize", "none"),
		planting_date = as.character(as.Date(r1$Date_Planted_Cas, "%m/%d/%Y")),
		harvest_date = as.character(as.Date(r1$Date_Harvested_Cas, "%m/%d/%Y")),
		plant_density = r1$Standha_Cas,
		stem_density = r1$Stemha_Cas,
		fwy_stems = r1$WtStemtha * 1000,
		marketable_root_density = r1$NoOKRootsha,
		yield = r1$RootYldtha * 1000,
		yield_part = "roots",
		yield_isfresh = TRUE
	)
	# from doi:10.1016/j.cropro.2021.105810, sole crop trials
	d1$variety <- ifelse(inter, NA, "TME 419")
	d1$row_spacing <- ifelse(inter, NA, 100)
	d1$plant_spacing <- ifelse(inter, NA, 80)
	# 400 kg/ha NPK 15-15-15
	d1$fertilizer_used <- ifelse(inter, NA, TRUE)
	d1$fertilizer_type <- ifelse(inter, NA, "NPK")
	d1$fertilizer_amount <- ifelse(inter, NA, 400)
	d1$N_fertilizer <- ifelse(inter, NA, 60)
	d1$P_fertilizer <- ifelse(inter, NA, 60 / 2.29)
	d1$K_fertilizer <- ifelse(inter, NA, 60 / 1.2051)

	d2 <- data.frame(base,
		crop = "maize",
		intercrops = "cassava",
		planting_date = as.character(as.Date(r1$Date_Planted_Mz, "%m/%d/%Y")),
		harvest_date = as.character(as.Date(r1$Date_Harvested_Mz, "%m/%d/%Y")),
		plant_density = r1$Standha_Mz,
		cob_density = r1$MzCobCount_ha,
		yield = r1$MzGrainYld_tha * 1000,
		yield_part = "grain",
		yield_moisture = 12
	)
	d2 <- d2[inter, ]

	d <- carobiner::bindr(d1, d2)
	d$record_id <- 1:nrow(d)

	# errors in the year
	d$planting_date <- sub("2018", "2017", d$planting_date)
	d$harvest_date <- sub("2015", "2018", d$harvest_date)

	cassava <- d$record_id[1:nrow(d1)]
	maize <- rep(NA, nrow(r1))
	maize[inter] <- d$record_id[-(1:nrow(d1))]

	species <- vector("list", 5)
	total <- vector("list", 6)
	control <- vector("list", 5)
	for (i in 1:6) {
		week <- 2 + 2 * i
		w <- sprintf("%02dWAP", week)
		# from m-2 to ha-1
		total[[i]] <- data.frame(record_id = cassava, DAP = 7L * as.integer(week),
			weed_density = 10000 * r1[[paste0("Wddenm2_", w)]])
		if (week == 14) next
		species[[i]] <- data.frame(record_id = cassava[match(r2$UniqueID, r1$UniqueID)], DAP = 7L * as.integer(week),
			weed_species = trimws(r2$WeedSpecies), weed_density = 10000 * r2[[paste0("Wdden_m2_", w)]])
		control[[i]] <- data.frame(record_id = rep(cassava, 4), DAP = 7L * as.integer(week),
			weed_species = rep(c(NA, "broadleaf", "grass", "sedge"), each = nrow(r1)),
			weed_control = c(r1[[paste0("TWControl_", w)]], r1[[paste0("Broadleaf_", w)]], r1[[paste0("Grass_", w)]], r1[[paste0("Sedge_", w)]]))
	}

	# from g/m2 to kg/ha
	biomass <- data.frame(record_id = rep(cassava, 4), DAP = 105L,
		weed_species = rep(c(NA, "broadleaf", "grass", "sedge"), each = nrow(r1)),
		weed_biomass_dry = 10 * c(r1$WdBiomass15_gm2, r1$Wdbiomass_BLf_gm2, r1$Wdbiomass_Grs_gm2, r1$Wdbiomass_Sdg_gm2))

	emerged <- data.frame(
		record_id = c(rep(cassava, 3), rep(maize, 3)),
		DAP = rep(c(28L, 42L, 56L, 14L, 28L, 42L), each = nrow(r1)),
		emerged_density = c(r1$CasSprt_ha_04WAP, r1$CasSprt_ha_06WAP, r1$CasSprt_ha_08WAP,
			r1$MzGerm_ha_02WAP, r1$MzGerm_ha_04WAP, r1$MzGerm_ha_06WAP)
	)

	species <- do.call(rbind, species)
	total <- do.call(rbind, total)
	control <- do.call(rbind, control)
	# correct the spelling and use the accepted names
	species$weed_species <- carobiner::replace_values(species$weed_species, c(
		"Acmella branchglossa" = "Acmella brachyglossa", "Althernanthera spp" = "Alternanthera sp.", "Amarantus spinosus" = "Amaranthus spinosus",
		"Aspilla africana" = "Aspilia africana", "Axonopus spp" = "Axonopus sp.", "Biden pilosa" = "Bidens pilosa",
		"Biophytus sp" = "Biophytum sp.", "Calapogonium mucunoides" = "Calopogonium mucunoides", "Celocia laxa" = "Celosia laxa",
		"Celosia spp" = "Celosia sp.", "Cenchrus spp" = "Cenchrus sp.", "Cissampelos spp" = "Cissampelos sp.", "Cochorus spp" = "Corchorus sp.",
		"Corchorus olitorus" = "Corchorus olitorius", "Crotalaria spp" = "Crotalaria sp.", "Cucumis spp" = "Cucumis sp.",
		"Cyper haspar" = "Cyperus haspan", "Euphorpia heterophylla" = "Euphorbia heterophylla",
		"Euphorpia hyssopifolia" = "Euphorbia hyssopifolia", "Glorioza superb" = "Gloriosa superba",
		"Gomephrena celosiodes" = "Gomphrena celosioides", "Heterostis rotundifolia" = "Heterotis rotundifolia", "Icacina sp" = "Icacina sp.",
		"Ipomea involucrata" = "Ipomoea involucrata", "Ipomoea batata" = "Ipomoea batatas", "Ipomoea spp" = "Ipomoea sp.",
		"Ludwigia sp" = "Ludwigia sp.", "Lycopasicum esculenta" = "Lycopersicon esculentum", "Mariscus alternifolia" = "Mariscus alternifolius",
		"Merremia aequptia" = "Merremia aegyptia", "Mitracarpus vilosus" = "Mitracarpus villosus", "Mollugo spp" = "Mollugo sp.",
		"Mormodica spp" = "Momordica sp.", "Oldenlandia spp" = "Oldenlandia sp.", "Pasplum scrobiculatum" = "Paspalum scrobiculatum",
		"Pennisetum pedunculatum" = "Pennisetum pedicellatum", "Pennisetum spp" = "Pennisetum sp.", "Phyllantus amarus" = "Phyllanthus amarus",
		"Physalis unguiculata" = "Physalis angulata", "Sclerocarpus" = "Sclerocarpus sp.", "Scoparia spp" = "Scoparia sp.",
		"Sebastian spp" = "Sebastiania sp.", "Sedges" = "sedge", "Similax sp" = "Smilax sp.", "Spermacoce spp" = "Spermacoce sp.",
		"Tridax pocumbens" = "Tridax procumbens", "Triumfetta spp" = "Triumfetta sp.", "Unidentified broadleaf" = "unidentified broadleaf",
		"Unidentified grass" = "unidentified grass", "Urena spp" = "Urena sp.", "Veronia spp" = "Vernonia sp.", "Vicoa spp" = "Vicoa sp.",
		"Wild corchorus" = "Corchorus sp.",
		# these species do not exist (World Checklist of Vascular Plants); only the genus is used
		"Bracharia longiseta" = "Brachiaria sp.", "Croton linctus" = "Croton sp.", "Kylinga hyssopifolia" = "Kyllinga sp.",
		"Passiflora nodiflora" = "Passiflora sp.", "Poulzozia cayanensis" = "Pouzolzia sp."
	))
	dd <- carobiner::bindr(
		species[!is.na(species$weed_density), ],
		total[!is.na(total$weed_density), ],
		control[!is.na(control$weed_control), ],
		biomass[!is.na(biomass$weed_biomass_dry), ],
		emerged[!is.na(emerged$emerged_density) & !is.na(emerged$record_id), ]
	)

	var_meta <- data.frame(variable = "soil_P", method = "Mehlich")

	carobiner::write_files(path, meta, d, long = dd, var_meta = var_meta, issues = issues, notes = notes)
}
