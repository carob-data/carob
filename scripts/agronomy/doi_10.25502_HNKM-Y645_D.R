# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"The project proposes to use win-win public-private partnership approaches to disseminate improved legume seeds and complementary crop management practices developed under PARTI collaboration over the past six years. Through PARTI partnerships, 5 varieties of soybean were released. Most of the varieties are drought tolerant, resistant to endemic pests and diseases, have end-user preferred traits, and show significant increases in yields on farmers’ fields."
  
issues <- "
	Yld_FW_kg_ha has FW in its name; verify whether soybean seed yield and Harvested_Biomass_kg_ha are fresh/field weight or air-dry weight.
	26 Angonia plots in biomass-analysis.csv have Yld_FW_kg_ha values that appear swapped/differing from canon-data.csv despite matching Plot, Treatment, Harvested_Biomass_kg_ha, PLST, NOD_WT, SPAD, and LAI; canon-data.csv values are used.
	Two SPAD readings exceed 100 (207.17 at Bvumbwe Y1718S R3R4 rep 3 plot 5; 193.27 at Namarripe Y1718S R5R6 rep 4 plot 3).
"

notes <- "
	canon-data.csv contains 480 unique plots repeated across 3 growth stages (R1R2, R3R4, R5R6); plot-level harvest variables are deduplicated to 1 row per plot (from R1R2) and stage-varying SPAD, LAI, and R3R4 shoot tissue N/P/K from biomass-analysis.csv are stored in long format.
	field.csv is identical to canon-data.csv and is not read.
	pH_value is confirmed from canon-data_dictionary.csv and treatment structure to be phosphorus application rate (0 or 40 kg P/ha).
	nodule_weight is calculated as dry nodule weight per plant (NOD_WT, mg) * plant population (PLST, plants/m2) / 100 to kg/ha (dry weight, whereas terminag nodule_weight describes fresh weight).
	Harvested_Biomass_kg_ha is mapped to fwy_total because HI equals Yld_FW_kg_ha / Harvested_Biomass_kg_ha.
	Not processed: Transpiration_E, Phosynthesis_A, WUE, Above_PAR, Below_PAR (no terminag variables), Biomass_plant_g (unit/sample-size scale inconsistent with Harvested_Biomass_kg_ha), First_Pod_Height_cm, Pods_sqm, Seeds_sqm, SEED_POD, HI, and intermediate phenology stages (R2, R3, R5, R6, R7).
"

	uri <- "doi:10.25502/HNKM-Y645/D"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		project="N2Africa", 
		publication= NA, 
		data_organization = "IITA;ICRAF;WUR", 
		carob_contributor="Effie Ochieng'", 
		carob_effort = NA,
		carob_date="2023-07-12",
		data_type="on-farm experiment",
		response_vars= "yield",
		treatment_vars="variety;N_fertilizer;P_fertilizer;inoculated"				
	)

	f1 <- ff[grep("canon-data.csv", basename(ff), ignore.case=TRUE)]
	f2 <- ff[grep("biomass-analysis.csv", basename(ff), ignore.case=TRUE)]
	r1 <- read.csv(f1)
	r2 <- read.csv(f2)

	# canon-data.csv repeats plot-level harvest observations across 3 stages (R1R2, R3R4, R5R6)
	# R1R2 has all 480 unique plots with complete harvest records
	r1a <- r1[r1$Stage == "R1R2", ]

	## note that P-fertilizer was labeled as pH_value (confirmed by canon-data_dictionary.csv)
	d <- data.frame(
		record_id = seq_len(nrow(r1a)),
		country = r1a$Country,
		location = r1a$Loc,
		treatment = r1a$Treatment,
		variety = r1a$Variety,
		P_fertilizer = r1a$pH_value,
		N_fertilizer = r1a$Nitrogen,
		K_fertilizer = 0,
		rep = as.integer(r1a$Rep),
		plot_id = as.character(r1a$Plot),
		yield = r1a$Yld_FW_kg_ha,
		fwy_total = r1a$Harvested_Biomass_kg_ha,
		flowering_days = r1a$Days_to_Flowering_R1,
		maturity_days = r1a$Days_to_Full_Maturity_R8,
		harvest_days = r1a$Days_to_Harvest,
		inoculated = r1a$Inoculant == "Yes",
		inoculant = ifelse(r1a$Inoculant == "Yes", "Biofix", NA_character_),
		nodule_plant = r1a$Nodules,
		# NOD_WT (mg/plant) * PLST (plants/m2) * 10000 (m2/ha) / 1e6 (mg/kg) = kg/ha
		nodule_weight = r1a$NOD_WT * r1a$PLST / 100,
		seed_weight = 1000 * r1a$Seed_Weiht_sqm_g / r1a$Seeds_sqm, # for 1000 seeds
		plant_density = 10000 * r1a$PLST, # to get plant population/ha
		plant_height = r1a$Avg_plant_height_cm,
		planting_date = ifelse(r1a$Season == "Y1617S", "2016", "2017"),
		harvest_date = ifelse(r1a$Season == "Y1617S", "2017", "2018"),
		season = "wet",
		trial_id = paste(r1a$Loc, r1a$Season, sep = "_")
	)
	d$harvest_days[d$harvest_days == 0] <- NA
	d$seed_weight[d$seed_weight == 0] <- NA

	# Loc holds research stations and towns, not GADM admin units
	geo <- data.frame(
		country = c("Malawi", "Mozambique", "Mozambique", "Zambia", "Zambia", "Malawi", "Mozambique"), 
		location = c("Bvumbwe", "Angonia", "Ruace", "Chipata", "Lusaka", "Chitedze", "Namarripe"), 
		longitude = c(35.0267, 34.1445, 36.7011, 32.6458, 29.3143, 33.6538, 38.92), 
		latitude = c(-15.9428, -14.7690, -15.1963, -13.6391, -15.3066, -13.9788, -15.23056),
		geo_from_source = FALSE
	)

	d <- merge(d, geo, by = c("country", "location"), all.x = TRUE, sort = FALSE)
	d$yield_part <- "seed"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$crop <- "soybean"

	# Stage-varying observations (SPAD, LAI) from r1 and R3R4 tissue N/P/K from r2
	id_key <- data.frame(
		record_id = seq_len(nrow(r1a)),
		Country = r1a$Country,
		Loc = r1a$Loc,
		Season = r1a$Season,
		Rep = r1a$Rep,
		Plot = r1a$Plot
	)
	m1 <- merge(id_key, r1[, c("Country", "Loc", "Season", "Rep", "Plot", "Stage", "SPAD", "LAI")],
		by = c("Country", "Loc", "Season", "Rep", "Plot"), all.x = TRUE, sort = FALSE)
	m1 <- merge(m1, r2[, c("Country", "Loc", "Season", "Rep", "Plot", "Stage", "perc_N", "P_perc", "K_perc")],
		by = c("Country", "Loc", "Season", "Rep", "Plot", "Stage"), all.x = TRUE, sort = FALSE)

	dlong <- data.frame(
		record_id = m1$record_id,
		growth_stage = m1$Stage,
		SPAD = m1$SPAD,
		LAI = m1$LAI,
		# mid-season (R3R4) whole-plant tissue nutrient concentrations (% -> mg/g)
		residue_N = m1$perc_N * 10,
		residue_P = m1$P_perc * 10,
		residue_K = m1$K_perc * 10
	)
	dlong <- dlong[rowSums(!is.na(dlong[, c("SPAD", "LAI", "residue_N", "residue_P", "residue_K")])) > 0, ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)

}
	
	 
