# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Cassava Weed Management Data

The ‘Sustainable Weed Management Technologies for Nigeria’ was a 5-year project that was developed and assessed with smallholder farmer participation modern, relevant and appropriate cassava weed management technologies suitable for sustainable intensification in major agro-ecological (humid rainforest, forest transition savanna and southern Guinea savanna) and socio-economic conditions of Nigeria. An important goal of the project was to help smallholder cassava growers achieve sustainable increases in their productivity and incomes through the development and adoption of improved weed control methods. The project evaluated enhanced cassava agronomy, including judicious, safe use of herbicides, toward improved weed management, across 4 states in Nigeria where cassava is central to food security and livelihoods of 4.5 million farm families.
Though Nigeria is still the global leader in the overall production of cassava with about 50 million tons on 3.8 million hectares, average yields in Nigeria are only about half of those in leading countries in Asia, and less than half of those typical from researcher-run trials in Nigeria. Diverse factors are responsible for low productivity on about 4.5 million cassava farms, but poor weed management is generally among the principal factors. Weed control in the humid tropics is always a challenge, but compared to most other field crops, weed control in cassava systems is much more demanding. The crop is in the field for a long time (12 to 18 months), and is sown at wide spacing, resulting in ample opportunity for weeds to occupy space under the cassava canopy and reduce productivity. Although weeds are one of the most important constraints to improving cassava productivity; for high yields, good weed control needs to be coupled with improved varieties sown in the right densities at the right time. Adequate plant nutrition and pest control are also important; however, such inputs will not result in better yields if weeds are not controlled.
Hand weeding is the predominant weed control practice on smallholder cassava farms. Conventionally, farmers weed cassava three times, but in cassava farms where perennial weeds, such as Imperata, are predominant, extra hoe weeding may be required. Weeding takes 50 to 80% of the total labor budget. Up to 200-500 hours of labor for mostly women and children per ha are needed to prevent economic cassava root losses in Nigeria.
IITA and its partners are therefore, through this project conducted research that developed innovative weed management practices, combining improved varieties, proper planting dates, plant populations, and plant nutrition, all coupled to intercropping and tillage options, through well-focused trials in the three agro-ecologies where cassava dominates in Nigeria. Herbicides, meeting globally accepted conventions and safety thresholds appropriate for smallholders, were tested for efficacy and economic merit. Multi-location on-station/off-station trials were followed with participatory farmer evaluations. Extension manuals and other tools for farmer and applicator learning were developed.
Results from this project showed that with appropriate weed management couple with best cassava agronomy cassava growers in can more than double the national yield average in Nigeria.
"


issues <- "
	N_fertilizer, P_fertilizer, and K_fertilizer are not reported in the dataset; verify from doi:10.1017/wet.2020.26 whether fertilizer was applied.
	One cassava plot (UniqueID Rv15FMn2161, IITA_Onne plot 161) records Wtstemtha = 377.083 t/ha (377,083 kg/ha), roughly 10x higher than all other plots (0.69-43.93 t/ha).
"

notes <- "
	Weed species in herbscreen2015_spp_allloc.csv are aggregated per plot (UniqueID) before merging to avoid duplicating crop yield records across weed species.
	Soil properties from 0-10 cm (d10) and 10-20 cm (d20) are stored in long format with depth_top/depth_bottom; N_d10/N_d20 (% N) is converted to soil_N_total (mg/kg) and Ca/Mg/K (cmol/kg) are mapped to soil_Ca_exch, soil_Mg_exch, and soil_K_exch.
	Cassava root yield is fresh weight (yield_isfresh = TRUE) and maize grain yield is at 12% moisture (yield_isfresh = FALSE, yield_moisture = 12) per herbicide_screen_2015_metadata.csv.
	Not processed: herbicide_amount (product labels mix L, kg, and g without active-ingredient concentrations and some treatments omit rates).
"

	uri <- "doi:10.25502/j046-5k77/d"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = "doi:10.1017/wet.2020.26",
		project = NA,
		carob_effort = NA,
		carob_date = "2025-11-19",
		design = NA,
		data_type = "experiment",
		treatment_vars = "herbicide_product",
		response_vars = "yield", 
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100	
	)

	f1 <- ff[basename(ff) == "herbicide_screen_2015.csv"]
	f2 <- ff[basename(ff) == "herbscreen2015_spp_allloc.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)

	#### process cassava and intercropped maize yields
	d1 <- data.frame(
		uid = r1$UniqueID,
		year = r1$Year,
		adm1 = r1$Location,
		location = carobiner::fix_name(r1$Site, "title"),
		crop_system = r1$CropSystem,
		rep = r1$Rep,
		plot_id = as.character(r1$PlotNo),
		herbicide1 = r1$Pretreat,
		herbicide2 = r1$Posttreat,
		treatment = r1$Treatment,
		weeding_done = TRUE,
		yield_c = r1$AllRootYldtha * 1000,
		fwy_stems_c = r1$Wtstemtha * 1000,
		fwy_stems_m = NA_real_,
		planting_date_c = as.character(as.Date(r1$Date_Planted_Cas, "%Y/%m/%d")),
		harvest_date_c = as.character(as.Date(r1$Date_Harvested_Cas, "%Y/%m/%d")),
		yield_m = r1$MzGrainYld_tha * 1000,
		planting_date_m = as.character(as.Date(r1$Date_Planted_Mz, "%Y/%m/%d")),
		harvest_date_m = as.character(as.Date(r1$Date_Harvested_Mz, "%Y/%m/%d")),
		herbicide_timing = as.character(r1$DaysPostApplied),
		country = "Nigeria",
		geo_from_source = FALSE,
		on_farm = TRUE,
		is_survey = FALSE
	)

	d <- reshape(d1,
		varying = list(c("yield_c", "yield_m"), c("planting_date_c", "planting_date_m"), c("harvest_date_c", "harvest_date_m"), c("fwy_stems_c", "fwy_stems_m")),
		v.names = c("yield", "planting_date", "harvest_date", "fwy_stems"),
		timevar = "crop",
		times = c("cassava", "maize"),
		direction = "long"
	)

	d$intercrops <- ifelse(d$crop == "cassava" & grepl("Intercrop", d$crop_system), "maize",
		ifelse(d$crop == "cassava" & grepl("Monocrop", d$crop_system), "none", "cassava"))

	d <- d[!is.na(d$yield), ]
	d$yield_part <- ifelse(d$crop == "cassava", "roots", "grain")
	d$yield_isfresh <- d$crop == "cassava"
	d$yield_moisture <- ifelse(d$crop == "maize", 12, NA_real_)
	d$record_id <- seq_len(nrow(d))

	### aggregate weed species per plot (UniqueID) so yield rows are not duplicated
	r2w <- r2[!is.na(r2$WeedSpecies) & trimws(r2$WeedSpecies) != "", c("UniqueID", "WeedSpecies")]
	# correct the spelling and use the accepted names
	r2w$WeedSpecies <- trimws(r2w$WeedSpecies)
	r2w$WeedSpecies <- carobiner::replace_values(r2w$WeedSpecies, c(
		"Acmella" = "Acmella sp.", "Acmilla branchglossa" = "Acmella brachyglossa", "Acroceras zizaniodes" = "Acroceras zizanioides",
		"Althernanthera spp" = "Alternanthera sp.", "Alysicarpus" = "Alysicarpus sp.", "Amarantus spinosus" = "Amaranthus spinosus",
		"Aspilla africana" = "Aspilia africana", "Axonopus sp" = "Axonopus sp.", "Bideenpilosa" = "Bidens pilosa", "Borreria spp" = "Borreria sp.",
		"Brachiaria spp" = "Brachiaria sp.", "Broadleaf 1" = "unidentified broadleaf", "Calapogonium mucunoides" = "Calopogonium mucunoides",
		"Carsia obtusifolia" = "Cassia obtusifolia", "Celosia iserti" = "Celosia isertii", "Celosia leptostachis" = "Celosia leptostachya",
		"Chamachrista" = "Chamaecrista sp.", "Cissampelos spp" = "Cissampelos sp.", "Cleome spp" = "Cleome sp.", "Cochorus spp" = "Corchorus sp.",
		"Corchorus olitorus" = "Corchorus olitorius", "Corchorus tricularia" = "Corchorus trilocularis", "Crotalaria spp" = "Crotalaria sp.",
		"Cucumis spp" = "Cucumis sp.", "Cyathula prosrata" = "Cyathula prostrata", "Cyper haspar" = "Cyperus haspan",
		"Cyper rotundus" = "Cyperus rotundus", "Cyper sedge" = "sedge", "Dioda spp" = "Diodia sp.", "Dioscorea spp" = "Dioscorea sp.",
		"Dissotis" = "Dissotis sp.", "Euphorpia heterophylla" = "Euphorbia heterophylla",
		"Fimbristylis littoralis/bulbistylis" = "Fimbristylis littoralis", "Fimbryastilia" = "Fimbristylis sp.",
		"Fleurya astuaris" = "Fleurya aestuans", "Gladiolus" = "Gladiolus sp.", "Glorioza superb" = "Gloriosa superba",
		"Gomephrena celosiodes" = "Gomphrena celosioides", "Grasses" = "grass", "Haungana madagaseanensis" = "Harungana madagascariensis",
		"Heterostis rotundifolia" = "Heterotis rotundifolia", "Hibisus spp" = "Hibiscus sp.", "Hibscus asper" = "Hibiscus asper",
		"Hyptis spp" = "Hyptis sp.", "Icacina" = "Icacina sp.", "Ipomea batata" = "Ipomoea batatas", "Ipomea eritrocarpa" = "Ipomoea eriocarpa",
		"Ipomea involucrata" = "Ipomoea involucrata", "Ipomea mauritiana" = "Ipomoea mauritiana", "Ipomea spp" = "Ipomoea sp.",
		"Ipomea triloba" = "Ipomoea triloba", "Kylinga" = "Kyllinga sp.", "Kylinga erecta" = "Kyllinga erecta",
		"Leurya aestuans" = "Fleurya aestuans", "Linderia" = "Lindernia sp.", "Lufa cylindrical" = "Luffa cylindrica", "Mariscus" = "Mariscus sp.",
		"Mariscus alternifolia" = "Mariscus alternifolius", "Merremia aequptia" = "Merremia aegyptia", "Millitia spp" = "Millettia sp.",
		"Mimosa" = "Mimosa sp.", "Mormodica spp" = "Momordica sp.", "Mtracarpus" = "Mitracarpus sp.", "NoWeed" = "none",
		"Okra" = "Abelmoschus esculentus", "Oldenladia spp" = "Oldenlandia sp.", "Pasiflora spp" = "Passiflora sp.", "Paspalum" = "Paspalum sp.",
		"Pasplum scrobiculatum" = "Paspalum scrobiculatum", "Pennisetum pendiculatum" = "Pennisetum pedicellatum",
		"Pennisetum polysachion" = "Pennisetum polystachion", "Pepperomia pellucida" = "Peperomia pellucida",
		"Phyllantus amarus" = "Phyllanthus amarus", "Physalis anguiculata" = "Physalis angulata", "Physalis micratha" = "Physalis micrantha",
		"Physalis spp" = "Physalis sp.", "Plastostoma" = "Platostoma sp.", "Platostime african" = "Platostoma africanum",
		"Portulace olearcea" = "Portulaca oleracea", "Pouzozia" = "Pouzolzia sp.", "Pteridium spp" = "Pteridium sp.",
		"Rottboellia" = "Rottboellia sp.", "Scoparia spp" = "Scoparia sp.", "Scotalaria retussa" = "Crotalaria retusa", "Sedges" = "sedge",
		"Senna spp" = "Senna sp.", "Serena occidentalis" = "Senna occidentalis", "Seteria barbata" = "Setaria barbata",
		"Seteria pumula" = "Setaria pumila", "Sida rhmbifolia" = "Sida rhombifolia", "Sidas acuta" = "Sida acuta",
		"Solanium nigron" = "Solanum nigrum", "Solanium spp" = "Solanum sp.", "Spermacoce spp" = "Spermacoce sp.",
		"Spigella anthelmia" = "Spigelia anthelmia", "Spillanthes filicalis" = "Spilanthes filicaulis",
		"Starchytarpheta cayenensis" = "Stachytarpheta cayennensis", "Stylosathes hamata" = "Stylosanthes hamata",
		"Tephorsia bracteolata" = "Tephrosia bracteolata", "Tephosia" = "Tephrosia sp.", "Tephrosia like" = "Tephrosia sp.",
		"Tithonia diversifoilia" = "Tithonia diversifolia", "Tridax pocumbens" = "Tridax procumbens",
		"Triumphetta cordifolia" = "Triumfetta cordifolia", "Triumphetta sp" = "Triumfetta sp.", "Unidentified spp" = "unknown",
		"Urena spp" = "Urena sp.", "Venornia ambiqua" = "Vernonia ambigua", "Veronia" = "Vernonia sp.", "Veronmia" = "Vernonia sp.",
		"Vigna like" = "Vigna sp.", "Wild corchorus" = "Corchorus sp.", "Zonia" = "Zornia sp.", "ludwajia" = "Ludwigia sp."
	))
	d2 <- aggregate(WeedSpecies ~ UniqueID, data = r2w, FUN = function(x) paste(sort(unique(trimws(x))), collapse = ";"))
	names(d2) <- c("uid", "weed_species")
	d <- merge(d, d2, by = "uid", all.x = TRUE, sort = FALSE)

	## fixing herbicide active ingredients
	P <- carobiner::fix_name(d$herbicide1)
	P <- gsub("Goal4F", "oxyfluorfen", P)
	P <- gsub("NoPre\\+HoeWeeded", "none", P)
	P <- gsub("Stallion3L", "pendimethalin", P)
	P <- gsub("Lagon1.25L", "isoxaflutole;aclonifene", P)
	P <- gsub("Authority1.25L", "sulfentrazone", P)
	P <- gsub("Gardoprin5L", "terbuthylazine", P)
	P <- gsub("Fierce0.32kg", "flumioxazin", P)
	P <- gsub("Vigon1.5L", "diflufenican", P)
	P <- gsub("MerlinTotal0.50L", "isoxaflutole", P)
	P <- gsub("Primextra4L", "atrazine;s-metolachlor", P)
	P <- gsub("Movon1.5L", "flufenacet;diflufenican;flurtamone", P)
	P <- gsub("CodalGold4L", "prometryn", P)
	P <- gsub("SencorPlus1.5L", "metribuzin;indaziflam", P)
	d$herbicide1 <- P

	P <- carobiner::fix_name(d$herbicide2)
	P <- gsub("Cobra\\+SelectMax", "lactofen;clethodim", P)
	P <- gsub("Envoke7g", "trifloxysulfuron-sodium", P)
	P <- gsub("NoPre\\+HoeWeeded|ZeroPost|HoeWeeded", "none", P)
	P <- gsub("MaisterPower1.5L|MaisterPower1.0L|Maister61WG", "foramsulfuron;iodosulfuron;thiencarbazone-methyl", P)
	d$herbicide2 <- P

	d$herbicide_product <- trimws(gsub("none;none", "none", paste(d$herbicide1, d$herbicide2, sep = ";")))
	d$herbicide_used <- !grepl("^none$", d$herbicide_product)

	d$trial_id <- paste(d$location, d$year, sep = "_")

	geo <- data.frame(
		location = c("Nrcri", "Aksu", "Uam", "Funaab", "Iita_westbank", "Iita_onne"),
		longitude = c(8.806, 7.768, 8.618, 3.449, 3.889, 7.176),
		latitude = c(9.736, 4.622, 7.775, 7.228, 7.486, 4.706)
	)
	d <- merge(d, geo, by = "location", all.x = TRUE, sort = FALSE)

	### Soil profile data (0-10 cm and 10-20 cm) in partly-wide long format
	s10 <- data.frame(
		uid = r1$UniqueID,
		depth_top = 0,
		depth_bottom = 10,
		soil_pH = r1$pH_d10,
		soil_SOC = r1$OC_d10,
		soil_N_total = r1$N_d10 * 10000,
		soil_P = r1$P_d10,
		soil_Ca_exch = r1$Ca_d10,
		soil_Mg_exch = r1$Mg_d10,
		soil_K_exch = r1$K_d10,
		soil_sand = r1$SAND_pct_d10,
		soil_silt = r1$SILT_pct_d10,
		soil_clay = r1$CLAY_pct_d10
	)
	s20 <- data.frame(
		uid = r1$UniqueID,
		depth_top = 10,
		depth_bottom = 20,
		soil_pH = r1$pH_H2O_d20,
		soil_SOC = r1$OC_d20,
		soil_N_total = r1$N_d20 * 10000,
		soil_P = r1$P_d20,
		soil_Ca_exch = r1$Ca_d20,
		soil_Mg_exch = r1$Mg_d20,
		soil_K_exch = r1$K_d20,
		soil_sand = r1$SAND_pct_d20,
		soil_silt = r1$SILT_pct_d20,
		soil_clay = r1$CLAY_pct_d20
	)
	dSoil <- merge(d[, c("record_id", "uid")], rbind(s10, s20), by = "uid", all.x = TRUE, sort = FALSE)
	dSoil$uid <- NULL
	svals <- c("soil_pH", "soil_SOC", "soil_N_total", "soil_P", "soil_Ca_exch", "soil_Mg_exch", "soil_K_exch", "soil_sand", "soil_silt", "soil_clay")
	dSoil <- dSoil[rowSums(!is.na(dSoil[, svals])) > 0, ]

	d$uid <- d$herbicide1 <- d$herbicide2 <- d$id <- d$crop_system <- d$year <- NULL

	carobiner::write_files(path, meta, d, long = dSoil, issues=issues, notes=notes)
}


