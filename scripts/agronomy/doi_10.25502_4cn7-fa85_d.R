# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Cassava Weed Management Data - Herbicide Screening 2014

The ‘Sustainable Weed Management Technologies for Nigeria’ was a 5-year project that was developed and assessed with smallholder farmer participation modern, relevant and appropriate cassava weed management technologies suitable for sustainable intensification in major agro-ecological (humid rainforest, forest transition savanna and southern Guinea savanna) and socio-economic conditions of Nigeria. An important goal of the project was to help smallholder cassava growers achieve sustainable increases in their productivity and incomes through the development and adoption of improved weed control methods. The project evaluated enhanced cassava agronomy, including judicious, safe use of herbicides, toward improved weed management, across 4 states in Nigeria where cassava is central to food security and livelihoods of 4.5 million farm families.
Though Nigeria is still the global leader in the overall production of cassava with about 50 million tons on 3.8 million hectares, average yields in Nigeria are only about half of those in leading countries in Asia, and less than half of those typical from researcher-run trials in Nigeria. Diverse factors are responsible for low productivity on about 4.5 million cassava farms, but poor weed management is generally among the principal factors. Weed control in the humid tropics is always a challenge, but compared to most other field crops, weed control in cassava systems is much more demanding. The crop is in the field for a long time (12 to 18 months), and is sown at wide spacing, resulting in ample opportunity for weeds to occupy space under the cassava canopy and reduce productivity. Although weeds are one of the most important constraints to improving cassava productivity; for high yields, good weed control needs to be coupled with improved varieties sown in the right densities at the right time. Adequate plant nutrition and pest control are also important; however, such inputs will not result in better yields if weeds are not controlled.
Hand weeding is the predominant weed control practice on smallholder cassava farms. Conventionally, farmers weed cassava three times, but in cassava farms where perennial weeds, such as Imperata, are predominant, extra hoe weeding may be required. Weeding takes 50 to 80% of the total labor budget. Up to 200-500 hours of labor for mostly women and children per ha are needed to prevent economic cassava root losses in Nigeria. IITA and its partners are therefore, through this project conducted research that developed innovative weed management practices, combining improved varieties, proper planting dates, plant populations, and plant nutrition, all coupled to intercropping and tillage options, through well-focused trials in the three agro-ecologies where cassava dominates in Nigeria. Herbicides, meeting globally accepted conventions and safety thresholds appropriate for smallholders, were tested for efficacy and economic merit. Multi-location on-station/off-station trials were followed with participatory farmer evaluations. Extension manuals and other tools for farmer and applicator learning were developed.
Results from this project showed that with appropriate weed management couple with best cassava agronomy cassava growers in can more than double the national yield average in Nigeria.
"

issues <- "
	herbicide_amount values parsed from treatment labels are formulated product rates (L/ha or kg/ha, not kg a.i./ha), and Merlin75WG omits its rate from the label (set to NA).
	Six plots have NA total root yield (WtTRootthaNt), including Og14FMn3137 which reports WtOkRootthaNt = 61.23 t/ha.
"

notes <- "
	Mapped active ingredients for premixed commercial herbicides from Ekeleme et al. (2020, doi:10.1017/wet.2020.26).
	Set herbicide_amount = 0 for HoeWeeded plot and Unweeded plot, and weeding_done = FALSE for Unweeded plot.
	Merged CropSystem from the weed species file to set intercrops (maize for Intercrop, none for Monocrop).
	MISSING: N_fertilizer, P_fertilizer, K_fertilizer, irrigated, and yield_moisture are not reported.
	NOT PROCESSED: multi-WAT sprouting, injury, weed control efficacy, weed dry biomass, and per-species weed density columns (Wdden_m2_04WAT..08WAT).
"

	uri <- "doi:10.25502/4cn7-fa85/d"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = "doi:10.1017/wet.2020.26",
		project = NA,
		carob_effort = NA,
		carob_date = "2025-10-29",
		design = NA,
		data_type = "experiment",
		treatment_vars = "herbicide_product;herbicide_amount",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100
	)

	f1 <- ff[basename(ff) == "herbscreen2014_weedspp_first_second_seasons_all_loc_datafile_rft.csv"]
	f2 <- ff[basename(ff) == "herbscreen2014_yield_first_second_seasons_all_loc_datafile_rft.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)

	d1 <- data.frame(
		trial_id = r1$UniqueID,
		year = r1$Year,
		season = r1$Season,
		adm1 = r1$Location,
		location = carobiner::fix_name(r1$Site, "title"),
		plot_no = r1$PlotNo,
		rep = r1$Rep,
		treatment = r1$Treatment,
		crop_system = r1$CropSystem,
		weed_species = r1$WeedSpecies
	)

	d <- data.frame(
		record_id = seq_len(nrow(r2)),
		trial_id = r2$UniqueID,
		year = r2$Year,
		season = r2$Season,
		adm1 = r2$Location,
		location = carobiner::fix_name(r2$Site, "title"),
		plot_no = r2$PlotNo,
		rep = as.integer(r2$Rep),
		treatment = r2$Treatment,
		latitude = r2$Latitude,
		longitude = r2$Longitude,
		geo_from_source = TRUE,
		country = "Nigeria",
		crop = "cassava",
		plant_density = r2$Standha_CasNt,
		yield = r2$WtTRootthaNt * 1000,
		yield_marketable = r2$WtOkRootthaNt * 1000,
		y_stems = r2$WtStemthaNt * 1000,
		yield_part = "roots",
		planting_date = as.character(as.Date(r2$Date_Planted_Cas, "%m/%d/%Y")),
		harvest_date = as.character(as.Date(r2$Date_Harvested_Cas, "%m/%d/%Y")),
		soil_pH = r2$pH_H2O,
		soil_SOC = r2$OC,
		soil_N_total = r2$N * 10000, # % -> mg/kg
		soil_P = r2$P,
		soil_Ca_exch = r2$Ca,
		soil_Mg_exch = r2$Mg,
		soil_K_exch = r2$K,
		soil_sand = r2$SAND_pct,
		soil_silt = r2$SILT_pct,
		soil_clay = r2$CLAY_pct,
		on_farm = TRUE,
		is_survey = FALSE,
		plot_area = 16 # m2
	)

	# correct the spelling and use the accepted names
	d1$weed_species <- carobiner::replace_values(d1$weed_species, c(
		"Acmilla branchglossa" = "Acmella brachyglossa", "Acroceras zizaniodes" = "Acroceras zizanioides",
		"Althernanthera spp" = "Alternanthera sp.", "Amarantus spinosus" = "Amaranthus spinosus", "Aspilla africana" = "Aspilia africana",
		"Axonopus sp" = "Axonopus sp.", "Bideenpilosa" = "Bidens pilosa", "Brachiaria spp" = "Brachiaria sp.",
		"Broadleaf 1" = "unidentified broadleaf", "Calapogonium mucunoides" = "Calopogonium mucunoides",
		"Carsia obtusifolia" = "Cassia obtusifolia", "Chamachrista" = "Chamaecrista sp.", "Chloria pilosa" = "Chloris pilosa",
		"Corchorus olitorus" = "Corchorus olitorius", "Corchorus tricularia" = "Corchorus trilocularis", "Crotalaria spp" = "Crotalaria sp.",
		"Cyathula prosrata" = "Cyathula prostrata", "Cyper haspar" = "Cyperus haspan", "Cyper rotundus" = "Cyperus rotundus",
		"Cyper sedge" = "sedge", "Dioscorea spp" = "Dioscorea sp.", "Eragrostis spp" = "Eragrostis sp.",
		"Euphorpia heterophylla" = "Euphorbia heterophylla", "Euphorpia hyssopifolia" = "Euphorbia hyssopifolia",
		"Fimbristylis littoralis/bulbistylis" = "Fimbristylis littoralis", "Fimbryastilia" = "Fimbristylis sp.",
		"Furbristalia" = "Fimbristylis sp.", "Gomephrena celosiodes" = "Gomphrena celosioides", "Grasses" = "grass",
		"Heterostis rotundifolia" = "Heterotis rotundifolia", "Hibscus asper" = "Hibiscus asper", "Hydrolea" = "Hydrolea sp.",
		"Hyptis spp" = "Hyptis sp.", "Ipomea batata" = "Ipomoea batatas", "Ipomea involucrata" = "Ipomoea involucrata",
		"Ipomea mauritiana" = "Ipomoea mauritiana", "Ipomea triloba" = "Ipomoea triloba", "Ipomea vagans" = "Ipomoea vagans",
		"Kylinga" = "Kyllinga sp.", "Kylinga erecta" = "Kyllinga erecta", "Leucena cencocepleta" = "Leucaena leucocephala",
		"Leurya aestuans" = "Fleurya aestuans", "Lycopasicum esculenta" = "Lycopersicon esculentum", "Mariscus" = "Mariscus sp.",
		"Mariscus alternifolia" = "Mariscus alternifolius", "Mimosa" = "Mimosa sp.", "Mtracarpus" = "Mitracarpus sp.", "NoWeed" = "none",
		"Oldenladia spp" = "Oldenlandia sp.", "Pasiflora spp" = "Passiflora sp.", "Paspalum" = "Paspalum sp.",
		"Pasplum scrobiculatum" = "Paspalum scrobiculatum", "Pennisetum polysachion" = "Pennisetum polystachion",
		"Phyllantus amarus" = "Phyllanthus amarus", "Physalis anguiculata" = "Physalis angulata", "Physalis micratha" = "Physalis micrantha",
		"Physalis spp" = "Physalis sp.", "Portulace olearcea" = "Portulaca oleracea", "Pouzozia" = "Pouzolzia sp.",
		"Psophocapus" = "Psophocarpus sp.", "Rottboellia" = "Rottboellia sp.", "Scoparia spp" = "Scoparia sp.", "Sedges" = "sedge",
		"Serena occidentalis" = "Senna occidentalis", "Seteria barbata" = "Setaria barbata", "Seteria pumula" = "Setaria pumila",
		"Sida rhmbifolia" = "Sida rhombifolia", "Sidas acuta" = "Sida acuta", "Spermacoce spp" = "Spermacoce sp.",
		"Spigella anthelmia" = "Spigelia anthelmia", "Tephorsia bracteolata" = "Tephrosia bracteolata", "Tephrosia like" = "Tephrosia sp.",
		"Tephrosia vogelli" = "Tephrosia vogelii", "Tithonia diversifoilia" = "Tithonia diversifolia", "Tridax pocumbens" = "Tridax procumbens",
		"Triumphetta sp" = "Triumfetta sp.", "Unidentified spp" = "unknown", "Unknown weed" = "unknown", "Urena spp" = "Urena sp.",
		"Veronia" = "Vernonia sp.", "ludwajia" = "Ludwigia sp."
	))

	keys <- c("trial_id", "year", "season", "adm1", "location", "plot_no", "rep", "treatment")
	cs <- unique(d1[, c(keys, "crop_system")])
	d <- merge(d, cs, by = keys, all.x = TRUE, sort = FALSE)
	stopifnot(nrow(d) == nrow(r2))
	d$intercrops <- ifelse(d$crop_system == "Intercrop", "maize",
		ifelse(d$crop_system == "Monocrop", "none", NA_character_))

	w <- merge(d1[, c(keys, "weed_species")], d[, c(keys, "record_id")], by = keys)
	long <- unique(data.frame(record_id = w$record_id, weed_species = w$weed_species))

	# Parse herbicide product and rate (note: Merlin75WG embeds 75% formulation strength, not rate)
	amt_str <- ifelse(d$treatment %in% c("HoeWeeded plot", "Unweeded plot"), "0",
		ifelse(d$treatment == "Merlin75WG", NA_character_,
			gsub("[^0-9\\.]", "", d$treatment)))
	d$herbicide_amount <- as.numeric(amt_str)

	prod <- gsub("[0-9\\.]+(L|kg)?$", "", d$treatment)
	prod_map <- c(
		"Authority" = "sulfentrazone",
		"Bullet" = "acetochlor;atrazine;terbuthylazine",
		"Callisto" = "mesotrione",
		"Challenge" = "aclonifene",
		"CodalGold" = "prometryn;s-metolachlor",
		"Fierce" = "flumioxazin;pyroxasulfone",
		"Gardoprim" = "s-metolachlor;terbuthylazine",
		"GoalTender" = "oxyfluorfen",
		"HoeWeeded plot" = "none",
		"Lagon" = "aclonifene;isoxaflutole",
		"Liberator" = "flufenacet;diflufenican",
		"Merlin75WG" = "isoxaflutole",
		"MerlinFlexx" = "isoxaflutole;cyprosulfamide",
		"MerlinTotal" = "isoxaflutole;indaziflam",
		"Metric" = "metribuzin",
		"Movon" = "flufenacet;diflufenican;flurtamone",
		"PrimextraG" = "s-metolachlor;atrazine",
		"Sencor" = "metribuzin",
		"SencorPlus" = "metribuzin;indaziflam",
		"Stallion" = "clomazone;pendimethalin",
		"Unweeded plot" = "none",
		"Vigon" = "flufenacet;diflufenican;flurtamone",
		"Wing-P" = "pendimethalin;dimethenamid-p"
	)
	stopifnot(all(prod %in% names(prod_map)))
	d$herbicide_product <- unname(prod_map[prod])
	d$herbicide_used <- d$herbicide_product != "none"
	d$weeding_done <- d$treatment != "Unweeded plot"
	d$weeding_method <- ifelse(d$treatment == "HoeWeeded plot", "hoeing", NA_character_)

	d$plot_no <- d$year <- d$crop_system <- NULL

	carobiner::write_files(path, meta, d, long = long, issues=issues, notes=notes)
}
