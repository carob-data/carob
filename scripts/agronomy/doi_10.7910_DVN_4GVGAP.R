# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# count        soil macrofauna or mesofauna density (individuals/m2) or species richness/abundance index
# taxon        taxonomic group name or summary index (species richness, species abundance)
# tax_domain   soil fauna size class ("Macrofauna" or "Mesofauna")

carob_script <- function(path) {

"
Replication Data for: Soil Biological Indices in Short and Long-Term Experiments in Kenya

Improving soil health by utilizing the appropriate tillage, cropping systems and soil management practices is important for enhanced soil quality and agricultural productivity. Of key importance is effect of these factors on the persistence of soil faunal diversity, biomass and their performance in the soil. Studies on the interactive effects of tillage, cropping systems and management practices on soil biology, diversity, abundance and activities in tropical agriculture is still scanty. With that regard, this study was crucial in investigating the effects of different tillage and cropping systems with varying rates of organic and inorganic inputs (i.e., maize stubble, manure, inorganic fertilizers and lime) on the abundance, biomass, taxonomic diversity and extracellular phosphatase enzyme activities of soil microbes, macro and mesofauna. Both Conservation agriculture and conventional tillage with rotations, intercrops and continuous cereal and legumes were compared within two long-term experiments, representing the prevailing conditions on sub-humid regions of the tropics. Also, data for one short term trial at Kenya Agricultural and Livestock Research Organization (KALRO) Kakamega station is included.
"

notes <- "
	Soil biological study (no crop yield data): soil macrofauna/mesofauna by depth (0-15, 15-30 cm) in long, and microbial biomass/phosphatase enzyme activities in d.
	Residue (+R = 2000 kg/ha) and lime (+L = 2000 kg/ha) rates in file 04 come from 01. Codes.xls; Minjingu P+micronutrient treatment has unreported numeric N/P rates (stored as fertilizer_type = 'Minjingu 1100').
	Fixed duplicate Rep = 1 typo (rows 21 and 54, KALRO CA ZTMBi+CR) to Rep = 3 in both Macrofauna and Mesofauna files.
	Georeferenced Embu-LT, KALRO Kakamega, Nyabeda (CT1), and Madeya (INM3, Siaya County) from published site locations and Google Maps (geo_from_source = FALSE).
	Missing: yield, yield_moisture, yield_part, K_fertilizer, planting_date, harvest_date (soil biological indices dataset).
	NOT PROCESSED
	01. Codes.xls: codebook only (used for treatment/unit decoding).
	05. Bacteria 2016.csv, 06. Fungi 2017.csv, 07. Bacteria 2017.csv: high-throughput microbial OTU/species abundance matrices (1400-2654 taxa), out of scope for carob.
"

	uri <- "doi:10.7910/DVN/4GVGAP"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIAT; UONBI",
		publication = "https://cgspace.cgiar.org/items/5439980c-e546-4f98-bed7-409a86445423",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "land_prep_method;crop_rotation;intercrops;residue_prevcrop_used",
		response_vars = "soil_MBC;soil_MBN;soil_MBP;soil_ACP;soil_ALP;taxon",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2026-08-18",
		carob_completion = 70,
		carob_effort = 3
	)

	f2 <- ff[basename(ff) == "02. Macrofauna.csv"]
	f3 <- ff[basename(ff) == "03. Mesofauna.csv"]
	f4 <- ff[basename(ff) == "04. Microbial Biomass and Enzyme Activities.csv"]

	r2 <- read.csv(f2)
	r3 <- read.csv(f3)
	r4 <- read.csv(f4)

	# 1. Macrofauna and Mesofauna (files 02 & 03)
	# Rows 21 and 54 (KALRO CA ZTMBi+CR) have Rep = 1 instead of 3 in both files
	r2_clean <- r2
	r2_clean$Rep[c(21, 54)] <- 3L
	col2 <- names(r2_clean)[!grepl("Site|Plot|Treat|Rep|Depth", names(r2_clean))]
	colnames(r2_clean) <- c("Site", "Plot", "Treat", "Rep", "Depth", paste0("Macrofauna_", col2))

	r3_clean <- r3
	r3_clean$Rep[c(21, 54)] <- 3L
	names(r3_clean) <- gsub("Descript", "Treat", names(r3_clean))
	col3 <- names(r3_clean)[!grepl("Site|Plot|Treat|Rep|Depth", names(r3_clean))]
	colnames(r3_clean) <- c("Site", "Plot", "Treat", "Rep", "Depth", paste0("Mesofauna_", col3))

	rr <- merge(r2_clean, r3_clean, by=c("Site", "Plot", "Treat", "Rep", "Depth"), all=TRUE)

	# One wide row per unique plot (Site x Plot x Treat x Rep), linking both depths in long via record_id
	plots1 <- unique(rr[, c("Site", "Plot", "Treat", "Rep")])
	plots1$record_id <- seq_len(nrow(plots1))
	rr <- merge(rr, plots1, by=c("Site", "Plot", "Treat", "Rep"), all.x=TRUE)

	col_tax <- names(rr)[grepl("Macrofauna_|Mesofauna_", names(rr))]
	d_lon <- rr[, c("record_id", "Depth", col_tax)]
	d_lon <- reshape(d_lon, varying=col_tax, v.names="count", direction="long")
	domain <- as.data.frame(do.call(rbind, strsplit(col_tax[d_lon$time], "_", fixed=TRUE)))
	tx <- c(
		"acari"="acarina", "collemb"="collembola", "diplur"="dipluran", "symp"="symphyla",
		"enchyt"="enchytraeids", "proturan"="proturan", "arachnid"="arachnida",
		"richness"="species richness", "abund"="species abundance", "olig"="oligochaeta",
		"coleo"="coleoptera", "hym"="hymenoptera", "dipt"="diptera", "isopt"="isoptera",
		"lepid"="lepidoptera", "diplop"="diplopoda", "chilop"="chilopoda", "arane"="araneae",
		"hemip"="hemiptera", "orthop"="orthoptera", "blatt"="blattodea", "odonata"="odonata",
		"isopod"="isopoda", "richness.total"="total species richness"
	)
	d_lon$taxon <- unname(tx[tolower(domain$V2)])
	d_lon$tax_domain <- domain$V1
	d_lon$depth_top <- as.numeric(sub("-.*", "", d_lon$Depth))
	d_lon$depth_bottom <- as.numeric(sub(".*-", "", d_lon$Depth))
	d_lon$id <- d_lon$time <- d_lon$Depth <- NULL
	rownames(d_lon) <- NULL

	loc1 <- carobiner::fix_name(plots1$Site, "title")
	loc1[loc1 == "Kalro"] <- "KALRO Kakamega"
	d1 <- data.frame(
		record_id = plots1$record_id,
		country = "Kenya",
		location = loc1,
		trial_id = loc1,
		plot_id = as.character(plots1$Plot),
		rep = as.integer(plots1$Rep),
		treatment = plots1$Treat,
		land_prep_method = ifelse(grepl("CT|FarmerP", plots1$Treat), "conventional", "none"),
		intercrops = ifelse(grepl("ZTMSi", plots1$Treat), "soybean",
			ifelse(grepl("CTMBi|ZTMBi", plots1$Treat), "common bean", "none")),
		crop_rotation = ifelse(grepl("ZTMSr|CTMSr", plots1$Treat), "maize;soybean", "none"),
		residue_prevcrop_used = grepl("\\+CR", plots1$Treat),
		residue_prevcrop = ifelse(grepl("-CR", plots1$Treat), 0, NA_real_),
		crop = ifelse(grepl("SB", plots1$Treat), "common bean", "maize"),
		on_farm = loc1 != "KALRO Kakamega"
	)

	# 2. Microbial Biomass and Enzyme Activities (file 04)
	ste <- c("CT1"="Nyabeda", "INM"="Madeya", "KAL"="KALRO Kakamega")
	loc2 <- unname(ste[r4$Site])
	n4 <- trimws(gsub("N", "", r4$N))
	n4[n4 == ""] <- NA_character_
	p4 <- trimws(gsub("P", "", r4$P))
	p4[p4 == ""] <- NA_character_
	res4 <- trimws(r4$Residue)
	lim4 <- trimws(r4$Lime)
	is_minj <- grepl("Minjingu", r4$Fert, ignore.case=TRUE)
	is_man <- grepl("\\+Manure", r4$Treatment.description)

	d2 <- data.frame(
		record_id = as.integer(nrow(plots1) + seq_len(nrow(r4))),
		country = "Kenya",
		location = loc2,
		trial_id = loc2,
		plot_id = as.character(r4$Plot),
		rep = as.integer(r4$Rep),
		treatment = trimws(r4$Treatment.description),
		N_fertilizer = as.numeric(n4),
		P_fertilizer = as.numeric(p4),
		fertilizer_type = ifelse(is_minj, "Minjingu 1100", NA_character_),
		OM_used = is_man,
		OM_type = ifelse(is_man, "farmyard manure", NA_character_),
		# From 01. Codes.xls: +R = 2 t/ha residue, -R = 0; +L = 2 t/ha lime, -L = 0
		residue_prevcrop_used = grepl("\\+R", res4),
		residue_prevcrop = ifelse(grepl("\\+R", res4), 2000, 0),
		lime = ifelse(grepl("\\+L", lim4), 2000, 0),
		land_prep_method = ifelse(grepl("CT", r4$Tillage), "conventional", "reduced tillage"),
		crop_rotation = tolower(gsub("-", ";", ifelse(grepl("rotation", r4$CS),
			trimws(gsub("rotation| \\(T-M\\)|\\(T-M-M\\)", "", r4$CS)), "none"))),
		intercrops = ifelse(grepl("soybean intercropping", r4$CS, ignore.case=TRUE), "soybean",
			ifelse(grepl("beans intercrop", r4$CS, ignore.case=TRUE), "common bean", "none")),
		crop = "maize",
		soil_ACP = r4$ACP, # acid phosphatase (ug p-nitrophenol/g/h)
		soil_ALP = r4$ALP, # alkaline phosphatase (ug p-nitrophenol/g/h)
		soil_MBC = r4$MBC, # mg/kg
		soil_MBN = r4$MBN, # mg/kg
		soil_MBP = r4$MBP, # mg/kg
		on_farm = loc2 != "KALRO Kakamega"
	)

	d <- carobiner::bindr(d1, d2)

	geo <- data.frame(
		location = c("Embu-Lt", "KALRO Kakamega", "Nyabeda", "Madeya"),
		adm1 = c("Embu", "Kakamega", "Siaya", "Siaya"),
		longitude = c(37.450, 34.7507, 34.411, 34.4038),
		latitude = c(-0.532, 0.2828, 0.133, 0.1384),
		geo_from_source = FALSE,
		geo_source = c("Google Maps", "Google Maps", "Google Maps", "CIAT INM3 site")
	)
	d <- merge(d, geo, by="location", all.x=TRUE)
	d$is_survey <- FALSE
	d$irrigated <- NA

	carobiner::write_files(path, meta, d, long=d_lon, notes=notes)
}


