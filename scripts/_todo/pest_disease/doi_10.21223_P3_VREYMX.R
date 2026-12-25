# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# source_field_location: farm community where the seed tubers were collected.
# source_field_elevation: elevation of the field where the seed tubers were collected (m).
# seed_tuber_weight: fresh weight of the planted seed tuber (g).
# seed_sprouts: number of sprouts on the seed tuber.
# seed_misshapen: was the seed tuber misshapen?
# seed_damaged: was the seed tuber mechanically damaged?
# seed_immature: was the seed tuber immature?
# emerged: had the plant emerged 45 days after planting?
# plant_part: what the pest or disease was scored on (seed tuber or daughter tubers).
# tuber_disorder: disorder that is not a pest or disease (misshapen, mechanical damage).
# tuber_disorder_incidence: tubers with the disorder (%).

carob_script <- function(path) {

"Replication Data for: Potato crop health quality and yield losses in Ecuador

A survey and a field experiment were performed in Ecuador to: (1) determine the incidence and severity of seed borne pests affecting the seed health quality, (2) understand how altitude and seed sources affect seed health quality, and (3) identify the influence of the seed health quality on the yield. The survey was performed, in 2010, in three provinces: Bolivar, Chimborazo and Tungurahua at an altitude between 2751 and 3634 meters above the sea level (m.a.s.l). It consisted on collecting tubers from farmers' fields, and assesing the prevalence of seed borne pests, and mechanical and physiological problems per tuber collected. These tubers were later planted (October 2010-December 2011) in a field experiment at CIP-Quito (altitude of 3058 m.a.s.l). Growth variables, yield and production quality were registered per tuber at harvest. The general characteristics of farmer fields (e.g., geographic information, farmer's seed sources, potato varieties and field sizes) are described in the \"Fields_Geographic_locations\" sheet, and the detailed information about the survey and field experiment is available in the \"Losses_yield_determination\" sheet."

	issues <- "
	Yields are from single plants, multiplied by the plant density. They are high because of the wide spacing and variable between plants.
	Each variety came from one to three farm fields, so the effects of variety, seed source and field cannot be separated.
	The cause of the cracking is uncertain. The dictionary says 'probably S. scabies', and it is stored as common scab.
	"

	notes <- "
	Each record is one plant, grown from one seed tuber.
	The crop grew at the CIP station in Quito. Coordinates, plant spacing (0.4 x 1.2 m) and seed treatment are from the publication.
	The fields where the seed was collected are described with the source_field variables and seed_source.
	Yield is the sum of the weights of four tuber size classes per plant, multiplied by the plant density.
	The variety means are within 1% of the means in the publication if the plants without tubers are left out.
	Yield is NA for the 49 plants that had not emerged after 45 days. It is zero for 24 plants that emerged but had no tubers.
	Planting was in October 2010, and the experiment ended in December 2011. The harvest was 130 to 180 days after planting.
	One plant height of 108.5 was in cm, the others were in m.
	One severity of '0,1' was changed to 0.1.
	One incidence of cracking of 140% was set to NA.
	Dataset P3/XVAGXC is an older version of these data. It was rejected.
	NOT PROCESSED
	The number and weight of tubers by size class (>80, 61-80, 41-60, <40 g). Only their totals are used.
	Brote (sprouting, not in the dictionary) and CIC (seed quality index).
	The coordinates of the farm fields where the seed was collected.
	"

	uri <- "doi:10.21223/P3/VREYMX"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP; INIAP; ESPOCH; UCE",
		publication = "https://dialnet.unirioja.es/descarga/articulo/6234723.pdf",
		project = NA,
		design = "Tubers from 11 farm fields planted at one site in one plot per field, without replicates",
		data_type = "experiment",
		treatment_vars = "variety;source_field_location;seed_source",
		response_vars = "yield;tuber_density;plant_height;disease_incidence;disease_severity;pest_severity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90,
		carob_effort = 5
	)

	f1 <- ff[basename(ff) == "Losses yield determination.xls"]
	f2 <- ff[basename(ff) == "Field geographic locations.xlsx"]

	r1 <- carobiner::read.excel(f1, na=c("", "NA", "."), guess_max=2000)
	r2 <- carobiner::read.excel(f2)

	r1$Rhizoctoniasis <- as.numeric(gsub(",", ".", r1$Rhizoctoniasis))
	r1$P_seg <- as.numeric(r1$P_seg)
	r1$P_cuar <- as.numeric(r1$P_cuar)
	r1$I_Agrietamiento[r1$I_Agrietamiento > 100] <- NA
	r1$Altura[which(r1$Altura > 10)] <- r1$Altura[which(r1$Altura > 10)] / 100

	varieties <- data.frame(
		Variedad = 1:6,
		variety = c("Dolores", "Única", "INIAP-Fripapa", "Chaucha Roja", "INIAP-Gabriela", "INIAP-Yana Shungo")
	)

	# Localidad: the field code in the dictionary, for each row of the sheet with the field locations.
	# The varieties in the two files agree with this.
	fields <- data.frame(
		Localidad = c(1, 3, 2, 10, 4, 5, 9, 6, 11, 7, 8),
		source_field_location = carobiner::fix_name(r2$`Community name`),
		source_field_elevation = r2$Altitude,
		seed_source = tolower(trimws(r2$`Seed source`))
	)

	# 0.4 x 1.2 m
	density <- 10000 / (0.4 * 1.2)

	r1$record_id <- 1:nrow(r1)

	d <- data.frame(
		record_id = r1$record_id,
		Localidad = r1$Localidad,
		Variedad = r1$Variedad,
		trial_id = "1",
		plot_id = as.character(r1$Localidad),
		country = "Ecuador",
		adm1 = "Pichincha",
		location = "CIP Quito",
		latitude = -0.3667,
		longitude = -78.55,
		elevation = 3058,
		geo_from_source = TRUE,
		geo_source = as.character(NA),
		geo_uncertainty = 2000,
		crop = "potato",
		on_farm = FALSE,
		is_survey = FALSE,
		planting_date = "2010-10",
		harvest_date = as.character(NA),
		row_spacing = 120,
		plant_spacing = 40,
		plant_density = density,
		seed_treatment = "captan;malathion",
		seed_tuber_weight = r1$Peso,
		seed_sprouts = as.integer(r1$NumBrote),
		seed_misshapen = r1$Deformidad == 1,
		seed_damaged = r1$D_mecanico == 1,
		seed_immature = r1$Pelona == 1,
		emerged = r1$Emerg == 1,
		stem_density = r1$Num_tallos * density,
		plant_height = r1$Altura * 100,
		tuber_density = rowSums(r1[, c("Num_prim", "Num_seg", "Num_ter", "Num_cuar")], na.rm=TRUE) * density,
		# g/plant to kg/ha
		yield = rowSums(r1[, c("P_prim", "P_seg", "P_ter", "P_cuar")], na.rm=TRUE) * density / 1000,
		yield_part = "tubers",
		yield_isfresh = TRUE,
		yield_moisture = as.numeric(NA),
		irrigated = NA,
		N_fertilizer = as.numeric(NA),
		P_fertilizer = as.numeric(NA),
		K_fertilizer = as.numeric(NA)
	)
	d$yield[!d$emerged] <- NA
	d$tuber_density[!d$emerged] <- NA
	d$stem_density[d$stem_density == 0] <- NA
	d$plant_height[d$plant_height == 0] <- NA

	d <- merge(d, varieties, by="Variedad", all.x=TRUE)
	d <- merge(d, fields, by="Localidad", all.x=TRUE)
	d <- d[order(d$record_id), ]
	d$Variedad <- d$Localidad <- NULL

	diseases <- data.frame(
		name = c("PVX", "PVY", "PVS", "PLRV", "APLV", "APMoV", "PVA", "PYVV", "Pie_Negro", "Agrietamiento", "Rhizoctoniasis", "Fusariosis", "Mancha_plateada", "Ronia", "S_Rhizoc", "S_Fusarium", "S_Agrietamiento", "I_Erwinia", "I_Rhizoc", "I_Fusarium", "I_Agrietamiento"),
		disease = c("potato virus X", "potato virus Y", "potato virus S", "potato leafroll virus", "Andean potato latent virus", "Andean potato mottle virus", "potato virus A", "potato yellow vein virus", "black leg", "common scab", "black scurf", "fusarium", "silver scurf", "powdery scab", "black scurf", "fusarium", "common scab", "black leg", "black scurf", "fusarium", "common scab"),
		variable = c(rep("virus", 8), rep("severity", 9), rep("incidence", 4)),
		plant_part = c(rep("seed tuber", 14), rep("daughter tubers", 7))
	)
	x <- lapply(1:nrow(diseases), \(i) {
		value <- r1[[diseases$name[i]]]
		data.frame(
			record_id = r1$record_id,
			plant_part = diseases$plant_part[i],
			disease = diseases$disease[i],
			value = value,
			variable = diseases$variable[i]
		)
	})
	x <- do.call(rbind, x)
	x <- x[!is.na(x$value), ]
	# virus: 0 is absent, 1 is present
	x$value[x$variable == "virus"] <- x$value[x$variable == "virus"] * 100
	x$variable[x$variable == "virus"] <- "incidence"
	inc <- x[x$variable == "incidence", ]
	inc$disease_incidence <- paste0(round(inc$value, 1), "%")
	sev <- x[x$variable == "severity", ]
	sev$disease_severity <- as.character(round(sev$value, 2))
	sev$severity_scale <- "0-100 (% of tuber area)"
	disease <- merge(sev, inc, by=c("record_id", "plant_part", "disease"), all=TRUE)
	disease <- disease[, c("record_id", "plant_part", "disease", "disease_severity", "severity_scale", "disease_incidence")]

	pests <- data.frame(
		name = c("Gusano_blanco", "Polilla", "Cutzo", "Gusano_alambre", "Pulguilla", "S_Gusano_blanco", "S_Cutzo", "I_Gusano_blanco", "I_Cutzo"),
		pest_species = c("Andean potato weevil", "potato tuber moth", "white grub", "wireworm", "flea beetle", "Andean potato weevil", "white grub", "Andean potato weevil", "white grub"),
		severity_scale = c(rep("0-100 (% of tuber area)", 7), rep("0-100 (% of tubers)", 2)),
		plant_part = c(rep("seed tuber", 5), rep("daughter tubers", 4))
	)
	pest <- lapply(1:nrow(pests), \(i) {
		data.frame(
			record_id = r1$record_id,
			plant_part = pests$plant_part[i],
			pest_species = pests$pest_species[i],
			pest_severity = as.character(round(r1[[pests$name[i]]], 2)),
			severity_scale = pests$severity_scale[i]
		)
	})
	pest <- do.call(rbind, pest)
	pest <- pest[!is.na(pest$pest_severity), ]

	disorder <- data.frame(
		record_id = rep(r1$record_id, 2),
		plant_part = "daughter tubers",
		tuber_disorder = rep(c("misshapen", "mechanical damage"), each=nrow(r1)),
		tuber_disorder_incidence = c(r1$I_Deformes, r1$I_Danio_Mec)
	)
	disorder <- disorder[!is.na(disorder$tuber_disorder_incidence), ]

	long <- carobiner::bindr(disease, pest, disorder)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
