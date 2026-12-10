# R script for EiA version of"carob"

## ISSUES
# 1. DOI missing
# 2. Data reads are still unstable and user needs to have access
# 3. License is missing (CC-BY)?

carob_script <- function(path) {
	
	"
	SOME DESCRIPTION GOES HERE...

"
	
	uri <- "GdaA2DubbI5JYVtSrlLmOKD"
	group <- "eia"
	
	meta <- data.frame(
		uri = uri,
		dataset_id = uri,
		publication = NA,
		authors = "Hung Van Nguyen",
		data_institute = "IRRI",
		title = NA,
		group = group,
		license = 'none',
		carob_contributor = "Cedric Ngakou",
		usecase_code = "USC018",
		usecase_name = 'Vietnam-DSRC-Validation',
		activity = 'validation',
		treatment_vars = "none",
		response_vars = "none",
		project = 'Excellence in Agronomy',
		data_type = "experiment",
		carob_date = "2026-11-08",
		notes = NA
	)
	
	# Manually build path (this can be automated...)
	dir.create(
		#"/home/jovyan/eia-carob1/data/raw/eia/Vietnam-DSRC-Validation",
		paste(path,"data", "raw", "eia", uri, sep = "/"),
		recursive = TRUE,
		showWarnings = FALSE
	)
	ff <- carobiner::get_data(uri = uri, path = path, group = group, files = list.files("~/carob-eia/data/raw/eia/Vietnam-DSRC-Validation/", full.names = T))
	
	# Retrieve relevant file(s)
	f1 <- ff[basename(ff) == "EiA_DSRC_Vietnam_Validation_clean_2018_2024.xlsx"]
	
	# Read relevant file(s) 
	#r1 <- readxl::read_excel(f1)
	r1 <- carobiner::read.excel(f1, fix_names = TRUE, na =c("n/a"))
	
	d <- data.frame(
		reference = r1$Reference,
		trial_id = r1$Trial.ID,
		year = r1$Year,
		planting_date = substr(r1$Year, 1, 4),
		harvest_date = substr(r1$Year, 6, 9),
		season = r1$Season,
		adm1 = r1$Province,
		On_farm = grepl("On-farm", r1$Trial.type.on.station.on.farm),
		treatment = r1$Treatment.to.be.used.for.meta.analysis,
		planting_method = ifelse(grepl("mDSR", r1$Treatment.to.be.used.for.meta.analysis), "direct seeding",
								 ifelse(grepl("drum seeder", r1$Treatment.to.be.used.for.meta.analysis), "drum seeding",
								 	   ifelse(grepl("transplanting", r1$Treatment.to.be.used.for.meta.analysis), "transplaning", "none"))),
		seed_rate = r1$Seed.rate.kg.ha,
		N_fertilizer = r1$Ferilizer.N.kg.ha,
		P_fertilizer = r1$Ferilizer.P2O5.kg.ha/2.20,
		K_fertilizer = r1$Ferilizer.K2O.kg.ha/1.2051,
		#r1$`No. of pesticide application`,
		yield = r1$Yield.t.ha*1000,
		#labour =  r1$Labor.productivity.kg.day,
		net_benefit = r1$Net.income.USD.ha.1,
		currency = "USD",
		emission_GHG = r1$GHGe.kg.CO2eq.ha,
		soil_CO2 = r1$CF.Total.kg.CO2eq.kg.rice,
		previous_crop_burnt = grepl("Straw burned", r1$Note),
		residue_prevcrop_used = grepl("Straw incorporated", r1$Note),
		crop = "rice"
	)
	d[d== ""] <- NA
	## Adding lon and lat coordinate 
	
	geo <- data.frame(
		adm1 = c("Can Tho", "Tien Giang", "Long An", "Soc Trang", "Dong Thap" ),
		longitude = c(105.5303,  106.3088	, 106.1714, 105.9261, 105.6075),
		latitude = c(10.1145, 10.3973, 10.7295, 9.5581, 10.5646),
		geo_from_source = FALSE,
		geo_source = "GADM 4.1, adm1",
		geo_uncertainty = c(37841, 57856, 77521, 43467, 59742)
	)
	
	d <- merge(d, geo, by= "adm1", all.x = TRUE)
	d$longitude <- round(d$longitude, 2)
	d$latitude <- round(d$latitude, 2)
	
	d$is_survey <- FALSE
	d$irrigated <- NA
	d$year <- NULL 
	d$usecase_name = "Vietnam-DSRC-Validation"
	#write.csv(d, paste(path, "compiled_data28.csv", sep= "/"), row.names = FALSE)
	
	carobiner::write_files(meta, d, path=path)
	
}
