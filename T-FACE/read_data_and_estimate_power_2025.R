rm(list = ls())



myfiles <- list.files("Z:\\tface_data/2024/"
                      ,pattern = "raw"
                      ,recursive = TRUE
                      ,full.names = TRUE)

tdata <- read.csv(file = myfiles[1]
                  ,skip = 4
                  ,header = FALSE
                  ,sep = ","
                  ,stringsAsFactors = FALSE
                  ,colClasses = 'character'
)


# Clear the contects of the existing data.frame and add more records than needed to hold the rest of the day.
# The records are estimated from the number of days of data and number of rings.
# This is necessary because of how R handles memory while reading external data. Without this reading is very slow, and some computers might run out of memory. 
tdata[1:88698,] <- NA
tdata$file_source <- NA # Add variable to show which file a record comes from. Used for handling data errors.
tdata$records <- NA # Add a variable to show how many records are in each file. Usd for handling data errors.


# Read every file and load it into the data.frame. Also prints the last read file and number of records, which is helpful for finding incorrectly formatted files.
running_total <- 0
my_counter <- 0
for (f in myfiles) {
  tf <- read.csv(f
                 ,skip = 4
                 ,header = FALSE
                 ,sep = ","
                 ,stringsAsFactors = FALSE
                 ,colClasses = 'character'
  )
  tf$file_source <- f
  records <- nrow(tf)
  tf$records <- records
  tdata[(my_counter+1):(my_counter+records),] <- tf
  my_counter <- my_counter+records
  print(paste(f, records))
  running_total = running_total+records
}

rm(f,tf,my_counter,records,running_total)


# Rename the variables from the default x_1...


names(tdata) <- c('TIMESTAMP',	'RECORD',	'TbodyRC_Avg',	'TbodyHC_Avg',	'mV_tpileR_Avg',	'mV_tpileH_Avg',	'TadjH_Avg',	'Target',	'PID_out_Avg',	'PID_lmt_Avg',	'ScldOut_Avg',	'Pnl_Tmp_Avg',	'heatmanset',	'rainon_Avg', 'file_source', 'number_of_records')

# Remove excess records created in the previous steps. Using "reporting_type" should accurately find only those records.
tdata <- tdata[!is.na(tdata$TIMESTAMP),]

tdata$id <- gsub(".*R.*_(.*)_24_.*","\\1",tdata$file_source)

tdata <- tdata[!duplicated(tdata),]

tdata$datetime <- as.POSIXct(tdata$TIMESTAMP,tz = 'GMT', format = "%Y-%m-%d %H:%M:%S")
tdata$ScldOut_Avg <- as.numeric(tdata$ScldOut_Avg)
tdata$ScldOut_Avg_scrubbed <- ifelse(tdata$ScldOut_Avg != 10000,tdata$ScldOut_Avg, NA)

tdata$wattxminute <- tdata$ScldOut_Avg*0.04
tdata$KWxhour <- tdata$wattxminute*60/1000

10000*2.4/10/1000/60
tdata$wattxminutescrubbed <- tdata$ScldOut_Avg_scrubbed*0.04
tdata$KWxhourscrubbed <- tdata$wattxminutescrubbed*60/1000

tdatasubmetertest <- tdata[tdata$id == "Aphrodite",]
tdatasubmetertest <- tdatasubmetertest[tdatasubmetertest$datetime >= as.POSIXct("2024-08-05 00:00:00", tz = "GMT"),]
tdatasubmetertest <- tdatasubmetertest[tdatasubmetertest$datetime <= as.POSIXct("2024-08-20 15:00:00", tz = "GMT"),]

plot(tdatasubmetertest$datetime,tdatasubmetertest$KWxhour, type = 'l')

sum(tdatasubmetertest$ScldOut_Avg, na.rm = TRUE)
sum(tdatasubmetertest$KWxhour, na.rm = TRUE)

sum(tdatasubmetertest$ScldOut_Avg_scrubbed, na.rm = TRUE)
sum(tdatasubmetertest$KWxhourscrubbed, na.rm = TRUE)


tdatasub <- tdata[tdata$datetime < as.POSIXct("2024-08-05", tz = "GMT"),]
tdatasub <- tdatasub[tdatasub$datetime >= as.POSIXct("2024-06-01", tz = "GMT"),]
sum(tdatasub$ScldOut_Avg_scrubbed, na.rm = TRUE)
sum(tdatasub$KWxhourscrubbed, na.rm = TRUE)
