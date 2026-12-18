require(lattice)

rm(list = ls())



myfiles <- list.files("Z:\\tface_data/2025/"
                      ,pattern = "raw"
                      ,recursive = FALSE
                      ,full.names = TRUE)

tdata <- read.csv(file = myfiles[1]
                  ,skip = 4
                  ,header = FALSE
                  ,sep = ","
                  ,stringsAsFactors = FALSE
                  ,colClasses = 'character'
)


# Clear the contents of the existing data.frame and add more records than needed to hold the rest of the day.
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


names(tdata) <- c('TIMESTAMP',	'RECORD',	'TbodyRC_Avg',	'TbodyHC_Avg',	'mV_tpileR_Avg',	'mV_tpileH_Avg',	'TadjH_Avg',	'Target',	'PID_lmt_Avg',	'ScldOut_Avg',	'Pnl_Tmp_Avg',	'heatmanset',	'is_raining_Avg','ekmMeterPulseCount_Tot','ekmMeterKWh', 'file_source', 'number_of_records')

# Remove excess records created in the previous steps. Using "TIMESTAMP" should accurately find only those records.
tdata <- tdata[!is.na(tdata$TIMESTAMP),]

tdata$id <- gsub(".*R.*_(.*)_25_.*","\\1",tdata$file_source)

#Fix array with unusual label
tdata[tdata$id == "63801",]$id <- "Aphrodite 63801"

tdata <- tdata[!duplicated(tdata),]

#### Pumpkin project ####


myfiles <- list.files("Z:\\tface_data/2025/HotPumpkin/"
                      ,pattern = "raw"
                      ,recursive = TRUE
                      ,full.names = TRUE)

tdatap <- read.csv(file = myfiles[1]
                   ,skip = 4
                   ,header = FALSE
                   ,sep = ","
                   ,stringsAsFactors = FALSE
                   ,colClasses = 'character'
)


# Clear the contents of the existing data.frame and add more records than needed to hold the rest of the day.
# The records are estimated from the number of days of data and number of rings.
# This is necessary because of how R handles memory while reading external data. Without this reading is very slow, and some computers might run out of memory. 
tdatap[1:88698,] <- NA
tdatap$file_source <- NA # Add variable to show which file a record comes from. Used for handling data errors.
tdatap$records <- NA # Add a variable to show how many records are in each file. Usd for handling data errors.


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
  tdatap[(my_counter+1):(my_counter+records),] <- tf
  my_counter <- my_counter+records
  print(paste(f, records))
  running_total = running_total+records
}

rm(f,tf,my_counter,records,running_total)


# Rename the variables from the default x_1...

names(tdatap) <- c('TIMESTAMP',	'RECORD',	'TbodyRC_Avg',	'TbodyHC_Avg',	'mV_tpileR_Avg',	'mV_tpileH_Avg',	'TadjH_Avg',	'Target', "something",	'PID_lmt_Avg',	'ScldOut_Avg',	'Pnl_Tmp_Avg',	'heatmanset',	'is_raining_Avg','ekmMeterPulseCount_Tot','ekmMeterKWh', 'file_source', 'number_of_records')

# Remove excess records created in the previous steps. Using "TIMESTAMP" should accurately find only those records.
tdatap <- tdatap[!is.na(tdatap$TIMESTAMP),]

tdatap$id <- gsub(".*/(.*)_.*","\\1",tdatap$file_source)

#Fix array with unusual label

tdatap <- tdatap[!duplicated(tdatap),]


tdatap$something <- NULL

tdatat <- rbind(tdata,tdatap)
tdata <- tdatat
#### Summarize ####




tdata$datetime <- as.POSIXct(tdata$TIMESTAMP,tz = 'GMT', format = "%Y-%m-%d %H:%M:%S")
tdata$ScldOut_Avg <- as.numeric(tdata$ScldOut_Avg)
tdata$ekmMeterPulseCount_Tot <- as.numeric(tdata$ekmMeterPulseCount_Tot)

tdata$ScldOut_Avg_scrubbed <- ifelse(tdata$ScldOut_Avg != 10000,tdata$ScldOut_Avg, NA)
tdata$ekmMeterKWhAdj <- tdata$ekmMeterPulseCount_Tot/800


10000*2.4/1000
tdata$wattxminute <- tdata$ScldOut_Avg*24
tdata$KWxhour <- (tdata$wattxminute/60/1000)

tdata$wattxminutescrubbed <- tdata$ScldOut_Avg_scrubbed*24
tdata$KWxhourscrubbed <- (tdata$wattxminutescrubbed/60/1000)

#Scaling the calculated kWh from ScldOut to the actual usage measured by the meter.
# 4 kWh at 10 minutes calculated, to 3.88 kWh at 10 minutes measured
tdata$KWxhourScaled <- tdata$KWxhour*0.97 

sum(tdata$KWxhour)
sum(tdata$KWxhourScaled)
sum(tdata$ekmMeterPulseCount_Tot)/800
sum(tdata$ekmMeterKWhAdj)

sum(tdata$KWxhourscrubbed, na.rm = TRUE)


xyplot(ScldOut_Avg ~ datetime, groups = id, data = tdata ,type = 'l', auto.key = TRUE)

tdatasubmetertest <- tdata[tdata$id == "Aphrodite 63801",]

plot(tdatasubmetertest$datetime,tdatasubmetertest$KWxhour, type = 'l')
lines(tdatasubmetertest$datetime,tdatasubmetertest$ekmMeterKWhAdj, type = 'l', col = 'red')


sum(tdatasubmetertest$ScldOut_Avg, na.rm = TRUE)
sum(tdatasubmetertest$KWxhour, na.rm = TRUE)
sum(tdatasubmetertest$ekmMeterKWhAdj, na.rm = TRUE)

sum(tdatasubmetertest$ScldOut_Avg_scrubbed, na.rm = TRUE)
sum(tdatasubmetertest$KWxhourscrubbed, na.rm = TRUE)
sum(tdatasubmetertest$ekmMeterKWhAdj, na.rm = TRUE)

plot(tdatasubmetertest$ekmMeterKWhAdj, tdatasubmetertest$KWxhour)
abline(a=0, b=1, col = 'red')

tdatasub <- tdata[tdata$datetime < as.POSIXct("2025-09-25", tz = "GMT"),]
tdatasub <- tdatasub[tdatasub$datetime >= as.POSIXct("2025-07-24", tz = "GMT"),]
sum(tdatasub$ScldOut_Avg_scrubbed, na.rm = TRUE)
sum(tdatasub$KWxhourscrubbed, na.rm = TRUE)


#estimated total power usage
# using the meter alone under estimates because the meter was on one of the lower running arrays
# using the estimation from ScldOut over estimates because the output is not linear and the actual power usage is lower than expected from ScldOut.
# This splits the difference between the two methods
105555.3 + (141903.6-105555.3)/2
