#' Collecting Canadian Weather Observations
#'
#' Getting hourly and daily Canadian Weather Observations within a bounding box
#'
#' Automatically collecting hourly and daily climate data within a bounding box, c(Lon1,Lon2,Lat1,Lat2),
#' from the ECCC station list which is avaialbe in this package, data(Station.list.CAN)
#'
#' Note: Download wget (https://gnuwin32.sourceforge.net/packages/wget.htm or https://www.gnu.org/software/wget/)
#' and follow instruction if you have any issues downloading data
#'
#' @param Interval 1: Hourly 2: Daily
#' @param BOX.Point A bounding box, ex: c(-128,-110,49,60)
#' @param buffer Buffer in decimal degree (default=0.5)
#' @param Min.Record.Length Minimum record length in year(default=20 years).
#' If a record length of a ECCC station is less than Min.Record.Length, this station is excluded from the list.
#' @param Output.folder Output folder to store collected climate data
#' @param Internal logical value, If TRUE, the station inventory internally stored in this package is used. If users downloads a latest station inventory, it should be Internal=FALSE and users need to input Inventory.Loc (the folder and file name of station inventory).
#' @param Inventory.Loc Location and file name of station inventory. When Internal=FALSE, this is activated.
#'
#' @return Collected climate data (Station.Name_Year_Month_Hourly.csv or Station.Name_Year_Daily.csv),
#' Station list collected (Station_Inventory_Collected.csv)
#' @export
#'
#' @examples Downloading_ECCC_BOX(Interval=2,BOX.Point=c(-128,-110,49,60),buffer=0.5,
#' Min.Record.Length=20,Output.folder='Output/ECCC_Station/')
#'
Downloading_ECCC_BOX<-function(Interval,BOX.Point,buffer=0.5,Min.Record.Length=20,Output.folder='',
                               Internal=TRUE,Inventory.Loc=NULL){
  library(raster)

  if(Internal) {
    data(Station.list.CAN)
  } else {
    Station.list.CAN<-read.csv(Inventory.Loc,skip=3)
  }

  Bd_West<- BOX.Point[1]-buffer
  Bd_East<- BOX.Point[2]+buffer
  Bd_South<- BOX.Point[3]-buffer
  Bd_North<- BOX.Point[4]+buffer

  lon.station.all<-Station.list.CAN$Longitude..Decimal.Degrees.
  lat.station.all<-Station.list.CAN$Latitude..Decimal.Degrees.
  #Finding stations without location information
  Missing.stations<-which(is.na(lon.station.all))

  Station.list.All<-Station.list.CAN[-c(Missing.stations),]  # removing NA
  lon.station.all<-lon.station.all[-c(Missing.stations)]
  lat.station.all<- lat.station.all[-c(Missing.stations)]

  Lon.Lat.list<-list(lon=lon.station.all,lat=lat.station.all)
  lon.lat.bd<-which(Lon.Lat.list$lon >= Bd_West & Lon.Lat.list$lon <= Bd_East &
                      Lon.Lat.list$lat>=Bd_South & Lon.Lat.list$lat<=Bd_North)

  Station.within.Boundary<-Station.list.All[lon.lat.bd,]
  if(Interval==1){
    Non.Missing.Hourly<-which(!is.na(Station.within.Boundary$HLY.First.Year))
    Station.Target<-Station.within.Boundary[Non.Missing.Hourly,]
  } else {
    Non.Missing.Day<-which(!is.na(Station.within.Boundary$DLY.First.Year))
    Station.Target<-Station.within.Boundary[Non.Missing.Day,]
  }

  #===============================================================================================
  # Station.Target: Hourly data are available with record length > 20 years
  if(Interval==1){
    Record.Length<-Station.Target$HLY.Last.Year-Station.Target$HLY.First.Year
  } else {
    Record.Length<-Station.Target$DLY.Last.Year-Station.Target$DLY.First.Year
  }

  STN.Selected<-which(Record.Length>Min.Record.Length)
  Station.Target<-Station.Target[STN.Selected,]
  #points(Station.Target$Longitude..Decimal.Degrees.,Station.Target$Latitude..Decimal.Degrees.)
  write.xlsx(Station.Target,file=paste0(Output.folder,'/Station_Inventory_Collected.xlsx'),rownames= F)
  #===============================================================================================
  for (i in 1:nrow(Station.Target)) {
    Station.Name<-Station.Target$Name[i]
    Station.ID<-Station.Target$Station.ID[i]

    if (Interval==1) {
      Start.Year<-Station.Target$HLY.First.Year[i]+1
      End.Year<-Station.Target$HLY.Last.Year[i]-1
      for (iYear in Start.Year:End.Year) {
        for (iMonth in 1:12) {
          if (iMonth<10) {
            iMon_text <- paste0("0",iMonth)
          } else {
            iMon_text <- as.character(iMonth)
          }
          print(paste0('Downloading hourly climate data, Station: ',Station.Name,", Year: ",iYear,' Month: ',iMonth))
          Source.url<-paste0('https://climate.weather.gc.ca/climate_data/bulk_data_e.html?format=csv&stationID=',Station.ID,
                             "&timeframe=1&Year=",iYear,'&Month=',iMon_text,'&submit=Download+Data')
          destfile<-file.path(Output.folder,paste0(Station.Name,'_',iYear,'_',iMon_text,'_Hourly.csv'))
          download.file(Source.url, destfile = destfile, method = "wget")
        }
      }
    } else {
      Start.Year<-Station.Target$DLY.First.Year[i]
      End.Year<-Station.Target$DLY.Last.Year[i]
      for (iYear in Start.Year:End.Year) {
        print(paste0('Downloading Daily climate data, Station: ',Station.Name,", Year: ",iYear))
        Source.url<-paste0('https://climate.weather.gc.ca/climate_data/bulk_data_e.html?format=csv&stationID=',Station.ID,
                           "&timeframe=2&Year=",iYear,'&submit=Download+Data')
        destfile<-file.path(Output.folder,paste0(Station.Name,'_',iYear,'_Daily.csv'))
        download.file(Source.url, destfile = destfile, method = "wget")
      }

    } # Time step
  } #i Station
}
