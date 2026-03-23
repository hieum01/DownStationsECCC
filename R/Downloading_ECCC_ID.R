#' Collecting Canadian Weather Observations
#'
#' Getting hourly and daily Canadian Weather Observations for Station ID
#'
#' Automatically collecting hourly and daily climate data for Station ID
#'
#' Note: Download wget (https://gnuwin32.sourceforge.net/packages/wget.htm or https://www.gnu.org/software/wget/)
#' and follow instruction if you have any issues downloading data
#'
#' @param Interval 1: Hourly 2: Daily
#' @param STN_Name Station name (Character) from the ECCC station list (Station.list.CAN), ex: CALGARY INT'L A
#' @param STN_ID Staion ID (numeric or Character), ex:  2205 for CALGARY INT'L A
#' @param STR.Year First year to download. If NULL, the first year in station inventory is set to download.
#' @param END.Year Last year to download. If NULL, the last year in station inventory is set to download.
#' @param Output.folder Output folder to store collected climate data
#' @param Internal logical value, If TRUE, the station inventory internally stored in this package is used. If users downloads a latest station inventory, it should be Internal=FALSE and users need to input Inventory.Loc (the folder and file name of station inventory).
#' @param Inventory.Loc Location and file name of station inventory. When Internal=FALSE, this is activated.
#'
#' @return Collected climate data (STN_Name_Year_Month_Hourly.csv or STN_Name_Year_Daily.csv),
#' @export
#'
#' @examples Downloading_ECCC_ID(Interval=1,STN_Name='CALGARY INTL A',STN_ID='2205',Output.folder='Output/ECCC_Station/')
#' @examples Downloading_ECCC_ID(Interval=1,STN_Name='CALGARY INTL A',STN_ID='2205',Output.folder='Output/ECCC_Station/',Internal=F,Inventory.Loc='My_Project/Station_List.csv')
#'
Downloading_ECCC_ID<-function(Interval,STN_Name,STN_ID,STR.Year=NULL,END.Year=NULL,Output.folder='',
                              Internal=TRUE,Inventory.Loc=NULL){

  #===============================================================================================
  if(Internal) {
    data(Station.list.CAN)
  } else {
    Station.list.CAN<-read.csv(Inventory.Loc)
  }

  Station.Name<-STN_Name
  Station.ID<-STN_ID

  Loc.STN.List<-which(Station.list.CAN$Station.ID==Station.ID)
  Station.Target<-Station.list.CAN[Loc.STN.List,]

  if (Interval==1) {
    if (is.null(STR.Year)) {
      Start.Year<-Station.Target$HLY.First.Year+1
    } else {
      Start.Year<-STR.Year
    }
    if (is.null(END.Year)) {
      End.Year<-Station.Target$HLY.Last.Year-1
    } else {
      End.Year<-END.Year
    }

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
    if (is.null(STR.Year)) {
      Start.Year<-Station.Target$DLY.First.Year
    } else {
      Start.Year<-STR.Year
    }
    if (is.null(END.Year)) {
      End.Year<-Station.Target$DLY.Last.Year
    } else {
      End.Year<-END.Year
    }

    for (iYear in Start.Year:End.Year) {
      print(paste0('Downloading Daily climate data, Station: ',Station.Name,", Year: ",iYear))
      Source.url<-paste0('https://climate.weather.gc.ca/climate_data/bulk_data_e.html?format=csv&stationID=',Station.ID,
                         "&timeframe=2&Year=",iYear,'&submit=Download+Data')
      destfile<-file.path(Output.folder,paste0(Station.Name,'_',iYear,'_Daily.csv'))
      download.file(Source.url, destfile = destfile, method = "wget")
    }

  } # Time step

}
