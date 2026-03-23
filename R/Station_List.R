#' Download station inventory file
#'
#' @description
#' The package has an internal data (Station.list.CAN) updated in Jan. 2023. Thus, users need to update the station inventory regularly for recent climate observations.
#'
#'@details
#' File name should include the path (designated folder) and file name. The file name should be csv format, e.g., "Station.csv".
#'
#'
#' @param File.name path and file name (csv format) in character
#'
#' @return
#' @export
#'
#' @examples Station.list("Download/Station_Inventory.csv")
Station.list<-function(File.name){
  install.packages("weathercan",
                   repos = c("https://ropensci.r-universe.dev",
                             "https://cloud.r-project.org"))
  library(weathercan)
  stations_dl()
  Station.list.ECCC<-stations()
  write.csv(Station.list.ECCC,File.name)

  # url<-paste0("https://drive.google.com/uc?export=download&id=",
  #             "1HDRnj41YBWpMioLPwAFiLlK4SK8NV72C")
  # download.file(url,File.name)
}
