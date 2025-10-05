url <- "http://www.minethatdata.com/Kevin_Hillstrom_MineThatData_E-MailAnalytics_DataMiningChallenge_2008.03.20.csv"
local_file_path <- "~/dev/learn_ci/data/email_data.csv"

if (!file.exists(local_file_path)) {
  download.file(url, local_file_path)
}

devtools::install_github("itamarcaspi/experimentdatar")
