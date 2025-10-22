#To test whether the indigenous robusta localities are more unusual than expected by chance (our null hypothesis) for GHI and GHI_topo
#Nature briefing here https://www.nature.com/articles/d41586-025-02539-1
#Paper here: https://www.nature.com/articles/s41586-025-09359-3

#import csv for occurrence data

df <- read.csv('data/canephora dist 4.csv')
#remove extra space at the end of the files
df <- df[1:584,]
#flag dups within 2 dp
df$longr <- round(df$Longitude, digits =2)
df$latr <- round(df$Latitude, digits =2)
#flag
df$dups <- as.numeric(duplicated(paste(df$longr,df$latr)))

#reduce to unique points only
library(dplyr) 
ddf <- distinct(df, longr,latr, .keep_all=TRUE)
#Check on the number of records
paste("orginal records",nrow(df))
paste("deduplicated records",nrow(ddf))

#build simple df for sampling
ll <- data.frame(lon=ddf$Longitude,lat=ddf$Latitude)

#open GHI file in nc format as a raster files
library (terra)
ghi_annual = rast("data/GHI/AFRICA_GHI_annual.nc")
#sample GHI and GHI_topo
canephora_ghi <- extract(ghi_annual,ll)

#build a null hypothesis dataset by moving points randomly ~ 10 km from the original data
null_ghi <- data.frame(ID=0,mask=0,GHI=0,GHI_topo=0)
null_ghi <- null_ghi[-1,] #lazy

#randomly sample 100 times to build the null hypothesis dataset
pvalues <- data.frame(GHI=0,GHI_topo=0)
pvalues <- pvalues[-1,] #lazy

#We have samples for robusta and the null hypothesis data for Global Humidity Index (GHI) and GHI_topo (with lateral water flow)
#Using a Kolmogorov-Smirnov Test to test for significant difference between the two datasets
#We would expect GHI to be similar (high p value) between Canephora and null for GHI only and if lateral flow is important GHI_topo to be different (low p value)
#We are fighting against georeferencing inaccuracies (>1km) and resolutions (~ 1 km) on to it may be hard to see a big difference (not finding significance does not mean it does not exist)

#Kolmogorov-Smirnov Test
library("dgof")


for (i in 1:100){
  llr <- data.frame(lon=ll$lon + runif(1,-0.1,0.1), lat= ll$nlat <- ll$lat + runif(1,-0.1,0.1))
  ghirsam <- extract(ghi_annual,llr)
  null_ghi <- rbind (ghirsam,ghir)
  cat (paste(i,""))
}
paste (mean(pvalues$GHI), mean(pvalues$GHI_topo))

#compare to all nulls 100
ks.test(canephora_ghi$GHI, null_ghi$GHI,simulate.p.value=TRUE)
ks.test(canephora_ghi$GHI_topo,null_ghi$GHI_topo, simulate.p.value=TRUE)

colMeans(canephora_ghi,na.rm=TRUE)
sd (canephora_ghi$GHI,na.rm=TRUE)
sd (canephora_ghi$GHI_topo,na.rm=TRUE)

colMeans(null_ghi,na.rm=TRUE)
sd (null_ghi$GHI,na.rm=TRUE)
sd (null_ghi$GHI_topo,na.rm=TRUE)




