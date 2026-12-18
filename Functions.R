plot_member_map<-function(countries){

require(ggplot2)
#library(sf)
#library(openxlsx)
require(rnaturalearth)
require(viridis)

'%nin%'<-Negate('%in%')
#countries<-memberdata$Country
#IMPORT THE BASEMAP AND TRANSFORM TO A NICER PROJECTION FOR THE NORTH PACIFIC
bg = ne_countries(scale = "medium",  returnclass = "sf")
member_countries<-data.frame(name=unique(countries))
member_countries$color<-viridis::plasma(n=length(unique(countries)))

#print(member_countries$name[member_countries$name%nin%bg$name])

all_countries<-data.frame(name=bg$name)
member_countries<-merge(all_countries,member_countries,by="name",all.x=TRUE)
member_countries$color[is.na(member_countries$color)]<-"grey50"
p<-ggplot(bg) +
  geom_sf(aes(fill = name))+
  #coord_sf(crs = st_crs(3035))+#, xlim = c(2800000, 6200000), ylim = c(1500000, 4000000))+
  theme(legend.position = "none")+
  annotate("text",x=-130,y=-35,label=paste0(length(countries)," total members"),size=2)+
  annotate("text",x=-130,y=-50,label=paste0(length(unique(countries))," Countries"),size=2)+
  scale_fill_manual(values = member_countries$color, na.value = "grey")

}
