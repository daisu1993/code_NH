###设置工作路径
setwd("~/Library/CloudStorage/OneDrive-ccmu.edu.cn/GBD")
######-----数据提取------
if (!require('dplyr')) install.packages('dplyr')
if (!require('maps')) install.packages('maps')
if (!require('sf')) install.packages('sf')
if (!require('patchwork')) install.packages('patchwork')
if (!require('ggplot2')) install.packages('ggplot2')
library(dplyr)
library(purrr)
library(sf)
library(maps)
library(patchwork)
library(ggplot2)

dat1 <- read.csv("DALYs.csv")

###读取绘制世界地图的经纬度等数据
world <- map_data('world')

###创建IHD新数据集, DALYs分析
map <- dat1 %>%
  filter(measure_name == "DALYs (Disability-Adjusted Life Years)") %>% #DALYs数据
  filter(year == 2021) %>% #年份
  filter(sex_name == "Both") %>% #性别
  filter(age_name == "Age-standardized") %>% #年龄
  filter(cause_name == "Ischemic heart disease") %>% #疾病
  mutate(val2 = cut(val, breaks = c(0,429.12,1438.26,2105.26,3187.89,10681.95,100000000),
                    labels = c("<429.12","429.12-1438.26","1438.26-2105.26","2105.26-3187.89","3187.89-10681.95",
                               ">10681.95"),  
                    include.lowest = T,right = T)) #建立新列，连续变量转换成分类变量，包含最小值所在区间且包括左端点而不包括右端点

###地区名称转换，方便之后数据集合并
map$location_name[map$location_name == 'United States of America'] = 'USA'
map$location_name[map$location_name == 'Russian Federation'] = 'Russia'
map$location_name[map$location_name == 'United Kingdom'] = 'UK'
map$location_name[map$location_name == 'Congo'] = 'Republic of Congo'
map$location_name[map$location_name == "Iran (Islamic Republic of)"] = 'Iran'
map$location_name[map$location_name == "Democratic People's Republic of Korea"] = 'North Korea'
map$location_name[map$location_name == "Taiwan (Province of China)"] = 'Taiwan'
map$location_name[map$location_name == "Republic of Korea"] = 'South Korea'
map$location_name[map$location_name == "United Republic of Tanzania"] = 'Tanzania'
map$location_name[map$location_name == "Bolivia (Plurinational State of)"] = 'Bolivia'
map$location_name[map$location_name == "Venezuela (Bolivarian Republic of)"] = 'Venezuela'
map$location_name[map$location_name == "Czechia"] = 'Czech Republic'
map$location_name[map$location_name == "Republic of Moldova"] = 'Moldova'
map$location_name[map$location_name == "Viet Nam"] = 'Vietnam'
map$location_name[map$location_name == "Lao People's Democratic Republic"] = 'Laos'
map$location_name[map$location_name == "Syrian Arab Republic"] = 'Syria'
map$location_name[map$location_name == "North Macedonia"] = 'Macedonia'
map$location_name[map$location_name == "Micronesia (Federated States of)"] = 'Micronesia'
map$location_name[map$location_name == "Macedonia"] = 'North Macedonia'
map$location_name[map$location_name == "Türkiye"] = 'Turkey'
map$location_name[map$location_name == "Trinidad and Tobago"] = 'Trinidad'
a <- map[map$location_name == "Trinidad",]
a$location_name <- 'Tobago'
map <- rbind(map,a)
map$location_name[map$location_name == "Cabo Verde"] = 'Cape Verde'
map$location_name[map$location_name == "United States Virgin Islands"] = 'Virgin Islands'
map$location_name[map$location_name == "Antigua and Barbuda"] = 'Antigua'
a <- map[map$location_name == "Antigua",]
a$location_name <- 'Barbuda'
map <- rbind(map,a)
map$location_name[map$location_name == "Saint Kitts and Nevis"] = 'Saint Kitts'
a <- map[map$location_name == "Saint Kitts",]
a$location_name <- 'Nevis'
map <- rbind(map,a)
map$location_name[map$location_name == "C_te d'Ivoire"] = 'Ivory Coast'
map$location_name[map$location_name == "Saint Vincent and the Grenadines"] = 'Saint Vincent'
a <- map[map$location_name == "Saint Vincent",]
a$location_name <- 'Grenadines'
map <- rbind(map,a)
map$location_name[map$location_name == "Eswatini"] = 'Swaziland'
map$location_name[map$location_name == "Brunei Darussalam"] = 'Brunei'

#合并数据集
map <- full_join(world,map,by = c('region'='location_name')) %>%
  filter(val != "NA")

###绘图
fig <- map %>%
  ggplot()+
  geom_polygon(aes(x = long, y = lat,group = group,fill=val2),
               colour="black",size=0.5) + #绘制地图
  theme_void()+ #主题设置
  scale_fill_manual(
    name = "IHD (per 100000)", 
    values=c("#019e73","#56b4e8","#f0e53e",
                             "#e79e01","#d65e00","#fe0000","#00468BFF")) + #手动添加颜色
  theme(legend.position = c(0.1,0.2), #设置图例位置
        legend.title = element_text(size = 13, face = "bold", color = "black"),
        legend.text = element_text(color="black",
                                   size = 12,
        ), #设置图例文字
        plot.title =  element_blank(), #取消图标题
        panel.grid=element_blank(), #取消图网格线
        axis.title.x = element_blank(), #取消x轴标题
        axis.text.x = element_blank(), #取消x轴标签
        axis.ticks.x = element_blank(), #取消x轴刻度标
        axis.title.y = element_blank(), #取消y轴标题
        axis.text.y = element_blank(), #取消y轴标签
        axis.ticks.y = element_blank(), #取消y轴刻度标
  ) 

fig ###呈现图片

###再绘图，方便后续绘制区域小图
fig2 <- map %>%
  ggplot()+  #主题设置
  geom_polygon(aes(x = long, y = lat,group = group,fill=val2),
               colour="black",size=0.5) + #绘制地图
  theme_bw()+ 
  scale_fill_manual(values=c("#019e73","#56b4e8","#f0e53e",
                             "#e79e01","#d65e00","#fe0000","#00468BFF")) + #手动添加颜色
  theme(legend.position = 'none', #取消图例
        legend.title = element_blank(), #取消图例标题
        plot.title = element_text(color="black",
                                  size = 10
        ), #设置图标题文字
        panel.grid=element_blank(), #取消图网格线
        panel.border = element_rect(color='black',
                                    fill=NA,
                                    size = 0.5), #设置图边框
        axis.title.x = element_blank(), #取消x轴标题
        axis.text.x = element_blank(), #取消x轴标签
        axis.ticks.x = element_blank(), #取消x轴刻度标
        axis.title.y = element_blank(), #取消y轴标题
        axis.text.y = element_blank(), #取消y轴标签
        axis.ticks.y = element_blank(), #取消y轴刻度标
  )

#绘制Caribbean and central America 地区
p2 <- fig2+ labs(x=" ",y="",title="Caribbean and central America")+
  coord_cartesian(xlim = c(-92,-60),ylim = c(5,27))

#绘制Persian Gulf 地区
p3 <- fig2+ labs(x=" ",y="",title="Persian Gulf")+
  coord_cartesian(xlim = c(45,55),ylim = c(19,31))

#绘制Balkan Peninsula 地区
p4 <- fig2+ labs(x=" ",y="",title="Balkan \nPeninsula")+
  coord_cartesian(xlim = c(12,32),ylim = c(35,53))

#绘制Sotheast Asia 地区
p5 <- fig2+ labs(x=" ",y="",title="Sotheast Asia")+
  coord_cartesian(xlim = c(98,123),ylim = c(-10,8))

#绘制West Africa 地区
p6 <- fig2+ labs(x=" ",y="",title="West Africa") +
  coord_cartesian(xlim = c(-17,-7),ylim = c(7,20))

#绘制Eastern Mediterranean 地区
p7 <- fig2+ labs(x=" ",y="",title="Eastern
Mediterranean")+
  coord_cartesian(xlim = c(32,37),ylim = c(29,35))

#绘制Northern Europe 地区
p8 <- fig2+ labs(x=" ",y="",title="Northern Europe") +
  coord_cartesian(xlim = c(5,25),ylim = c(48,60))

###组合绘图
A= (p6|p7)/p8 
plot1 <- fig +
  (p2+p3+p4+p5+A+plot_layout(ncol = 5,widths=c(1.5,1,1.1,1.2,1)))+
  plot_layout(ncol = 1,heights = c(9, 3))

###呈现图片
plot1

###导出图片（tiff格式/dpi=300）
ggsave("IHD_DALYs_map_2021.tiff",
       plot = plot1,       # 你的组合图对象
       width = 18,         # 宽度（单位默认英寸）
       height = 12,        # 高度（单位默认英寸）
       dpi = 300,          # 分辨率 300 像素/英寸
       units = "in",       # 单位：英寸
       compression = "lzw",# 压缩方式（期刊常要求）
       device = "tiff")    # 导出格式

###创建Stroke新数据集, DALYs分析
map <- dat1 %>%
  filter(measure_name == "DALYs (Disability-Adjusted Life Years)") %>% #DALYs数据
  filter(year == 2021) %>% #年份
  filter(sex_name == "Both") %>% #性别
  filter(age_name == "Age-standardized") %>% #年龄
  filter(cause_name == "Stroke") %>% #疾病
  mutate(val2 = cut(val, breaks = c(0,333.33,983.37,2017.17,3074.25,6103.10,100000000),
                    labels = c("<333.33","333.33-983.37","983.37-2017.17","2017.17-3074.25","3074.25-6103.10",
                               ">6103.10"),  
                    include.lowest = T,right = T)) #建立新列，连续变量转换成分类变量，包含最小值所在区间且包括左端点而不包括右端点

###地区名称转换，方便之后数据集合并
map$location_name[map$location_name == 'United States of America'] = 'USA'
map$location_name[map$location_name == 'Russian Federation'] = 'Russia'
map$location_name[map$location_name == 'United Kingdom'] = 'UK'
map$location_name[map$location_name == 'Congo'] = 'Republic of Congo'
map$location_name[map$location_name == "Iran (Islamic Republic of)"] = 'Iran'
map$location_name[map$location_name == "Democratic People's Republic of Korea"] = 'North Korea'
map$location_name[map$location_name == "Taiwan (Province of China)"] = 'Taiwan'
map$location_name[map$location_name == "Republic of Korea"] = 'South Korea'
map$location_name[map$location_name == "United Republic of Tanzania"] = 'Tanzania'
map$location_name[map$location_name == "Bolivia (Plurinational State of)"] = 'Bolivia'
map$location_name[map$location_name == "Venezuela (Bolivarian Republic of)"] = 'Venezuela'
map$location_name[map$location_name == "Czechia"] = 'Czech Republic'
map$location_name[map$location_name == "Republic of Moldova"] = 'Moldova'
map$location_name[map$location_name == "Viet Nam"] = 'Vietnam'
map$location_name[map$location_name == "Lao People's Democratic Republic"] = 'Laos'
map$location_name[map$location_name == "Syrian Arab Republic"] = 'Syria'
map$location_name[map$location_name == "North Macedonia"] = 'Macedonia'
map$location_name[map$location_name == "Micronesia (Federated States of)"] = 'Micronesia'
map$location_name[map$location_name == "Macedonia"] = 'North Macedonia'
map$location_name[map$location_name == "Türkiye"] = 'Turkey'
map$location_name[map$location_name == "Trinidad and Tobago"] = 'Trinidad'
a <- map[map$location_name == "Trinidad",]
a$location_name <- 'Tobago'
map <- rbind(map,a)
map$location_name[map$location_name == "Cabo Verde"] = 'Cape Verde'
map$location_name[map$location_name == "United States Virgin Islands"] = 'Virgin Islands'
map$location_name[map$location_name == "Antigua and Barbuda"] = 'Antigua'
a <- map[map$location_name == "Antigua",]
a$location_name <- 'Barbuda'
map <- rbind(map,a)
map$location_name[map$location_name == "Saint Kitts and Nevis"] = 'Saint Kitts'
a <- map[map$location_name == "Saint Kitts",]
a$location_name <- 'Nevis'
map <- rbind(map,a)
map$location_name[map$location_name == "C_te d'Ivoire"] = 'Ivory Coast'
map$location_name[map$location_name == "Saint Vincent and the Grenadines"] = 'Saint Vincent'
a <- map[map$location_name == "Saint Vincent",]
a$location_name <- 'Grenadines'
map <- rbind(map,a)
map$location_name[map$location_name == "Eswatini"] = 'Swaziland'
map$location_name[map$location_name == "Brunei Darussalam"] = 'Brunei'

#合并数据集
map <- full_join(world,map,by = c('region'='location_name')) %>%
  filter(val != "NA")

###绘图
fig <- map %>%
  ggplot()+
  geom_polygon(aes(x = long, y = lat,group = group,fill=val2),
               colour="black",size=0.5) + #绘制地图
  theme_void()+ #主题设置
  scale_fill_manual(
    name = "Stroke (per 100000)", 
    values=c("#019e73","#56b4e8","#f0e53e",
             "#e79e01","#d65e00","#fe0000","#00468BFF")) + #手动添加颜色
  theme(legend.position = c(0.1,0.2), #设置图例位置
        legend.title = element_text(size = 13, face = "bold", color = "black"),
        legend.text = element_text(color="black",
                                   size = 12,
        ), #设置图例文字
        plot.title =  element_blank(), #取消图标题
        panel.grid=element_blank(), #取消图网格线
        axis.title.x = element_blank(), #取消x轴标题
        axis.text.x = element_blank(), #取消x轴标签
        axis.ticks.x = element_blank(), #取消x轴刻度标
        axis.title.y = element_blank(), #取消y轴标题
        axis.text.y = element_blank(), #取消y轴标签
        axis.ticks.y = element_blank(), #取消y轴刻度标
  ) 

fig ###呈现图片

###再绘图，方便后续绘制区域小图
fig2 <- map %>%
  ggplot()+  #主题设置
  geom_polygon(aes(x = long, y = lat,group = group,fill=val2),
               colour="black",size=0.5) + #绘制地图
  theme_bw()+ 
  scale_fill_manual(values=c("#019e73","#56b4e8","#f0e53e",
                             "#e79e01","#d65e00","#fe0000","#00468BFF")) + #手动添加颜色
  theme(legend.position = 'none', #取消图例
        legend.title = element_blank(), #取消图例标题
        plot.title = element_text(color="black",
                                  size = 10
        ), #设置图标题文字
        panel.grid=element_blank(), #取消图网格线
        panel.border = element_rect(color='black',
                                    fill=NA,
                                    size = 0.5), #设置图边框
        axis.title.x = element_blank(), #取消x轴标题
        axis.text.x = element_blank(), #取消x轴标签
        axis.ticks.x = element_blank(), #取消x轴刻度标
        axis.title.y = element_blank(), #取消y轴标题
        axis.text.y = element_blank(), #取消y轴标签
        axis.ticks.y = element_blank(), #取消y轴刻度标
  )

#绘制Caribbean and central America 地区
p2 <- fig2+ labs(x=" ",y="",title="Caribbean and central America")+
  coord_cartesian(xlim = c(-92,-60),ylim = c(5,27))

#绘制Persian Gulf 地区
p3 <- fig2+ labs(x=" ",y="",title="Persian Gulf")+
  coord_cartesian(xlim = c(45,55),ylim = c(19,31))

#绘制Balkan Peninsula 地区
p4 <- fig2+ labs(x=" ",y="",title="Balkan \nPeninsula")+
  coord_cartesian(xlim = c(12,32),ylim = c(35,53))

#绘制Sotheast Asia 地区
p5 <- fig2+ labs(x=" ",y="",title="Sotheast Asia")+
  coord_cartesian(xlim = c(98,123),ylim = c(-10,8))

#绘制West Africa 地区
p6 <- fig2+ labs(x=" ",y="",title="West Africa") +
  coord_cartesian(xlim = c(-17,-7),ylim = c(7,20))

#绘制Eastern Mediterranean 地区
p7 <- fig2+ labs(x=" ",y="",title="Eastern
Mediterranean")+
  coord_cartesian(xlim = c(32,37),ylim = c(29,35))

#绘制Northern Europe 地区
p8 <- fig2+ labs(x=" ",y="",title="Northern Europe") +
  coord_cartesian(xlim = c(5,25),ylim = c(48,60))

###组合绘图
A= (p6|p7)/p8 
plot2 <- fig +
  (p2+p3+p4+p5+A+plot_layout(ncol = 5,widths=c(1.5,1,1.1,1.2,1)))+
  plot_layout(ncol = 1,heights = c(9, 3))

###呈现图片
plot2

###导出图片（tiff格式/dpi=300）
ggsave("Chroke_DALYs_map_2021.tiff",
       plot = plot2,       # 你的组合图对象
       width = 18,         # 宽度（单位默认英寸）
       height = 12,        # 高度（单位默认英寸）
       dpi = 300,          # 分辨率 300 像素/英寸
       units = "in",       # 单位：英寸
       compression = "lzw",# 压缩方式（期刊常要求）
       device = "tiff")    # 导出格式

###创建T2DM新数据集, Incidence分析
map <- dat1 %>%
  filter(measure_name == "DALYs (Disability-Adjusted Life Years)") %>% #DALYs数据
  filter(year == 2021) %>% #年份
  filter(sex_name == "Both") %>% #性别
  filter(age_name == "Age-standardized") %>% #年龄
  filter(cause_name == "Diabetes mellitus type 2") %>% #疾病
  mutate(val2 = cut(val, breaks = c(0,307.04,723.26,1179.74,1817.56,7322.66,100000000),
                    labels = c("<307.04","307.04-723.26","723.26-1179.74","1179.74-1817.56","1817.56-7322.65",
                               ">7322.66"),  
                    include.lowest = T,right = T)) #建立新列，连续变量转换成分类变量，包含最小值所在区间且包括左端点而不包括右端点

###地区名称转换，方便之后数据集合并
map$location_name[map$location_name == 'United States of America'] = 'USA'
map$location_name[map$location_name == 'Russian Federation'] = 'Russia'
map$location_name[map$location_name == 'United Kingdom'] = 'UK'
map$location_name[map$location_name == 'Congo'] = 'Republic of Congo'
map$location_name[map$location_name == "Iran (Islamic Republic of)"] = 'Iran'
map$location_name[map$location_name == "Democratic People's Republic of Korea"] = 'North Korea'
map$location_name[map$location_name == "Taiwan (Province of China)"] = 'Taiwan'
map$location_name[map$location_name == "Republic of Korea"] = 'South Korea'
map$location_name[map$location_name == "United Republic of Tanzania"] = 'Tanzania'
map$location_name[map$location_name == "Bolivia (Plurinational State of)"] = 'Bolivia'
map$location_name[map$location_name == "Venezuela (Bolivarian Republic of)"] = 'Venezuela'
map$location_name[map$location_name == "Czechia"] = 'Czech Republic'
map$location_name[map$location_name == "Republic of Moldova"] = 'Moldova'
map$location_name[map$location_name == "Viet Nam"] = 'Vietnam'
map$location_name[map$location_name == "Lao People's Democratic Republic"] = 'Laos'
map$location_name[map$location_name == "Syrian Arab Republic"] = 'Syria'
map$location_name[map$location_name == "North Macedonia"] = 'Macedonia'
map$location_name[map$location_name == "Micronesia (Federated States of)"] = 'Micronesia'
map$location_name[map$location_name == "Macedonia"] = 'North Macedonia'
map$location_name[map$location_name == "Türkiye"] = 'Turkey'
map$location_name[map$location_name == "Trinidad and Tobago"] = 'Trinidad'
a <- map[map$location_name == "Trinidad",]
a$location_name <- 'Tobago'
map <- rbind(map,a)
map$location_name[map$location_name == "Cabo Verde"] = 'Cape Verde'
map$location_name[map$location_name == "United States Virgin Islands"] = 'Virgin Islands'
map$location_name[map$location_name == "Antigua and Barbuda"] = 'Antigua'
a <- map[map$location_name == "Antigua",]
a$location_name <- 'Barbuda'
map <- rbind(map,a)
map$location_name[map$location_name == "Saint Kitts and Nevis"] = 'Saint Kitts'
a <- map[map$location_name == "Saint Kitts",]
a$location_name <- 'Nevis'
map <- rbind(map,a)
map$location_name[map$location_name == "C_te d'Ivoire"] = 'Ivory Coast'
map$location_name[map$location_name == "Saint Vincent and the Grenadines"] = 'Saint Vincent'
a <- map[map$location_name == "Saint Vincent",]
a$location_name <- 'Grenadines'
map <- rbind(map,a)
map$location_name[map$location_name == "Eswatini"] = 'Swaziland'
map$location_name[map$location_name == "Brunei Darussalam"] = 'Brunei'

#合并数据集
map <- full_join(world,map,by = c('region'='location_name')) %>%
  filter(val != "NA")

###绘图
fig <- map %>%
  ggplot()+
  geom_polygon(aes(x = long, y = lat,group = group,fill=val2),
               colour="black",size=0.5) + #绘制地图
  theme_void()+ #主题设置
  scale_fill_manual(
    name = "T2DM (per 100000)", 
    values=c("#019e73","#56b4e8","#f0e53e",
             "#e79e01","#d65e00","#fe0000","#00468BFF")) + #手动添加颜色
  theme(legend.position = c(0.1,0.2), #设置图例位置
        legend.title = element_text(size = 13, face = "bold", color = "black"),
        legend.text = element_text(color="black",
                                   size = 12,
        ), #设置图例文字
        plot.title =  element_blank(), #取消图标题
        panel.grid=element_blank(), #取消图网格线
        axis.title.x = element_blank(), #取消x轴标题
        axis.text.x = element_blank(), #取消x轴标签
        axis.ticks.x = element_blank(), #取消x轴刻度标
        axis.title.y = element_blank(), #取消y轴标题
        axis.text.y = element_blank(), #取消y轴标签
        axis.ticks.y = element_blank(), #取消y轴刻度标
  ) 

fig ###呈现图片

###再绘图，方便后续绘制区域小图
fig2 <- map %>%
  ggplot()+  #主题设置
  geom_polygon(aes(x = long, y = lat,group = group,fill=val2),
               colour="black",size=0.5) + #绘制地图
  theme_bw()+ 
  scale_fill_manual(values=c("#019e73","#56b4e8","#f0e53e",
                             "#e79e01","#d65e00","#fe0000","#00468BFF")) + #手动添加颜色
  theme(legend.position = 'none', #取消图例
        legend.title = element_blank(), #取消图例标题
        plot.title = element_text(color="black",
                                  size = 10
        ), #设置图标题文字
        panel.grid=element_blank(), #取消图网格线
        panel.border = element_rect(color='black',
                                    fill=NA,
                                    size = 0.5), #设置图边框
        axis.title.x = element_blank(), #取消x轴标题
        axis.text.x = element_blank(), #取消x轴标签
        axis.ticks.x = element_blank(), #取消x轴刻度标
        axis.title.y = element_blank(), #取消y轴标题
        axis.text.y = element_blank(), #取消y轴标签
        axis.ticks.y = element_blank(), #取消y轴刻度标
  )

#绘制Caribbean and central America 地区
p2 <- fig2+ labs(x=" ",y="",title="Caribbean and central America")+
  coord_cartesian(xlim = c(-92,-60),ylim = c(5,27))

#绘制Persian Gulf 地区
p3 <- fig2+ labs(x=" ",y="",title="Persian Gulf")+
  coord_cartesian(xlim = c(45,55),ylim = c(19,31))

#绘制Balkan Peninsula 地区
p4 <- fig2+ labs(x=" ",y="",title="Balkan \nPeninsula")+
  coord_cartesian(xlim = c(12,32),ylim = c(35,53))

#绘制Sotheast Asia 地区
p5 <- fig2+ labs(x=" ",y="",title="Sotheast Asia")+
  coord_cartesian(xlim = c(98,123),ylim = c(-10,8))

#绘制West Africa 地区
p6 <- fig2+ labs(x=" ",y="",title="West Africa") +
  coord_cartesian(xlim = c(-17,-7),ylim = c(7,20))

#绘制Eastern Mediterranean 地区
p7 <- fig2+ labs(x=" ",y="",title="Eastern
Mediterranean")+
  coord_cartesian(xlim = c(32,37),ylim = c(29,35))

#绘制Northern Europe 地区
p8 <- fig2+ labs(x=" ",y="",title="Northern Europe") +
  coord_cartesian(xlim = c(5,25),ylim = c(48,60))

###组合绘图
A= (p6|p7)/p8 
plot3 <- fig +
  (p2+p3+p4+p5+A+plot_layout(ncol = 5,widths=c(1.5,1,1.1,1.2,1)))+
  plot_layout(ncol = 1,heights = c(9, 3))

###呈现图片
plot3

###导出图片（tiff格式/dpi=300）
ggsave("T2DM_DALYs_map_2021.tiff",
       plot = plot3,       # 你的组合图对象
       width = 18,         # 宽度（单位默认英寸）
       height = 12,        # 高度（单位默认英寸）
       dpi = 300,          # 分辨率 300 像素/英寸
       units = "in",       # 单位：英寸
       compression = "lzw",# 压缩方式（期刊常要求）
       device = "tiff")    # 导出格式

###创建CKD新数据集, DALYs分析
map <- dat1 %>%
  filter(measure_name == "DALYs (Disability-Adjusted Life Years)") %>% #DALYs数据
  filter(year == 2021) %>% #年份
  filter(sex_name == "Both") %>% #性别
  filter(age_name == "Age-standardized") %>% #年龄
  filter(cause_name == "Chronic kidney disease") %>% #疾病
  mutate(val2 = cut(val, breaks = c(0,145.15,393.35,758.70,1083.68,2196.12,100000000),
                    labels = c("<145.15","145.15-393.35","393.35-758.70","758.70-1083.68","1083.68-2196.12",
                               ">2196.12"),  
                    include.lowest = T,right = T)) #建立新列，连续变量转换成分类变量，包含最小值所在区间且包括左端点而不包括右端点


###地区名称转换，方便之后数据集合并
map$location_name[map$location_name == 'United States of America'] = 'USA'
map$location_name[map$location_name == 'Russian Federation'] = 'Russia'
map$location_name[map$location_name == 'United Kingdom'] = 'UK'
map$location_name[map$location_name == 'Congo'] = 'Republic of Congo'
map$location_name[map$location_name == "Iran (Islamic Republic of)"] = 'Iran'
map$location_name[map$location_name == "Democratic People's Republic of Korea"] = 'North Korea'
map$location_name[map$location_name == "Taiwan (Province of China)"] = 'Taiwan'
map$location_name[map$location_name == "Republic of Korea"] = 'South Korea'
map$location_name[map$location_name == "United Republic of Tanzania"] = 'Tanzania'
map$location_name[map$location_name == "Bolivia (Plurinational State of)"] = 'Bolivia'
map$location_name[map$location_name == "Venezuela (Bolivarian Republic of)"] = 'Venezuela'
map$location_name[map$location_name == "Czechia"] = 'Czech Republic'
map$location_name[map$location_name == "Republic of Moldova"] = 'Moldova'
map$location_name[map$location_name == "Viet Nam"] = 'Vietnam'
map$location_name[map$location_name == "Lao People's Democratic Republic"] = 'Laos'
map$location_name[map$location_name == "Syrian Arab Republic"] = 'Syria'
map$location_name[map$location_name == "North Macedonia"] = 'Macedonia'
map$location_name[map$location_name == "Micronesia (Federated States of)"] = 'Micronesia'
map$location_name[map$location_name == "Macedonia"] = 'North Macedonia'
map$location_name[map$location_name == "Türkiye"] = 'Turkey'
map$location_name[map$location_name == "Trinidad and Tobago"] = 'Trinidad'
a <- map[map$location_name == "Trinidad",]
a$location_name <- 'Tobago'
map <- rbind(map,a)
map$location_name[map$location_name == "Cabo Verde"] = 'Cape Verde'
map$location_name[map$location_name == "United States Virgin Islands"] = 'Virgin Islands'
map$location_name[map$location_name == "Antigua and Barbuda"] = 'Antigua'
a <- map[map$location_name == "Antigua",]
a$location_name <- 'Barbuda'
map <- rbind(map,a)
map$location_name[map$location_name == "Saint Kitts and Nevis"] = 'Saint Kitts'
a <- map[map$location_name == "Saint Kitts",]
a$location_name <- 'Nevis'
map <- rbind(map,a)
map$location_name[map$location_name == "C_te d'Ivoire"] = 'Ivory Coast'
map$location_name[map$location_name == "Saint Vincent and the Grenadines"] = 'Saint Vincent'
a <- map[map$location_name == "Saint Vincent",]
a$location_name <- 'Grenadines'
map <- rbind(map,a)
map$location_name[map$location_name == "Eswatini"] = 'Swaziland'
map$location_name[map$location_name == "Brunei Darussalam"] = 'Brunei'

#合并数据集
map <- full_join(world,map,by = c('region'='location_name')) %>%
  filter(val != "NA")

###绘图
fig <- map %>%
  ggplot()+
  geom_polygon(aes(x = long, y = lat,group = group,fill=val2),
               colour="black",size=0.5) + #绘制地图
  theme_void()+ #主题设置
  scale_fill_manual(
    name = "CKD(per 100000)", 
    values=c("#019e73","#56b4e8","#f0e53e",
             "#e79e01","#d65e00","#fe0000","#00468BFF")) + #手动添加颜色
  theme(legend.position = c(0.1,0.2), #设置图例位置
        legend.title = element_text(size = 13, face = "bold", color = "black"),
        legend.text = element_text(color="black",
                                   size = 12,
        ), #设置图例文字
        plot.title =  element_blank(), #取消图标题
        panel.grid=element_blank(), #取消图网格线
        axis.title.x = element_blank(), #取消x轴标题
        axis.text.x = element_blank(), #取消x轴标签
        axis.ticks.x = element_blank(), #取消x轴刻度标
        axis.title.y = element_blank(), #取消y轴标题
        axis.text.y = element_blank(), #取消y轴标签
        axis.ticks.y = element_blank(), #取消y轴刻度标
  ) 

fig ###呈现图片

###再绘图，方便后续绘制区域小图
fig2 <- map %>%
  ggplot()+  #主题设置
  geom_polygon(aes(x = long, y = lat,group = group,fill=val2),
               colour="black",size=0.5) + #绘制地图
  theme_bw()+ 
  scale_fill_manual(values=c("#019e73","#56b4e8","#f0e53e",
                             "#e79e01","#d65e00","#fe0000","#00468BFF")) + #手动添加颜色
  theme(legend.position = 'none', #取消图例
        legend.title = element_blank(), #取消图例标题
        plot.title = element_text(color="black",
                                  size = 10
        ), #设置图标题文字
        panel.grid=element_blank(), #取消图网格线
        panel.border = element_rect(color='black',
                                    fill=NA,
                                    size = 0.5), #设置图边框
        axis.title.x = element_blank(), #取消x轴标题
        axis.text.x = element_blank(), #取消x轴标签
        axis.ticks.x = element_blank(), #取消x轴刻度标
        axis.title.y = element_blank(), #取消y轴标题
        axis.text.y = element_blank(), #取消y轴标签
        axis.ticks.y = element_blank(), #取消y轴刻度标
  )

#绘制Caribbean and central America 地区
p2 <- fig2+ labs(x=" ",y="",title="Caribbean and central America")+
  coord_cartesian(xlim = c(-92,-60),ylim = c(5,27))

#绘制Persian Gulf 地区
p3 <- fig2+ labs(x=" ",y="",title="Persian Gulf")+
  coord_cartesian(xlim = c(45,55),ylim = c(19,31))

#绘制Balkan Peninsula 地区
p4 <- fig2+ labs(x=" ",y="",title="Balkan \nPeninsula")+
  coord_cartesian(xlim = c(12,32),ylim = c(35,53))

#绘制Sotheast Asia 地区
p5 <- fig2+ labs(x=" ",y="",title="Sotheast Asia")+
  coord_cartesian(xlim = c(98,123),ylim = c(-10,8))

#绘制West Africa 地区
p6 <- fig2+ labs(x=" ",y="",title="West Africa") +
  coord_cartesian(xlim = c(-17,-7),ylim = c(7,20))

#绘制Eastern Mediterranean 地区
p7 <- fig2+ labs(x=" ",y="",title="Eastern
Mediterranean")+
  coord_cartesian(xlim = c(32,37),ylim = c(29,35))

#绘制Northern Europe 地区
p8 <- fig2+ labs(x=" ",y="",title="Northern Europe") +
  coord_cartesian(xlim = c(5,25),ylim = c(48,60))

###组合绘图
A= (p6|p7)/p8 
plot4 <- fig +
  (p2+p3+p4+p5+A+plot_layout(ncol = 5,widths=c(1.5,1,1.1,1.2,1)))+
  plot_layout(ncol = 1,heights = c(9, 3))

###呈现图片
plot4

###导出图片（tiff格式/dpi=300）
ggsave("CKD_DALYs_map_2021.tiff",
       plot = plot4,       # 你的组合图对象
       width = 18,         # 宽度（单位默认英寸）
       height = 12,        # 高度（单位默认英寸）
       dpi = 300,          # 分辨率 300 像素/英寸
       units = "in",       # 单位：英寸
       compression = "lzw",# 压缩方式（期刊常要求）
       device = "tiff")    # 导出格式

if (!require("cowplot")) install.packages("cowplot")
library(cowplot)

# 上下合并A+B和C+D，左上角加大标签
ab_plot <- plot_grid(plot1, plot2, ncol = 1, labels = c("A", "B"),
                     label_size = 26, label_fontface = "bold", label_x = 0.01, label_y = 0.99,
                     align = "v", rel_heights = c(1,1))
cd_plot <- plot_grid(plot3, plot4, ncol = 1, labels = c("C", "D"),
                     label_size = 26, label_fontface = "bold", label_x = 0.01, label_y = 0.99,
                     align = "v", rel_heights = c(1,1))

# 展示
print(ab_plot)
print(cd_plot)

# 保存，宽16，高16英寸，DPI=400，tiff格式
ggsave(
  filename = "AB_plot.tiff",
  plot = ab_plot,
  width = 16, height = 16,
  units = "in",
  dpi = 400,
  compression = "lzw",
  device = "tiff"
)

ggsave(
  filename = "CD_plot.tiff",
  plot = cd_plot,
  width = 16, height = 16,
  units = "in",
  dpi = 400,
  compression = "lzw",
  device = "tiff"
)

##################################################
#################共病ASR-DALYS率对比##############
# ===== 1. 加载包 =====
library(tidyverse)
library(patchwork)
library(maps)
library(magick)

# ===== 2. 读取数据 =====
dalys_raw <- read.csv("DALYs.csv")

dat <- dalys_raw %>%
  filter(
    measure_name == "DALYs (Disability-Adjusted Life Years)",
    year == 2021,
    sex_name == "Both",
    age_name == "Age-standardized"
  ) %>%
  select(location_name, cause_name, val) %>%
  mutate(
    abbr = case_when(
      cause_name == "Ischemic heart disease"          ~ "IHD",
      cause_name == "Stroke"                          ~ "Stroke",
      cause_name == "Diabetes mellitus type 2"        ~ "T2DM",
      cause_name == "Chronic kidney disease"          ~ "CKD",
      TRUE                                            ~ NA_character_
    )
  ) %>%
  select(-cause_name) %>%
  pivot_wider(names_from = abbr, values_from = val)

# ===== 3. 共病组合列 =====
dat <- dat %>%
  mutate(
    A = IHD + Stroke,
    B = IHD + T2DM,
    C = IHD + CKD,
    D = Stroke + T2DM,
    E = Stroke + CKD,
    F = T2DM + CKD,
    G = IHD + Stroke + T2DM,
    H = IHD + Stroke + CKD,
    I = IHD + T2DM + CKD,
    J = Stroke + T2DM + CKD,
    K = IHD + Stroke + T2DM + CKD
  )
write.csv(dat, "appendix_table2.csv", row.names = FALSE) #导出生成表格
# ===== 4. 地区标准化 =====
recode_map <- c(
  'United States of America' = 'USA',
  'Russian Federation' = 'Russia',
  'United Kingdom' = 'UK',
  'Congo' = 'Republic of Congo',
  'Iran (Islamic Republic of)' = 'Iran',
  "Democratic People's Republic of Korea" = 'North Korea',
  "Taiwan (Province of China)" = 'Taiwan',
  "Republic of Korea" = 'South Korea',
  "United Republic of Tanzania" = 'Tanzania',
  "Bolivia (Plurinational State of)" = 'Bolivia',
  "Venezuela (Bolivarian Republic of)" = 'Venezuela',
  "Czechia" = 'Czech Republic',
  "Republic of Moldova" = 'Moldova',
  "Viet Nam" = 'Vietnam',
  "Lao People's Democratic Republic" = 'Laos',
  "Syrian Arab Republic" = 'Syria',
  "North Macedonia" = 'Macedonia',
  "Micronesia (Federated States of)" = 'Micronesia',
  "Türkiye" = 'Turkey',
  "Trinidad and Tobago" = 'Trinidad',
  "Cabo Verde" = 'Cape Verde',
  "United States Virgin Islands" = 'Virgin Islands',
  "Antigua and Barbuda" = 'Antigua',
  "Saint Kitts and Nevis" = 'Saint Kitts',
  "C_te d'Ivoire" = 'Ivory Coast',
  "Saint Vincent and the Grenadines" = 'Saint Vincent',
  "Eswatini" = 'Swaziland',
  "Brunei Darussalam" = 'Brunei'
)
dat$location_name <- recode(dat$location_name, !!!recode_map)

# 添加二级岛屿国家
add_entry <- function(original, new) {
  temp <- dat[dat$location_name == original, ]
  temp$location_name <- new
  dat <<- bind_rows(dat, temp)
}
add_entry("Trinidad", "Tobago")
add_entry("Antigua", "Barbuda")
add_entry("Saint Kitts", "Nevis")
add_entry("Saint Vincent", "Grenadines")

# ===== 5. 地图数据与标签定义 =====
world <- map_data("world")
colors <- c("#019e73", "#56b4e8", "#f0e53e", "#e79e01", "#d65e00", "#fe0000", "#00468BFF")

label_map <- c(
  A = "IHD + Stroke",
  B = "IHD + T2DM",
  C = "IHD + CKD",
  D = "Stroke + T2DM",
  E = "Stroke + CKD",
  F = "T2DM + CKD",
  G = "IHD + Stroke + T2DM",
  H = "IHD + Stroke + CKD",
  I = "IHD + T2DM + CKD",
  J = "Stroke + T2DM + CKD",
  K = "IHD + Stroke + T2DM + CKD"
)

breaks_list <- list(
  A = c(853.88, 1924.43, 3227.64, 4524.23, 5454.55, 7021.61, 16785.05),
  B = c(793.21, 1945.70, 3040.53, 3542.08, 4374.79, 5579.49, 15557.71),
  C = c(574.93, 1740.78, 2446.03, 3036.57, 3624.59, 4614.28, 12466.94),
  D = c(731.39, 1498.58, 2600.66, 3399.40, 4242.24, 5046.32, 10978.86),
  E = c(561.90, 1191.62, 2177.55, 2777.80, 3584.62, 4533.86, 7888.09),
  F = c(456.81, 893.36, 1444.72, 2025.36, 2568.44, 3317.69, 8635.63),
  G = c(1217.97, 2832.19, 4828.66, 5866.83, 6959.81, 8590.13, 21660.81),
  H = c(999.70, 2448.41, 4129.27, 5276.05, 6504.66, 7741.11, 18570.04),
  I = c(939.02, 2430.06, 3871.91, 4417.81, 5156.19, 6717.86, 17342.71),
  J = c(934.66, 1921.30, 3203.42, 4250.07, 5342.08, 6233.59, 12763.86),
  K = c(1363.78, 3287.75, 5631.46, 6769.92, 7920.20, 9334.63, 23445.80)
)

# ===== 6. 绘图循环 A–K =====
for (letter in names(breaks_list)) {
  brks <- breaks_list[[letter]]
  labs_v <- c(
    paste0("<", brks[2]),
    paste0(brks[2], "-", brks[3]),
    paste0(brks[3], "-", brks[4]),
    paste0(brks[4], "-", brks[5]),
    paste0(brks[5], "-", brks[6]),
    paste0(">", brks[6])
  )
  
  dat_tmp <- dat %>%
    mutate(val = !!sym(letter)) %>%
    filter(!is.na(val)) %>%
    mutate(val2 = cut(val, breaks = brks, labels = labs_v, include.lowest = TRUE))
  
  map_plot <- full_join(world, dat_tmp, by = c("region" = "location_name")) %>%
    filter(!is.na(val2))
  
  title_label <- paste0(letter, ". ", label_map[[letter]])
  
  map_main <- ggplot(map_plot, aes(x = long, y = lat, group = group, fill = val2)) +
    geom_polygon(color = "black", size = 0.5) +
    annotate("text", x = -180, y = 88, label = title_label,
             hjust = 0, vjust = 1, size = 6, fontface = "bold", color = "black") +
    theme_void() +
    scale_fill_manual(
      name = "ASR DALYs (per 100,000)",
      values = colors,
      drop = FALSE
    ) +
    theme(
      legend.position = c(0.1, 0.2),
      legend.title = element_text(size = 13, face = "bold"),
      legend.text  = element_text(size = 12)
    )
  
  # 小图模板
  fig2 <- ggplot(map_plot, aes(x = long, y = lat, group = group, fill = val2)) +
    geom_polygon(color = "black", size = 0.5) +
    theme_bw() +
    scale_fill_manual(values = colors, drop = FALSE) +
    theme(legend.position = "none", axis.text = element_blank(),
          axis.ticks = element_blank(), axis.title = element_blank(),
          panel.grid = element_blank(),
          panel.border = element_rect(color = 'black', fill = NA, size = 0.5))
  
  p2 <- fig2 + labs(title = "Caribbean and Central America") + coord_cartesian(xlim = c(-92, -60), ylim = c(5, 27))
  p3 <- fig2 + labs(title = "Persian Gulf") + coord_cartesian(xlim = c(45, 55), ylim = c(19, 31))
  p4 <- fig2 + labs(title = "Balkan\nPeninsula") + coord_cartesian(xlim = c(12, 32), ylim = c(35, 53))
  p5 <- fig2 + labs(title = "Southeast Asia") + coord_cartesian(xlim = c(98, 123), ylim = c(-10, 8))
  p6 <- fig2 + labs(title = "West Africa") + coord_cartesian(xlim = c(-17, -7), ylim = c(7, 20))
  p7 <- fig2 + labs(title = "Eastern\nMediterranean") + coord_cartesian(xlim = c(32, 37), ylim = c(29, 35))
  p8 <- fig2 + labs(title = "Northern Europe") + coord_cartesian(xlim = c(5, 25), ylim = c(48, 60))
  mini_panel <- (p6 | p7) / p8
  
  final_plot <- map_main +
    (p2 + p3 + p4 + p5 + mini_panel + plot_layout(ncol = 5, widths = c(1.5,1,1.1,1.2,1))) +
    plot_layout(ncol = 1, heights = c(9, 3))
  
  # ===== 导出高分辨率 TIFF =====
  ggsave(
    paste0("comorbidity_", letter, ".tiff"),
    plot = final_plot,
    width = 16, height = 11, dpi = 400,
    units = "in", compression = "lzw", device = "tiff"
  )
  message("✅ Saved: comorbidity_", letter, ".tiff")
}

# ===== 7. 高清拼接导出 TIFF（保留分辨率） =====
library(magick)

# 读取各字母单图
letters_all <- LETTERS[1:11]
img_list <- lapply(letters_all, function(l) {
  image_read(paste0("comorbidity_", l, ".tiff"))
})
names(img_list) <- letters_all

# 统一图像尺寸（防止拼接时压缩）
# 假设每张原图宽约 4800 px、高约 3300 px，对齐大小
img_list <- lapply(img_list, function(img) image_scale(img, "4800x3300!"))

# ---------- A–F（两行三列） ----------
row1 <- image_append(c(img_list$A, img_list$B, img_list$C))
row2 <- image_append(c(img_list$D, img_list$E, img_list$F))
group_AF <- image_append(c(row1, row2), stack = TRUE)

image_write(
  group_AF,
  path = "comorbidity_group_A_to_F.tiff",
  format = "tiff",
  compression = "lzw",
  density = "400x400"
)
message("✅ Saved: comorbidity_group_A_to_F.tiff")

# ---------- G–J（两行两列） ----------
row3 <- image_append(c(img_list$G, img_list$H))
row4 <- image_append(c(img_list$I, img_list$J))
group_GJ <- image_append(c(row3, row4), stack = TRUE)

image_write(
  group_GJ,
  path = "comorbidity_group_G_to_J.tiff",
  format = "tiff",
  compression = "lzw",
  density = "400x400"
)
message("✅ Saved: comorbidity_group_G_to_J.tiff")

# ---------- K（单图） ----------
image_write(
  img_list$K,
  path = "comorbidity_group_K.tiff",
  format = "tiff",
  compression = "lzw",
  density = "400x400"
)
message("✅ Saved: comorbidity_group_K.tiff")

##################################################
########心脑血管vs代谢大类主导型对比##############
library(dplyr)
library(tidyr)
map <- dat1 %>%
  filter(measure_name == "DALYs (Disability-Adjusted Life Years)") %>%
  filter(year == 2021) %>%
  filter(sex_name == "Both") %>%
  filter(age_name == "Age-standardized") %>%
  filter(cause_name %in% c("Chronic kidney disease", "Diabetes mellitus type 2", 
                           "Ischemic heart disease", "Stroke")) %>%
  # Group diseases into two categories
  mutate(disease_group = case_when(
    cause_name %in% c("Chronic kidney disease", "Diabetes mellitus type 2") ~ "disease1",
    cause_name %in% c("Ischemic heart disease", "Stroke") ~ "disease2"
  )) %>%
  # Sum values by location and disease group
  group_by(location_name, disease_group) %>%
  summarise(total_val = sum(val), .groups = "drop") %>%
  # Spread disease groups into columns
  pivot_wider(names_from = disease_group, values_from = total_val) %>%
  # Calculate quintiles for each disease group
  mutate(
    quintile_disease1 = ntile(disease1, 5),
    quintile_disease2 = ntile(disease2, 5),
    # Compare quintiles
    compare = case_when(
      quintile_disease1 == quintile_disease2 ~ "Consistent",
      quintile_disease1 > quintile_disease2 ~ "Metabolic dominant",
      quintile_disease1 < quintile_disease2 ~ "Cardiovascular dominant",
      TRUE ~ NA_character_
    )
  )

# View the result
head(map)
prop.table(table(map$compare))

###地区名称转换，方便之后数据集合并
map$location_name[map$location_name == 'United States of America'] = 'USA'
map$location_name[map$location_name == 'Russian Federation'] = 'Russia'
map$location_name[map$location_name == 'United Kingdom'] = 'UK'
map$location_name[map$location_name == 'Congo'] = 'Republic of Congo'
map$location_name[map$location_name == "Iran (Islamic Republic of)"] = 'Iran'
map$location_name[map$location_name == "Democratic People's Republic of Korea"] = 'North Korea'
map$location_name[map$location_name == "Taiwan (Province of China)"] = 'Taiwan'
map$location_name[map$location_name == "Republic of Korea"] = 'South Korea'
map$location_name[map$location_name == "United Republic of Tanzania"] = 'Tanzania'
map$location_name[map$location_name == "Bolivia (Plurinational State of)"] = 'Bolivia'
map$location_name[map$location_name == "Venezuela (Bolivarian Republic of)"] = 'Venezuela'
map$location_name[map$location_name == "Czechia"] = 'Czech Republic'
map$location_name[map$location_name == "Republic of Moldova"] = 'Moldova'
map$location_name[map$location_name == "Viet Nam"] = 'Vietnam'
map$location_name[map$location_name == "Lao People's Democratic Republic"] = 'Laos'
map$location_name[map$location_name == "Syrian Arab Republic"] = 'Syria'
map$location_name[map$location_name == "North Macedonia"] = 'Macedonia'
map$location_name[map$location_name == "Micronesia (Federated States of)"] = 'Micronesia'
map$location_name[map$location_name == "Macedonia"] = 'North Macedonia'
map$location_name[map$location_name == "Türkiye"] = 'Turkey'
map$location_name[map$location_name == "Trinidad and Tobago"] = 'Trinidad'
a <- map[map$location_name == "Trinidad",]
a$location_name <- 'Tobago'
map <- rbind(map,a)
map$location_name[map$location_name == "Cabo Verde"] = 'Cape Verde'
map$location_name[map$location_name == "United States Virgin Islands"] = 'Virgin Islands'
map$location_name[map$location_name == "Antigua and Barbuda"] = 'Antigua'
a <- map[map$location_name == "Antigua",]
a$location_name <- 'Barbuda'
map <- rbind(map,a)
map$location_name[map$location_name == "Saint Kitts and Nevis"] = 'Saint Kitts'
a <- map[map$location_name == "Saint Kitts",]
a$location_name <- 'Nevis'
map <- rbind(map,a)
map$location_name[map$location_name == "C_te d'Ivoire"] = 'Ivory Coast'
map$location_name[map$location_name == "Saint Vincent and the Grenadines"] = 'Saint Vincent'
a <- map[map$location_name == "Saint Vincent",]
a$location_name <- 'Grenadines'
map <- rbind(map,a)
map$location_name[map$location_name == "Eswatini"] = 'Swaziland'
map$location_name[map$location_name == "Brunei Darussalam"] = 'Brunei'

#合并数据集
map <- full_join(world,map,by = c('region'='location_name')) %>%
  filter(compare != "NA")
prop.table(table(map$compare))
###绘图
fig <- map %>%
  ggplot()+
  geom_polygon(aes(x = long, y = lat,group = group,fill=compare),
               colour="black",size=0.5) + #绘制地图
  theme_void()+ #主题设置
  scale_fill_manual(values=c("#019e73","#56b4e8","#f0e53e")) + #手动添加颜色
  theme(legend.position = c(0.1,0.2), #设置图例位置
        legend.title = element_blank(), #取消图例标题
        legend.text = element_text(color="black",
                                   size = 12,
        ), #设置图例文字
        plot.title =  element_blank(), #取消图标题
        panel.grid=element_blank(), #取消图网格线
        axis.title.x = element_blank(), #取消x轴标题
        axis.text.x = element_blank(), #取消x轴标签
        axis.ticks.x = element_blank(), #取消x轴刻度标
        axis.title.y = element_blank(), #取消y轴标题
        axis.text.y = element_blank(), #取消y轴标签
        axis.ticks.y = element_blank(), #取消y轴刻度标
  ) 

fig ###呈现图片

###再绘图，方便后续绘制区域小图
fig2 <- map %>%
  ggplot()+  #主题设置
  geom_polygon(aes(x = long, y = lat,group = group,fill=compare),
               colour="black",size=0.5) + #绘制地图
  theme_bw()+ 
  scale_fill_manual(values=c("#019e73","#56b4e8","#f0e53e")) + #手动添加颜色
  theme(legend.position = 'none', #取消图例
        legend.title = element_blank(), #取消图例标题
        plot.title = element_text(color="black",
                                  size = 10
        ), #设置图标题文字
        panel.grid=element_blank(), #取消图网格线
        panel.border = element_rect(color='black',
                                    fill=NA,
                                    size = 0.5), #设置图边框
        axis.title.x = element_blank(), #取消x轴标题
        axis.text.x = element_blank(), #取消x轴标签
        axis.ticks.x = element_blank(), #取消x轴刻度标
        axis.title.y = element_blank(), #取消y轴标题
        axis.text.y = element_blank(), #取消y轴标签
        axis.ticks.y = element_blank(), #取消y轴刻度标
  )

#绘制Caribbean and central America 地区
p2 <- fig2+ labs(x=" ",y="",title="Caribbean and central America")+
  coord_cartesian(xlim = c(-92,-60),ylim = c(5,27))

#绘制Persian Gulf 地区
p3 <- fig2+ labs(x=" ",y="",title="Persian Gulf")+
  coord_cartesian(xlim = c(45,55),ylim = c(19,31))

#绘制Balkan Peninsula 地区
p4 <- fig2+ labs(x=" ",y="",title="Balkan \nPeninsula")+
  coord_cartesian(xlim = c(12,32),ylim = c(35,53))

#绘制Sotheast Asia 地区
p5 <- fig2+ labs(x=" ",y="",title="Sotheast Asia")+
  coord_cartesian(xlim = c(98,123),ylim = c(-10,8))

#绘制West Africa 地区
p6 <- fig2+ labs(x=" ",y="",title="West Africa") +
  coord_cartesian(xlim = c(-17,-7),ylim = c(7,20))

#绘制Eastern Mediterranean 地区
p7 <- fig2+ labs(x=" ",y="",title="Eastern
Mediterranean")+
  coord_cartesian(xlim = c(32,37),ylim = c(29,35))

#绘制Northern Europe 地区
p8 <- fig2+ labs(x=" ",y="",title="Northern Europe") +
  coord_cartesian(xlim = c(5,25),ylim = c(48,60))

###组合绘图
A= (p6|p7)/p8 
plot5 <- fig +
  (p2+p3+p4+p5+A+plot_layout(ncol = 5,widths=c(1.5,1,1.1,1.2,1)))+
  plot_layout(ncol = 1,heights = c(9, 3))

###呈现图片
plot5

###导出图片（tiff格式/dpi=300）
ggsave("car_meta_compared_DALYs_map_2021.tiff",
       plot = plot5,       # 你的组合图对象
       width = 12,         # 宽度（单位默认英寸）
       height = 8,         # 高度（单位默认英寸）
       dpi = 300,          # 分辨率 300 像素/英寸
       units = "in",       # 单位：英寸
       compression = "lzw",# 压缩方式（期刊常要求）
       device = "tiff")    # 导出格式

#########四种疾病两两比较#############
library(dplyr)
library(tidyr)
library(ggplot2)
library(maps)
library(patchwork)

# 疾病缩写映射
disease_abbr <- c(
  "Ischemic heart disease" = "IHD",
  "Stroke" = "Stroke",
  "Diabetes mellitus type 2" = "T2DM",
  "Chronic kidney disease" = "CKD"
)

# 颜色
color_palette <- c(
  "CKD dominant" = "#1b9e77",
  "T2DM dominant" = "#a6d854",
  "Consistent" = "#f0e53e",
  "IHD dominant" = "#e41a1c",
  "Stroke dominant" = "#377eb8"
)

disease_priority <- c(
  "Ischemic heart disease" = 1,
  "Stroke" = 2,
  "Diabetes mellitus type 2" = 3,
  "Chronic kidney disease" = 4
)

# 数据处理
dat_pairwise <- dat1 %>%
  filter(measure_name == "DALYs (Disability-Adjusted Life Years)",
         year == 2021,
         sex_name == "Both",
         age_name == "Age-standardized",
         cause_name %in% c("Chronic kidney disease", "Diabetes mellitus type 2",
                           "Ischemic heart disease", "Stroke")) %>%
  select(location_name, cause_name, val) %>%
  pivot_wider(names_from = cause_name, values_from = val)

# 两两组合
pairs <- combn(colnames(dat_pairwise)[-1], 2, simplify = FALSE)
pair_names <- sapply(pairs, function(x) paste0(x[1], " vs ", x[2]))

# 应用五分位一致性判断
for (i in seq_along(pairs)) {
  disease1 <- pairs[[i]][1]
  disease2 <- pairs[[i]][2]
  colname <- paste0(disease1, " vs ", disease2)
  quintile1 <- ntile(dat_pairwise[[disease1]], 5)
  quintile2 <- ntile(dat_pairwise[[disease2]], 5)
  dat_pairwise[[colname]] <- case_when(
    quintile1 == quintile2 ~ "Consistent",
    dat_pairwise[[disease1]] > dat_pairwise[[disease2]] ~ paste0(disease_abbr[disease1], " dominant"),
    dat_pairwise[[disease1]] < dat_pairwise[[disease2]] ~ paste0(disease_abbr[disease2], " dominant"),
    TRUE ~ NA_character_
  )
}

# 国家/地区标准化
standardize_location_names <- function(df, name_col = "location_name") {
  df[[name_col]][df[[name_col]] == 'United States of America'] <- 'USA'
  df[[name_col]][df[[name_col]] == 'Russian Federation'] <- 'Russia'
  df[[name_col]][df[[name_col]] == 'United Kingdom'] <- 'UK'
  df[[name_col]][df[[name_col]] == 'Congo'] <- 'Republic of Congo'
  df[[name_col]][df[[name_col]] == "Iran (Islamic Republic of)"] <- 'Iran'
  df[[name_col]][df[[name_col]] == "Democratic People's Republic of Korea"] <- 'North Korea'
  df[[name_col]][df[[name_col]] == "Taiwan (Province of China)"] <- 'Taiwan'
  df[[name_col]][df[[name_col]] == "Republic of Korea"] <- 'South Korea'
  df[[name_col]][df[[name_col]] == "United Republic of Tanzania"] <- 'Tanzania'
  df[[name_col]][df[[name_col]] == "Bolivia (Plurinational State of)"] <- 'Bolivia'
  df[[name_col]][df[[name_col]] == "Venezuela (Bolivarian Republic of)"] <- 'Venezuela'
  df[[name_col]][df[[name_col]] == "Czechia"] <- 'Czech Republic'
  df[[name_col]][df[[name_col]] == "Republic of Moldova"] <- 'Moldova'
  df[[name_col]][df[[name_col]] == "Viet Nam"] <- 'Vietnam'
  df[[name_col]][df[[name_col]] == "Lao People's Democratic Republic"] <- 'Laos'
  df[[name_col]][df[[name_col]] == "Syrian Arab Republic"] <- 'Syria'
  df[[name_col]][df[[name_col]] == "North Macedonia"] <- 'Macedonia'
  df[[name_col]][df[[name_col]] == "Micronesia (Federated States of)"] <- 'Micronesia'
  df[[name_col]][df[[name_col]] == "Türkiye"] <- 'Turkey'
  df[[name_col]][df[[name_col]] == "Trinidad and Tobago"] <- 'Trinidad'
  df_extra <- df[df[[name_col]] == "Trinidad",]
  df_extra[[name_col]] <- 'Tobago'
  df <- rbind(df, df_extra)
  df[[name_col]][df[[name_col]] == "Cabo Verde"] <- 'Cape Verde'
  df[[name_col]][df[[name_col]] == "United States Virgin Islands"] <- 'Virgin Islands'
  df[[name_col]][df[[name_col]] == "Antigua and Barbuda"] <- 'Antigua'
  df_extra <- df[df[[name_col]] == "Antigua",]
  df_extra[[name_col]] <- 'Barbuda'
  df <- rbind(df, df_extra)
  df[[name_col]][df[[name_col]] == "Saint Kitts and Nevis"] <- 'Saint Kitts'
  df_extra <- df[df[[name_col]] == "Saint Kitts",]
  df_extra[[name_col]] <- 'Nevis'
  df <- rbind(df, df_extra)
  df[[name_col]][df[[name_col]] == "C_te d'Ivoire"] <- 'Ivory Coast'
  df[[name_col]][df[[name_col]] == "Saint Vincent and the Grenadines"] <- 'Saint Vincent'
  df_extra <- df[df[[name_col]] == "Saint Vincent",]
  df_extra[[name_col]] <- 'Grenadines'
  df <- rbind(df, df_extra)
  df[[name_col]][df[[name_col]] == "Eswatini"] <- 'Swaziland'
  df[[name_col]][df[[name_col]] == "Brunei Darussalam"] <- 'Brunei'
  return(df)
}

# 绘图函数
plot_pairwise_map <- function(compare_df, pair_col_name, world_map, panel_letter) {
  diseases <- unlist(strsplit(pair_col_name, " vs "))
  abbr_ordered <- disease_abbr[diseases]
  legend_levels <- c(
    paste0(abbr_ordered[1], " dominant"),
    "Consistent",
    paste0(abbr_ordered[2], " dominant")
  )
  legend_colors <- color_palette[legend_levels]
  df <- compare_df %>%
    select(location_name, !!pair_col_name := !!sym(pair_col_name)) %>%
    rename(compare = !!pair_col_name)
  df <- standardize_location_names(df)
  map_data <- full_join(world_map, df, by = c('region' = 'location_name')) %>%
    filter(!is.na(compare))
  map_data$compare <- factor(map_data$compare, levels = legend_levels)
  p <- ggplot(map_data) +
    geom_polygon(aes(x = long, y = lat, group = group, fill = compare),
                 colour = "gray90", size = 0.2) +
    theme_void() +
    annotate("text", x = -180, y = 100,
             label = paste0(panel_letter, ". ", abbr_ordered[1], " vs ", abbr_ordered[2]),
             hjust = 0, vjust = 1, size = 3.8, fontface = "bold") +
    scale_fill_manual(
      values = legend_colors,
      limits = legend_levels,
      drop = FALSE,
      na.value = "grey90"
    ) +
    theme(
      legend.position = "bottom",
      legend.title = element_blank(),
      legend.text = element_text(size = 10)
    )
  return(p)
}

# 世界地图数据
world <- map_data("world")
panel_letters <- LETTERS[1:length(pair_names)]

# 生成所有配对地图
map_list <- lapply(seq_along(pair_names), function(i) {
  plot_pairwise_map(dat_pairwise, pair_names[i], world, panel_letters[i])
})

# 分两组，每组三个子图纵向排列
group1 <- map_list[[1]] / map_list[[2]] / map_list[[3]]
group2 <- map_list[[4]] / map_list[[5]] / map_list[[6]]

# 分别显示或保存
group1
group2

###导出图片（tiff格式/dpi=300）
ggsave("pairwise_disease_group1_3plots.tiff",
       plot = group1,      # 你的组合图对象
       width = 12,         # 宽度（单位默认英寸）
       height = 18,        # 高度（单位默认英寸）
       dpi = 300,          # 分辨率 300 像素/英寸
       units = "in",       # 单位：英寸
       compression = "lzw",# 压缩方式（期刊常要求）
       device = "tiff")    # 导出格式

ggsave("pairwise_disease_group2_3plots.tiff",
       plot = group2,      # 你的组合图对象
       width = 12,         # 宽度（单位默认英寸）
       height = 18,        # 高度（单位默认英寸）
       dpi = 300,          # 分辨率 300 像素/英寸
       units = "in",       # 单位：英寸
       compression = "lzw",# 压缩方式（期刊常要求）
       device = "tiff")    # 导出格式

#######################高风险共现地图####################################
library(dplyr)
library(tidyr)
library(ggplot2)
library(maps)
library(patchwork)

# ==== 四种疾病缩写 ====
disease_abbr <- c(
  "Ischemic heart disease" = "IHD",
  "Stroke" = "Stroke",
  "Diabetes mellitus type 2" = "T2DM",
  "Chronic kidney disease" = "CKD"
)
target_causes <- names(disease_abbr)

# ==== 数据处理 ====
df <- dat1 %>%
  filter(measure_name == "DALYs (Disability-Adjusted Life Years)",
         year == 2021,
         sex_name == "Both",
         age_name == "Age-standardized",
         cause_name %in% target_causes) %>%
  select(location_name, cause_name, val)

# ==== 计算80%分位阈值 ====
thresholds <- df %>%
  group_by(cause_name) %>%
  summarise(p80 = quantile(val, 0.8, na.rm = TRUE), .groups = "drop")

# ==== 标记Top20% ====
df_top <- df %>%
  left_join(thresholds, by = "cause_name") %>%
  mutate(top20 = ifelse(val >= p80, 1, 0)) %>%
  select(location_name, cause_name, top20) %>%
  pivot_wider(names_from = cause_name, values_from = top20, values_fill = 0)

write.csv(df_top, "df_top.csv", row.names = FALSE) 

# ==== 生成所有2、3、4种疾病组合 ====
all_combinations <- list()
for (k in 2:4) {
  combos <- combn(target_causes, k, simplify = FALSE)
  for (combo in combos) {
    col_name <- paste0("score_", paste(combo, collapse = "_"))
    df_top[[col_name]] <- rowSums(df_top[, combo])
    all_combinations[[col_name]] <- col_name
  }
}

# ==== 地图绘图函数 ====
plot_comorbidity_map <- function(data, score_col, panel_letter, world_map, show_title = TRUE) {
  combo_abbr <- sapply(strsplit(gsub("score_", "", score_col), "_")[[1]], function(x) disease_abbr[x])
  abbr_title <- paste(combo_abbr, collapse = " + ")
  
  df <- data %>%
    select(location_name, score = all_of(score_col))
  df <- standardize_location_names(df)
  map_data <- full_join(world_map, df, by = c("region" = "location_name")) %>%
    filter(!is.na(score))
  
  p <- ggplot(map_data) +
    geom_polygon(aes(x = long, y = lat, group = group, fill = score),
                 color = "gray90", size = 0.2) +
    scale_fill_gradient(
      low = "#fee8c8", high = "#e34a33",
      name = "Co-occurrence intensity score",
      breaks = 0:max(df$score, na.rm = TRUE)
    ) +
    coord_fixed(1.3) +
    theme_void() +
    theme(
      plot.title = element_text(hjust = 0, size = 10, face = "bold"),
      legend.position = "bottom",
      legend.title = element_text(size = 10, face = "bold"),
      legend.text = element_text(size = 8),
      plot.margin = ggplot2::margin(10, 10, 10, 10, unit = "pt")
    )
  if (show_title) {
    p <- p + labs(title = paste0(panel_letter, ". ", abbr_title))
  }
  return(p)
}

world <- map_data("world")

# ==== 分类组合名称 ====
combo_by_count <- lapply(2:4, function(k) {
  Filter(function(x) length(strsplit(gsub("score_", "", x), "_")[[1]]) == k, names(all_combinations))
})
names(combo_by_count) <- c("2-disease", "3-disease", "4-disease")

output_info <- list(
  "2-disease" = list(file = "CIS_2_disease.png"),
  "3-disease" = list(file = "CIS_3_disease.png"),
  "4-disease" = list(file = "CIS_4_disease.png")
)

# ==== 批量绘制与输出 ====
for (group_name in names(combo_by_count)) {
  score_cols <- combo_by_count[[group_name]]
  panel_letters <- LETTERS[1:length(score_cols)]
  
  plot_list <- mapply(function(score_col, letter) {
    show_title <- !(group_name == "4-disease")
    plot_comorbidity_map(df_top, score_col, ifelse(show_title, letter, ""), world, show_title = show_title)
  }, score_cols, panel_letters, SIMPLIFY = FALSE)
  
  # 针对不同组合分开设置布局与尺寸
  if (group_name == "2-disease") {
    ncol_final <- 2   # 两列三行
    nrow_final <- 3
    width_out <- 16   # 每列宽8
    height_out <- 15  # 每行高5
  } else if (group_name == "3-disease") {
    ncol_final <- 2   # 两列两行
    nrow_final <- 2
    width_out <- 12   # 每列宽6
    height_out <- 10  # 每行高5
  } else {
    ncol_final <- ifelse(length(plot_list) == 1, 1, 2)
    nrow_final <- NULL
    width_out <- 8
    height_out <- 5
  }
  
  combined_plot <- wrap_plots(plot_list, ncol = ncol_final, nrow = nrow_final) +
    plot_layout(guides = "collect") &
    theme(legend.position = "bottom")
  
  # === 导出高分辨率 TIFF ===
  ggsave(
    filename = paste0("CIS_", group_name, ".tiff"),
    plot = combined_plot,
    width = width_out,
    height = height_out,
    dpi = 300, 
    units = "in",
    device = "tiff",
    compression = "lzw"
  )
  
  message("✅ Saved: CIS_", group_name, ".tiff (400 dpi 高分辨率)")
}

# ======================
# 合并五个协变量 + UHC插值
# ======================

library(readr)
library(dplyr)
library(tidyr)

# ---- 文件路径（请根据需要修改）----
dalys_path   <- "DALYs.csv"
sdi_path     <- "SDI_index.csv"
uhc_path     <- "UHC_index.csv"
spending_path<- "health_spending.csv"
elderly_path <- "elderly_rate.csv"
region_path  <- "region.csv"

# ---- 读取数据 ----
dalys    <- read_csv(dalys_path, show_col_types = FALSE) %>%
  rename(DALYs_rate = val)
sdi      <- read_csv(sdi_path, show_col_types = FALSE)
uhc      <- read_csv(uhc_path, show_col_types = FALSE)
spending <- read_csv(spending_path, show_col_types = FALSE)
elderly  <- read_csv(elderly_path, show_col_types = FALSE)
region   <- read_csv(region_path, show_col_types = FALSE)

# ---- SDI 处理 ----
sdi_wide <- sdi %>%
  filter(year_id %in% c(2015, 2017, 2019)) %>%
  select(location_id, year_id, mean_value) %>%
  pivot_wider(names_from = year_id, values_from = mean_value,
              names_prefix = "sdi_")

# ---- UHC 处理 ----
uhc_wide <- uhc %>%
  filter(year_id %in% c(2010, 2019)) %>%
  select(location_id, year_id, val) %>%
  pivot_wider(names_from = year_id, values_from = val,
              names_prefix = "uhc_")

# ---- Health Spending 处理 ----
spending_wide <- spending %>%
  filter(year %in% c(2015, 2017, 2019)) %>%
  select(location_id, year, the_per_cap_ppp_mean) %>%
  pivot_wider(names_from = year, values_from = the_per_cap_ppp_mean,
              names_prefix = "per_cap_")

# ---- Elderly Rate ----
elderly_sel <- elderly %>%
  select(location_id, elderly_rate_15, elderly_rate_17, elderly_rate_19)

# ---- Region ----
region_sel <- region %>%
  select(location_id, region = level2, super_region = level3)

# ---- 合并到 DALYs ----
dat2 <- dalys %>%
  left_join(sdi_wide,     by = "location_id") %>%
  left_join(uhc_wide,     by = "location_id") %>%
  left_join(spending_wide,by = "location_id") %>%
  left_join(elderly_sel,  by = "location_id") %>%
  left_join(region_sel,   by = "location_id")

# ---- UHC 插值 (2015 & 2017)，直接使用 uhc_10 和 uhc_19 ----
interp <- function(u2010, u2019, t){
  u2010 + (t/9) * (u2019 - u2010)
}

dat2 <- dat2 %>%
  mutate(
    uhc_15 = if_else(!is.na(uhc_2010) & !is.na(uhc_2019),
                     interp(uhc_2010, uhc_2019, 5), NA_real_),
    uhc_17 = if_else(!is.na(uhc_2010) & !is.na(uhc_2019),
                     interp(uhc_2010, uhc_2019, 7), NA_real_)
  ) %>%
  relocate(uhc_15, uhc_17, .after = uhc_2010)

write_csv(dat2, "dat2.csv")

##################合并dat2和risk_factor（2021年attributed burden）数据，每个risk factor一列###########################
# 加载必要包
library(dplyr)
library(tidyr)
library(readr)

# 读取数据
risk_factor <- read.csv("risk_factor_detailed.csv")
dat2 <- read.csv("dat2.csv")

# 仅保留 rei_level 为 "detailed" 的行
risk_factor_filtered <- risk_factor %>%
  filter(rei_level == "detailed")

# 选择需要的列，并进行宽数据转换
risk_wide <- risk_factor_filtered %>%
  select(location_id, cause_name, rei_name, val) %>%
  pivot_wider(
    names_from = rei_name,
    values_from = val
  )

# 合并到 dat2
dat2_merged <- dat2 %>%
  left_join(risk_wide, by = c("location_id", "cause_name"))

# 查看结果
print(head(dat2_merged))

# 导出合并结果
write.csv(dat2_merged, "dat2_merged.csv", row.names = FALSE)


#####合并dat2和SEVs数据，每个risk factor一列###########################
# 加载必要包
library(dplyr)
library(tidyr)
library(readr)

# 读取数据
dat2 <- read_csv("dat2.csv")
sevs_short <- read_csv("SEV_short.csv")
sevs_middle <- read_csv("SEV_middle.csv")
sevs_long <- read_csv("SEV_long.csv")

# 将 SEVs 数据转宽：每个 rei_name 成为一列，val 为值
sevs_wide_short <- sevs_short %>%
  select(location_id, rei_name, val) %>%
  pivot_wider(names_from = rei_name, values_from = val)

sevs_wide_middle <- sevs_middle %>%
  select(location_id, rei_name, val) %>%
  pivot_wider(names_from = rei_name, values_from = val)

sevs_wide_long <- sevs_long %>%
  select(location_id, rei_name, val) %>%
  pivot_wider(names_from = rei_name, values_from = val)

# 合并到 dat2 中
dat2_merged_short <- dat2 %>%
  left_join(sevs_wide_short, by = "location_id")

dat2_merged_middle <- dat2 %>%
  left_join(sevs_wide_middle, by = "location_id")

dat2_merged_long <- dat2 %>%
  left_join(sevs_wide_long, by = "location_id")

# 保存结果
write_csv(dat2_merged_short, "dat2_sevs_short.csv")
write_csv(dat2_merged_middle, "dat2_sevs_middle.csv")
write_csv(dat2_merged_long, "dat2_sevs_long.csv")

########################### SHAP 分析（单病 + 共病 + Top20合图，批处理三个时期） ###########################

# ===== 1. 安装并加载包 =====
# （首次运行需要安装；已安装可注释掉）
install.packages(c("xgboost", "SHAPforxgboost", "dplyr", "readr", "tidyr",
                   "stringr", "Matrix", "ggplot2", "patchwork"))

library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(Matrix)
library(xgboost)
library(SHAPforxgboost)
library(ggplot2)
library(patchwork)

# ===== 2. 通用函数 =====
# 2.1 病名缩写
abbr_disease <- function(name) {
  abbr_list <- list(
    "Ischemic heart disease" = "IHD",
    "Stroke" = "Stroke",
    "Diabetes mellitus type 2" = "T2DM",
    "Chronic kidney disease" = "CKD"
  )
  if (grepl(" \\+ ", name)) {
    parts <- strsplit(name, " \\+ ")[[1]]
    abbr_parts <- sapply(parts, abbr_disease)
    return(paste(abbr_parts, collapse = " + "))
  } else {
    return(abbr_list[[name]])
  }
}

# 2.2 共病组合排序（按 main_order）
sort_combos_by_disease_order <- function(combo_names, disease_order) {
  get_order_key <- function(combo) {
    parts <- strsplit(combo, " \\+ ")[[1]]
    match(parts, disease_order)
  }
  order_keys <- lapply(combo_names, get_order_key)
  key_matrix <- do.call(rbind, lapply(order_keys, function(x) c(x, rep(Inf, 4 - length(x)))))
  combo_names[do.call(order, as.data.frame(key_matrix))]
}

# 2.3 单图：Top20（带标签）
plot_top20_with_tag <- function(shap_df, disease_name, tag) {
  df_plot <- shap_df %>%
    filter(cause_name == disease_name) %>%
    arrange(desc(mean_abs_shap)) %>%
    slice_head(n = 20) %>%
    arrange(mean_abs_shap)
  
  abbr_title <- abbr_disease(disease_name)
  full_title <- paste0(tag, ". ", abbr_title)
  
  ggplot(df_plot, aes(x = mean_abs_shap, y = reorder(variable, mean_abs_shap))) +
    geom_col(fill = "#2c7fb8") +
    geom_text(aes(label = sprintf("%.2f", mean_abs_shap)), hjust = -0.1, size = 3.2) +
    labs(title = full_title, x = "Mean(|SHAP|)", y = "Risk factors") +
    theme_bw(base_size = 11) +
    theme(
      plot.title = element_text(hjust = 0, face = "bold"),
      plot.margin = ggplot2::margin(t = 5, r = 5, b = 5, l = 5, unit = "pt")
    ) +
    xlim(0, max(df_plot$mean_abs_shap, na.rm = TRUE) * 1.1)
}

# 2.4 多图拼接保存（已改为TIFF输出，300dpi）
save_grid_plots <- function(df, group_names, file_name, tags, ncol = 2) {
  current_plots <- mapply(
    plot_top20_with_tag,
    shap_df = list(df),
    disease_name = group_names,
    tag = tags,
    SIMPLIFY = FALSE
  )
  nrow <- ceiling(length(group_names) / ncol)
  combined <- wrap_plots(current_plots, ncol = ncol)
  
  # 将文件名改为 .tiff
  tiff_file <- sub("\\.png$", ".tiff", file_name)
  
  ggsave(
    filename = tiff_file,
    plot = combined,
    width = 9 * ncol,
    height = 5 * nrow,
    device = "tiff",
    dpi = 300,
    compression = "lzw"
  )
}

# ===== 3. 单数据集完整流程（封装）=====
run_pipeline <- function(input_csv, suffix_tag) {
  message(">>> Start: ", input_csv, " (", suffix_tag, ")")
  
  # --- 3.1 读取数据，设定预测变量 ---
  df <- read_csv(input_csv)
  df$region <- as.factor(df$region)
  df$cause_name <- as.factor(df$cause_name)
  
  # 预测变量从 super_region 之后开始
  super_region_index <- which(names(df) == "super_region")
  predictors <- names(df)[(super_region_index + 1):ncol(df)]
  
  # --- 3.2 单病 SHAP ---
  get_shap_for_disease <- function(disease_name, df, predictors) {
    df_disease <- df %>% filter(cause_name == disease_name)
    y <- df_disease$DALYs_rate
    X <- df_disease %>% select(all_of(predictors)) %>% as.matrix()
    model <- xgboost(data = X, label = y, nrounds = 100,
                     objective = "reg:squarederror", verbose = 0)
    shap_values <- shap.values(xgb_model = model, X_train = X)
    shap_long <- shap.prep(shap_contrib = shap_values$shap_score, X_train = X)
    shap_long <- shap_long %>% mutate(cause_name = disease_name)
    return(shap_long)
  }
  
  cause_list <- unique(df$cause_name)
  shap_all <- do.call(rbind, lapply(cause_list, get_shap_for_disease, df = df, predictors = predictors))
  
  shap_summary <- shap_all %>%
    group_by(cause_name, variable) %>%
    summarise(mean_abs_shap = mean(abs(value), na.rm = TRUE), .groups = "drop_last") %>%
    arrange(cause_name, desc(mean_abs_shap))
  
  # 单病汇总导出
  out_single_csv <- paste0("shap_summary_", suffix_tag, ".csv")
  write_csv(shap_summary, out_single_csv)
  
  # --- 3.3 共病 SHAP（绝对值平均）---
  main_causes <- c("Ischemic heart disease", "Stroke", "Diabetes mellitus type 2", "Chronic kidney disease")
  shap_all_main <- shap_all %>% filter(cause_name %in% main_causes)
  
  combo_results <- list()
  for (n in 2:4) {
    combos <- combn(main_causes, n, simplify = FALSE)
    for (combo in combos) {
      combo_name <- paste(combo, collapse = " + ")
      common_vars <- Reduce(intersect, lapply(combo, function(cn) {
        shap_all_main %>% filter(cause_name == cn) %>% pull(variable)
      }))
      for (var in common_vars) {
        shap_vals <- shap_all_main %>%
          filter(cause_name %in% combo, variable == var) %>%
          pull(value)
        mean_val <- mean(abs(shap_vals), na.rm = TRUE)
        combo_results[[length(combo_results) + 1]] <- data.frame(
          cause_name = combo_name,
          variable = var,
          mean_abs_shap = mean_val
        )
      }
    }
  }
  
  shap_combo_df <- bind_rows(combo_results)
  
  # 合并单病 + 共病
  shap_combined <- bind_rows(
    shap_summary,
    shap_combo_df
  ) %>%
    arrange(cause_name, desc(mean_abs_shap))
  
  # --- 3.4 绘图输出（与原逻辑一致）---
  main_order <- c("Ischemic heart disease", "Stroke", "Diabetes mellitus type 2", "Chronic kidney disease")
  
  # 单病：A-D
  single_diseases <- main_order
  single_tags <- LETTERS[1:4]
  save_grid_plots(
    shap_combined, single_diseases,
    file_name = paste0("shap_combined_single_grid_", suffix_tag, ".tiff"),
    tags = single_tags, ncol = 2
  )
  
  # 两病：A-F
  two_combos <- shap_combined %>%
    filter(str_count(cause_name, "\\+") == 1) %>%
    distinct(cause_name) %>%
    pull() %>%
    sort_combos_by_disease_order(main_order)
  two_tags <- LETTERS[1:6]
  save_grid_plots(
    shap_combined, two_combos,
    file_name = paste0("shap_combined_two_grid_", suffix_tag, ".tiff"),
    tags = two_tags, ncol = 2
  )
  
  # 三病：G-J
  three_combos <- shap_combined %>%
    filter(str_count(cause_name, "\\+") == 2) %>%
    distinct(cause_name) %>%
    pull() %>%
    sort_combos_by_disease_order(main_order)
  three_tags <- LETTERS[7:10]
  save_grid_plots(
    shap_combined, three_combos,
    file_name = paste0("shap_combined_three_grid_", suffix_tag, ".tiff"),
    tags = three_tags, ncol = 2
  )
  
  # 四病：K
  four_combo <- shap_combined %>%
    filter(str_count(cause_name, "\\+") == 3) %>%
    distinct(cause_name) %>%
    pull()
  plot_four <- plot_top20_with_tag(shap_combined, four_combo, tag = "K")
  ggsave(
    filename = paste0("shap_combined_four_", suffix_tag, ".tiff"),
    plot = plot_four,
    width = 8,
    height = 10,
    device = "tiff",
    dpi = 300,
    compression = "lzw"
  )
  
  # --- 3.5 导出完整合并表 ---
  out_combined_csv <- paste0("shap_combined_top20_single_and_comorbidity_", suffix_tag, ".csv")
  write_csv(shap_combined, out_combined_csv)
  
  message(">>> Done: ", input_csv, " (", suffix_tag, ")")
}

# ===== 4. 批处理三个文件 =====
file_plan <- list(
  list(path = "dat2_sevs_short.csv",  tag = "short"),   # 2019–2020
  list(path = "dat2_sevs_middle.csv", tag = "middle"),  # 2016–2018
  list(path = "dat2_sevs_long.csv",   tag = "long")     # 2011–2015
)

for (item in file_plan) {
  run_pipeline(item$path, item$tag)
}


######################## SHAP vs PAF 四象限散点图（long/middle/short 三张） ########################

# ==== 安装并加载必要包 ====
# 如已安装可跳过安装行
# install.packages(c("ggplot2", "ggrepel", "dplyr", "readr", "stringr", "patchwork"))

library(ggplot2)
library(ggrepel)
library(dplyr)
library(readr)
library(stringr)
library(patchwork)

# ==== 四象限命名与颜色 ====
quadrant_colors <- c(
  "high-high" = "forestgreen",
  "high-low"  = "darkorange",
  "low-low"   = "grey50",
  "low-high"  = "steelblue"
)

# ==== 疾病缩写标题（修正 Stroke 标题） ====
title_map <- c(
  "Ischemic heart disease"   = "A. IHD",
  "Stroke"                   = "B. Stroke",
  "Diabetes mellitus type 2" = "C. T2DM",
  "Chronic kidney disease"   = "D. CKD"
)

# ==== 单图绘图函数 ====
plot_quadrants <- function(df, disease) {
  sub <- df %>% filter(cause_name == disease)
  
  # 若该病种数据不足，返回空图占位，避免报错
  if (nrow(sub) == 0 || all(!is.finite(sub$mean_abs_shap)) || all(!is.finite(sub$paf))) {
    return(ggplot() + theme_void() + ggtitle(title_map[[disease]] %||% disease))
  }
  
  q50_shap <- quantile(sub$mean_abs_shap, 0.5, na.rm = TRUE)
  q50_paf  <- quantile(sub$paf,            0.5, na.rm = TRUE)
  
  sub <- sub %>%
    mutate(
      quadrant = case_when(
        mean_abs_shap > q50_shap & paf > q50_paf ~ "high-high",
        mean_abs_shap > q50_shap & paf <= q50_paf ~ "high-low",
        mean_abs_shap <= q50_shap & paf <= q50_paf ~ "low-low",
        mean_abs_shap <= q50_shap & paf > q50_paf ~ "low-high"
      )
    )
  
  # 仅高-高象限做标注，并对两个特定变量单独微调
  to_label <- sub %>% filter(quadrant == "high-high")
  to_label_rest <- to_label %>% filter(!variable %in% c("Diet low in fruits", "High body mass index"))
  special_label_diet <- to_label %>% filter(variable == "Diet low in fruits")
  special_label_hbmi <- to_label %>% filter(variable == "High body mass index")
  
  x_max <- max(sub$paf, na.rm = TRUE); if (!is.finite(x_max)) x_max <- 0
  y_max <- max(sub$mean_abs_shap, na.rm = TRUE); if (!is.finite(y_max)) y_max <- 0
  x_pad <- 0.05 * x_max
  y_pad <- 0.05 * y_max
  
  p <- ggplot(sub, aes(x = paf, y = mean_abs_shap)) +
    geom_point(aes(color = quadrant), size = 2) +
    scale_color_manual(values = quadrant_colors, name = "Quadrant") +
    geom_hline(yintercept = q50_shap, color = "red", linetype = "dashed") +
    geom_vline(xintercept = q50_paf,  color = "red", linetype = "dashed") +
    # 单独标签处理（两个特例 + 其余）
    geom_text(
      data = special_label_diet,
      aes(label = variable),
      vjust = -1.2,
      size = 3.2,
      color = "black"
    ) +
    geom_text(
      data = special_label_hbmi,
      aes(label = variable),
      hjust = -0.1,
      vjust = -0.5,
      size = 3.2,
      color = "black"
    ) +
    ggrepel::geom_text_repel(
      data = to_label_rest,
      aes(label = variable),
      size = 3.2,
      box.padding = 0.9,
      point.padding = 0.8,
      max.overlaps = Inf,
      force_pull = 1,
      segment.color = "gray50",
      segment.size = 0.5,
      segment.curvature = 0.1
    ) +
    labs(
      title = title_map[[disease]],
      x = "PAF",
      y = "Mean(|SHAP|)"
    ) +
    xlim(0, x_max + x_pad) +
    ylim(0, y_max + y_pad) +
    theme_bw() +
    theme(
      legend.position = "bottom",
      legend.title = element_text(size = 10),
      legend.text  = element_text(size = 9),
      plot.title   = element_text(size = 14, face = "bold")
    )
  
  return(p)
}

# ==== 将 shap 与 paf 合并并出图的通用函数 ====
# shap_path:  SHAP csv 路径
# paf_path:   PAF  csv 路径
# out_path:   输出图片路径
make_quadrant_4panel <- function(shap_path, paf_path, out_path, width = 16, height = 12, dpi = 300) {
  # 读取
  shap_df <- read_csv(shap_path, show_col_types = FALSE)
  paf_df  <- read_csv(paf_path,  show_col_types = FALSE)
  
  # 对齐字段名
  paf_df <- paf_df %>% rename(variable = rei_name)
  
  # 仅保留必要列并合并
  merged_df <- shap_df %>%
    select(cause_name, variable, mean_abs_shap) %>%
    inner_join(
      paf_df %>% select(cause_name, variable, paf),
      by = c("cause_name", "variable")
    )
  
  # 需要生成的四个病种
  diseases <- c(
    "Ischemic heart disease",
    "Stroke",
    "Diabetes mellitus type 2",
    "Chronic kidney disease"
  )
  
  # 分病种绘图
  p_list <- lapply(diseases, function(d) plot_quadrants(merged_df, d))
  p1 <- p_list[[1]]
  p2 <- p_list[[2]]
  p3 <- p_list[[3]]
  p4 <- p_list[[4]]
  
  # 合并 2×2 并统一图例
  final_plot <- ((p1 | p2) / (p3 | p4)) +
    plot_layout(guides = "collect") &
    theme(legend.position = "bottom")
  
  # 保存为TIFF格式（300dpi，无损压缩）
  ggsave(
    filename = out_path,
    plot = final_plot,
    width = width,
    height = height,
    device = "tiff",
    dpi = 300,
    compression = "lzw"
  )
  message("Saved: ", out_path)
}

# ==== 三组数据分别生成图片（保存为TIFF） ====

# long
make_quadrant_4panel(
  shap_path = "shap_combined_top20_single_and_comorbidity_long.csv",
  paf_path  = "paf_long.csv",
  out_path  = "quadrant_4panel_plot_long.tiff"
)

# middle
make_quadrant_4panel(
  shap_path = "shap_combined_top20_single_and_comorbidity_middle.csv",
  paf_path  = "paf_middle.csv",
  out_path  = "quadrant_4panel_plot_middle.tiff"
)

# short
make_quadrant_4panel(
  shap_path = "shap_combined_top20_single_and_comorbidity_short.csv",
  paf_path  = "paf_short.csv",
  out_path  = "quadrant_4panel_plot_short.tiff"
)

################生成四象限对应风险因素的excel表格（PAF-SHAP）#######################
# ==== 加载必要包 ====
library(readr)
library(dplyr)
library(openxlsx)  # 写Excel

# ==== 读取数据 ====
shap_df <- read_csv("shap_combined_top20_single_and_comorbidity.csv")
paf_df <- read_csv("paf.csv")

# ==== 整合数据 ====
paf_df <- paf_df %>% rename(variable = rei_name)
merged_df <- shap_df %>%
  select(cause_name, variable, mean_abs_shap) %>%
  inner_join(paf_df %>% select(cause_name, variable, paf),
             by = c("cause_name", "variable"))

# ==== 疾病缩写映射 ====
title_map <- c(
  "Ischemic heart disease" = "IHD",
  "Stroke" = "Stroke",
  "Diabetes mellitus type 2" = "T2DM",
  "Chronic kidney disease" = "CKD"
)

# ==== 计算象限并合并风险因素 ====
get_quadrant_summary <- function(df, disease) {
  sub <- df %>% filter(cause_name == disease)
  q50_shap <- quantile(sub$mean_abs_shap, 0.5, na.rm = TRUE)
  q50_paf <- quantile(sub$paf, 0.5, na.rm = TRUE)
  
  sub <- sub %>%
    mutate(
      Disease = title_map[[disease]],
      Quadrant = case_when(
        mean_abs_shap > q50_shap & paf > q50_paf ~ "high-high",
        mean_abs_shap > q50_shap & paf <= q50_paf ~ "high-low",
        mean_abs_shap <= q50_shap & paf <= q50_paf ~ "low-low",
        mean_abs_shap <= q50_shap & paf > q50_paf ~ "low-high"
      )
    ) %>%
    group_by(Disease, Quadrant) %>%
    summarise(Risk_factors = paste(variable, collapse = ", "), .groups = "drop")
  
  return(sub)
}

# ==== 汇总所有疾病 ====
summary_table <- bind_rows(
  get_quadrant_summary(merged_df, "Ischemic heart disease"),
  get_quadrant_summary(merged_df, "Stroke"),
  get_quadrant_summary(merged_df, "Diabetes mellitus type 2"),
  get_quadrant_summary(merged_df, "Chronic kidney disease")
)

# ==== 导出为Excel ====
write.xlsx(summary_table, file = "risk_factors_by_quadrant_summary.xlsx", rowNames = FALSE)

# ==== 提取并导出每个疾病的 high-high 风险因素 ====
extract_high_high <- function(df, disease) {
  sub <- df %>% filter(cause_name == disease)
  q50_shap <- quantile(sub$mean_abs_shap, 0.5, na.rm = TRUE)
  q50_paf <- quantile(sub$paf, 0.5, na.rm = TRUE)
  
  high_high_df <- sub %>%
    filter(mean_abs_shap > q50_shap, paf > q50_paf) %>%
    arrange(desc(mean_abs_shap)) %>%
    select(cause_name, variable, mean_abs_shap, paf)
  
  return(high_high_df)
}

# 提取每个疾病的high-high数据
high_high_ihd <- extract_high_high(merged_df, "Ischemic heart disease")
high_high_stroke <- extract_high_high(merged_df, "Stroke")
high_high_t2dm <- extract_high_high(merged_df, "Diabetes mellitus type 2")
high_high_ckd <- extract_high_high(merged_df, "Chronic kidney disease")

# 合并为一个总表并保存
high_high_all <- bind_rows(high_high_ihd, high_high_stroke, high_high_t2dm, high_high_ckd)

# 导出为CSV文件
write_csv(high_high_all, "high_shap_high_paf_risk_factors_by_disease.csv")

################ 生成四象限对应风险因素的 Excel/CSV（按 long/middle/short 各一套） ################

# ==== 加载必要包 ====
# 如已安装可跳过安装行
# install.packages(c("readr","dplyr","openxlsx"))
library(readr)
library(dplyr)
library(openxlsx)

# ==== 文件路径（按 exposure 对应三组文件） ====
shap_files <- c(
  long   = "shap_combined_top20_single_and_comorbidity_long.csv",
  middle = "shap_combined_top20_single_and_comorbidity_middle.csv",
  short  = "shap_combined_top20_single_and_comorbidity_short.csv"
)

paf_files <- c(
  long   = "paf_long.csv",
  middle = "paf_middle.csv",
  short  = "paf_short.csv"
)

# ==== 疾病缩写映射 ====
title_map <- c(
  "Ischemic heart disease"   = "IHD",
  "Stroke"                   = "Stroke",
  "Diabetes mellitus type 2" = "T2DM",
  "Chronic kidney disease"   = "CKD"
)

# ==== 数据整合函数：读取 shap/paf 并合并 ====
make_merged_df <- function(shap_path, paf_path) {
  shap_df <- read_csv(shap_path, show_col_types = FALSE)
  paf_df  <- read_csv(paf_path,  show_col_types = FALSE) %>%
    rename(variable = rei_name)
  
  merged_df <- shap_df %>%
    select(cause_name, variable, mean_abs_shap) %>%
    inner_join(paf_df %>% select(cause_name, variable, paf),
               by = c("cause_name", "variable"))
  return(merged_df)
}

# ==== 计算四象限并合并风险因素（按病种聚合成“逗号分隔”的字符串） ====
get_quadrant_summary <- function(df, disease) {
  sub <- df %>% filter(cause_name == disease)
  if (nrow(sub) == 0) {
    return(tibble(
      Disease = title_map[[disease]],
      Quadrant = character(0),
      Risk_factors = character(0)
    ))
  }
  
  q50_shap <- quantile(sub$mean_abs_shap, 0.5, na.rm = TRUE)
  q50_paf  <- quantile(sub$paf,            0.5, na.rm = TRUE)
  
  sub %>%
    mutate(
      Disease = title_map[[disease]],
      Quadrant = dplyr::case_when(
        mean_abs_shap > q50_shap & paf > q50_paf  ~ "high-high",
        mean_abs_shap > q50_shap & paf <= q50_paf ~ "high-low",
        mean_abs_shap <= q50_shap & paf <= q50_paf ~ "low-low",
        mean_abs_shap <= q50_shap & paf > q50_paf ~ "low-high"
      )
    ) %>%
    group_by(Disease, Quadrant) %>%
    summarise(Risk_factors = paste(variable, collapse = ", "), .groups = "drop")
}

# ==== 提取每个疾病的 high-high 风险因素，供导出 CSV 明细表 ====
extract_high_high <- function(df, disease) {
  sub <- df %>% filter(cause_name == disease)
  if (nrow(sub) == 0) return(sub)
  
  q50_shap <- quantile(sub$mean_abs_shap, 0.5, na.rm = TRUE)
  q50_paf  <- quantile(sub$paf,            0.5, na.rm = TRUE)
  
  sub %>%
    filter(mean_abs_shap > q50_shap, paf > q50_paf) %>%
    arrange(desc(mean_abs_shap)) %>%
    select(cause_name, variable, mean_abs_shap, paf)
}

# ==== 主流程：按 exposure 循环，分别导出 Excel 与 CSV ====
process_exposure <- function(exposure_tag) {
  message("Processing: ", exposure_tag)
  
  merged_df <- make_merged_df(shap_files[[exposure_tag]], paf_files[[exposure_tag]])
  
  # 四个病种
  diseases <- c(
    "Ischemic heart disease",
    "Stroke",
    "Diabetes mellitus type 2",
    "Chronic kidney disease"
  )
  
  # 1) 汇总表（按 Quadrant 汇总为“逗号分隔”的风险因素列表）
  summary_table <- bind_rows(lapply(diseases, function(d) get_quadrant_summary(merged_df, d)))
  
  # 2) high-high 明细总表（逐病种拼接）
  high_high_all <- bind_rows(lapply(diseases, function(d) extract_high_high(merged_df, d)))
  
  # === 导出 ===
  # Excel（仅汇总表）
  excel_path <- sprintf("risk_factors_by_quadrant_summary_%s.xlsx", exposure_tag)
  write.xlsx(summary_table, file = excel_path, rowNames = FALSE)
  
  # CSV（仅 high-high 明细）
  csv_path <- sprintf("high_shap_high_paf_risk_factors_by_disease_%s.csv", exposure_tag)
  write_csv(high_high_all, csv_path)
  
  message("Saved: ", excel_path)
  message("Saved: ", csv_path)
}

# ==== 执行：long / middle / short 三份 ====
process_exposure("long")
process_exposure("middle")
process_exposure("short")

#####################整理RR分析数据集（long/middle/short）#########################
##############long#####################
# ===== 1) 加载包 =====
library(dplyr)
library(readr)
library(tidyr)
library(purrr)
library(stringr)

# ===== 2) 读取数据 =====
df <- read_csv("dat2_sevs_long.csv")
shap_top <- read_csv("shap_combined_top20_single_and_comorbidity_long.csv")

# ===== 3) 删除无用列 =====
cols_to_remove <- c(
  "measure_id","measure_name","sex_id","sex_name","age_id","age_name",
  "cause_id","metric_id","metric_name","year","upper","lower",
  "sdi_2017","sdi_2019","uhc_2010","uhc_17","uhc_2019",
  "per_cap_2017","per_cap_2019","elderly_rate_17","elderly_rate_19"
)
df_clean <- df %>% select(-any_of(cols_to_remove))

# ===== 4) 疾病顺序 & 标准化组合名 =====
disease_order <- c("Ischemic heart disease", "Stroke", "Diabetes mellitus type 2", "Chronic kidney disease")

standardize_cause_name <- function(name) {
  parts <- strsplit(as.character(name), "\\+")[[1]] |>
    trimws() |>
    intersect(disease_order) |>
    factor(levels = disease_order) |>
    sort() |>
    as.character()
  paste(parts, collapse = "+")
}

# ===== 5) 标准化 cause_name =====
df_clean <- df_clean %>% mutate(cause_name = sapply(cause_name, standardize_cause_name))
shap_top <- shap_top %>%
  mutate(
    cause_name = sapply(cause_name, standardize_cause_name),
    variable   = trimws(variable)
  )

# ===== 6) 列角色划分 =====
# 需要无条件保留的静态列（不会被掩蔽；导出时放在 DALYs_rate 后）
static_keep <- intersect(
  c("sdi_2015","uhc_15","per_cap_2015","elderly_rate_15","region","super_region"),
  names(df_clean)
)

# “super_region 之后的列”视为风险因素列（满足你的原始定义）
if (!("super_region" %in% names(df_clean))) {
  stop("列 super_region 不存在，请确认源数据。")
}
risk_vars <- names(df_clean)[(which(names(df_clean) == "super_region") + 1):ncol(df_clean)]

# ===== 7) 提取每个国家的静态列（每国一行）=====
safe_first <- function(x) {
  y <- na.omit(x)
  if (length(y) == 0) return(NA)
  y[1]
}
loc_static <- df_clean %>%
  group_by(location_name) %>%
  summarise(across(all_of(static_keep), safe_first), .groups = "drop")

# ===== 8) 单病汇总 =====
df_single <- df_clean %>%
  group_by(location_name, cause_name) %>%
  summarise(
    DALYs_rate = sum(DALYs_rate, na.rm = TRUE),
    across(all_of(risk_vars), ~ sum(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  left_join(loc_static, by = "location_name")

# ===== 9) 共病生成（2/3/4 组合，固定顺序 + 带回静态列）=====
create_comorbidity_df <- function(k) {
  combs <- combn(disease_order, k, simplify = FALSE)
  map_dfr(combs, function(combo) {
    combo_name <- paste(combo, collapse = "+")
    df_single %>%
      filter(cause_name %in% combo) %>%
      group_by(location_name) %>%
      summarise(
        cause_name = combo_name,
        DALYs_rate = sum(DALYs_rate, na.rm = TRUE),
        across(all_of(risk_vars), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      ) %>%
      left_join(loc_static, by = "location_name")
  })
}
df_2 <- create_comorbidity_df(2)
df_3 <- create_comorbidity_df(3)
df_4 <- create_comorbidity_df(4)

# ===== 10) 合并单病 + 共病 =====
df_all <- bind_rows(df_single, df_2, df_3, df_4)

# ===== 11) 仅保留各 cause_name 的 SHAP Top20 风险因素（其他风险因素置 NA）=====
# 只对 risk_vars 动手，不动 DALYs_rate / static_keep
df_masked <- df_all
df_masked[risk_vars] <- NA

top_vars_by_cause <- shap_top %>%
  group_by(cause_name) %>%
  slice_max(order_by = mean_abs_shap, n = 20, with_ties = FALSE) %>%
  summarise(top_vars = list(intersect(variable, risk_vars)), .groups = "drop")

for (i in seq_len(nrow(top_vars_by_cause))) {
  cname <- top_vars_by_cause$cause_name[i]
  topv  <- top_vars_by_cause$top_vars[[i]]
  idx   <- df_all$cause_name == cname
  if (length(topv) > 0) {
    df_masked[idx, topv] <- df_all[idx, topv]
  }
}

# ===== 12) 生成缩写版 cause_combo，并放在第一列 =====
abbr_map <- c(
  "Ischemic heart disease"  = "IHD",
  "Stroke"                  = "Stroke",
  "Diabetes mellitus type 2"= "T2DM",
  "Chronic kidney disease"  = "CKD"
)
abbrev_cause <- function(name) {
  if (is.na(name) || name == "") return(NA_character_)
  parts <- strsplit(name, "\\+")[[1]] |> trimws()
  abbr  <- unname(abbr_map[parts])
  abbr[is.na(abbr)] <- parts[is.na(abbr)]  # 兜底处理
  paste(abbr, collapse = "+")
}
df_masked <- df_masked %>%
  mutate(cause_combo = sapply(cause_name, abbrev_cause))

# ===== 13) 列顺序：cause_combo | location_name | DALYs_rate | 静态列 | 风险因素 =====
id_cols <- c("cause_combo", "location_name")
col_order <- c(id_cols, "DALYs_rate", static_keep, risk_vars)
col_order <- intersect(col_order, names(df_masked)) # 防御性：只选存在的列
df_final <- df_masked %>% select(all_of(col_order))

# ===== 14) 导出 =====
write_csv(df_final, "rr_dataset_long.csv")


########################middle##########################
# ===== 1) 加载包 =====
library(dplyr)
library(readr)
library(tidyr)
library(purrr)
library(stringr)

# ===== 2) 读取数据 =====
df <- read_csv("dat2_sevs_middle.csv")
shap_top <- read_csv("shap_combined_top20_single_and_comorbidity_middle.csv")

# ===== 3) 删除无用列 =====
cols_to_remove <- c(
  "measure_id","measure_name","sex_id","sex_name","age_id","age_name",
  "cause_id","metric_id","metric_name","year","upper","lower",
  "sdi_2015","sdi_2019","uhc_2010","uhc_15","uhc_2019",
  "per_cap_2015","per_cap_2019","elderly_rate_15","elderly_rate_19"
)
df_clean <- df %>% select(-any_of(cols_to_remove))

# ===== 4) 疾病顺序 & 标准化组合名 =====
disease_order <- c("Ischemic heart disease", "Stroke", "Diabetes mellitus type 2", "Chronic kidney disease")

standardize_cause_name <- function(name) {
  parts <- strsplit(as.character(name), "\\+")[[1]] |>
    trimws() |>
    intersect(disease_order) |>
    factor(levels = disease_order) |>
    sort() |>
    as.character()
  paste(parts, collapse = "+")
}

# ===== 5) 标准化 cause_name =====
df_clean <- df_clean %>% mutate(cause_name = sapply(cause_name, standardize_cause_name))
shap_top <- shap_top %>%
  mutate(
    cause_name = sapply(cause_name, standardize_cause_name),
    variable   = trimws(variable)
  )

# ===== 6) 列角色划分 =====
# 需要无条件保留的静态列（不会被掩蔽；导出时放在 DALYs_rate 后）
static_keep <- intersect(
  c("sdi_2017","uhc_17","per_cap_2017","elderly_rate_17","region","super_region"),
  names(df_clean)
)

# “super_region 之后的列”视为风险因素列
if (!("super_region" %in% names(df_clean))) {
  stop("列 super_region 不存在，请确认源数据。")
}
risk_vars <- names(df_clean)[(which(names(df_clean) == "super_region") + 1):ncol(df_clean)]

# 基本ID列
id_cols_internal <- intersect(c("location_name","cause_name"), names(df_clean))

# ===== 7) 提取每个国家的静态列（每国一行）=====
safe_first <- function(x) {
  y <- na.omit(x)
  if (length(y) == 0) return(NA)
  y[1]
}
loc_static <- df_clean %>%
  group_by(location_name) %>%
  summarise(across(all_of(static_keep), safe_first), .groups = "drop")

# ===== 8) 单病汇总 =====
df_single <- df_clean %>%
  group_by(location_name, cause_name) %>%
  summarise(
    DALYs_rate = sum(DALYs_rate, na.rm = TRUE),
    across(all_of(risk_vars), ~ sum(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  left_join(loc_static, by = "location_name")

# ===== 9) 共病生成（2/3/4 组合，固定顺序 + 带回静态列）=====
create_comorbidity_df <- function(k) {
  combs <- combn(disease_order, k, simplify = FALSE)
  map_dfr(combs, function(combo) {
    combo_name <- paste(combo, collapse = "+")
    df_single %>%
      filter(cause_name %in% combo) %>%
      group_by(location_name) %>%
      summarise(
        cause_name = combo_name,
        DALYs_rate = sum(DALYs_rate, na.rm = TRUE),
        across(all_of(risk_vars), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      ) %>%
      left_join(loc_static, by = "location_name")
  })
}
df_2 <- create_comorbidity_df(2)
df_3 <- create_comorbidity_df(3)
df_4 <- create_comorbidity_df(4)

# ===== 10) 合并单病 + 共病 =====
df_all <- bind_rows(df_single, df_2, df_3, df_4)

# ===== 11) 仅保留各 cause_name 的 SHAP Top20 风险因素（其他风险因素置 NA）=====
# 只对 risk_vars 动手，不动 ID/DALYs_rate/static_keep
df_masked <- df_all
df_masked[risk_vars] <- NA

top_vars_by_cause <- shap_top %>%
  group_by(cause_name) %>%
  slice_max(order_by = mean_abs_shap, n = 20, with_ties = FALSE) %>%
  summarise(top_vars = list(intersect(variable, risk_vars)), .groups = "drop")

for (i in seq_len(nrow(top_vars_by_cause))) {
  cname <- top_vars_by_cause$cause_name[i]
  topv  <- top_vars_by_cause$top_vars[[i]]
  idx   <- df_all$cause_name == cname
  if (length(topv) > 0) {
    df_masked[idx, topv] <- df_all[idx, topv]
  }
}

# ===== 12) 生成缩写版 cause_combo，并放在第一列 =====
abbr_map <- c(
  "Ischemic heart disease" = "IHD",
  "Stroke"                  = "Stroke",
  "Diabetes mellitus type 2"= "T2DM",
  "Chronic kidney disease"  = "CKD"
)
abbrev_cause <- function(name) {
  if (is.na(name) || name == "") return(NA_character_)
  parts <- strsplit(name, "\\+")[[1]] |> trimws()
  abbr  <- unname(abbr_map[parts])
  abbr[is.na(abbr)] <- parts[is.na(abbr)]  # 兜底：未知名保留原文
  paste(abbr, collapse = "+")
}
df_masked <- df_masked %>%
  mutate(cause_combo = sapply(cause_name, abbrev_cause))

# ===== 13) 列顺序：cause_combo | location_name | DALYs_rate | 静态列 | 风险因素 =====
id_cols <- c("cause_combo", "location_name")
col_order <- c(id_cols, "DALYs_rate", static_keep, risk_vars)
col_order <- intersect(col_order, names(df_masked))
df_final <- df_masked %>% select(all_of(col_order))

# ===== 14) 导出 =====
write_csv(df_final, "rr_dataset_middle.csv")


########################short##########################
# ===== 1) 加载包 =====
library(dplyr)
library(readr)
library(tidyr)
library(purrr)
library(stringr)

# ===== 2) 读取数据 =====
df <- read_csv("dat2_sevs_short.csv")
shap_top <- read_csv("shap_combined_top20_single_and_comorbidity_short.csv")

# ===== 3) 删除无用列 =====
cols_to_remove <- c(
  "measure_id","measure_name","sex_id","sex_name","age_id","age_name",
  "cause_id","metric_id","metric_name","year","upper","lower",
  "sdi_2015","sdi_2017","uhc_2010","uhc_15","uhc_17",
  "per_cap_2015","per_cap_2017","elderly_rate_15","elderly_rate_17"
)
df_clean <- df %>% select(-any_of(cols_to_remove))

# ===== 4) 疾病顺序 & 标准化组合名 =====
disease_order <- c("Ischemic heart disease", "Stroke", "Diabetes mellitus type 2", "Chronic kidney disease")

standardize_cause_name <- function(name) {
  parts <- strsplit(as.character(name), "\\+")[[1]] |>
    trimws() |>
    intersect(disease_order) |>
    factor(levels = disease_order) |>
    sort() |>
    as.character()
  paste(parts, collapse = "+")
}

# ===== 5) 标准化 cause_name =====
df_clean <- df_clean %>% mutate(cause_name = sapply(cause_name, standardize_cause_name))
shap_top <- shap_top %>%
  mutate(
    cause_name = sapply(cause_name, standardize_cause_name),
    variable   = trimws(variable)
  )

# ===== 6) 列角色划分 =====
# 需要无条件保留的静态列（不会被掩蔽；导出时放在 DALYs_rate 后）
static_keep <- intersect(
  c("sdi_2019","uhc_2019","per_cap_2019","elderly_rate_19","region","super_region"),
  names(df_clean)
)

# “super_region 之后的列”视为风险因素列
if (!("super_region" %in% names(df_clean))) {
  stop("列 super_region 不存在，请确认源数据。")
}
risk_vars <- names(df_clean)[(which(names(df_clean) == "super_region") + 1):ncol(df_clean)]

# 基本ID列
id_cols <- intersect(c("location_name","cause_name"), names(df_clean))

# ===== 7) 提取每个国家的静态列（每国一行）=====
safe_first <- function(x) {
  y <- na.omit(x)
  if (length(y) == 0) return(NA)
  y[1]
}
loc_static <- df_clean %>%
  group_by(location_name) %>%
  summarise(across(all_of(static_keep), safe_first), .groups = "drop")

# ===== 8) 单病汇总 =====
df_single <- df_clean %>%
  group_by(location_name, cause_name) %>%
  summarise(
    DALYs_rate = sum(DALYs_rate, na.rm = TRUE),
    across(all_of(risk_vars), ~ sum(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  left_join(loc_static, by = "location_name")

# ===== 9) 共病生成（2/3/4 组合，固定顺序 + 带回静态列）=====
create_comorbidity_df <- function(k) {
  combs <- combn(disease_order, k, simplify = FALSE)
  map_dfr(combs, function(combo) {
    combo_name <- paste(combo, collapse = "+")
    df_single %>%
      filter(cause_name %in% combo) %>%
      group_by(location_name) %>%
      summarise(
        cause_name = combo_name,
        DALYs_rate = sum(DALYs_rate, na.rm = TRUE),
        across(all_of(risk_vars), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      ) %>%
      left_join(loc_static, by = "location_name")
  })
}
df_2 <- create_comorbidity_df(2)
df_3 <- create_comorbidity_df(3)
df_4 <- create_comorbidity_df(4)

# ===== 10) 合并单病 + 共病 =====
df_all <- bind_rows(df_single, df_2, df_3, df_4)

# ===== 11) 仅保留各 cause_name 的 SHAP Top20 风险因素（其他风险因素置 NA）=====
# 只对 risk_vars 动手，不动 id_cols / DALYs_rate / static_keep
df_masked <- df_all
df_masked[risk_vars] <- NA

top_vars_by_cause <- shap_top %>%
  group_by(cause_name) %>%
  slice_max(order_by = mean_abs_shap, n = 20, with_ties = FALSE) %>%
  summarise(top_vars = list(intersect(variable, risk_vars)), .groups = "drop")

for (i in seq_len(nrow(top_vars_by_cause))) {
  cname <- top_vars_by_cause$cause_name[i]
  topv  <- top_vars_by_cause$top_vars[[i]]
  idx   <- df_all$cause_name == cname
  if (length(topv) > 0) {
    df_masked[idx, topv] <- df_all[idx, topv]
  }
}

# ===== 12) 生成缩写版的 cause_combo，并放在第一列 =====
abbr_map <- c(
  "Ischemic heart disease" = "IHD",
  "Stroke"                 = "Stroke",
  "Diabetes mellitus type 2" = "T2DM",
  "Chronic kidney disease" = "CKD"
)

to_combo_abbr <- function(x) {
  parts <- strsplit(as.character(x), "\\+")[[1]] |> trimws()
  abbrs <- unname(ifelse(parts %in% names(abbr_map), abbr_map[parts], parts))
  paste(abbrs, collapse = "+")
}

df_masked <- df_masked %>%
  mutate(cause_combo = sapply(cause_name, to_combo_abbr))

# ===== 13) 列顺序：cause_combo | location_name | DALYs_rate | 静态列 | 风险因素 =====
col_order <- c("cause_combo", "location_name", "DALYs_rate", static_keep, risk_vars)
col_order <- intersect(col_order, names(df_masked))
df_final <- df_masked %>%
  select(all_of(col_order))

# ===== 14) 导出 =====
write_csv(df_final, "rr_dataset_short.csv")


################计算RR值和95%CI，绘制森林图####################
########################long########################
# ===== 1. 加载 R 包 =====
packages <- c("tidyverse", "broom", "ggplot2", "scales", "patchwork")
install.packages(setdiff(packages, rownames(installed.packages())), dependencies = TRUE)
invisible(lapply(packages, library, character.only = TRUE))

# ===== 2. 读取数据 =====
df <- read_csv("rr_dataset_long.csv")

# ---- 2.1 基础清理：可选，将 region 设为因子；确保列名一致 ----
if (!("cause_combo" %in% names(df))) stop("缺少列 cause_combo")
if (!("location_name" %in% names(df))) stop("缺少列 location_name")
if (!("DALYs_rate" %in% names(df))) stop("缺少列 DALYs_rate")
if (!("super_region" %in% names(df))) stop("缺少列 super_region")

df <- df %>%
  mutate(
    region = as.factor(region)
  )

# ===== 3. 明确控制变量与风险因素 =====
controls <- intersect(c("sdi_2015", "uhc_15", "per_cap_2015", "elderly_rate_15", "region"),
                      names(df))

# 从 super_region 之后的列起，全部视为风险因素
sr_idx <- which(names(df) == "super_region")
risk_vars_all <- names(df)[(sr_idx + 1):ncol(df)]

# ===== 4. 初始化结果容器 =====
glm_results <- list()
cause_list <- unique(df$cause_combo)

# ===== 5. 按 cause_combo 分组拟合 =====
for (cause in cause_list) {
  df_sub <- df %>% filter(cause_combo == cause)
  
  # 5.1 在该疾病组合中，选择“至少有一个非缺失”的风险因素列
  if (length(risk_vars_all) == 0) next
  non_na_counts <- colSums(!is.na(df_sub[, risk_vars_all, drop = FALSE]))
  valid_risk_vars <- risk_vars_all[non_na_counts > 0]
  if (length(valid_risk_vars) == 0) next
  
  # 5.2 构建建模数据：DALYs_rate + 控制变量 + 风险因素
  model_df <- df_sub %>%
    select(all_of(c("DALYs_rate", controls, valid_risk_vars))) %>%
    # 仅对“风险因素”做标准化（保留控制变量原值）
    mutate(across(all_of(valid_risk_vars), ~ as.numeric(scale(.x))))
  
  # 5.3 去除缺失（GLM 需要完整数据）
  model_df <- model_df %>% drop_na()
  if (nrow(model_df) < 10) next  # 防御：样本过少则跳过
  
  # 5.4 构建公式：DALYs_rate ~ 控制变量 + 所有风险因素
  # 处理可能包含特殊字符的列名
  safe_vars <- function(v) paste0("`", v, "`")
  rhs_terms <- c(safe_vars(controls), safe_vars(valid_risk_vars))
  fml <- as.formula(paste("DALYs_rate ~", paste(rhs_terms, collapse = " + ")))
  
  # 5.5 拟合 Gamma(log) GLM（与原脚本一致）
  model <- tryCatch(
    glm(fml, family = Gamma(link = "log"), data = model_df),
    error = function(e) NULL
  )
  if (is.null(model)) next
  
  # 5.6 提取显著风险因素（排除截距与所有控制变量项；region 会展开为虚拟变量，统一排除）
  ctrl_prefix <- paste0("^", gsub("([\\^\\$\\*\\+\\?\\|\\{\\}\\(\\)\\.\\[\\]\\\\])", "\\\\\\1", controls), collapse = "|^")
  tidy_res <- tidy(model, conf.int = TRUE, conf.level = 0.95, exponentiate = TRUE) %>%
    filter(term != "(Intercept)") %>%
    filter(!str_detect(term, ctrl_prefix)) %>%
    filter(p.value < 0.05, estimate > 1) %>%
    transmute(
      cause_combo = cause,
      term,
      RR = estimate,
      conf_low = conf.low,
      conf_high = conf.high,
      p_value = p.value,
      RR_CI = sprintf("%.2f (%.2f–%.2f)", RR, conf_low, conf_high)
    ) %>%
    arrange(desc(RR))
  
  if (nrow(tidy_res) > 0) glm_results[[cause]] <- tidy_res
}

# ===== 6. 合并与导出 =====
glm_final_df <- bind_rows(glm_results)
write_csv(glm_final_df, "glm_final_long.csv")

# ===== 7. 可选：快速查看每个组合提取到的显著条目数 =====
summary_counts <- glm_final_df %>%
  count(cause_combo, name = "n_sig_RR_gt1") %>%
  arrange(desc(n_sig_RR_gt1))
print(summary_counts)

# ===== 1. 加载必要包 =====
library(tidyverse)
library(forestploter)
library(grid)

# ==== 自定义图形宽度和高度设置 ====
# 为每个图形页面设置不同的宽度（厘米）
custom_plot_widths  <- c(14, 16, 16, 13)  # 第1-4页宽度
# 为每个图形页面设置不同的高度（厘米）
custom_plot_heights <- c(10, 13, 8, 4)     # 第1-4页高度

# ==== 1. 读取数据 ====
data <- read.csv("glm_final_long.csv") %>%
  mutate(
    term = gsub("`", "", term),
    term = stringr::str_replace_all(term, "_", " "),
    term = stringr::str_trim(term),
    term = ifelse(grepl("^[A-Z0-9]+$", term), term, stringr::str_to_sentence(term)),
    cause_combo = as.character(cause_combo)
  )


# 若没有 RR_CI 列，自动生成
if (!"RR_CI" %in% names(data) && all(c("RR","conf_low","conf_high") %in% names(data))) {
  data <- data %>%
    mutate(RR_CI = sprintf("%.2f (%.2f–%.2f)", RR, conf_low, conf_high))
}

# ==== 2. 组合顺序：单病 -> 两病 -> 三病 -> 四病（固定顺序）====
abbr_order <- c("IHD", "Stroke", "T2DM", "CKD")
make_levels <- function(abbr_order) {
  singles <- abbr_order
  twos    <- apply(combn(abbr_order, 2), 2, function(x) paste(x, collapse = "+"))
  threes  <- apply(combn(abbr_order, 3), 2, function(x) paste(x, collapse = "+"))
  four    <- paste(abbr_order, collapse = "+")
  c(singles, twos, threes, four)
}
desired_levels <- make_levels(abbr_order)

# 仅保留数据中实际出现的组合，并按既定顺序排序
all_diseases <- desired_levels[desired_levels %in% unique(data$cause_combo)]

# ==== 2.1 分页配置（自适应实际组合个数）====
# 目标分页：4, 6, 4, 其余（通常=1）
split_counts <- c(4, 6, 4)
idx <- 1
pages <- list()
for (cnt in split_counts) {
  if (idx > length(all_diseases)) break
  end <- min(idx + cnt - 1, length(all_diseases))
  pages[[length(pages) + 1]] <- all_diseases[idx:end]
  idx <- end + 1
}
# 剩余放在最后一页
if (idx <= length(all_diseases)) {
  pages[[length(pages) + 1]] <- all_diseases[idx:length(all_diseases)]
}

# ==== 3. 设置主题 ====
tm <- forest_theme(
  base_size = 10,
  refline_gp = gpar(col = "black", lty = 2),
  ci_pch = 18,
  ci_col = "#D62728",
  ci_lwd = 2,
  arrow_type = "closed",
  summary_label_fontface = "bold", # 加粗标题行
  label_fontface = "plain"
)

# ==== 4. 分页循环绘图 ====
for (i in seq_along(pages)) {
  diseases_on_page <- pages[[i]]
  
  # 拼接当前页数据（带“标题行”）
  plot_data <- purrr::map_dfr(diseases_on_page, function(d) {
    subset <- data %>%
      filter(cause_combo == d) %>%
      arrange(desc(RR)) %>%
      mutate(
        group = d,
        term  = paste0("  ", term)  # 风险因素缩进两个空格
      )
    
    # 疾病标题行
    title_row <- tibble(
      term = d,
      `RR_CI`   = "",
      RR        = NA_real_,
      conf_low  = NA_real_,
      conf_high = NA_real_,
      group     = d
    )
    bind_rows(title_row, subset %>% rename(`RR_CI` = RR_CI))
  })
  
  # 添加占位列（30个空格）
  plot_data$` ` <- paste(rep(" ", 30), collapse = "")
  
  # 选择绘图列（注意：forest() 的 labeltext 放在前 3 列）
  # 这里把 RR_CI 列标题改成人类可读的
  plot_show <- plot_data %>%
    select(
      `Risk factors` = term,
      `RR (95%CI)`   = `RR_CI`,
      ` `,
      RR, conf_low, conf_high
    )
  
  # ==== 打印当前页面的绘图数据到控制台（便于核查） ====
  cat("\n========== 第", i, "页森林图数据 ==========\n")
  cat("疾病列表:", paste(diseases_on_page, collapse = ", "), "\n")
  cat("数据行数:", nrow(plot_show), "\n\n")
  print(plot_show)
  cat("\n")
  
  # 图像高度自适应
  n_rows <- nrow(plot_show)
  height_per_row <- 0.45
  plot_height <- min(n_rows * height_per_row, 45)
  
  # 标题行（is_summary）
  is_title <- plot_show$`Risk factors` %in% diseases_on_page
  
  # 绘制森林图
  # 绘制森林图（修正版）
  p <- forest(
    data  = as.data.frame(plot_show[, 1:3]),   # ⬅️ 这里用 data=
    est   = plot_show$RR,
    lower = plot_show$conf_low,
    upper = plot_show$conf_high,
    sizes = 0.6,
    ci_column = 3,            # CI 画在第3列后
    ref_line = 1,
    xlog = TRUE,
    xlim = c(1.0, 1.6),
    ticks_at = seq(1.0, 1.6, by = 0.2),
    theme = tm,
    colwidths = unit(c(30, 25, 140), "mm"),
    is_summary = is_title
  )
  
  
  # 获取当前页面的自定义宽度和高度（若超出已定义页数，用最后一个）
  idx_w <- min(i, length(custom_plot_widths))
  idx_h <- min(i, length(custom_plot_heights))
  current_width  <- custom_plot_widths[idx_w]
  current_height <- custom_plot_heights[idx_h]
  
  # 保存图像
  ggsave(
    filename = paste0("forest_page_", i, "_long.tiff"),
    plot = p,
    width = current_width,
    height = current_height,
    dpi = 300,
    units = "cm",
    device = "tiff",
    compression = "lzw"
  )
  
  cat("✅ 已保存图像:", paste0("forest_page_", i, "_long.tiff"),
      "（宽度:", current_width, "cm，高度:", current_height, "cm, 300 dpi）\n")
}

########################middle########################
# ===== 1. 加载 R 包 =====
packages <- c("tidyverse", "broom", "ggplot2", "scales", "patchwork")
install.packages(setdiff(packages, rownames(installed.packages())), dependencies = TRUE)
invisible(lapply(packages, library, character.only = TRUE))

# ===== 2. 读取数据 =====
df <- read_csv("rr_dataset_middle.csv")

# ---- 2.1 基础清理：可选，将 region 设为因子；确保列名一致 ----
if (!("cause_combo" %in% names(df))) stop("缺少列 cause_combo")
if (!("location_name" %in% names(df))) stop("缺少列 location_name")
if (!("DALYs_rate" %in% names(df))) stop("缺少列 DALYs_rate")
if (!("super_region" %in% names(df))) stop("缺少列 super_region")

df <- df %>%
  mutate(
    region = as.factor(region)
  )

# ===== 3. 明确控制变量与风险因素 =====
controls <- intersect(c("sdi_2017", "uhc_17", "per_cap_2017", "elderly_rate_17", "region"),
                      names(df))

# 从 super_region 之后的列起，全部视为风险因素
sr_idx <- which(names(df) == "super_region")
risk_vars_all <- names(df)[(sr_idx + 1):ncol(df)]

# ===== 4. 初始化结果容器 =====
glm_results <- list()
cause_list <- unique(df$cause_combo)

# ===== 5. 按 cause_combo 分组拟合 =====
for (cause in cause_list) {
  df_sub <- df %>% filter(cause_combo == cause)
  
  # 5.1 在该疾病组合中，选择“至少有一个非缺失”的风险因素列
  if (length(risk_vars_all) == 0) next
  non_na_counts <- colSums(!is.na(df_sub[, risk_vars_all, drop = FALSE]))
  valid_risk_vars <- risk_vars_all[non_na_counts > 0]
  if (length(valid_risk_vars) == 0) next
  
  # 5.2 构建建模数据：DALYs_rate + 控制变量 + 风险因素
  model_df <- df_sub %>%
    select(all_of(c("DALYs_rate", controls, valid_risk_vars))) %>%
    # 仅对“风险因素”做标准化（保留控制变量原值）
    mutate(across(all_of(valid_risk_vars), ~ as.numeric(scale(.x))))
  
  # 5.3 去除缺失（GLM 需要完整数据）
  model_df <- model_df %>% drop_na()
  if (nrow(model_df) < 10) next  # 防御：样本过少则跳过
  
  # 5.4 构建公式：DALYs_rate ~ 控制变量 + 所有风险因素
  # 处理可能包含特殊字符的列名
  safe_vars <- function(v) paste0("`", v, "`")
  rhs_terms <- c(safe_vars(controls), safe_vars(valid_risk_vars))
  fml <- as.formula(paste("DALYs_rate ~", paste(rhs_terms, collapse = " + ")))
  
  # 5.5 拟合 Gamma(log) GLM（与原脚本一致）
  model <- tryCatch(
    glm(fml, family = Gamma(link = "log"), data = model_df),
    error = function(e) NULL
  )
  if (is.null(model)) next
  
  # 5.6 提取显著风险因素（排除截距与所有控制变量项；region 会展开为虚拟变量，统一排除）
  ctrl_prefix <- paste0("^", gsub("([\\^\\$\\*\\+\\?\\|\\{\\}\\(\\)\\.\\[\\]\\\\])", "\\\\\\1", controls), collapse = "|^")
  tidy_res <- tidy(model, conf.int = TRUE, conf.level = 0.95, exponentiate = TRUE) %>%
    filter(term != "(Intercept)") %>%
    filter(!str_detect(term, ctrl_prefix)) %>%
    filter(p.value < 0.05, estimate > 1) %>%
    transmute(
      cause_combo = cause,
      term,
      RR = estimate,
      conf_low = conf.low,
      conf_high = conf.high,
      p_value = p.value,
      RR_CI = sprintf("%.2f (%.2f–%.2f)", RR, conf_low, conf_high)
    ) %>%
    arrange(desc(RR))
  
  if (nrow(tidy_res) > 0) glm_results[[cause]] <- tidy_res
}

# ===== 6. 合并与导出 =====
glm_final_df <- bind_rows(glm_results)
write_csv(glm_final_df, "glm_final_middle.csv")

# ===== 7. 可选：快速查看每个组合提取到的显著条目数 =====
summary_counts <- glm_final_df %>%
  count(cause_combo, name = "n_sig_RR_gt1") %>%
  arrange(desc(n_sig_RR_gt1))
print(summary_counts)

# ===== 1. 加载必要包 =====
library(tidyverse)
library(forestploter)
library(grid)

# ==== 自定义图形宽度和高度设置 ====
# 为每个图形页面设置不同的宽度（厘米）
custom_plot_widths  <- c(13, 16, 16, 13)  # 第1-4页宽度
# 为每个图形页面设置不同的高度（厘米）
custom_plot_heights <- c(9, 13, 8, 5)     # 第1-4页高度

# ==== 1. 读取数据 ====
data <- read.csv("glm_final_middle.csv") %>%
  mutate(
    term = gsub("`", "", term),
    term = stringr::str_replace_all(term, "_", " "),
    term = stringr::str_trim(term),
    term = ifelse(grepl("^[A-Z0-9]+$", term), term, stringr::str_to_sentence(term)),
    cause_combo = as.character(cause_combo)
  )


# 若没有 RR_CI 列，自动生成
if (!"RR_CI" %in% names(data) && all(c("RR","conf_low","conf_high") %in% names(data))) {
  data <- data %>%
    mutate(RR_CI = sprintf("%.2f (%.2f–%.2f)", RR, conf_low, conf_high))
}

# ==== 2. 组合顺序：单病 -> 两病 -> 三病 -> 四病（固定顺序）====
abbr_order <- c("IHD", "Stroke", "T2DM", "CKD")
make_levels <- function(abbr_order) {
  singles <- abbr_order
  twos    <- apply(combn(abbr_order, 2), 2, function(x) paste(x, collapse = "+"))
  threes  <- apply(combn(abbr_order, 3), 2, function(x) paste(x, collapse = "+"))
  four    <- paste(abbr_order, collapse = "+")
  c(singles, twos, threes, four)
}
desired_levels <- make_levels(abbr_order)

# 仅保留数据中实际出现的组合，并按既定顺序排序
all_diseases <- desired_levels[desired_levels %in% unique(data$cause_combo)]

# ==== 2.1 分页配置（自适应实际组合个数）====
# 目标分页：4, 6, 4, 其余（通常=1）
split_counts <- c(4, 6, 4)
idx <- 1
pages <- list()
for (cnt in split_counts) {
  if (idx > length(all_diseases)) break
  end <- min(idx + cnt - 1, length(all_diseases))
  pages[[length(pages) + 1]] <- all_diseases[idx:end]
  idx <- end + 1
}
# 剩余放在最后一页
if (idx <= length(all_diseases)) {
  pages[[length(pages) + 1]] <- all_diseases[idx:length(all_diseases)]
}

# ==== 3. 设置主题 ====
tm <- forest_theme(
  base_size = 10,
  refline_gp = gpar(col = "black", lty = 2),
  ci_pch = 18,
  ci_col = "#D62728",
  ci_lwd = 2,
  arrow_type = "closed",
  summary_label_fontface = "bold", # 加粗标题行
  label_fontface = "plain"
)

# ==== 4. 分页循环绘图 ====
for (i in seq_along(pages)) {
  diseases_on_page <- pages[[i]]
  
  # 拼接当前页数据（带“标题行”）
  plot_data <- purrr::map_dfr(diseases_on_page, function(d) {
    subset <- data %>%
      filter(cause_combo == d) %>%
      arrange(desc(RR)) %>%
      mutate(
        group = d,
        term  = paste0("  ", term)  # 风险因素缩进两个空格
      )
    
    # 疾病标题行
    title_row <- tibble(
      term = d,
      `RR_CI`   = "",
      RR        = NA_real_,
      conf_low  = NA_real_,
      conf_high = NA_real_,
      group     = d
    )
    bind_rows(title_row, subset %>% rename(`RR_CI` = RR_CI))
  })
  
  # 添加占位列（30个空格）
  plot_data$` ` <- paste(rep(" ", 30), collapse = "")
  
  # 选择绘图列（注意：forest() 的 labeltext 放在前 3 列）
  # 这里把 RR_CI 列标题改成人类可读的
  plot_show <- plot_data %>%
    select(
      `Risk factors` = term,
      `RR (95%CI)`   = `RR_CI`,
      ` `,
      RR, conf_low, conf_high
    )
  
  # ==== 打印当前页面的绘图数据到控制台（便于核查） ====
  cat("\n========== 第", i, "页森林图数据 ==========\n")
  cat("疾病列表:", paste(diseases_on_page, collapse = ", "), "\n")
  cat("数据行数:", nrow(plot_show), "\n\n")
  print(plot_show)
  cat("\n")
  
  # 图像高度自适应
  n_rows <- nrow(plot_show)
  height_per_row <- 0.45
  plot_height <- min(n_rows * height_per_row, 45)
  
  # 标题行（is_summary）
  is_title <- plot_show$`Risk factors` %in% diseases_on_page
  
  # 绘制森林图
  # 绘制森林图（修正版）
  p <- forest(
    data  = as.data.frame(plot_show[, 1:3]),   # ⬅️ 这里用 data=
    est   = plot_show$RR,
    lower = plot_show$conf_low,
    upper = plot_show$conf_high,
    sizes = 0.6,
    ci_column = 3,            # CI 画在第3列后
    ref_line = 1,
    xlog = TRUE,
    xlim = c(1.0, 1.6),
    ticks_at = seq(1.0, 1.6, by = 0.2),
    theme = tm,
    colwidths = unit(c(30, 25, 140), "mm"),
    is_summary = is_title
  )
  
  
  # 获取当前页面的自定义宽度和高度（若超出已定义页数，用最后一个）
  idx_w <- min(i, length(custom_plot_widths))
  idx_h <- min(i, length(custom_plot_heights))
  current_width  <- custom_plot_widths[idx_w]
  current_height <- custom_plot_heights[idx_h]
  
  # 保存图像
  ggsave(
    filename = paste0("forest_page_", i, "_middle.tiff"),
    plot = p,
    width = current_width,
    height = current_height,
    dpi = 300,
    units = "cm",
    device = "tiff",
    compression = "lzw"
  )
  
  cat("✅ 已保存图像:", paste0("forest_page_", i, "_middle.tiff"),
      "（宽度:", current_width, "cm，高度:", current_height, "cm, 300 dpi）\n")
}

########################short########################
# ===== 1. 加载 R 包 =====
packages <- c("tidyverse", "broom", "ggplot2", "scales", "patchwork")
install.packages(setdiff(packages, rownames(installed.packages())), dependencies = TRUE)
invisible(lapply(packages, library, character.only = TRUE))

# ===== 2. 读取数据 =====
df <- read_csv("rr_dataset_short.csv")

# ---- 2.1 基础清理：可选，将 region 设为因子；确保列名一致 ----
if (!("cause_combo" %in% names(df))) stop("缺少列 cause_combo")
if (!("location_name" %in% names(df))) stop("缺少列 location_name")
if (!("DALYs_rate" %in% names(df))) stop("缺少列 DALYs_rate")
if (!("super_region" %in% names(df))) stop("缺少列 super_region")

df <- df %>%
  mutate(
    region = as.factor(region)
  )

# ===== 3. 明确控制变量与风险因素 =====
controls <- intersect(c("sdi_2019", "uhc_2019", "per_cap_2019", "elderly_rate_19", "region"),
                      names(df))

# 从 super_region 之后的列起，全部视为风险因素
sr_idx <- which(names(df) == "super_region")
risk_vars_all <- names(df)[(sr_idx + 1):ncol(df)]

# ===== 4. 初始化结果容器 =====
glm_results <- list()
cause_list <- unique(df$cause_combo)

# ===== 5. 按 cause_combo 分组拟合 =====
for (cause in cause_list) {
  df_sub <- df %>% filter(cause_combo == cause)
  
  # 5.1 在该疾病组合中，选择“至少有一个非缺失”的风险因素列
  if (length(risk_vars_all) == 0) next
  non_na_counts <- colSums(!is.na(df_sub[, risk_vars_all, drop = FALSE]))
  valid_risk_vars <- risk_vars_all[non_na_counts > 0]
  if (length(valid_risk_vars) == 0) next
  
  # 5.2 构建建模数据：DALYs_rate + 控制变量 + 风险因素
  model_df <- df_sub %>%
    select(all_of(c("DALYs_rate", controls, valid_risk_vars))) %>%
    # 仅对“风险因素”做标准化（保留控制变量原值）
    mutate(across(all_of(valid_risk_vars), ~ as.numeric(scale(.x))))
  
  # 5.3 去除缺失（GLM 需要完整数据）
  model_df <- model_df %>% drop_na()
  if (nrow(model_df) < 10) next  # 防御：样本过少则跳过
  
  # 5.4 构建公式：DALYs_rate ~ 控制变量 + 所有风险因素
  # 处理可能包含特殊字符的列名
  safe_vars <- function(v) paste0("`", v, "`")
  rhs_terms <- c(safe_vars(controls), safe_vars(valid_risk_vars))
  fml <- as.formula(paste("DALYs_rate ~", paste(rhs_terms, collapse = " + ")))
  
  # 5.5 拟合 Gamma(log) GLM（与原脚本一致）
  model <- tryCatch(
    glm(fml, family = Gamma(link = "log"), data = model_df),
    error = function(e) NULL
  )
  if (is.null(model)) next
  
  # 5.6 提取显著风险因素（排除截距与所有控制变量项；region 会展开为虚拟变量，统一排除）
  ctrl_prefix <- paste0("^", gsub("([\\^\\$\\*\\+\\?\\|\\{\\}\\(\\)\\.\\[\\]\\\\])", "\\\\\\1", controls), collapse = "|^")
  tidy_res <- tidy(model, conf.int = TRUE, conf.level = 0.95, exponentiate = TRUE) %>%
    filter(term != "(Intercept)") %>%
    filter(!str_detect(term, ctrl_prefix)) %>%
    filter(p.value < 0.05, estimate > 1) %>%
    transmute(
      cause_combo = cause,
      term,
      RR = estimate,
      conf_low = conf.low,
      conf_high = conf.high,
      p_value = p.value,
      RR_CI = sprintf("%.2f (%.2f–%.2f)", RR, conf_low, conf_high)
    ) %>%
    arrange(desc(RR))
  
  if (nrow(tidy_res) > 0) glm_results[[cause]] <- tidy_res
}

# ===== 6. 合并与导出 =====
glm_final_df <- bind_rows(glm_results)
write_csv(glm_final_df, "glm_final_short.csv")

# ===== 7. 可选：快速查看每个组合提取到的显著条目数 =====
summary_counts <- glm_final_df %>%
  count(cause_combo, name = "n_sig_RR_gt1") %>%
  arrange(desc(n_sig_RR_gt1))
print(summary_counts)

# ===== 1. 加载必要包 =====
library(tidyverse)
library(forestploter)
library(grid)

# ==== 自定义图形宽度和高度设置 ====
# 为每个图形页面设置不同的宽度（厘米）
custom_plot_widths  <- c(14, 16, 16, 13)  # 第1-4页宽度
# 为每个图形页面设置不同的高度（厘米）
custom_plot_heights <- c(9, 11, 9, 5)     # 第1-4页高度

# ==== 1. 读取数据 ====
data <- read.csv("glm_final_short.csv") %>%
  mutate(
    term = gsub("`", "", term),
    term = stringr::str_replace_all(term, "_", " "),
    term = stringr::str_trim(term),
    term = ifelse(grepl("^[A-Z0-9]+$", term), term, stringr::str_to_sentence(term)),
    cause_combo = as.character(cause_combo)
  )


# 若没有 RR_CI 列，自动生成
if (!"RR_CI" %in% names(data) && all(c("RR","conf_low","conf_high") %in% names(data))) {
  data <- data %>%
    mutate(RR_CI = sprintf("%.2f (%.2f–%.2f)", RR, conf_low, conf_high))
}

# ==== 2. 组合顺序：单病 -> 两病 -> 三病 -> 四病（固定顺序）====
abbr_order <- c("IHD", "Stroke", "T2DM", "CKD")
make_levels <- function(abbr_order) {
  singles <- abbr_order
  twos    <- apply(combn(abbr_order, 2), 2, function(x) paste(x, collapse = "+"))
  threes  <- apply(combn(abbr_order, 3), 2, function(x) paste(x, collapse = "+"))
  four    <- paste(abbr_order, collapse = "+")
  c(singles, twos, threes, four)
}
desired_levels <- make_levels(abbr_order)

# 仅保留数据中实际出现的组合，并按既定顺序排序
all_diseases <- desired_levels[desired_levels %in% unique(data$cause_combo)]

# ==== 2.1 分页配置（自适应实际组合个数）====
# 目标分页：4, 6, 4, 其余（通常=1）
split_counts <- c(4, 6, 4)
idx <- 1
pages <- list()
for (cnt in split_counts) {
  if (idx > length(all_diseases)) break
  end <- min(idx + cnt - 1, length(all_diseases))
  pages[[length(pages) + 1]] <- all_diseases[idx:end]
  idx <- end + 1
}
# 剩余放在最后一页
if (idx <= length(all_diseases)) {
  pages[[length(pages) + 1]] <- all_diseases[idx:length(all_diseases)]
}

# ==== 3. 设置主题 ====
tm <- forest_theme(
  base_size = 10,
  refline_gp = gpar(col = "black", lty = 2),
  ci_pch = 18,
  ci_col = "#D62728",
  ci_lwd = 2,
  arrow_type = "closed",
  summary_label_fontface = "bold", # 加粗标题行
  label_fontface = "plain"
)

# ==== 4. 分页循环绘图 ====
for (i in seq_along(pages)) {
  diseases_on_page <- pages[[i]]
  
  # 拼接当前页数据（带“标题行”）
  plot_data <- purrr::map_dfr(diseases_on_page, function(d) {
    subset <- data %>%
      filter(cause_combo == d) %>%
      arrange(desc(RR)) %>%
      mutate(
        group = d,
        term  = paste0("  ", term)  # 风险因素缩进两个空格
      )
    
    # 疾病标题行
    title_row <- tibble(
      term = d,
      `RR_CI`   = "",
      RR        = NA_real_,
      conf_low  = NA_real_,
      conf_high = NA_real_,
      group     = d
    )
    bind_rows(title_row, subset %>% rename(`RR_CI` = RR_CI))
  })
  
  # 添加占位列（30个空格）
  plot_data$` ` <- paste(rep(" ", 30), collapse = "")
  
  # 选择绘图列（注意：forest() 的 labeltext 放在前 3 列）
  # 这里把 RR_CI 列标题改成人类可读的
  plot_show <- plot_data %>%
    select(
      `Risk factors` = term,
      `RR (95%CI)`   = `RR_CI`,
      ` `,
      RR, conf_low, conf_high
    )
  
  # ==== 打印当前页面的绘图数据到控制台（便于核查） ====
  cat("\n========== 第", i, "页森林图数据 ==========\n")
  cat("疾病列表:", paste(diseases_on_page, collapse = ", "), "\n")
  cat("数据行数:", nrow(plot_show), "\n\n")
  print(plot_show)
  cat("\n")
  
  # 图像高度自适应
  n_rows <- nrow(plot_show)
  height_per_row <- 0.45
  plot_height <- min(n_rows * height_per_row, 45)
  
  # 标题行（is_summary）
  is_title <- plot_show$`Risk factors` %in% diseases_on_page
  
  # 绘制森林图
  # 绘制森林图（修正版）
  p <- forest(
    data  = as.data.frame(plot_show[, 1:3]),   # ⬅️ 这里用 data=
    est   = plot_show$RR,
    lower = plot_show$conf_low,
    upper = plot_show$conf_high,
    sizes = 0.6,
    ci_column = 3,            # CI 画在第3列后
    ref_line = 1,
    xlog = TRUE,
    xlim = c(1.0, 1.6),
    ticks_at = seq(1.0, 1.6, by = 0.2),
    theme = tm,
    colwidths = unit(c(30, 25, 140), "mm"),
    is_summary = is_title
  )
  
  
  # 获取当前页面的自定义宽度和高度（若超出已定义页数，用最后一个）
  idx_w <- min(i, length(custom_plot_widths))
  idx_h <- min(i, length(custom_plot_heights))
  current_width  <- custom_plot_widths[idx_w]
  current_height <- custom_plot_heights[idx_h]
  
  # 保存图像
  ggsave(
    filename = paste0("forest_page_", i, "_short.tiff"),
    plot = p,
    width = current_width,
    height = current_height,
    dpi = 300,
    units = "cm",
    device = "tiff",
    compression = "lzw"
  )
  
  cat("✅ 已保存图像:", paste0("forest_page_", i, "_short.tiff"),
      "（宽度:", current_width, "cm，高度:", current_height, "cm, 300 dpi）\n")
}

##################### Exposure Score 全球分布地图（单病 + 共病；一次性生成 long/middle/short） #####################
# ====== 1. 安装并加载必要包 ======
req_pkgs <- c("readr","dplyr","stringr","ggplot2","tidyr","maps","patchwork","cowplot")
new_pkgs <- setdiff(req_pkgs, rownames(installed.packages()))
if (length(new_pkgs)) install.packages(new_pkgs, dependencies = TRUE)
invisible(lapply(req_pkgs, library, character.only = TRUE))

# ====== 2. 通用工具与样式 ======
# 疾病缩写
label_abbr <- function(name) {
  stringr::str_replace_all(name, c(
    "Ischemic heart disease" = "IHD",
    "Stroke" = "Stroke",
    "Diabetes mellitus type 2" = "T2DM",
    "Chronic kidney disease" = "CKD"
  ))
}

# 疾病优先级（用于组合名标准化与排序）
disease_priority <- c("Ischemic heart disease", "Stroke", "Diabetes mellitus type 2", "Chronic kidney disease")

# 组合名标准化（与 desired_order 的“空格 + 号空格”一致）
standardize_combo_name <- function(combo_name) {
  if (is.na(combo_name) || !nzchar(trimws(combo_name))) return(NA_character_)
  parts <- stringr::str_split(combo_name, "\\+", simplify = TRUE)
  parts <- trimws(parts)
  ord <- match(parts, disease_priority)
  if (any(is.na(ord))) return(paste(parts, collapse = " + "))
  paste(parts[order(ord)], collapse = " + ")
}

# 角标标题（自动转缩写）
add_corner_title <- function(p, label_full) {
  lab_no   <- stringr::str_trim(stringr::str_sub(label_full, 1, 2))              # "A."
  lab_text <- stringr::str_trim(stringr::str_split_fixed(label_full, "\\. ", 2)[,2])
  parts    <- stringr::str_split(lab_text, "\\s\\+\\s", simplify = TRUE)
  parts    <- if (length(parts)) label_abbr(parts) else lab_text
  lab_abbr <- if (length(parts)) paste(parts, collapse = " + ") else label_abbr(lab_text)
  cowplot::ggdraw() +
    cowplot::draw_plot(p) +
    cowplot::draw_text(paste(lab_no, lab_abbr), x = 0.02, y = 0.98, hjust = 0, vjust = 1,
                       size = 14, fontface = "bold")
}

# 10色分位配色（低→高）
decile_colors <- c("#4575b4", "#74add1", "#abd9e9", "#e0f3f8", "#ffffbf",
                   "#fee090", "#fdae61", "#f46d43", "#d73027", "#a50026")

# 地图底图与两个绘图模板
world <- ggplot2::map_data("world")

make_base_maps <- function(df) {
  ggplot(df) +
    geom_polygon(aes(x = long, y = lat, group = group, fill = val2),
                 colour = "black", size = 0.5) +
    theme_void() +
    scale_fill_manual(
      name = "CRI (decile)",
      values = decile_colors,
      guide = guide_legend(ncol = 2)
    ) +
    theme(
      legend.position = c(0.1, 0.2),
      legend.title = element_text(size = 13, face = "bold", color = "black"),
      legend.text  = element_text(size = 12, color = "black"),
      plot.title   = element_blank(),
      panel.grid   = element_blank(),
      axis.title   = element_blank(),
      axis.text    = element_blank(),
      axis.ticks   = element_blank()
    )
}

make_inset_map <- function(df) {
  ggplot(df) +
    geom_polygon(aes(x = long, y = lat, group = group, fill = val2),
                 colour = "black", size = 0.5) +
    theme_bw() +
    scale_fill_manual(values = decile_colors) +
    theme(
      legend.position = 'none',
      legend.title = element_blank(),
      plot.title  = element_text(color = "black", size = 10),
      panel.grid  = element_blank(),
      panel.border = element_rect(color = 'black', fill = NA, size = 0.5),
      axis.title  = element_blank(),
      axis.text   = element_blank(),
      axis.ticks  = element_blank()
    )
}

# 常见地名映射
name_fix <- function(df) {
  df$location_name[df$location_name == 'United States of America'] <- 'USA'
  df$location_name[df$location_name == 'Russian Federation'] <- 'Russia'
  df$location_name[df$location_name == 'United Kingdom'] <- 'UK'
  df$location_name[df$location_name == 'Congo'] <- 'Republic of Congo'
  df$location_name[df$location_name == "Iran (Islamic Republic of)"] <- 'Iran'
  df$location_name[df$location_name == "Democratic People's Republic of Korea"] <- 'North Korea'
  df$location_name[df$location_name == "Taiwan (Province of China)"] <- 'Taiwan'
  df$location_name[df$location_name == "Republic of Korea"] <- 'South Korea'
  df$location_name[df$location_name == "United Republic of Tanzania"] <- 'Tanzania'
  df$location_name[df$location_name == "Bolivia (Plurinational State of)"] <- 'Bolivia'
  df$location_name[df$location_name == "Venezuela (Bolivarian Republic of)"] <- 'Venezuela'
  df$location_name[df$location_name == "Czechia"] <- 'Czech Republic'
  df$location_name[df$location_name == "Republic of Moldova"] <- 'Moldova'
  df$location_name[df$location_name == "Viet Nam"] <- 'Vietnam'
  df$location_name[df$location_name == "Lao People's Democratic Republic"] <- 'Laos'
  df$location_name[df$location_name == "Syrian Arab Republic"] <- 'Syria'
  df$location_name[df$location_name == "North Macedonia"] <- 'Macedonia'
  df$location_name[df$location_name == "Micronesia (Federated States of)"] <- 'Micronesia'
  df$location_name[df$location_name == "Macedonia"] <- 'North Macedonia'
  df$location_name[df$location_name == "Türkiye"] <- 'Turkey'
  df$location_name[df$location_name == "Trinidad and Tobago"] <- 'Trinidad'
  a <- df[df$location_name == "Trinidad",]; if (nrow(a)) { a$location_name <- 'Tobago'; df <- rbind(df, a) }
  df$location_name[df$location_name == "Cabo Verde"] <- 'Cape Verde'
  df$location_name[df$location_name == "United States Virgin Islands"] <- 'Virgin Islands'
  df$location_name[df$location_name == "Antigua and Barbuda"] <- 'Antigua'
  a <- df[df$location_name == "Antigua",]; if (nrow(a)) { a$location_name <- 'Barbuda'; df <- rbind(df, a) }
  df$location_name[df$location_name == "Saint Kitts and Nevis"] <- 'Saint Kitts'
  a <- df[df$location_name == "Saint Kitts",]; if (nrow(a)) { a$location_name <- 'Nevis'; df <- rbind(df, a) }
  df$location_name[df$location_name == "C_te d'Ivoire"] <- 'Ivory Coast'
  df$location_name[df$location_name == "Saint Vincent and the Grenadines"] <- 'Saint Vincent'
  a <- df[df$location_name == "Saint Vincent",]; if (nrow(a)) { a$location_name <- 'Grenadines'; df <- rbind(df, a) }
  df$location_name[df$location_name == "Eswatini"] <- 'Swaziland'
  df$location_name[df$location_name == "Brunei Darussalam"] <- 'Brunei'
  df
}

# 目标顺序（固定）
desired_single <- c(
  "Ischemic heart disease",
  "Stroke",
  "Diabetes mellitus type 2",
  "Chronic kidney disease"
)
desired_two <- c(
  "Ischemic heart disease + Stroke",
  "Ischemic heart disease + Diabetes mellitus type 2",
  "Ischemic heart disease + Chronic kidney disease",
  "Stroke + Diabetes mellitus type 2",
  "Stroke + Chronic kidney disease",
  "Diabetes mellitus type 2 + Chronic kidney disease"
)
desired_three <- c(
  "Ischemic heart disease + Stroke + Diabetes mellitus type 2",
  "Ischemic heart disease + Stroke + Chronic kidney disease",
  "Stroke + Diabetes mellitus type 2 + Chronic kidney disease"
)
desired_four <- c(
  "Ischemic heart disease + Stroke + Diabetes mellitus type 2 + Chronic kidney disease"
)

# ====== 3. 单时段处理函数 ======
generate_for_period <- function(period) {
  message("\n========== 开始生成：", period, " ==========")
  
  # 期望的文件名
  shap_fp <- sprintf("shap_combined_top20_single_and_comorbidity_%s.csv", period)
  sevs_fp <- sprintf("dat2_sevs_%s.csv", period)
  
  # 若缺文件则跳过该时段
  if (!file.exists(shap_fp) || !file.exists(sevs_fp)) {
    warning(sprintf("[跳过 %s] 缺少文件：%s 或 %s", period, shap_fp, sevs_fp))
    return(invisible(NULL))
  }
  
  # 读取
  shap_df <- readr::read_csv(shap_fp, show_col_types = FALSE) %>%
    dplyr::mutate(
      variable_clean = stringr::str_trim(stringr::str_to_lower(variable)),
      cause_name     = stringr::str_trim(cause_name)
    )
  
  sevs_df <- readr::read_csv(sevs_fp, show_col_types = FALSE) %>%
    dplyr::mutate(location_name = stringr::str_trim(location_name))
  names(sevs_df) <- stringr::str_trim(stringr::str_to_lower(names(sevs_df)))
  
  # 基本检查
  if (!"location_name" %in% names(sevs_df)) {
    warning(sprintf("[跳过 %s] sevs_df 缺少 location_name。", period)); return(invisible(NULL))
  }
  if (!all(c("cause_name","variable_clean","mean_abs_shap") %in% names(shap_df))) {
    warning(sprintf("[跳过 %s] shap_df 缺少必须列：cause_name / variable_clean / mean_abs_shap。", period)); return(invisible(NULL))
  }
  
  # 计算 Exposure Score
  diseases  <- sort(unique(shap_df$cause_name))
  locations <- unique(sevs_df$location_name)
  result_list <- vector("list", length(diseases) * length(locations))
  ptr <- 0L
  
  for (disease in diseases) {
    top_vars <- shap_df %>%
      dplyr::filter(cause_name == disease) %>%
      dplyr::arrange(dplyr::desc(mean_abs_shap)) %>%
      dplyr::slice(1:20) %>%
      dplyr::pull(variable_clean) %>%
      unique()
    
    sev_quantiles <- sevs_df %>%
      dplyr::select(tidyr::any_of(top_vars)) %>%
      dplyr::select(where(is.numeric))
    
    if (ncol(sev_quantiles) == 0) {
      warning(sprintf("[跳过] %s：在 sevs_df 中未找到对应 Top 变量列。", disease))
      next
    }
    
    sev_quantiles <- sev_quantiles %>%
      dplyr::summarise(dplyr::across(dplyr::everything(), list(
        q1 = ~quantile(., 0.25, na.rm = TRUE),
        q2 = ~quantile(., 0.50, na.rm = TRUE),
        q3 = ~quantile(., 0.75, na.rm = TRUE)
      ))) %>%
      tidyr::pivot_longer(dplyr::everything(), names_to = c("variable", ".value"), names_sep = "_")
    
    for (loc in locations) {
      country_data <- sevs_df %>% dplyr::filter(location_name == loc)
      score <- 0
      for (var in intersect(top_vars, sev_quantiles$variable)) {
        vals <- suppressWarnings(as.numeric(country_data[[var]]))
        val  <- if (length(vals) && any(!is.na(vals))) vals[which(!is.na(vals))[1]] else NA_real_
        thr  <- sev_quantiles %>% dplyr::filter(variable == var)
        if (!is.na(val) && nrow(thr) == 1) {
          if (val <= thr$q1) {
            score <- score + 0
          } else if (val <= thr$q2) {
            score <- score + 1
          } else if (val <= thr$q3) {
            score <- score + 2
          } else {
            score <- score + 3
          }
        }
      }
      ptr <- ptr + 1L
      result_list[[ptr]] <- dplyr::tibble(
        location_name = loc,
        cause_name    = disease,
        exposure_score = score
      )
    }
  }
  
  exposure_df <- dplyr::bind_rows(result_list) %>%
    dplyr::group_by(cause_name) %>%
    dplyr::mutate(risk_decile = if (dplyr::n() >= 10) dplyr::ntile(exposure_score, 10) else
      as.integer(ceiling(rank(exposure_score, ties.method = "first") / dplyr::n() * 10))) %>%
    dplyr::ungroup()
  
  out_score_fp <- sprintf("exposure_score_%s.csv", period)
  write.csv(exposure_df, out_score_fp, row.names = FALSE)
  message("已生成：", out_score_fp)
  
  # 地名修正
  exposure_df <- name_fix(exposure_df)
  
  # 疾病列表按优先级排序
  disease_list <- sort(unique(shap_df$cause_name))
  disease_list <- disease_list[order(match(disease_list, disease_priority))]
  
  all_plots <- list()
  
  for (disease_name in disease_list) {
    cat("绘图中(", period, "): ", disease_name, "\n")
    map_dat <- exposure_df %>% dplyr::filter(cause_name == disease_name)
    if (!nrow(map_dat)) next
    
    join_df <- dplyr::full_join(world, map_dat, by = c("region" = "location_name")) %>%
      dplyr::filter(!is.na(risk_decile)) %>%
      dplyr::mutate(val2 = factor(risk_decile, levels = 1:10, labels = paste0("D", 1:10)))
    
    if (!nrow(join_df)) {
      warning(sprintf("地图为空：%s（可能国家名未匹配）。", disease_name))
      next
    }
    
    fig  <- make_base_maps(join_df)
    fig2 <- make_inset_map(join_df)
    
    p2 <- fig2 + labs(title = "Caribbean and central America") + coord_cartesian(xlim = c(-92, -60), ylim = c(5, 27))
    p3 <- fig2 + labs(title = "Persian Gulf")                  + coord_cartesian(xlim = c(45, 55),   ylim = c(19, 31))
    p4 <- fig2 + labs(title = "Balkan \nPeninsula")            + coord_cartesian(xlim = c(12, 32),   ylim = c(35, 53))
    p5 <- fig2 + labs(title = "Southeast Asia")                + coord_cartesian(xlim = c(98, 123),  ylim = c(-10, 8))
    p6 <- fig2 + labs(title = "West Africa")                   + coord_cartesian(xlim = c(-17, -7),  ylim = c(7, 20))
    p7 <- fig2 + labs(title = "Eastern\nMediterranean")        + coord_cartesian(xlim = c(32, 37),   ylim = c(29, 35))
    p8 <- fig2 + labs(title = "Northern Europe")               + coord_cartesian(xlim = c(5, 25),    ylim = c(48, 60))
    
    A   <- (p6 | p7) / p8
    plot1 <- fig + (p2 + p3 + p4 + p5 + A + patchwork::plot_layout(ncol = 5, widths = c(1.5, 1, 1.1, 1.2, 1))) +
      patchwork::plot_layout(ncol = 1, heights = c(9, 3))
    
    std_name <- standardize_combo_name(disease_name)
    if (is.na(std_name) || !nzchar(std_name)) std_name <- disease_name
    all_plots[[std_name]] <- plot1
  }
  
  if (!length(all_plots)) { warning(sprintf("[%s] 没有生成任何地图。", period)); return(invisible(NULL)) }
  if (is.null(names(all_plots))) { warning(sprintf("[%s] all_plots 无名称。", period)); return(invisible(NULL)) }
  
  std_names  <- names(all_plots)
  plus_count <- stringr::str_count(std_names, "\\+")
  grouped_names <- split(std_names, plus_count)
  
  label_idx <- 1L

  # 单病
  if ("0" %in% names(grouped_names)) {
    ids <- intersect(desired_single, grouped_names[["0"]])
    if (length(ids)) {
      plots <- mapply(add_corner_title, all_plots[ids],
                      paste0(LETTERS[label_idx:(label_idx + length(ids) - 1)], ". ", ids),
                      SIMPLIFY = FALSE)
      wrap <- patchwork::wrap_plots(plots, ncol = 1)
      outf <- sprintf("ExposureMap_%s_SingleDisease.tiff", period)
      ggsave(outf, wrap, width = 16, height = 40, dpi = 300,
             device = "tiff", compression = "lzw")
      message("已保存：", outf)
      label_idx <- label_idx + length(ids)
    }
  }
  
  # 两病（long 时段从 A 重新编号）
  if ("1" %in% names(grouped_names)) {
    ids <- intersect(desired_two, grouped_names[["1"]])
    if (length(ids)) {
      if (period == "long") {
        label_idx <- 1L
        message("【long 时段】两病组合从 A 重新编号。")
      }
      labs <- paste0(LETTERS[label_idx:(label_idx + length(ids) - 1)], ". ", ids)
      plots <- mapply(add_corner_title, all_plots[ids], labs, SIMPLIFY = FALSE)
      wrap <- patchwork::wrap_plots(plots, ncol = 2)
      outf <- sprintf("ExposureMap_%s_TwoDisease.tiff", period)
      ggsave(outf, wrap, width = 28, height = 30, dpi = 300,
             device = "tiff", compression = "lzw")
      message("已保存：", outf)
      label_idx <- label_idx + length(ids)
    }
  }
  
  # 三病
  if ("2" %in% names(grouped_names)) {
    ids <- intersect(desired_three, grouped_names[["2"]])
    if (length(ids)) {
      labs <- paste0(LETTERS[label_idx:(label_idx + length(ids) - 1)], ". ", ids)
      plots <- mapply(add_corner_title, all_plots[ids], labs, SIMPLIFY = FALSE)
      wrap <- patchwork::wrap_plots(plots, ncol = 1)
      outf <- sprintf("ExposureMap_%s_ThreeDisease.tiff", period)
      ggsave(outf, wrap, width = 24, height = 40, dpi = 300,
             device = "tiff", compression = "lzw")
      message("已保存：", outf)
      label_idx <- label_idx + length(ids)
    }
  }
  
  # 四病
  if ("3" %in% names(grouped_names)) {
    ids <- intersect(desired_four, grouped_names[["3"]])
    if (length(ids)) {
      for (j in seq_along(ids)) {
        lab <- paste0(LETTERS[label_idx], ". ", ids[j])
        plot <- add_corner_title(all_plots[[ids[j]]], lab)
        outf <- sprintf("ExposureMap_%s_FourDisease_%s.tiff",
                        period, stringr::str_replace_all(ids[j], " ", "_"))
        ggsave(outf, plot, width = 16, height = 10, dpi = 300,
               device = "tiff", compression = "lzw")
        message("已保存：", outf)
        label_idx <- label_idx + 1L
      }
    }
  }
  
  invisible(NULL)
}

# ====== 4. 一次性跑三个时段 ======
for (PERIOD in c("long","middle","short")) {
  generate_for_period(PERIOD)
}

message("\n全部完成（存在缺文件的时段会被跳过并已提示）。")

###############################生成CRI表格##########################################
# =========================
#  依赖
# =========================
need_pkgs <- c("tidyverse", "readr", "stringr", "dplyr", "tidyr", "purrr", "openxlsx")
to_install <- setdiff(need_pkgs, rownames(installed.packages()))
if (length(to_install) > 0) install.packages(to_install, dependencies = TRUE)
invisible(lapply(need_pkgs, library, character.only = TRUE))

# =========================
#  参数（按需修改）
# =========================
dat2_path <- "dat2.csv"

exposure_files <- list(
  long   = "exposure_score_long.csv",
  middle = "exposure_score_middle.csv",
  short  = "exposure_score_short.csv"
)

# 若 exposure 文件有 year 列：设定各期优先年；设 NA 表示对每对 (location_name, cause_name) 取“最新年”
prefer_years <- list(
  long   = NA_integer_,
  middle = NA_integer_,
  short  = NA_integer_
)

# 导出时数值四舍五入位数；设为 NULL 则不改动
round_digits <- 2

# =========================
#  工具函数
# =========================
`%||%` <- function(a, b) if (!is.null(a)) a else b

# 更智能的地名规范化：Title Case + 小词小写（非首尾）+ 保留原始全大写缩写
normalize_loc <- function(x) {
  x0 <- stringr::str_squish(x)
  caps_tokens <- unique(unlist(stringr::str_extract_all(x0, "\\b[A-Z]{2,}\\b")))
  if (length(caps_tokens) == 0) caps_tokens <- character(0)
  
  x1 <- stringr::str_to_title(x0)
  
  small_words <- c(
    "of","and","the","in","on","at","to","for","from","by","with","as","or","nor","per","vs","via",
    "de","da","del","la","le","du","von","van","der","den","di","d","l","el","las","los","y","a"
  )
  sw_title <- stringr::str_to_title(small_words)
  for (w in sw_title) {
    pat <- paste0("(?<!^)\\b", w, "\\b(?!$)")
    x1  <- gsub(pat, tolower(w), x1, perl = TRUE)
  }
  
  if (length(caps_tokens) > 0) {
    for (tok in caps_tokens) {
      pat <- paste0("\\b", tok, "\\b")
      x1  <- gsub(pat, tok, x1, ignore.case = TRUE, perl = TRUE)
    }
  }
  x1
}

# 疾病缩写与排序（稳健；输出组合用 " + "）
priority <- c("IHD", "Stroke", "T2DM", "CKD")
abbr_map <- c(
  "ischemic heart disease"   = "IHD",
  "ischaemic heart disease"  = "IHD",
  "ihd"                      = "IHD",
  "stroke"                   = "Stroke",
  "type 2 diabetes mellitus" = "T2DM",
  "diabetes mellitus type 2" = "T2DM",
  "t2dm"                     = "T2DM",
  "chronic kidney disease"   = "CKD",
  "ckd"                      = "CKD"
)

# 规范为缩写组合，且加号两侧留空格
normalize_cause <- function(x) {
  if (is.na(x)) return(NA_character_)
  x_clean <- gsub("\\s*\\+\\s*", " + ", x)
  x_clean <- gsub("\\s+", " ", x_clean)
  parts   <- strsplit(x_clean, "\\s*\\+\\s*")[[1]] %>% trimws()
  parts_lc <- tolower(parts)
  
  parts_abbr <- vapply(seq_along(parts_lc), function(i) {
    p_lc <- parts_lc[i]
    if (is.na(p_lc) || p_lc == "") return(NA_character_)
    if (p_lc %in% names(abbr_map)) abbr_map[[p_lc]] else parts[i]
  }, character(1))
  
  known   <- parts_abbr[parts_abbr %in% priority]
  unknown <- parts_abbr[!(parts_abbr %in% priority) & !is.na(parts_abbr)]
  known   <- known[order(match(known, priority))]
  if (length(unknown) > 0) unknown <- sort(unknown)
  paste(c(known, unknown), collapse = " + ")
}

# 列排序键（兼容 " + "）
split_and_rank <- function(cause) {
  parts <- strsplit(cause, "\\s*\\+\\s*")[[1]]
  c_len <- length(parts)
  pos <- sapply(parts, function(p) if (p %in% priority) match(p, priority) else 99L)
  paste(c(c_len, sprintf("%02d", pos)), collapse = "-")
}

# 诊断：映射表之外的片段（可注释）
diagnose_unknown_causes <- function(df, cause_col = "cause_name") {
  raw <- df[[cause_col]]
  raw <- raw[!is.na(raw)]
  tokens <- unlist(strsplit(gsub("\\s*\\+\\s*", "+", raw), "\\+")) %>% trimws()
  tokens_lc <- unique(tolower(tokens[tokens != ""]))
  unknown <- setdiff(tokens_lc, names(abbr_map))
  if (length(unknown) > 0) {
    message("以下 cause 片段未在映射表中（已原样保留，建议按需加入 abbr_map）：")
    print(head(sort(unknown), 30))
    if (length(unknown) > 30) message("...（更多未列出）")
  } else {
    message("所有 cause 片段均已成功匹配到缩写。")
  }
}

# super_region 分组标题与缩进（不输出 super_region 列）
make_block <- function(df_grp) {
  sr <- unique(df_grp$super_region) %>% as.character()
  
  df_grp2 <- df_grp %>%
    dplyr::mutate(location_name = paste0("  ", location_name),
                  .row_type = "country")
  
  title_row <- tibble::tibble(
    super_region  = sr,
    location_name = sr,
    .row_type     = "group"
  )
  
  dplyr::bind_rows(title_row, df_grp2)
}

# =========================
#  主函数：处理一个时段文件
# =========================
build_cri_tables <- function(exposure_file,
                             dat2_path = "dat2.csv",
                             period = "long",
                             prefer_year = NA_integer_,
                             round_digits = NULL) {
  if (!file.exists(exposure_file)) {
    message(sprintf("【跳过】%s 文件不存在：%s", period, exposure_file))
    return(invisible(NULL))
  }
  message(sprintf("====== 开始处理：%s (%s) ======", period, exposure_file))
  
  dat2_raw <- readr::read_csv(dat2_path, guess_max = 1e6, show_col_types = FALSE)
  expo_raw <- readr::read_csv(exposure_file, guess_max = 1e6, show_col_types = FALSE)
  
  stopifnot("location_name" %in% names(dat2_raw))
  stopifnot(all(c("location_name", "cause_name") %in% names(expo_raw)))
  
  dat2 <- dat2_raw %>% mutate(location_name = normalize_loc(location_name))
  expo <- expo_raw %>% mutate(location_name = normalize_loc(location_name))
  
  if (!"super_region" %in% names(dat2)) {
    stop("dat2.csv 缺少 super_region 列。")
  }
  if (!"exposure_score" %in% names(expo)) {
    stop(sprintf("%s 中未发现 exposure_score 列（CRI 值）。", exposure_file))
  }
  
  # dat2: location -> super_region 去重映射
  sr_map_full <- dat2 %>% distinct(location_name, super_region)
  sr_multi <- sr_map_full %>% count(location_name) %>% filter(n > 1)
  if (nrow(sr_multi) > 0) {
    message("警告：dat2 中存在同一 location_name 对应多个 super_region，按频次取最常见映射。示例：")
    print(head(sr_multi, 10))
    sr_map <- dat2 %>%
      count(location_name, super_region, name = "freq") %>%
      arrange(location_name, desc(freq)) %>%
      group_by(location_name) %>% slice(1) %>% ungroup() %>%
      select(location_name, super_region)
  } else {
    sr_map <- sr_map_full
  }
  
  # 初始重复行排查
  dup0 <- expo %>% count(location_name, cause_name, name = "n") %>% filter(n > 1)
  if (nrow(dup0) > 0) {
    message("发现 (location_name, cause_name) 重复（可能源于 year/sex/age_group 等）。示例：")
    print(head(dup0, 10))
  }
  
  # 处理 year：按 prefer_year 或每对取最新年
  if ("year" %in% names(expo)) {
    if (!is.na(prefer_year)) {
      message(sprintf("[%s] 仅保留指定年份：year == %s", period, prefer_year))
      expo <- expo %>% filter(year == prefer_year)
    } else {
      message(sprintf("[%s] 未指定年份：对每对 (location_name, cause_name) 取最新 year。", period))
      expo <- expo %>%
        group_by(location_name, cause_name) %>%
        filter(year == max(year, na.rm = TRUE)) %>%
        ungroup()
    }
  }
  
  # 再查重复
  dup1 <- expo %>% count(location_name, cause_name, name = "n") %>% filter(n > 1)
  if (nrow(dup1) > 0) {
    message("处理年份后仍存在重复：将对同组 exposure_score 取均值。示例：")
    print(head(dup1, 10))
  }
  
  # 连接 super_region
  expo_joined <- expo %>% left_join(sr_map, by = "location_name")
  missing_sr <- expo_joined %>% filter(is.na(super_region)) %>% distinct(location_name) %>% pull(location_name)
  if (length(missing_sr) > 0) {
    message("提示：以下 location_name 未匹配到 super_region（将显示为 NA）：")
    print(head(missing_sr, 20)); if (length(missing_sr) > 20) message("...（更多未列出）")
  }
  
  # 诊断未知疾病片段（可注释）
  diagnose_unknown_causes(expo_joined, "cause_name")
  
  # 规范化 cause（得到缩写/组合，" + " 连接）
  expo_norm <- expo_joined %>%
    mutate(cause_abbr = vapply(cause_name, normalize_cause, character(1)))
  
  # 聚合到 (location_name, super_region, cause_abbr)
  expo_agg <- expo_norm %>%
    group_by(location_name, super_region, cause_abbr) %>%
    summarise(CRI = mean(exposure_score, na.rm = TRUE), .groups = "drop")
  
  # ---- 透视宽表（并兜底统一列名为缩写组合，保证 " + " 空格）----
  wide_tbl <- expo_agg %>%
    tidyr::pivot_wider(
      id_cols    = c(super_region, location_name),
      names_from = cause_abbr,
      values_from = CRI
    )
  
  abbr_colname <- function(s) {
    if (s %in% c("super_region","location_name")) return(s)
    normalize_cause(s)
  }
  new_names <- vapply(names(wide_tbl), abbr_colname, character(1))
  new_names <- make.unique(new_names, sep = "_")
  names(wide_tbl) <- new_names
  
  # 列顺序：先疾病数（1→4），同层内按优先级键
  all_causes <- setdiff(names(wide_tbl), c("super_region","location_name"))
  ord <- order(vapply(all_causes, split_and_rank, character(1)))
  all_causes <- all_causes[ord]
  
  wide_tbl <- wide_tbl %>%
    dplyr::select(super_region, location_name, dplyr::all_of(all_causes))
  
  # 数值四舍五入
  if (!is.null(round_digits) && is.finite(round_digits)) {
    num_cols <- setdiff(names(wide_tbl), c("super_region", "location_name"))
    wide_tbl[num_cols] <- lapply(wide_tbl[num_cols], function(x) if (is.numeric(x)) round(x, round_digits) else x)
  }
  
  # 插入分组标题 & 缩进（标记行类型）
  wide_grouped <- wide_tbl %>%
    arrange(super_region, location_name) %>%
    group_split(super_region, .keep = TRUE) %>%
    purrr::map_df(make_block)
  
  # 输出前删除 super_region 列（仅保留 .row_type 供样式使用）
  wide_grouped_noSR <- wide_grouped %>%
    select(-super_region)
  
  # 导出 CSV（不含 super_region、不含 .row_type）
  csv_out <- sprintf("CRI_table_%s_grouped.csv", period)
  readr::write_csv(wide_grouped_noSR %>% select(-.row_type), csv_out, na = "")
  message(sprintf("已导出 CSV：%s", csv_out))
  
  # 导出 Excel（group 行加粗、国家行缩进；不含 super_region 列）
  xlsx_out <- sprintf("CRI_table_%s_grouped.xlsx", period)
  wb <- openxlsx::createWorkbook()
  sh <- paste0("CRI_", period)
  openxlsx::addWorksheet(wb, sh)
  
  to_write <- wide_grouped_noSR
  openxlsx::writeData(wb, sh, to_write %>% select(-.row_type), startRow = 1, startCol = 1)
  openxlsx::setColWidths(wb, sh, cols = 1:ncol(to_write), widths = "auto")
  
  bold_style   <- openxlsx::createStyle(textDecoration = "bold")
  indent_style <- openxlsx::createStyle(halign = "left", indent = 1)
  
  n_rows <- nrow(to_write)
  # 注意：writeData 写入后数据从第 2 行开始，因此样式 rows = r + 1
  for (r in 1:n_rows) {
    if (to_write$.row_type[r] == "group") {
      openxlsx::addStyle(wb, sh, style = bold_style, rows = r + 1, cols = 1, gridExpand = FALSE)
    } else if (to_write$.row_type[r] == "country") {
      openxlsx::addStyle(wb, sh, style = indent_style, rows = r + 1, cols = 1, gridExpand = FALSE)
    }
  }
  
  openxlsx::freezePane(wb, sh, firstActiveRow = 2, firstActiveCol = 2)
  openxlsx::saveWorkbook(wb, xlsx_out, overwrite = TRUE)
  message(sprintf("已导出 Excel：%s", xlsx_out))
  
  message(sprintf("====== 完成：%s ======\n", period))
  invisible(list(csv = csv_out, xlsx = xlsx_out))
}

# =========================
#  批处理：一键生成长/中/短
# =========================
run_all_periods <- function(exposure_files, dat2_path, prefer_years, round_digits = 2) {
  purrr::iwalk(exposure_files, function(path, nm) {
    build_cri_tables(
      exposure_file = path,
      dat2_path     = dat2_path,
      period        = nm,
      prefer_year   = prefer_years[[nm]],
      round_digits  = round_digits
    )
  })
}

# =========================
#  执行
# =========================
run_all_periods(
  exposure_files = exposure_files,
  dat2_path      = dat2_path,
  prefer_years   = prefer_years,
  round_digits   = round_digits
)

############################# CRI 全流程（合并 + 统计 + 绘图） #############################

# ===== 0. 加载必要包 =====
suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(stringr)
  library(tidyr)
  library(rlang)
  library(ggplot2)
  library(patchwork)
})

# ===== 1. 公用映射与工具函数 =====

# 1.1 疾病/组合缩写映射与顺序
abbr_map <- c(
  "Ischemic heart disease" = "IHD",
  "Stroke" = "Stroke",
  "Diabetes mellitus type 2" = "T2DM",
  "Chronic kidney disease" = "CKD",
  "Ischemic heart disease + Stroke" = "IHD+Stroke",
  "Ischemic heart disease + Diabetes mellitus type 2" = "IHD+T2DM",
  "Ischemic heart disease + Chronic kidney disease" = "IHD+CKD",
  "Stroke + Diabetes mellitus type 2" = "Stroke+T2DM",
  "Stroke + Chronic kidney disease" = "Stroke+CKD",
  "Diabetes mellitus type 2 + Chronic kidney disease" = "T2DM+CKD",
  "Ischemic heart disease + Stroke + Diabetes mellitus type 2" = "IHD+Stroke+T2DM",
  "Ischemic heart disease + Stroke + Chronic kidney disease" = "IHD+Stroke+CKD",
  "Ischemic heart disease + Diabetes mellitus type 2 + Chronic kidney disease" = "IHD+T2DM+CKD",
  "Stroke + Diabetes mellitus type 2 + Chronic kidney disease" = "Stroke+T2DM+CKD",
  "Ischemic heart disease + Stroke + Diabetes mellitus type 2 + Chronic kidney disease" = "IHD+Stroke+T2DM+CKD"
)
abbr_levels <- unname(abbr_map)

# 1.2 替换 cause 名称为缩写（兼容单病/共病）
replace_cause_abbr <- function(name) {
  name <- gsub("Ischemic heart disease", "IHD", name)
  name <- gsub("Diabetes mellitus type 2", "T2DM", name)
  name <- gsub("Chronic kidney disease", "CKD", name)
  name <- gsub("Stroke", "Stroke", name)
  name
}

# 1.3 中位数 + 四分位格式
format_stats <- function(x) {
  q <- quantile(x, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)
  sprintf("%.1f [%.1f-%.1f]", q[2], q[1], q[3])
}

# 1.4 稳健五分位（避免 cut+quantile 断点重复问题）
safe_quintile <- function(v) {
  v <- suppressWarnings(as.numeric(v))
  if (all(is.na(v))) return(factor(rep(NA_integer_, length(v)), levels = 1:5))
  out <- rep(NA_integer_, length(v))
  not_na <- !is.na(v)
  out[not_na] <- dplyr::ntile(v[not_na], 5)
  factor(out, levels = 1:5)
}

# 1.5 读取层级表
read_hierarchy <- function(path = "LOCATION_HIERARCHY.csv") {
  read_csv(path, show_col_types = FALSE) %>%
    rename(location_name = Location_name) %>%
    mutate(location_name = str_trim(location_name)) %>%
    select(location_name, level2) %>%
    distinct()
}

# 1.6 组合定义（用于绘图分面）
groups_single <- c("IHD", "Stroke", "T2DM", "CKD")
groups_double <- c("IHD + Stroke", "IHD + T2DM", "IHD + CKD",
                   "Stroke + T2DM", "Stroke + CKD", "T2DM + CKD")
groups_triple <- c("IHD + Stroke + T2DM", "IHD + Stroke + CKD",
                   "IHD + T2DM + CKD", "Stroke + T2DM + CKD")
group_quadruple <- "IHD + Stroke + T2DM + CKD"

# 1.7 三期文件路径与列名映射
durations <- c("long","middle","short")
file_exp <- function(d) paste0("exposure_score_", d, ".csv")
file_dat <- function(d) paste0("dat2_sevs_", d, ".csv")
map_cols <- list(
  long   = list(sdi="sdi_2015",  uhc="uhc_15",   per_cap="per_cap_2015",   elderly="elderly_rate_15"),
  middle = list(sdi="sdi_2017",  uhc="uhc_17",   per_cap="per_cap_2017",   elderly="elderly_rate_17"),
  short  = list(sdi="sdi_2019",  uhc="uhc_2019", per_cap="per_cap_2019",   elderly="elderly_rate_19")
)

# 1.8 颜色板（按 super_region）
deep_colors <- c("#1b9e77","#d95f02","#7570b3","#e7298a","#66a61e","#e6ab02","#a6761d","#666666")

# 固定三期统一的 super_region 顺序（若您有指定顺序，可替换此向量）
# 这里默认按所有期的 union 的字母序，保证三期颜色一致
compute_super_region_levels <- function(dfs) {
  lev <- sort(unique(unlist(lapply(dfs, function(x) unique(x$super_region)))))
  lev
}

# ===== 2. 单期数据处理：合并 + 统计 =====
process_period <- function(duration, exposure_file, dat2_file, sdi_col, uhc_col, per_cap_col, elderly_col) {
  message(">>> Processing period: ", duration)
  
  exposure_score <- read_csv(exposure_file, show_col_types = FALSE) %>%
    mutate(location_name = str_trim(location_name))
  
  dat2_with_sevs <- read_csv(dat2_file, show_col_types = FALSE) %>%
    mutate(location_name = str_trim(location_name))
  
  # 取 location -> region/super_region
  stopifnot(all(c("region","super_region") %in% names(dat2_with_sevs)))
  location_region_map <- dat2_with_sevs %>%
    select(location_name, region, super_region) %>%
    distinct()
  
  exposure_with_region <- exposure_score %>%
    left_join(location_region_map, by = "location_name")
  
  write.csv(exposure_with_region,
            paste0("exposure_score_with_region_", duration, ".csv"),
            row.names = FALSE)
  
  # 合并 level2
  hierarchy <- read_hierarchy()
  
  # 检查该期列是否存在
  need_cols <- c(sdi_col, uhc_col, per_cap_col, elderly_col)
  if (!all(need_cols %in% names(dat2_with_sevs))) {
    miss <- need_cols[!(need_cols %in% names(dat2_with_sevs))]
    stop(sprintf("[%s] 缺少列：%s", duration, paste(miss, collapse = ", ")))
  }
  
  dat2_extras <- dat2_with_sevs %>%
    select(location_name, !!sym(sdi_col), !!sym(uhc_col), !!sym(per_cap_col), !!sym(elderly_col)) %>%
    distinct()
  
  # 合并出完整表，并统一标准字段名
  exposure_full <- exposure_with_region %>%
    left_join(hierarchy, by = "location_name") %>%
    left_join(dat2_extras, by = "location_name") %>%
    mutate(
      sdi_index    = .data[[sdi_col]],
      uhc_index    = .data[[uhc_col]],
      per_cap      = .data[[per_cap_col]],
      elderly_rate = .data[[elderly_col]]
    )
  
  write.csv(exposure_full,
            paste0("exposure_score_with_level2_uhc_sdi_", duration, ".csv"),
            row.names = FALSE)
  
  # 生成五分位
  df <- exposure_full %>%
    mutate(
      uhc_quintile      = safe_quintile(uhc_index),
      sdi_quintile      = safe_quintile(sdi_index),
      per_cap_quintile  = safe_quintile(per_cap),
      elderly_quintile  = safe_quintile(elderly_rate),
      cause_abbr        = abbr_map[cause_name],
      cause_abbr        = factor(cause_abbr, levels = abbr_levels, ordered = TRUE)
    )
  
  # 6 类分组统计
  group_vars <- c("region", "level2", "uhc_quintile", "sdi_quintile", "per_cap_quintile", "elderly_quintile")
  summary_list <- vector("list", length(group_vars)); names(summary_list) <- group_vars
  
  for (group_var in group_vars) {
    summary_table <- df %>%
      group_by(.data[[group_var]], cause_abbr, .drop = FALSE) %>%
      summarise(exposure_summary = format_stats(exposure_score), .groups = "drop") %>%
      tidyr::pivot_wider(names_from = cause_abbr, values_from = exposure_summary) %>%
      rename(group_value = !!group_var) %>%
      mutate(grouping_var = group_var, duration = duration, .before = 1)
    summary_list[[group_var]] <- summary_table
  }
  
  combined_summary <- bind_rows(summary_list)
  
  write_csv(combined_summary, paste0("exposure_summary_all_types_", duration, ".csv"))
  
  return(list(full = exposure_full, summary = combined_summary))
}

# ===== 3. 逐期运行：合并 + 统计 =====
res_long <- process_period("long",
                           file_exp("long"), file_dat("long"),
                           sdi_col = map_cols$long$sdi, uhc_col = map_cols$long$uhc,
                           per_cap_col = map_cols$long$per_cap, elderly_col = map_cols$long$elderly)

res_middle <- process_period("middle",
                             file_exp("middle"), file_dat("middle"),
                             sdi_col = map_cols$middle$sdi, uhc_col = map_cols$middle$uhc,
                             per_cap_col = map_cols$middle$per_cap, elderly_col = map_cols$middle$elderly)

res_short <- process_period("short",
                            file_exp("short"), file_dat("short"),
                            sdi_col = map_cols$short$sdi, uhc_col = map_cols$short$uhc,
                            per_cap_col = map_cols$short$per_cap, elderly_col = map_cols$short$elderly)

# ===== 4. 跨三期总汇总表 =====
combined_all_summary <- bind_rows(res_long$summary, res_middle$summary, res_short$summary) %>%
  select(duration, grouping_var, group_value, all_of(abbr_levels))
write_csv(combined_all_summary, "exposure_summary_all_types_combined_long_middle_short.csv")

message(">>> 统计汇总完成：",
        "\n- exposure_score_with_region_{long,middle,short}.csv",
        "\n- exposure_score_with_level2_uhc_sdi_{long,middle,short}.csv",
        "\n- exposure_summary_all_types_{long,middle,short}.csv",
        "\n- exposure_summary_all_types_combined_long_middle_short.csv")

# ===== 5. 绘图：CRI vs {SDI, UHC, per_cap, elderly_rate}（按 super_region 分色） =====

# 5.1 读入三期合并后的 full 表（含 super_region 与标准字段）
read_full <- function(d) read_csv(paste0("exposure_score_with_level2_uhc_sdi_", d, ".csv"),
                                  show_col_types = FALSE) %>%
  mutate(
    cause_name   = replace_cause_abbr(cause_name),
    sdi_index    = as.numeric(sdi_index),
    uhc_index    = as.numeric(uhc_index),
    per_cap      = as.numeric(per_cap),
    elderly_rate = as.numeric(elderly_rate)
  )

full_long   <- read_full("long")
full_middle <- read_full("middle")
full_short  <- read_full("short")

# 5.2 统一三期的 super_region 顺序，确保配色稳定
super_levels <- compute_super_region_levels(list(full_long, full_middle, full_short))

lock_super_levels <- function(df) {
  df %>% mutate(super_region = factor(super_region, levels = super_levels))
}
full_long   <- lock_super_levels(full_long)
full_middle <- lock_super_levels(full_middle)
full_short  <- lock_super_levels(full_short)

# 5.3 构建 super_region -> 颜色 的映射（三期共用）
super_cols <- setNames(deep_colors[seq_along(super_levels)], super_levels)

# 5.4 单图绘制函数
make_plot <- function(df, yvar, ylab, title_letter, show_legend = FALSE) {
  if (nrow(df) == 0 || all(is.na(df$exposure_score)) || all(is.na(df[[yvar]]))) {
    return(
      ggplot() +
        annotate("text", x = 0.5, y = 0.5, label = paste0(title_letter, ". No data"),
                 size = 5, hjust = 0.5) +
        theme_void()
    )
  }
  
  ggplot(df, aes(x = exposure_score, y = .data[[yvar]], fill = super_region)) +
    geom_point(shape = 21, size = 1.8, stroke = 0.4, color = "black", na.rm = TRUE) +
    geom_smooth(method = "lm", se = TRUE, color = "black", linetype = "dashed",
                fill = "grey80", size = 0.7, na.rm = TRUE) +
    scale_fill_manual(values = super_cols, drop = FALSE) +
    labs(
      x = "CRI",
      y = ylab,
      fill = "GBD super-region",
      caption = paste0(title_letter, ". ", unique(df$cause_name))
    ) +
    theme_minimal() +
    theme(
      plot.caption = element_text(hjust = 0, face = "bold", size = 10, margin = margin(t = 8)),
      plot.caption.position = "plot",
      axis.title  = element_text(face = "bold", size = 10),
      axis.text   = element_text(size = 9),
      panel.grid  = element_blank(),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background  = element_rect(fill = "white", color = NA),
      axis.line   = element_line(color = "black"),
      legend.position = ifelse(show_legend, "top", "none"),
      legend.direction = "horizontal",
      legend.title = element_text(face = "bold", hjust = 0),
      legend.text  = element_text(size = 8)
    )
}

# 5.5 组图函数
make_group_plot <- function(dat, group_list, yvar, ylab, layout_nrow, layout_ncol, filename) {
  plots <- vector("list", length(group_list))
  for (i in seq_along(group_list)) {
    df_sub <- dat %>% filter(cause_name == group_list[i])
    show_legend <- (i == 1)
    plots[[i]] <- make_plot(df_sub, yvar, ylab, LETTERS[i], show_legend)
  }
  while (length(plots) < layout_nrow * layout_ncol) {
    plots[[length(plots) + 1]] <- ggplot() + theme_void()
  }
  
  final_plot <- wrap_plots(plots, nrow = layout_nrow, ncol = layout_ncol, guides = "collect") &
    guides(fill = guide_legend(ncol = 2, title.position = "top")) &
    theme(
      legend.position = "top",
      legend.box.just = "left",
      legend.justification = "left",
      legend.title.align = 0,
      legend.text.align  = 0,
      legend.title = element_text(face = "bold", hjust = 0, size = 9),
      legend.text  = element_text(size = 9),
      legend.key.height = unit(0.4, "lines"),
      legend.spacing.y  = unit(0.05, "cm")
    )
  
  ggsave(
    filename = filename,
    plot = final_plot,
    width = 9, height = 9.2, units = "in",
    dpi = 300, compression = "lzw"
  )
}

# 5.6 按期 & 按 y 变量批量绘图
yvars <- list(
  sdi_index     = "SDI",
  uhc_index     = "UHC index",
  per_cap       = "total health spending per person (2023 PPP)",
  elderly_rate  = "population ages 65 and above (% of total population)"
)

plot_one_duration <- function(dat, dur) {
  for (y in names(yvars)) {
    ylab <- yvars[[y]]
    make_group_plot(dat %>% filter(cause_name %in% groups_single),  groups_single,  y, ylab, 2, 2,
                    paste0("CRI_vs_", toupper(y), "_Single_", dur, ".tiff"))
    make_group_plot(dat %>% filter(cause_name %in% groups_double),  groups_double,  y, ylab, 2, 3,
                    paste0("CRI_vs_", toupper(y), "_Double_", dur, ".tiff"))
    make_group_plot(dat %>% filter(cause_name %in% groups_triple),  groups_triple,  y, ylab, 2, 2,
                    paste0("CRI_vs_", toupper(y), "_Triple_", dur, ".tiff"))
    make_group_plot(dat %>% filter(cause_name %in% group_quadruple), group_quadruple, y, ylab, 1, 1,
                    paste0("CRI_vs_", toupper(y), "_Quadruple_", dur, ".tiff"))
  }
  message(">> 绘图完成：", dur)
}

plot_one_duration(full_long,   "long")
plot_one_duration(full_middle, "middle")
plot_one_duration(full_short,  "short")

message(">>> 全部绘图完成：已输出三期的 CRI vs {SDI, UHC, per_cap, elderly_rate}（按 super_region 分色）的四套图（Single/Double/Triple/Quadruple）")