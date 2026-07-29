# K-MEDOID CLUSTERING

# Instal paket-paket yang diperlukan
install.packages("knitr")               # Membuat laporan reproducible dengan R Markdown
install.packages("REdaS")               # Preprocessing, eksplorasi data, analisis
install.packages("clValid")             # Validasi Clustering
install.packages("dplyr")               # Manipulasi data dalam bentuk data frame
install.packages("car")                 # Uji asumsi
install.packages("ggpubr")              # Membuat visualisasi data menggunakan ggplot2
install.packages("PerformanceAnalytics") # Analisis kinerja portofolio
install.packages("DataExplorer")        # Eksplorasi data dan visualisasi
install.packages("tidyverse")           # Paket yang menggabungkan beberapa paket data manipulation
install.packages("cluster")             # Algoritma Clustering
install.packages("factoextra")          # Ekstra visualisasi untuk analisis faktor dan clustering
install.packages("ggplot2")             # Pustaka untuk visualisasi data

# Muat semua paket yang diperlukan
library(knitr)
library(REdaS)
library(clValid)
library(dplyr)
library(car)
library(ggpubr)
library(PerformanceAnalytics)
library(DataExplorer)
library(tidyverse)
library(cluster)
library(factoextra)
library(ggplot2)

#input data
data <- read.csv(file.choose(), header = T, sep = ";")
data = data.frame(data)
head(data)
summary(data)

#mengubah nama variabel menjadi index
kluster=data.frame(data[,2:4])
rownames(kluster)=data$PULVIRIZER[1:38]
kluster

#Melihat Missing Value
anyNA(kluster) 

#mengecek outlier
boxplot(scale(kluster))
boxplot(scale(kluster), main = "Boxplot Pemeliharaan Mesin Berdasarkan Jumlah Tipe Pekerjaan", col = c("yellow","green","blue"))
library(MVN)
outlier = mvn(kluster, multivariateOutlierMethod = "quan", showNewData = TRUE)
databaru = outlier$newData #ini syntax membuang data outlier


#pengecekan korelasi antar variabel
cor(kluster)
plot_correlation(kluster)
chart.Correlation(kluster)

#uji asumsi multikolinearitas untuk melihat nilai korelasi
# Pengecekan asumsi multiko
##MENGHITUNG NILAI VIF
kluster = data.frame(kluster)
vif(lm(EM~.,data=kluster))
vif(lm(CM~.,data=kluster))
vif(lm(CD~.,data=kluster))


#melakukan standarisasi data
data_standarisasi = scale(kluster)

#menghitung jarak antar observasi
cluster = data.frame (data_standarisasi)
library(factoextra)
jarak = get_dist(cluster) 
fviz_dist(jarak, gradient = list(low = "blue", mid = "white", high = "orange"))

#pembentukan klaster
#--perbedaan medasar k-means (non hirarki) dan metode hirarki adalah pada pembentukan nilai k atau banyaknya klaster yang terbebntuk
#--apabila banyak nya k pada metode hirarki ditentukan berdasarkan banyaknya dedogram yang terbentuk,
#--maka k dapat ditentukan oleh peneliti
#--pada data ini akan dibentuk menjadi 3 kelompok (kemiskinan rendah, sedang dan tinggi)
##peta jarak dengan metode k-means##

#Penentuan jumlah k 
library(fpc)
pamk.result <- pamk(kluster)
pamk.result
pamk.result$nc

#penentuan jumlah k menggunakan grafik
fviz_nbclust(cluster, pam , method = "gap_stat")
fviz_nbclust(cluster, pam , method = "silhouette")
fviz_nbclust(cluster, pam , method = "wss")


# Tentukan jumlah cluster optimal menggunakan PAM
pam_clustering <- function(x, k) {
  pam(x, k)$clustering
}

# Visualisasi jumlah cluster optimal
fviz_nbclust(data, pam_clustering, method = "silhouette")


# Menjalankan pamk untuk menentukan jumlah cluster optimal
pamk_result <- pamk(data)

# Print jumlah cluster optimal
optimal_clusters <- pamk_result$nc
print(optimal_clusters)

#dengan standarisasi data 3 cluster
kluster1=data.frame(cluster)
kluster1
pam.hasil <- pam(cluster, 3)
summary(pam.hasil)


#visualisasi
fviz_cluster(pam.hasil, data=cluster)
df.cluster = data.frame(cluster,pam.hasil$cluster)
df.cluster
kluster1%>%
  mutate(Cluster = pam.hasil$cluster) %>%
  group_by(Cluster) %>%
  summarise_all("mean")


