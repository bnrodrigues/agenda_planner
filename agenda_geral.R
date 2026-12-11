###############################################################################
# Características quero na agenda                                             #
# - folhas A6 (1/4 de sulfite A4)                                             #
# - 1 dia por página (2 dias por folha)                                       #
#    * cada pág. de dia:                                                      #
#          . dia, mês, ano, lua, dia da semana                                #
#          . se é feriado e de que                                            #
#          . padrão quadriculado                                              #
#          . horário do dia por "linha" (das 7 a 22): 16 linhas               #
#          . 6 itens de check-box no top                                      #
#          . rodapé com linhas 7 pt                                           #
# - 1 pág com o calendário do ano e do ano seguinte                           #
# - 1 pág por mês intercalado com anotações por dia, hora e gerais            #
# - 3 folhas de anotações gerais                                              #
# - 1 página de porta-papéis saltos                                           #
###############################################################################

# usar tons dee cinza na estrutura e preto apenas no nomes e escritos
# parte geral e constante: svg (inkscape) --> exporta png (tamanho A6 res. 600)
# pág. de anotações por mês: excel --> inkscape --> png (tamanho A6 res. 600)

########################
# Calendario
###############################################################################

## install.packages("calendR")
library(calendR)
library(ggplot2)
library(png)
# https://r-coder.com/calendar-plot-r/

################################################################################
# 

setwd("G:/coisasPessoais/desenhos/calendario/agenda")

# nomes dos dias da semana (e abreviações)
diasSemana <- data.frame(fullname = c("Sunday","Monday","Tuesday","Wednesday","Thursday","Friday","Saturday"),
                         sgl = c("Dom","Seg","Ter","Qua","Qui","Sex","Sáb") )
# para permitir começar em qlqr dia da semana e completar uma semana:
diasSemana <- rbind.data.frame(diasSemana,diasSemana)
# meses do ano de forma abreviada
mesesAno <- c("Jan","Fev","Mar","Abr","Mai","Jun","Jul","Ago","Set","Out","Nov","Dez")
compl.mesesAno <- c("Janeiro","Fevereiro","Março","Abril","Maio","Junho",
                    "Julho","Agosto","Setembro","Outubro","Novembro","Dezembro")
################################################################################
# cria um data frame para armazenar inf de todos os dias do ano

# 1o dia do ano foco
diaUm <- as.Date("2026-01-01")

bisexto <- as.numeric(format(diaUm, format = "%Y")) %% 4

if(bisexto == 0){
    diasAno <- data.frame(dias = 1:366)
    diasDoAno <- 366
} else {
    diasAno <- data.frame(dias = 1:365)
    diasDoAno <- 365
}


dataAno <- sapply(diasAno$dias, 
                  function(x) as.character(x-1+diaUm))
tmp <- strsplit(dataAno, "-")
tmp2 <- as.data.frame(matrix(unlist(tmp),ncol = 3, byrow = T))
colnames(tmp2) <- c("ano","mes","dia")
diasAno <- cbind.data.frame(diasAno, dataAno,tmp2)
tmp <- grep(weekdays(diaUm),diasSemana[,1])[1]
diasAno <- data.frame(diasAno,
                      nMes = mesesAno[as.numeric(diasAno$mes)],
                      dSem = rep_len(diasSemana[tmp:(tmp+6),1], length.out = diasDoAno),
                      sgls = rep_len(diasSemana[tmp:(tmp+6),2], length.out = diasDoAno),
                      bim = vector("numeric", length = diasDoAno),
                      atvdds = rep(NA, diasDoAno))
diasAno$ano <- as.numeric(diasAno$ano)
diasAno$mes <- as.numeric(diasAno$mes)
diasAno$dia <- as.numeric(diasAno$dia)


# Feriados
diasAno$atvdds[diasAno$dia == 17 & diasAno$mes == 02] <- "Carnaval" # XXXXX muda todo ano
diasAno$atvdds[diasAno$dia == 03 & diasAno$mes == 04] <- "Paixao de Cristo" # XXXXX muda todo ano

diasAno$atvdds[diasAno$dia == 01 & diasAno$mes == 01] <- "Confraternização"
diasAno$atvdds[diasAno$dia == 21 & diasAno$mes == 04] <- "Tiradentes"
diasAno$atvdds[diasAno$dia == 01 & diasAno$mes == 05] <- "Dia do trabalho"
diasAno$atvdds[diasAno$dia == 09 & diasAno$mes == 07] <- "Feriado do estado de SP"
diasAno$atvdds[diasAno$dia == 15 & diasAno$mes == 08] <- "Aniversário de Sorocaba"
diasAno$atvdds[diasAno$dia == 07 & diasAno$mes == 09] <- "Independência do Brasil"
diasAno$atvdds[diasAno$dia == 12 & diasAno$mes == 10] <- "Dia de Nossa Sra."
diasAno$atvdds[diasAno$dia == 02 & diasAno$mes == 11] <- "Finados"
diasAno$atvdds[diasAno$dia == 15 & diasAno$mes == 11] <- "Proclamação da Rep."
diasAno$atvdds[diasAno$dia == 20 & diasAno$mes == 11] <- "Consciência Negra"
diasAno$atvdds[diasAno$dia == 25 & diasAno$mes == 12] <- "Natal"


# adiciona a coluna de cores
diasAno <- cbind(diasAno, cores = "")

# colore domingos e feriados
diasAno$cores[!is.na(diasAno$atvdds)] <- "#ccc"
diasAno$cores[diasAno$dSem == "Sunday"] <- "#ccc"

# dias do ano que são domingos ou feriados
special <- diasAno$dias[diasAno$cores == "#ccc"]


# calendario do ano vigente
# para inches = mm / 25.4

png(filename= "01_ano2026.png",
    bg = "transparent",
    width = 95, height = 148, units = "mm", res = 600)

calendR(
    year = format(diaUm, format = "%Y"), 
    start = "S",
    weeknames = diasSemana$sgl[2:(2+6)],
    monthnames = compl.mesesAno,
    special.days = special,
    special.col = "#ccc",
    margin = 1,
    orientation = "p",
    weeknames.size = 2,
    months.size = 10,
    day.size = 2)

dev.off()

# calendario do ano seguinte
png(filename= "02_ano2027.png",
    bg = "transparent",
    width = 95, height = 148, units = "mm", res = 600)

calendR(
    year = (as.numeric(format(diaUm, format = "%Y")) + 1), 
    start = "S",
    weeknames = diasSemana$sgl[2:(2+6)],
    monthnames = compl.mesesAno,
    margin = 1,
    orientation = "p",
    weeknames.size = 2,
    months.size = 10,
    day.size = 2)

dev.off()


# calendario do mes
for (mesFoco in 1:12) {
    #mesFoco <- 01
    mspecial <- rep(NA, length(diasAno$dia[diasAno$mes == mesFoco]))
    mspecial[diasAno$dia[diasAno$mes == mesFoco & diasAno$cores != ""]] <- "f"
   
    tmp <- calendR(
            year = format(diaUm, format = "%Y"), month = mesFoco,
            special.days = mspecial,
            special.col = "#ccc",
            weeknames = diasSemana$sgl[2:8],
            weeknames.size = 3,
            day.size = 2,
            title = "",
            title.size = 15,
            subtitle = compl.mesesAno[mesFoco],
            subtitle.size = 10,
            margin = 0,
            lunar = T,
            lunar.size = 2
            ) 
    
    png(paste0("03_",mesFoco,"-",
               unique(diasAno$nMes[diasAno$mes == mesFoco]),".png"),
        width = 95, height = 138, units = "mm", res = 600)
    print(tmp)
    dev.off()
}
   


### Folha por dia da agenda
# https://stackoverflow.com/questions/23807021/how-to-do-in-r-load-an-image-file-print-text-on-image-save-modified-image
#read file
# img<-readPNG("A6_dia_fichario.png")
img<-readPNG("A6_dia_fichario_4mm.png")

#get size
h<-dim(img)[1]
w<-dim(img)[2]

# set margins
par(mar=c(0,0,0,0), xpd=NA, mgp=c(0,0,0), oma=c(0,0,0,0), ann=F)

#i <- 1
mesFoco <- 4

# se o diretorio não existe, cria um diretorio
if(!dir.exists(paste0(sprintf("%02d", mesFoco),"_",mesesAno[mesFoco]))){
    dir.create(paste0(sprintf("%02d", mesFoco),"_",mesesAno[mesFoco]))
    }

diaFoco <- diasAno$dias[diasAno$mes == mesFoco]
for (i in diaFoco) {
    #open new file for output
    png(paste0(sprintf("%02d", mesFoco),"_",mesesAno[mesFoco],
               "/04_",mesFoco,"-", diasAno$dia[i],".png"), 
        width=w, height=h)
    
    # open a new plot
    plot.new()
    plot.window(xlim = c(0,105), ylim = c(0,148))
    
    #fill plot with image
    usr<-par("usr")    
    rasterImage(img, usr[1], usr[3], usr[2], usr[4])
    
    #add text
    text(x = 53, y = 146, diasAno$dia[i], cex=10, col="#555")
    text(x = 61, y = 146, diasAno$nMes[i], cex=6, col="#555")
    text(x = 44, y = 146, diasAno$sgls[i], cex=6, col="#555")
    text(x = 96, y = 146, diasAno$atvdds[i], cex=3, col="#555",adj = c(1,0.5))
    # fase da lua
    lua <- suncalc::getMoonIllumination(date = as.Date(diasAno$dataAno[i]), #Sys.Date(), 
                                        keep = c("fraction", "phase", "angle"))
    lua <- paste0("Lua: ",round(lua$fraction,2))
    text(x = 12, y = 145, lua, cex=3, col="#555")
    
    #close image
    dev.off()
}


