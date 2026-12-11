########################
# Calendario
###############################################################################

install.packages("calendR")
library(calendR)
library(ggplot2)
library(png)
# https://r-coder.com/calendar-plot-r/

################################################################################
# 

# nomes dos dias da semana (e abreviações)
diasSemana <- data.frame(fullname = c("Sunday","Monday","Tuesday","Wednesday","Thursday","Friday","Saturday"),
                         sgl = c("do","2a","3a","4a","5a","6a","sa") )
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
diasAno$atvdds[c(grep(as.character(diaUm), diasAno$dataAno), # Confraternização Universal
                 grep(paste0(format(diaUm, format = "%Y"),"-03-04"), diasAno$dataAno), ### carnaval XXXX mudam todo ano
                 grep(paste0(format(diaUm, format = "%Y"),"-04-18"), diasAno$dataAno), ### Sexta-Feira Santa XXXX mudam todo ano
                 grep(paste0(format(diaUm, format = "%Y"),"-04-21"), diasAno$dataAno), # Tiradentes
                 grep(paste0(format(diaUm, format = "%Y"),"-05-01"), diasAno$dataAno), # dia do trabalho
                 grep(paste0(format(diaUm, format = "%Y"),"-07-09"), diasAno$dataAno), # feriado do estado de SP
                 grep(paste0(format(diaUm, format = "%Y"),"-08-15"), diasAno$dataAno), # aniversaria da cidade
                 grep(paste0(format(diaUm, format = "%Y"),"-09-07"), diasAno$dataAno), # Independência do Brasil
                 grep(paste0(format(diaUm, format = "%Y"),"-10-12"), diasAno$dataAno), # Dia de Nossa Sra.
                 grep(paste0(format(diaUm, format = "%Y"),"-11-02"), diasAno$dataAno), # Finados
                 grep(paste0(format(diaUm, format = "%Y"),"-11-15"), diasAno$dataAno), # proclamação da rep
                 grep(paste0(format(diaUm, format = "%Y"),"-11-20"), diasAno$dataAno), # Dia Nacional de Zumbi e da Consciência Negra
                 grep(paste0(format(diaUm, format = "%Y"),"-12-25"), diasAno$dataAno))] <- "Feriado"

cores.atvdds <- data.frame(atvdds = c("Feriado"),
                           crs = c("#ff0202"))
row.names(cores.atvdds) <- cores.atvdds$atvdds
cores <- rep(NA, diasDoAno)
cores <-  cores.atvdds[diasAno$atvdds, 2]
diasAno <- data.frame(diasAno, cores)


# calendario do mes
mesFoco <- 09
special <- rep(NA, length(diasAno$dia[diasAno$mes == mesFoco]))
special[diasAno$dia[diasAno$mes == mesFoco & diasAno$sgls == "sa"]] <- "fds"
special[diasAno$dia[diasAno$mes == mesFoco & diasAno$sgls == "do"]] <- "fds"
special[diasAno$dia[diasAno$mes == mesFoco & diasAno$atvdds == "Feriado"]] <- "feriado"
if (all(is.na(special[diasAno$dia[diasAno$mes == mesFoco & diasAno$atvdds == "Feriado"]]))){
    cr.special <- c("#b0e9fc")
}else{
    cr.special <- c("#b0e9fc","#b0e9fc")
}

png(filename= paste0("C:/Users/PC-BNR/Pictures/calendario/mes_",
                     unique(diasAno$nMes[diasAno$mes == mesFoco]),".png"),
    bg = "transparent",
    width = 21, height = 15, units = "cm", res = 300)
if (all(is.na(diasAno$atvdds[diasAno$mes == mesFoco]))){
    calendR(
        year = format(diaUm, format = "%Y"), month = mesFoco,
        start = "S",
        special.days = special,
        special.col = cr.special,
        low.col = "white",
        weeknames = diasSemana$sgl[2:8],
        title = compl.mesesAno[mesFoco],
        lunar = T,
        lunar.size = 2
    )    
}else{
    at.txt <- na.omit(diasAno$atvdds[diasAno$mes == mesFoco])
    ps.txt <- diasAno$dia[!is.na(diasAno$atvdds) & diasAno$mes == mesFoco]
    cr.txt <- diasAno$cores[diasAno$mes == mesFoco]
    calendR(
        year = format(diaUm, format = "%Y"), month = mesFoco,
        start = "S",
        special.days = special,
        special.col = cr.special,
        text = at.txt, 
        text.pos = ps.txt,      
        text.size = 4.5,             
        text.col = cr.txt,
        low.col = "white",
        weeknames = diasSemana$sgl[2:8],
        title = compl.mesesAno[mesFoco],
        lunar = T,
        lunar.size = 2
    )
}
dev.off()


horas <- seq(8,8+14,1)
hManha <- horas[1:5]
hTarde <- horas[6:10]
hNoite <- horas[11:15]

ggplot(aes(1:10,1:10))
