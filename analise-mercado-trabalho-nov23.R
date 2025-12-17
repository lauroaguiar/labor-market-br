#########TRABALHO FINAL MACRO APLICADA - MERCADO DE TRABALHO#########

# Pacotes que vamos utilizar
pkg <- c("tidyverse",
         "sidrar",
         "rbcb",
         "ipeadatar",
         "mFilter")
install.packages("dynlm")
library(dynlm)



# Descomente a linha abaixo para instalar os pacotes caso ainda não o tenha feito
lapply(pkg,install.packages)
# Carregando os pacotes
lapply(pkg,library,character.only=T)



desocup <- sidrar::get_sidra(api="/t/6381/n1/all/v/4099/p/all/d/v4099%201") %>% 
  select(10,5) %>% 
  set_names("date","value") %>% 
  mutate(date = paste0(date,"01"),
         date = ymd(date),
         value = value/100)

# Taxa de desemprego
desocup %>% 
  ggplot(aes(x=date,y=value)) +
  geom_line() +
  theme_bw() +
  scale_y_continuous(labels=scales::percent) +
  labs(title = 'Taxa de Desemprego')

# Variação percentual na taxa de desemprego
desocup %>% 
  mutate(value = (value - lag(value,12))*100) %>% 
  ggplot(aes(x=date,y=value)) +
  geom_line() +
  theme_bw() +
  scale_y_continuous(labels=scales::number_format(suffix="p.p")) +
  geom_hline(yintercept = 0) + 
  labs(title = 'Variação Percentual na Taxa de Desemprego')


# Filtrar os dados apenas para setembro de cada ano desde 2029
desocup_setembro <- desocup %>%
  filter(month(date) == 9 & year(date) >= 2019) %>%
  mutate(month_year = paste(month(date, label = TRUE), year(date)))

# Gráfico de barras para a taxa de desemprego em setembro de cada ano
ggplot(desocup_setembro, aes(x = month_year, y = value)) +
  geom_bar(stat = "identity", fill = "black", color = "black") +
  geom_text(aes(label = scales::percent(value), y = value), vjust = -0.5, size = 3) +
  theme_bw() +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Taxa de Desemprego",
    x = "Mês e Ano",
    y = "Taxa de Desemprego"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.major = element_blank(),  # Remove linhas de grade principais
    panel.grid.minor = element_blank()   # Remove linhas de grade secundárias
  )


ts <- ts(desocup$value,start=c(2012,3),freq=12)

dynlm <- dynlm(ts ~ season(ts))

desocup_sa <- residuals(dynlm) + mean(fitted(dynlm))

desocup <- desocup %>% 
  mutate(value2=desocup_sa)

desocup %>% 
  ggplot(aes(date,value,color="Original")) +
  geom_line() +
  geom_line(aes(y=value2,color="Ajuste Sazonal")) +
  scale_color_manual(values=c("Original" = "red", "Ajuste Sazonal" = "blue")) +
  theme_bw() +
  scale_y_continuous(labels=scales::percent) + 
  labs(title = "Taxa de Desocupação")

#Comentário: A taxa de desocupação (desemprego) é calculada pela divisão (Pessoas desempregadas/Força de Trabalho)
#É o indicador mais importante sobre o mercado de trabalho
#Como essa variável tem um alto grau de sazonalidade, dessazonalizamos a série


#Taxa de participação na força de trabalho, na semana de referência, das pessoas de 14 
#anos ou mais de idade (%):   

### Taxa de participação no mercado de trabalho. 

tx_pcp <- get_sidra(api="/t/5944/n1/all/v/4096/p/all/d/v4096%201") %>% 
  select(10,5) %>% 
  set_names("date","value") %>% 
  mutate(date = paste0(date,"01"),
         date = ymd(date),
         value = value/100) 

tx_pcp %>% 
  ggplot(aes(x=date,y=value)) +
  geom_line() +
  scale_y_continuous(labels=scales::percent) +
  theme_bw() + 
  labs(title = 'Taxa de Participação no Mercado de Trabalho')

# Variação percentual na taxa de participação no mercado de trabalho
tx_pcp %>% 
  mutate(value = (value - lag(value,12))*100) %>% 
  ggplot(aes(x=date,y=value)) +
  geom_line() +
  scale_y_continuous(labels=scales::number_format(suffix="p.p")) +
  theme_bw() +
  labs(title = 'Variação Percentual na Taxa de Participação no Mercado de Trabalho')

ocup <- get_sidra(api="/t/6320/n1/all/v/4090/p/last%201/c11913/31722,31723,31724,31727,31731,96165,96170,96171") %>% 
  select(10,5,13) %>% 
  set_names("date","value","id") %>% 
  mutate(date = paste0(date,"01"),
         date=ymd(date),
         total = 99653)

ocup %>% 
  mutate(value=value/total) %>% 
  filter(id != "Total") %>% 
  arrange(desc(value)) %>% 
  ggplot(aes(x = reorder(id,value),value,fill="blue")) +
  geom_bar(stat="identity") +
  scale_y_continuous(labels=scales::percent)+
  coord_flip() +
  labs(x="",
       y="") +
  theme(legend.position = "none") +
  labs(title = 'Taxa de Ocupação')
  

rend <- get_sidra(api="/t/6387/n1/all/v/5935/p/all") %>% 
  select(10,5) %>% 
  set_names("date","value") %>% 
  mutate(date=paste0(date,"01"),
         date=ymd(date))

rend %>% 
  ggplot(aes(x=date,y=value)) +
  geom_line() +
  scale_y_continuous(labels=scales::dollar_format(prefix = "R$")) +
  theme_bw() +
  labs(y="",
       x="") + 
  labs(title = 'Renda')

rend %>% 
  mutate(value=value/lag(value,12)-1) %>% 
  ggplot(aes(x=date,y=value)) +
  geom_line() +
  scale_y_continuous(labels=scales::percent) +
  theme_bw() +
  labs(y="",
       x="") + 
  labs(title = 'Variação Percentual na Renda')

ts <- ts(rend$value,start=c(2012,3),freq=12)

dynlm <- dynlm(ts ~ season(ts))

rend_sa <- residuals(dynlm) + mean(fitted(dynlm))

rend <- rend %>% 
  mutate(value2=rend_sa)

rend %>% 
  ggplot(aes(date,value,color="Original")) +
  geom_line() +
  geom_line(aes(y=value2,color="Ajuste Sazonal")) +
  scale_color_manual(values=c("Original" = "red", "Ajuste Sazonal" = "blue")) +
  theme_bw() +
  scale_y_continuous(labels=scales::dollar_format(prefix = "R$")) +
  labs(title = 'Renda com ajuste sazonal')



### Coletando outras variáveis que seram analisadas 

names <- c('julho/20', 'julho/19', 'Variação (%)')
ultima <- as.Date('2023-09-01')
times = seq(as.Date('2019-04-01'), ultima, 
            by='month')
install.packages("plyr")
install.packages("stargazer")
install.packages("reshape2")
install.packages("ggplot2")
library(ggplot2)
library(forecast)
library(stargazer)
library(ggplot2)
library(sidrar)
library(scales)
library(gridExtra)
library(reshape2)
library(xts)
library(plyr)


### Coletar dados no SIDRA IBGE
populacao = get_sidra(api='/t/6022/n1/all/v/606/p/all')$Valor
t1 = get_sidra(api='/t/6318/n1/all/v/1641/p/all/c629/all')
po = get_sidra(api='/t/6320/n1/all/v/4090/p/all/c11913/allxt')
po2 = get_sidra(api='/t/6323/n1/all/v/4090/p/all')
renda = get_sidra(api='/t/6390/n1/all/v/5929,5933/p/all')
massa = get_sidra(api='/t/6392/n1/all/v/6288,6293/p/all')
## Obter séries individuais (pode ser mais rápido)
pia = t1$Valor[t1$`Condição em relação à força de trabalho e condição de ocupação (Código)`==32385]
pea = t1$Valor[t1$`Condição em relação à força de trabalho e condição de ocupação (Código)`==32386]
ocupada = t1$Valor[t1$`Condição em relação à força de trabalho e condição de ocupação (Código)`==32387]
desocupada = t1$Valor[t1$`Condição em relação à força de trabalho e condição de ocupação (Código)`==32446]
pnea = t1$Valor[t1$`Condição em relação à força de trabalho e condição de ocupação (Código)`==32447]
carteira = po$Valor[po$`Posição na ocupação e categoria do emprego no trabalho principal (Código)`=='31722']
scarteira = po$Valor[po$`Posição na ocupação e categoria do emprego no trabalho principal (Código)`=='31723']
domestico = po$Valor[po$`Posição na ocupação e categoria do emprego no trabalho principal (Código)`=='31724']
publico = po$Valor[po$`Posição na ocupação e categoria do emprego no trabalho principal (Código)`=='31727']
empregador = po$Valor[po$`Posição na ocupação e categoria do emprego no trabalho principal (Código)`=='96170']
cpropria = po$Valor[po$`Posição na ocupação e categoria do emprego no trabalho principal (Código)`=='96171']
tfa = po$Valor[po$`Posição na ocupação e categoria do emprego no trabalho principal (Código)`=='31731']
agro = po2$Valor[po2$`Grupamento de atividades no trabalho principal - PNADC (Código)`==33357]
ind = po2$Valor[po2$`Grupamento de atividades no trabalho principal - PNADC (Código)`==33358]
const = po2$Valor[po2$`Grupamento de atividades no trabalho principal - PNADC (Código)`==33360]
comercio = po2$Valor[po2$`Grupamento de atividades no trabalho principal - PNADC (Código)`==33361]
transporte = po2$Valor[po2$`Grupamento de atividades no trabalho principal - PNADC (Código)`==33362]
alojamento = po2$Valor[po2$`Grupamento de atividades no trabalho principal - PNADC (Código)`==33363]
informacao = po2$Valor[po2$`Grupamento de atividades no trabalho principal - PNADC (Código)`==33364]
admpub = po2$Valor[po2$`Grupamento de atividades no trabalho principal - PNADC (Código)`==39325]
outserv = po2$Valor[po2$`Grupamento de atividades no trabalho principal - PNADC (Código)`==33367]
servdom = po2$Valor[po2$`Grupamento de atividades no trabalho principal - PNADC (Código)`==33368]
rendanominal = renda$Valor[renda$`Variável (Código)`==5929]
rendareal = renda$Valor[renda$`Variável (Código)`==5933]
massanominal = massa$Valor[massa$`Variável (Código)`==6288]
massareal = massa$Valor[massa$`Variável (Código)`==6293]

#Juntando todos os dados em forma de um dataframe com base temporal
dados.df<-cbind(populacao,pia,pea,ocupada,desocupada,
                pnea,carteira,scarteira,
                domestico,publico,empregador,
                cpropria,tfa,rendanominal,
                rendareal,massanominal,massareal)
data = dados.df
# dados iniciam em jan-fev-mar 2012 - trimestres moveis mensais
pnadcm = ts(data, start=c(2012,03), freq=12)
colnames(pnadcm) <- c('População', 'PIA', 'PEA', 'PO', "PD",
                      'PNEA', 'Carteira', 'Sem Carteira',
                      'Doméstico','Público', 'Empregador', 
                      'Conta Própria','TFA', 'Renda Nominal', 
                      'Renda Real', 'Massa Nominal', 'Massa Real')


##POPULAÇÃO DESOCUPADA (PDO)
desemprego = data.frame(time=times,
                        pd=tail(pnadcm[,5],length(times)))

ggplot(desemprego, aes(x=time, y=pd/1000))+
  geom_line(size=.8, colour='blue')+
  scale_x_date(breaks = date_breaks("1 months"),
               labels = date_format("%b/%Y"))+
  theme(axis.text.x=element_text(angle=45, hjust=1))+
  geom_point(size=9, shape=21, colour="green", fill="green")+
  geom_text(aes(label=round(pd/1000,2)), size=2.1, 
            hjust=0.5, vjust=0.5, shape=21, colour="black")+
  xlab('')+ylab('milhões de pessoas')+
  labs(title='População Desocupada na PNAD Contínua',
       subtitle = "Brasil, Fev./2019-Set./2023",
       caption = "Fonte: dados básicos do SIDRA-IBGE")


desemprego_filtrado <- desemprego %>%
  filter(time >= as.Date("2022-01-01"))

# Definindo a cor azul no tom #091657
tom_azul <- rgb(9, 22, 87, maxColorValue = 255)

ggplot(desemprego_filtrado, aes(x = time, y = pd / 1000)) +
  geom_line(size = 0.8, colour = tom_azul) +
  scale_x_date(breaks = date_breaks("1 months"), labels = date_format("%b/%Y")) +
  theme_bw() +  # Define o tema com fundo branco
  theme(panel.background = element_rect(fill = "white")) +  
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  geom_point(size = 15, shape = 21, colour = tom_azul, fill = tom_azul) + 
  geom_text(aes(label = round(pd / 1000, 2)), size = 4, hjust = 0.5, vjust = 0.5, shape = 21, colour = "white") + 
  xlab('') + ylab('milhões de pessoas') +
  labs(title = 'População Desocupada na PNAD Contínua',
       subtitle = "Brasil, Fev./2022-Set./2023",
       caption = "Fonte: dados básicos do SIDRA-IBGE")



##POPULAÇÃO ECONOMICAMENTE ATIVA (PEA)
pop_e_a <- data.frame(time = times, pea = tail(pnadcm[,3], length(times)))

# Definindo a cor azul no tom #091657
tom_azul <- rgb(9, 22, 87, maxColorValue = 255)

ggplot(pop_e_a, aes(x = time, y = pea / 1000)) +
  geom_line(size = 0.8, colour = 'black') +
  scale_x_date(breaks = date_breaks("1 months"), labels = date_format("%b/%Y")) +
  theme_bw() +  # Define o tema com fundo branco
  theme(panel.background = element_rect(fill = "white")) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  geom_point(size = 9, shape = 21, colour = tom_azul, fill = tom_azul) +
  geom_text(aes(label = format(round(pea / 1000), nsmall = 0)), size = 2.1, hjust = 0.5, vjust = 0.5, shape = 21, colour = "white") + 
  xlab('') + ylab('milhões de pessoas') +
  labs(title = 'População Economicamente Ativa na PNAD Contínua')



#Análise do Gráfico: É possível perceber que a População Economicamente Ativa (PEA) apresentou uma
#queda drástica no início da pandemia, indo de 107 milhões de pessoas para 96 milhões
#É importante entender os motivos


## RENDA NOMINAL MENSAL
renda.df = data.frame(time=times,
                      renda_nom=as.numeric(tail(pnadcm[,14],length(times))),
                      renda_real=as.numeric(tail(pnadcm[,15],length(times))))

ggplot(renda.df, aes(x=time, y=renda_nom))+
  geom_line(size=.8, colour='blue')+
  scale_x_date(breaks = date_breaks("1 months"),
               labels = date_format("%b/%Y"))+
  theme(axis.text.x=element_text(angle=45, hjust=1))+
  geom_point(size=9, shape=21, colour="green", fill="green")+
  geom_text(aes(label=round(renda_nom,2)), size=2.1, 
            hjust=0.5, vjust=0.5, shape=21, colour="black")+
  xlab('')+ylab('renda')+
  labs(title='Renda Nominal mensal na PNAD Contínua',
       subtitle = "Brasil, Abr./2019-Set./2023",
       caption = "Fonte: dados básicos do SIDRA-IBGE")

## RENDA REAL MENSAL
ggplot(renda.df, aes(x=time, y=renda_real))+
  geom_line(size=.8, colour='red')+
  scale_x_date(breaks = date_breaks("1 months"),
               labels = date_format("%b/%Y"))+
  theme(axis.text.x=element_text(angle=45, hjust=1))+
  geom_point(size=9, shape=21, colour="green", fill="green")+
  geom_text(aes(label=round(renda_real,2)), size=2.1, 
            hjust=0.5, vjust=0.5, shape=21, colour="black")+
  xlab('')+ylab('renda')+
  labs(title='Renda Real mensal na PNAD Contínua',
       subtitle = "Brasil, Abr./2019-Set./2023",
       caption = "Fonte: dados básicos do SIDRA-IBGE")

## Comparando as duas rendas

# Criar o gráfico para a renda nominal
plot_renda <- ggplot(renda.df, aes(x = time)) +
  geom_line(aes(y = renda_nom, colour = 'Renda Nominal'), size = 0.8) +
  geom_text(aes(x = time, y = renda_nom, label = round(renda_nom, 2), colour = 'Renda Nominal'),
            size = 2.1, hjust = 0.5, vjust = 0.5) +
  scale_x_date(breaks = date_breaks("1 months"), labels = date_format("%b/%Y")) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  xlab('') + ylab('renda') +
  labs(title = 'Renda Nominal e Real Mensal na PNAD Contínua',
       subtitle = 'Brasil, Abr./2019-Set./2023',
       caption = 'Fonte: dados básicos do SIDRA-IBGE')


# Criar o gráfico para a renda nominal e real
plot_renda <- ggplot(renda.df, aes(x = time)) +
  geom_line(aes(y = renda_nom, colour = 'Renda Nominal'), size = 0.8) +
  geom_line(aes(y = renda_real, colour = 'Renda Real'), size = 0.8) +
  scale_x_date(breaks = date_breaks("1 year"), labels = function(x) format(x, "%Y")) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  xlab('') + ylab('renda') +
  labs(title = 'Renda Nominal e Real Mensal na PNAD Contínua (Reais)',
       subtitle = 'Brasil, Abr./2019-Set./2023',
       caption = 'Fonte: dados básicos do SIDRA-IBGE') +
  scale_color_manual(values = c('Renda Nominal' = 'blue', 'Renda Real' = 'red')) +
  labs(colour = "Tipo de Renda") +
  theme_bw() +
  theme(panel.background = element_rect(fill = "white"))

# Exibir o gráfico
print(plot_renda)


#Interpretação: A renda nominal e a renda real convergem para o mesmo ponto 


####ANÁLISE DE HORAS TRABALHADAS
install.packages("zoo")
library(zoo)


#horas efetivamente trabalhadas por sexo
horas_sexo = get_sidra(api = "/t/6371/n1/all/n3/all/v/8188/p/all/c2/all/d/v8188%201")


horas_sexo_df = horas_sexo %>%
  mutate(data = as.yearqtr(`Trimestre (Código)`, 
                           format='%Y%q')) %>%
  select(data, `Brasil e Unidade da Federação`, Valor, Sexo) %>% 
  filter(`Brasil e Unidade da Federação` == "Brasil") %>% 
  group_by(data)

ggplot(horas_sexo_df, aes(x = data, y = Valor, color = Sexo)) +
  geom_line(aes(linetype = Sexo)) +
  geom_point() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(size = 12, face = 'bold', hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5),
    panel.background = element_rect(fill = "white")  # Define o plano de fundo como branco
  ) +
  scale_x_yearqtr(
    breaks = pretty_breaks(n = 8),
    format = "%YQ%q"
  ) +
  labs(
    x = 'Período',
    y = 'Horas',
    title = 'Horas Habitualmente Trabalhadas',
    subtitle = 'Todos os Trabalhos - Brasil',
    caption = 'Dados extraídos da PNADc - Trimestral - IBGE'
  )


#horas efetivamente trabalhadas por idade
horas_idade = get_sidra(api = "/t/6372/n1/all/n3/all/v/8188/p/all/c58/all/d/v8188%201")

horas_idade_df = horas_idade %>%
  mutate(data = as.yearqtr(`Trimestre (Código)`, 
                           format='%Y%q')) %>%
  select(data, `Brasil e Unidade da Federação`, Valor, `Grupo de idade`) %>% 
  filter(`Brasil e Unidade da Federação` == "Brasil") %>% 
  group_by(data)

ggplot(horas_idade_df, aes(x = data, y = Valor, color = `Grupo de idade`)) +
  geom_line(aes(linetype = `Grupo de idade`)) +
  geom_point() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(size = 12, face = 'bold', hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5),
    panel.background = element_rect(fill = "white")  # Define o plano de fundo como branco
  ) +
  scale_x_yearqtr(
    breaks = pretty_breaks(n = 8),
    format = "%YQ%q"
  ) +
  labs(
    x = 'Período',
    y = 'Horas',
    title = 'Horas Habitualmente Trabalhadas',
    subtitle = 'Todos os Trabalhos - Brasil',
    caption = 'Dados extraídos da PNADc - Trimestral - IBGE'
  )

#horas efetivamente trabalhadas por nível de escolaridade
horas_instrucao = get_sidra(api = "/t/6373/n1/all/n3/all/v/8186/p/all/c1568/all/d/v8186%201")

horas_instrucao_df = horas_instrucao %>%
  mutate(data = as.yearqtr(`Trimestre (Código)`, 
                           format='%Y%q')) %>%
  select(data, `Brasil e Unidade da Federação`, Valor, `Nível de instrução`) %>% 
  filter(`Brasil e Unidade da Federação` == "Brasil") %>% 
  group_by(data)

ggplot(horas_instrucao_df, aes(x = data, y = Valor, color = `Nível de instrução`)) +
  geom_line(aes(linetype = `Nível de instrução`)) +
  geom_point() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(size = 12, face = 'bold', hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5),
    panel.background = element_rect(fill = "white")  # Define o plano de fundo como branco
  ) +
  scale_x_yearqtr(
    breaks = pretty_breaks(n = 8),
    format = "%YQ%q"
  ) +
  labs(
    x = 'Período',
    y = 'Horas',
    title = 'Horas Habitualmente Trabalhadas',
    subtitle = 'Todos os Trabalhos - Brasil',
    caption = 'Dados extraídos da PNADc - Trimestral - IBGE'
  )


#Taxa de subocupação por insuficiência de horas trabalhadas, na semana de referência, 
#das pessoas de 14 anos ou mais de idade (% [jan-fev-mar 2012 a jul-ago-set 2015, out-nov-dez 2015 a jul-ago-set 2023])

pkg <- c("tidyverse",
         "sidrar",
         "rbcb",
         "ipeadatar",
         "mFilter")
install.packages("dynlm")
library(dynlm)


# Descomente a linha abaixo para instalar os pacotes caso ainda não o tenha feito
lapply(pkg,install.packages)
# Carregando os pacotes
lapply(pkg,library,character.only=T)


# Obter os dados e realizar manipulações
subocup <- sidrar::get_sidra(api="/t/6785/n1/all/v/9819/p/all/d/v9819%201") %>% 
  select(10, 5) %>% 
  set_names("date", "value") %>% 
  mutate(date = paste0(date, "01"),
         date = ymd(date),
         value = value / 100)

# Converta a coluna 'date' para um formato de data legível
subocup$date <- as.POSIXct(subocup$date, format = "%Y%m%d%H")

# Visualize as primeiras linhas da coluna 'date' para verificar a conversão
head(subocup$date)

ggplot(data = subocup , aes(x = date, y = value)) +
  geom_line() +
  labs(title = "Taxa de subocupação por insuficiência de horas trabalhadas",
       x = "Data",
       y = "Taxa (%)")


# Filtrar os dados somente a partir de 2019
subocup_1 <- subocup  %>%
  filter(year(date) >= 2021)

# Filtrar somente os valores de setembro de cada ano
setembro <- subocup_1 %>%
  filter(month(date) == 9)

# gráfico de linha com fundo branco e marcações somente em setembro (cor verde)
ggplot(data = subocup_1, aes(x = date, y = value)) +
  geom_line() +
  labs(title = "Taxa de subocupação por insuficiência de horas trabalhadas",
       x = "Data",
       y = "Taxa (%)") +
  theme_minimal() +
  theme(panel.background = element_rect(fill = "white")) +
  geom_text(data = setembro,
            aes(label = paste0(value * 100, "%"), x = date, y = value),
            color = "green", size = 3, hjust = -0.2, vjust = -0.5) +
  geom_point(data = setembro,
             color = "green", size = 3)

## Taxa composta de subutilização da força de trabalho, na semana de referência, 
#das pessoas de 14 anos ou mais de idade (%)

subutilizado <- sidrar::get_sidra(api="/t/6441/n1/all/v/4118/p/all/d/v4118%201") %>% 
  select(10, 5) %>% 
  set_names("date", "value") %>% 
  mutate(date = paste0(date, "01"),
         date = ymd(date),
         value = value / 100)
# Converta a coluna 'date' para um formato de data legível
subutilizado$date <- as.POSIXct(subutilizado$date, format = "%Y%m%d%H")

# Visualize as primeiras linhas da coluna 'date' para verificar a conversão
head(subutilizado$date)

# Filtrando os dados desde 2019
subutilizado_filtrado <- subutilizado %>%
  filter(year(date) >= 2019)

# Filtrando apenas os valores de setembro de cada ano
setembro <- subutilizado_filtrado %>%
  filter(month(date) == 9)

# Plotting do gráfico principal
ggplot(data = subutilizado_filtrado, aes(x = date, y = value)) +
  geom_line() +
  labs(title = "Taxa de Subutilização da Força de Trabalho",
       x = "Data",
       y = "Taxa (%)") +
  theme_minimal() +
  theme(panel.background = element_rect(fill = "white")) +
  
  # Adicionando os pontos verdes para valores de setembro
  geom_point(data = setembro, aes(x = date, y = value), color = "green", size = 3) +
  
  # Adicionando texto para valores de setembro
  geom_text(data = setembro, aes(label = paste0(value * 100, "%"), x = date, y = value),
            color = "green", size = 3, hjust = -0.5, vjust = -0.5)


############### Análise de variáveis exógenas 

pkg <- c("tidyverse",
         "sidrar",
         "rbcb",
         "ipeadatar",
         "mFilter")
install.packages("dynlm")
library(dynlm)



# Descomente a linha abaixo para instalar os pacotes caso ainda não o tenha feito
lapply(pkg,install.packages)
# Carregando os pacotes
lapply(pkg,library,character.only=T)


pnadc <- rbcb::get_series(24369) %>%
  set_names('date','pnadc')%>%
  mutate(pnadc=pnadc/100)
desemprego <- rbcb::get_series(10777) %>%
  set_names('date','desemprego')%>%
  mutate(desemprego=desemprego/100)
ipca <- rbcb::get_series(433) %>%
  set_names ('date','ipca') %>%
  mutate(ipca=ipca/100)

###### IPCA

unemp <- rbcb::get_series(24369) %>%
  set_names(c('date','unemp')) %>%
  mutate(unemp = unemp / 100)


metrounemp <- rbcb::get_series(10777) %>%
  set_names(c('date','metrounemp')) %>%
  mutate(metrounemp = metrounemp / 100)

# Combine todas as séries temporais diretamente sem considerar apenas dezembro
unempc <- merge(unemp, metrounemp, all = TRUE)
data_inicio_unemp <- as.Date("2012-12-01")
unempc$unemp[unempc$date < data_inicio_unemp] <- unempc$metrounemp[unempc$date < data_inicio_unemp]
unempc <- unempc[, c("date", "unemp")]

# Série de inflação (IPCA)
ipca <- rbcb::get_series(433) %>%
  set_names(c('date', 'ipca'))

# Verifique o número de linhas em cada conjunto de dados
nrow_unempc <- nrow(unempc)
nrow_ipca <- nrow(ipca)

# Visualize a diferença no número de linhas
print(paste("Número de linhas em unempc:", nrow_unempc))
print(paste("Número de linhas em ipca:", nrow_ipca))


if (nrow_unempc != nrow_ipca) {
  min_rows <- min(nrow_unempc, nrow_ipca)
  unempc <- unempc[1:min_rows, ]
  ipca <- ipca[1:min_rows, ]
}

# Combine as séries de desemprego e inflação
db <- data.frame(Ano = unempc$date, UnemploymentRate = unempc$unemp, InflationRate = ipca$ipca)

ggplot(data = db, aes(x = UnemploymentRate, y = InflationRate)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  labs(x = "Unemployment Rate PNADC", y = "IPCA Monthly % var") +
  ggtitle("Relationship between Unemployment and Inflation") +
  theme_bw()


## Selic

# Importar a série da taxa SELIC
selic <- rbcb::get_series(4189) %>%
  set_names(c('date', 'selic'))

# Ajustar para ter o mesmo número de linhas que unempc
selic <- selic[1:nrow(unempc), ]

# Combinar dados de desemprego, inflação e SELIC
db <- data.frame(
  Ano = unempc$date,
  UnemploymentRate = unempc$unemp,
  SelicRate = selic$selic
)

# Adicionando uma pequena constante aos dados para evitar log(0)
db$UnemploymentRate <- log(db$UnemploymentRate + 0.001)
db$SelicRate <- log(db$SelicRate + 0.001)

ggplot(data = db, aes(x = UnemploymentRate, y = SelicRate)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +  
  labs(x = "Log(Unemployment Rate)", y = "Log(SELIC Rate)") +
  ggtitle("Relationship between Log(Unemployment) and Log(SELIC)") +
  theme_bw()  

### índice de atividade econômica

ibc <- c("ibc" = 24363)
ibc <- rbcb::get_series(ibc)

ibc_sa <- c("ibc_sa" = 24364)
ibc_sa <- rbcb::get_series(ibc_sa)

ibc <- merge(ibc,ibc_sa,by="date")

ibc_sa %>% 
  pivot_longer(-date, names_to='id', values_to="value") %>% 
  ggplot(aes(x=date,y=value)) +
  geom_line() +
  facet_wrap(~id) +
  labs(y="",
       x="") +
  theme_bw()
