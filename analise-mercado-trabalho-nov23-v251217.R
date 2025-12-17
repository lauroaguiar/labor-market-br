# -----------------------------------------------------------------------------
# TRABALHO FINAL MACRO APLICADA - MERCADO DE TRABALHO
# -----------------------------------------------------------------------------

# =============================================================================
# 1. CONFIGURAÇÃO INICIAL E PACOTES
# =============================================================================

# Lista de pacotes necessários
pkg <- c(
  "tidyverse",  # Inclui ggplot2, dplyr, readr, etc.
  "sidrar",     # Dados do IBGE/SIDRA
  "rbcb",       # Dados do Banco Central
  "ipeadatar",  # Dados do IPEA
  "mFilter",    # Filtros de séries temporais
  "dynlm",      # Modelos dinâmicos lineares
  "scales",     # Formatação de eixos
  "lubridate",  # Manipulação de datas
  "zoo",        # Séries temporais irregulares/trimestrais
  "forecast",   # Previsões e séries temporais
  "stargazer",  # Tabelas de regressão
  "gridExtra",  # Arranjo de gráficos
  "reshape2",   # Manipulação de formatos de dados
  "plyr"        # Manipulação de dados (Carregado antes do dplyr/tidyverse para evitar conflitos)
)

# Instalação e carregamento seguro
# install.packages(pkg) # Descomente se precisar instalar
invisible(lapply(pkg, library, character.only = TRUE))

# Definição de Tema Padrão para os Gráficos (Estética Unificada)
theme_default <- theme_bw() +
  theme(
    panel.background = element_rect(fill = "white"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# Definição de Cores Padrão
cor_azul_escuro <- rgb(9, 22, 87, maxColorValue = 255)

# =============================================================================
# 2. TAXA DE DESEMPREGO (SIDRA)
# =============================================================================

# 2.1. Coleta e Tratamento
desocup <- sidrar::get_sidra(api = "/t/6381/n1/all/v/4099/p/all/d/v4099%201") %>% 
  select(10, 5) %>% 
  set_names("date", "value") %>% 
  mutate(
    date = ymd(paste0(date, "01")),
    value = value / 100
  )

# 2.2. Gráfico: Taxa de Desemprego (Série Histórica)
desocup %>% 
  ggplot(aes(x = date, y = value)) +
  geom_line() +
  scale_y_continuous(labels = scales::percent) +
  labs(title = 'Taxa de Desemprego', x = "", y = "") +
  theme_default

# 2.3. Gráfico: Variação Percentual (YoY)
desocup %>% 
  mutate(value = (value - lag(value, 12)) * 100) %>% 
  ggplot(aes(x = date, y = value)) +
  geom_line() +
  geom_hline(yintercept = 0) + 
  scale_y_continuous(labels = scales::number_format(suffix = "p.p")) +
  labs(title = 'Variação Percentual na Taxa de Desemprego', x = "", y = "") +
  theme_default

# 2.4. Gráfico: Comparativo Setembro (Barras)
desocup_setembro <- desocup %>%
  filter(month(date) == 9 & year(date) >= 2019) %>%
  mutate(month_year = paste(month(date, label = TRUE), year(date)))

ggplot(desocup_setembro, aes(x = month_year, y = value)) +
  geom_bar(stat = "identity", fill = "black", color = "black") +
  geom_text(aes(label = scales::percent(value), y = value), vjust = -0.5, size = 3) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Taxa de Desemprego (Setembro)",
    x = "Mês e Ano",
    y = "Taxa de Desemprego"
  ) +
  theme_default

# 2.5. Ajuste Sazonal
ts_desocup <- ts(desocup$value, start = c(2012, 3), freq = 12)
modelo_dynlm <- dynlm(ts_desocup ~ season(ts_desocup))
desocup_sa <- residuals(modelo_dynlm) + mean(fitted(modelo_dynlm))

desocup <- desocup %>% mutate(value2 = desocup_sa)

desocup %>% 
  ggplot(aes(date, value, color = "Original")) +
  geom_line() +
  geom_line(aes(y = value2, color = "Ajuste Sazonal")) +
  scale_color_manual(values = c("Original" = "red", "Ajuste Sazonal" = "blue")) +
  scale_y_continuous(labels = scales::percent) + 
  labs(title = "Taxa de Desocupação c/ Ajuste Sazonal", x = "", y = "", color = "") +
  theme_default

# =============================================================================
# 3. PARTICIPAÇÃO NA FORÇA DE TRABALHO E OCUPAÇÃO
# =============================================================================

# 3.1. Taxa de Participação
tx_pcp <- get_sidra(api = "/t/5944/n1/all/v/4096/p/all/d/v4096%201") %>% 
  select(10, 5) %>% 
  set_names("date", "value") %>% 
  mutate(
    date = ymd(paste0(date, "01")),
    value = value / 100
  ) 

# Gráfico Nível
tx_pcp %>% 
  ggplot(aes(x = date, y = value)) +
  geom_line() +
  scale_y_continuous(labels = scales::percent) +
  labs(title = 'Taxa de Participação no Mercado de Trabalho', x = "", y = "") +
  theme_default

# Gráfico Variação
tx_pcp %>% 
  mutate(value = (value - lag(value, 12)) * 100) %>% 
  ggplot(aes(x = date, y = value)) +
  geom_line() +
  scale_y_continuous(labels = scales::number_format(suffix = "p.p")) +
  labs(title = 'Variação Percentual na Taxa de Participação', x = "", y = "") +
  theme_default

# 3.2. Taxa de Ocupação por Categoria
ocup <- get_sidra(api = "/t/6320/n1/all/v/4090/p/last%201/c11913/31722,31723,31724,31727,31731,96165,96170,96171") %>% 
  select(10, 5, 13) %>% 
  set_names("date", "value", "id") %>% 
  mutate(
    date = ymd(paste0(date, "01")),
    total = 99653
  )

ocup %>% 
  mutate(value = value / total) %>% 
  filter(id != "Total") %>% 
  arrange(desc(value)) %>% 
  ggplot(aes(x = reorder(id, value), value, fill = "blue")) +
  geom_bar(stat = "identity") +
  scale_y_continuous(labels = scales::percent) +
  coord_flip() +
  labs(title = 'Taxa de Ocupação por Categoria', x = "", y = "") +
  theme_default +
  theme(legend.position = "none")

# =============================================================================
# 4. RENDA
# =============================================================================

# 4.1. Coleta
rend <- get_sidra(api = "/t/6387/n1/all/v/5935/p/all") %>% 
  select(10, 5) %>% 
  set_names("date", "value") %>% 
  mutate(date = ymd(paste0(date, "01")))

# 4.2. Gráficos Renda
# Nível
rend %>% 
  ggplot(aes(x = date, y = value)) +
  geom_line() +
  scale_y_continuous(labels = scales::dollar_format(prefix = "R$")) +
  labs(title = 'Renda Média', x = "", y = "") +
  theme_default

# Variação
rend %>% 
  mutate(value = value / lag(value, 12) - 1) %>% 
  ggplot(aes(x = date, y = value)) +
  geom_line() +
  scale_y_continuous(labels = scales::percent) +
  labs(title = 'Variação Percentual na Renda', x = "", y = "") +
  theme_default

# 4.3. Ajuste Sazonal Renda
ts_rend <- ts(rend$value, start = c(2012, 3), freq = 12)
modelo_rend <- dynlm(ts_rend ~ season(ts_rend))
rend_sa <- residuals(modelo_rend) + mean(fitted(modelo_rend))

rend <- rend %>% mutate(value2 = rend_sa)

rend %>% 
  ggplot(aes(date, value, color = "Original")) +
  geom_line() +
  geom_line(aes(y = value2, color = "Ajuste Sazonal")) +
  scale_color_manual(values = c("Original" = "red", "Ajuste Sazonal" = "blue")) +
  scale_y_continuous(labels = scales::dollar_format(prefix = "R$")) +
  labs(title = 'Renda com ajuste sazonal', x = "", y = "", color = "") +
  theme_default

# =============================================================================
# 5. ANÁLISE DETALHADA PNAD CONTÍNUA (AGREGADOS)
# =============================================================================

# 5.1. Coleta de Múltiplas Séries
# Nota: Mantendo a lógica original de extração
populacao  <- get_sidra(api='/t/6022/n1/all/v/606/p/all')$Valor
t1         <- get_sidra(api='/t/6318/n1/all/v/1641/p/all/c629/all')
po         <- get_sidra(api='/t/6320/n1/all/v/4090/p/all/c11913/allxt')
po2        <- get_sidra(api='/t/6323/n1/all/v/4090/p/all')
renda      <- get_sidra(api='/t/6390/n1/all/v/5929,5933/p/all')
massa      <- get_sidra(api='/t/6392/n1/all/v/6288,6293/p/all')

# Filtros das séries (mantidos conforme original)
pia        <- t1$Valor[t1$`Condição em relação à força de trabalho e condição de ocupação (Código)`==32385]
pea        <- t1$Valor[t1$`Condição em relação à força de trabalho e condição de ocupação (Código)`==32386]
ocupada    <- t1$Valor[t1$`Condição em relação à força de trabalho e condição de ocupação (Código)`==32387]
desocupada <- t1$Valor[t1$`Condição em relação à força de trabalho e condição de ocupação (Código)`==32446]
pnea       <- t1$Valor[t1$`Condição em relação à força de trabalho e condição de ocupação (Código)`==32447]

# Categorias de ocupação
carteira   <- po$Valor[po$`Posição na ocupação e categoria do emprego no trabalho principal (Código)`=='31722']
scarteira  <- po$Valor[po$`Posição na ocupação e categoria do emprego no trabalho principal (Código)`=='31723']
domestico  <- po$Valor[po$`Posição na ocupação e categoria do emprego no trabalho principal (Código)`=='31724']
publico    <- po$Valor[po$`Posição na ocupação e categoria do emprego no trabalho principal (Código)`=='31727']
empregador <- po$Valor[po$`Posição na ocupação e categoria do emprego no trabalho principal (Código)`=='96170']
cpropria   <- po$Valor[po$`Posição na ocupação e categoria do emprego no trabalho principal (Código)`=='96171']
tfa        <- po$Valor[po$`Posição na ocupação e categoria do emprego no trabalho principal (Código)`=='31731']

# Renda e Massa
rendanominal <- renda$Valor[renda$`Variável (Código)`==5929]
rendareal    <- renda$Valor[renda$`Variável (Código)`==5933]
massanominal <- massa$Valor[massa$`Variável (Código)`==6288]
massareal    <- massa$Valor[massa$`Variável (Código)`==6293]

# 5.2. Criação do Dataframe Unificado
dados.df <- cbind(populacao, pia, pea, ocupada, desocupada, pnea, carteira, scarteira,
                  domestico, publico, empregador, cpropria, tfa, rendanominal,
                  rendareal, massanominal, massareal)

# Criando Série Temporal (Trimestres móveis mensais iniciados em mar/2012)
pnadcm <- ts(dados.df, start = c(2012, 03), freq = 12)
colnames(pnadcm) <- c('População', 'PIA', 'PEA', 'PO', "PD",
                      'PNEA', 'Carteira', 'Sem Carteira',
                      'Doméstico', 'Público', 'Empregador', 
                      'Conta Própria', 'TFA', 'Renda Nominal', 
                      'Renda Real', 'Massa Nominal', 'Massa Real')

# Configuração de datas para os plots
ultima <- as.Date('2023-09-01')
times <- seq(as.Date('2012-03-01'), by = 'month', length.out = nrow(dados.df))
# Ajuste conforme o original (embora o original usasse datas hardcoded '2019-04-01' que pareciam cortar dados)
# Vou manter a lógica do original para 'desemprego' usar 'times'
times_plot <- seq(as.Date('2019-04-01'), ultima, by='month')

# 5.3. População Desocupada (Gráficos Detalhados)
desemprego_df <- data.frame(time = times_plot, 
                            pd = tail(pnadcm[,5], length(times_plot)))

# Gráfico Geral
ggplot(desemprego_df, aes(x = time, y = pd/1000)) +
  geom_line(linewidth = 0.8, colour = 'blue') +
  scale_x_date(breaks = date_breaks("1 months"), labels = date_format("%b/%Y")) +
  geom_point(size = 9, shape = 21, colour = "green", fill = "green") +
  geom_text(aes(label = round(pd/1000, 2)), size = 2.1, colour = "black") +
  labs(title = 'População Desocupada na PNAD Contínua',
       subtitle = "Brasil, Fev./2019-Set./2023",
       caption = "Fonte: dados básicos do SIDRA-IBGE",
       x = '', y = 'milhões de pessoas') +
  theme_default

# Gráfico Filtrado (>= 2022)
desemprego_filtrado <- desemprego_df %>% filter(time >= as.Date("2022-01-01"))

ggplot(desemprego_filtrado, aes(x = time, y = pd / 1000)) +
  geom_line(linewidth = 0.8, colour = cor_azul_escuro) +
  scale_x_date(breaks = date_breaks("1 months"), labels = date_format("%b/%Y")) +
  geom_point(size = 15, shape = 21, colour = cor_azul_escuro, fill = cor_azul_escuro) +
  geom_text(aes(label = round(pd / 1000, 2)), size = 4, colour = "white") +
  labs(title = 'População Desocupada (Recorte Recente)',
       subtitle = "Brasil, Fev./2022-Set./2023",
       caption = "Fonte: dados básicos do SIDRA-IBGE",
       x = '', y = 'milhões de pessoas') +
  theme_default

# 5.4. População Economicamente Ativa (PEA)
pop_e_a <- data.frame(time = times_plot, pea = tail(pnadcm[,3], length(times_plot)))

ggplot(pop_e_a, aes(x = time, y = pea / 1000)) +
  geom_line(linewidth = 0.8, colour = 'black') +
  scale_x_date(breaks = date_breaks("1 months"), labels = date_format("%b/%Y")) +
  geom_point(size = 9, shape = 21, colour = cor_azul_escuro, fill = cor_azul_escuro) +
  geom_text(aes(label = format(round(pea / 1000), nsmall = 0)), size = 2.1, colour = "white") +
  labs(title = 'População Economicamente Ativa', x = '', y = 'milhões de pessoas') +
  theme_default

# 5.5. Renda Nominal vs Real
renda_df <- data.frame(
  time = times_plot,
  renda_nom = as.numeric(tail(pnadcm[,14], length(times_plot))),
  renda_real = as.numeric(tail(pnadcm[,15], length(times_plot)))
)

ggplot(renda_df, aes(x = time)) +
  geom_line(aes(y = renda_nom, colour = 'Renda Nominal'), linewidth = 0.8) +
  geom_line(aes(y = renda_real, colour = 'Renda Real'), linewidth = 0.8) +
  scale_x_date(breaks = date_breaks("1 year"), labels = function(x) format(x, "%Y")) +
  scale_color_manual(values = c('Renda Nominal' = 'blue', 'Renda Real' = 'red')) +
  labs(title = 'Renda Nominal e Real Mensal (Reais)',
       subtitle = 'Brasil, Abr./2019-Set./2023',
       caption = 'Fonte: dados básicos do SIDRA-IBGE',
       x = '', y = 'Renda', colour = "Tipo de Renda") +
  theme_default

# =============================================================================
# 6. ANÁLISE DE HORAS TRABALHADAS (ZOO)
# =============================================================================

# 6.1. Horas por Sexo
horas_sexo <- get_sidra(api = "/t/6371/n1/all/n3/all/v/8188/p/all/c2/all/d/v8188%201")
horas_sexo_df <- horas_sexo %>%
  mutate(data = as.yearqtr(`Trimestre (Código)`, format='%Y%q')) %>%
  filter(`Brasil e Unidade da Federação` == "Brasil")

ggplot(horas_sexo_df, aes(x = data, y = Valor, color = Sexo)) +
  geom_line(aes(linetype = Sexo)) +
  geom_point() +
  scale_x_yearqtr(breaks = pretty_breaks(n = 8), format = "%YQ%q") +
  labs(title = 'Horas Habitualmente Trabalhadas por Sexo',
       subtitle = 'Todos os Trabalhos - Brasil',
       caption = 'PNADc - Trimestral', x = 'Período', y = 'Horas') +
  theme_default

# 6.2. Horas por Idade
horas_idade <- get_sidra(api = "/t/6372/n1/all/n3/all/v/8188/p/all/c58/all/d/v8188%201")
horas_idade_df <- horas_idade %>%
  mutate(data = as.yearqtr(`Trimestre (Código)`, format='%Y%q')) %>%
  filter(`Brasil e Unidade da Federação` == "Brasil")

ggplot(horas_idade_df, aes(x = data, y = Valor, color = `Grupo de idade`)) +
  geom_line(aes(linetype = `Grupo de idade`)) +
  geom_point() +
  scale_x_yearqtr(breaks = pretty_breaks(n = 8), format = "%YQ%q") +
  labs(title = 'Horas Habitualmente Trabalhadas por Idade', x = 'Período', y = 'Horas') +
  theme_default

# 6.3. Horas por Instrução
horas_instrucao <- get_sidra(api = "/t/6373/n1/all/n3/all/v/8186/p/all/c1568/all/d/v8186%201")
horas_instrucao_df <- horas_instrucao %>%
  mutate(data = as.yearqtr(`Trimestre (Código)`, format='%Y%q')) %>%
  filter(`Brasil e Unidade da Federação` == "Brasil")

ggplot(horas_instrucao_df, aes(x = data, y = Valor, color = `Nível de instrução`)) +
  geom_line(aes(linetype = `Nível de instrução`)) +
  geom_point() +
  scale_x_yearqtr(breaks = pretty_breaks(n = 8), format = "%YQ%q") +
  labs(title = 'Horas Habitualmente Trabalhadas por Instrução', x = 'Período', y = 'Horas') +
  theme_default

# =============================================================================
# 7. SUBOCUPAÇÃO E SUBUTILIZAÇÃO
# =============================================================================

# 7.1. Subocupação (Insuficiência de Horas)
subocup <- sidrar::get_sidra(api="/t/6785/n1/all/v/9819/p/all/d/v9819%201") %>% 
  select(10, 5) %>% 
  set_names("date", "value") %>% 
  mutate(
    date = ymd(paste0(date, "01")), # Padronizando para Date
    value = value / 100
  )

# Filtrando e destacando Setembro
subocup_filtrado <- subocup %>% filter(year(date) >= 2021)
setembro_subocup <- subocup_filtrado %>% filter(month(date) == 9)

ggplot(data = subocup_filtrado, aes(x = date, y = value)) +
  geom_line() +
  geom_point(data = setembro_subocup, color = "green", size = 3) +
  geom_text(data = setembro_subocup, 
            aes(label = scales::percent(value)), 
            color = "green", size = 3, hjust = -0.2, vjust = -0.5) +
  labs(title = "Taxa de Subocupação (Insuficiência de Horas)", x = "Data", y = "Taxa (%)") +
  theme_default

# 7.2. Taxa Composta de Subutilização
subutilizado <- sidrar::get_sidra(api="/t/6441/n1/all/v/4118/p/all/d/v4118%201") %>% 
  select(10, 5) %>% 
  set_names("date", "value") %>% 
  mutate(
    date = ymd(paste0(date, "01")),
    value = value / 100
  )

subutilizado_filtrado <- subutilizado %>% filter(year(date) >= 2019)
setembro_subutil <- subutilizado_filtrado %>% filter(month(date) == 9)

ggplot(data = subutilizado_filtrado, aes(x = date, y = value)) +
  geom_line() +
  geom_point(data = setembro_subutil, color = "green", size = 3) +
  geom_text(data = setembro_subutil, 
            aes(label = scales::percent(value)), 
            color = "green", size = 3, hjust = -0.5, vjust = -0.5) +
  labs(title = "Taxa de Subutilização da Força de Trabalho", x = "Data", y = "Taxa (%)") +
  theme_default

# =============================================================================
# 8. VARIÁVEIS EXÓGENAS E CORRELAÇÕES (CURVA DE PHILLIPS / TAYLOR)
# =============================================================================

# 8.1. Coleta via BCB
pnadc_bcb <- rbcb::get_series(24369) %>% set_names('date','pnadc') %>% mutate(pnadc = pnadc/100)
desemprego_bcb <- rbcb::get_series(10777) %>% set_names('date','desemprego') %>% mutate(desemprego = desemprego/100)
ipca_bcb <- rbcb::get_series(433) %>% set_names('date','ipca') %>% mutate(ipca = ipca/100)
selic_bcb <- rbcb::get_series(4189) %>% set_names('date', 'selic')

# 8.2. Merge de Séries de Desemprego (Histórico + Recente)
unempc <- merge(pnadc_bcb, desemprego_bcb, all = TRUE)
data_inicio_unemp <- as.Date("2012-12-01")
unempc$pnadc[unempc$date < data_inicio_unemp] <- unempc$desemprego[unempc$date < data_inicio_unemp]
unempc <- unempc[, c("date", "pnadc")] %>% rename(unemp = pnadc)

# 8.3. Sincronização de Tamanho (Proteção de Linhas)
# Nota: Garante que IPCA e Selic tenham mesmo tamanho que Desemprego para o dataframe
n_rows <- min(nrow(unempc), nrow(ipca_bcb), nrow(selic_bcb))

unempc_cut <- unempc[1:n_rows, ]
ipca_cut <- ipca_bcb[1:n_rows, ]
selic_cut <- selic_bcb[1:n_rows, ]

# Criação do Dataframe de Correlação
db_corr <- data.frame(
  Ano = unempc_cut$date,
  UnemploymentRate = unempc_cut$unemp,
  InflationRate = ipca_cut$ipca,
  SelicRate = selic_cut$selic
)

# 8.4. Gráfico: Curva de Phillips (Desemprego vs Inflação)
ggplot(data = db_corr, aes(x = UnemploymentRate, y = InflationRate)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Relação Desemprego vs Inflação", 
       x = "Taxa Desemprego (PNADC)", y = "IPCA Mensal") +
  theme_default

# 8.5. Gráfico: Desemprego vs Selic (Log-Log)
# Adicionando constante pequena para evitar log(0)
db_corr <- db_corr %>%
  mutate(
    log_unemp = log(UnemploymentRate + 0.001),
    log_selic = log(SelicRate + 0.001)
  )

ggplot(data = db_corr, aes(x = log_unemp, y = log_selic)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(title = "Relação Log(Desemprego) vs Log(Selic)", 
       x = "Log(Taxa Desemprego)", y = "Log(Taxa Selic)") +
  theme_default

# =============================================================================
# 9. ÍNDICE DE ATIVIDADE ECONÔMICA (IBC-Br)
# =============================================================================

ibc <- rbcb::get_series(c("ibc" = 24363, "ibc_sa" = 24364))

# Transformação e Plot
ibc %>% 
  pivot_longer(-date, names_to = 'id', values_to = "value") %>% 
  ggplot(aes(x = date, y = value)) +
  geom_line() +
  facet_wrap(~id, scales = "free_y") +
  labs(title = "Índice de Atividade Econômica (IBC-Br)", x = "", y = "") +
  theme_default