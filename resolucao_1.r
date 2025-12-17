T <- c(1,1,2)

for (i in 4:15) {
  print(T)
  novo_termo <- T[i-1] + T[i-2] + T[i-3]
  T <- c(T, novo_termo)
}

T[15]


# 1. Definir os três números iniciais da Sequência de Tribonacci (T)
T_convergencia <- c(1, 1, 2)

# 2. Definir um número grande de iterações para garantir a convergência
# 40 termos já são suficientes para uma precisão de 5 casas decimais
n_max <- 1000

# 3. Loop para calcular os termos seguintes
for (i in 4:n_max) {
  # O novo termo é a soma dos três termos anteriores
  novo_termo <- T_convergencia[i-1] + T_convergencia[i-2] + T_convergencia[i-3]
  
  # Adicionar o novo termo ao vetor T
  T_convergencia <- c(T_convergencia, novo_termo)
}

# 4. Calcular a razão do último termo gerado (x_n / x_{n-1})
# n_max é a posição do último termo.
# A razão é T[n_max] / T[n_max - 1]
ultima_razao <- T_convergencia[n_max] / T_convergencia[n_max - 2]

# 5. Formatar o resultado para 5 casas decimais (como pedido)
valor_convergencia <- round(ultima_razao, 5)

# Imprimir o resultado
cat("A razão (u_i) está convergindo para (arredondado a 5 casas decimais):", valor_convergencia, "\n")



shift <- function(x, ...) {
  a <- min(x, ...)
  b <- max(x, ...) - a
  res <- (x - a)/b
  return(res)
}
shift(c(2,3,6))
shift(c(90))


# Reexecutando o cálculo de forma mais limpa, usando 'i' como o número de termos que já foram somados:

pi_approx <- 0
i <- 0 # Começa o contador de termos em 0
ultimo_impar <- 1
ultimo_sinal <- 1

# Inicializa o erro alto para entrar no loop
erro <- limite_erro + 1 

while (erro >= limite_erro) {
  i <- i + 1 # Primeiro, incrementa o contador de termos (i=1, 2, 3, ...)
  
  # 1. Calcular o termo atual
  termo_atual <- ultimo_sinal * (4 / ultimo_impar)
  
  # 2. Adicionar o termo à aproximação de Pi
  pi_approx <- pi_approx + termo_atual
  
  # 3. Atualizar as variáveis para a próxima iteração
  ultimo_impar <- ultimo_impar + 2
  ultimo_sinal <- ultimo_sinal * -1
  
  # 4. Calcular o novo erro. Se for menor que 0.00015, o loop para na próxima verificação.
  erro <- abs(pi_approx - pi_verdadeiro)
}

# O valor de 'i' neste ponto é o número mínimo de termos.
numero_minimo_termos <- i

cat("O número mínimo de termos para que o erro seja inferior a 0.00015 é:", numero_minimo_termos, "\n")


# Constante Pi (valor verdadeiro para calcular o erro)
pi_verdadeiro <- 3.141592653589793

# Variáveis de inicialização (baseadas no enunciado)
ultimo_num <- 2  # O primeiro número ímpar do produto no denominador. Incrementa +2
ultimo_sinal <- 1  # Começa positivo (1), depois -1, 1, -1, ...
i <- 0             # Contador de termos
pi_approx <- 3     # A aproximação de Pi começa em 3 (primeiro termo da série)

# Limite de erro
limite_erro <- 0.00010

# Inicializa o erro alto para entrar no loop
erro <- limite_erro + 1 

# Loop: enquanto o erro for maior ou igual ao limite, continue adicionando termos
while (erro >= limite_erro) {
  
  i <- i + 1 # Primeiro, incrementa o contador de termos (i=1, 2, 3, ...)
  
  # 1. Calcular o denominador: num * (num + 1) * (num + 2)
  denominador <- ultimo_num * (ultimo_num + 1) * (ultimo_num + 2)
  
  # 2. Calcular o termo atual: sinal * (4 / denominador)
  termo_atual <- ultimo_sinal * (4 / denominador)
  
  # 3. Adicionar o termo à aproximação de Pi
  pi_approx <- pi_approx + termo_atual
  
  # 4. Calcular o novo erro. Se for menor que 0.00010, o loop para na próxima verificação.
  erro <- abs(pi_approx - pi_verdadeiro)
  
  # 5. Atualizar as variáveis para a próxima iteração
  ultimo_num <- ultimo_num + 2        # Avança o ímpar inicial do produto (2 -> 4 -> 6 ...)
  ultimo_sinal <- ultimo_sinal * -1   # Inverte o sinal (1, -1, 1, -1, ...)
  
}

# O valor de 'i' neste ponto é o número mínimo de termos adicionais necessários (além do 3).
numero_minimo_termos <- i

cat("O número mínimo de termos (adições/subtrações) para que o erro seja inferior a 0.00010 é:", numero_minimo_termos, "\n")





ultimo_treino_C <- max(registro_treinos$Numero[registro_treinos$Programa == "C"])

# A questão "Quantas vezes ele terá feito o treino C?" é ambígua, pois
# o contador vai até o treino 109. O número de treinos C é: floor(109/3).
# Se 109 for o último A, B ou C, o número de treinos C é o número de vezes
# que o índice '3' foi usado.

# Como 109 / 3 = 36.333, o ciclo A-B-C se repete 36 vezes (36 * 3 = 108 treinos).
# O treino 109 é o início de um novo ciclo A.
vezes_treino_C <- floor(109 / 3) # O ciclo C foi completo 36 vezes

install.packages("dplyr")
library(dplyr)

# --- CONSTANTES GLOBAIS ---
CAPACIDADE_MAXIMA <- 1.6e8
TAXA_BASAL <- 0.28
MAX_DIAS_REGISTRO <- 1000

# --- TABELAS DE AJUSTE (Simulação das Tabelas 1 e 2) ---

# Tabela 1: Fator de Ajuste da Reprodução
tabela_ajuste_reproducao <- data.frame(
  Estacao = c("Primavera", "Verao", "Outono", "Inverno"),
  FatorReproducao = c(0.12, 0.09, 0.14, 0.10)
)

# Tabela 2: Percentual de Peixes Pescados
# Para simplificar a lógica de busca, vamos usar a média da faixa de pH como chave
# Nota: A faixa de pH será mapeada para um valor discreto
tabela_pesca_ph <- data.frame(
  FaixaPH = c("6.0-6.5", "6.6-7.0", "7.1-7.5", "7.6-8.0"),
  PercentualPescado = c(0.16, 0.09, 0.03, 0.01)
)

# Função para mapear o pH de entrada para uma das faixas da Tabela 2
mapear_faixa_ph <- function(ph) {
  if (ph >= 6.0 && ph <= 6.5) return("6.0-6.5")
  if (ph > 6.5 && ph <= 7.0) return("6.6-7.0")
  if (ph > 7.0 && ph <= 7.5) return("7.1-7.5")
  if (ph > 7.5 && ph <= 8.0) return("7.6-8.0")
  # Caso o pH esteja fora das faixas válidas
  return(NA) 
}


simular_lago <- function(dias, peixes_iniciais, estacao, ph) {
  
  # 1. Pré-cálculos e Lookup das Taxas
  
  # A) Fator de Ajuste (Tabela 1)
  fator_ajuste <- tabela_ajuste_reproducao$FatorReproducao[
    tabela_ajuste_reproducao$Estacao == estacao
  ]
  taxa_reproducao_ajustada <- TAXA_BASAL + fator_ajuste
  
  # B) Percentual de Pesca (Tabela 2)
  faixa_ph_map <- mapear_faixa_ph(ph)
  percentual_pescado <- tabela_pesca_ph$PercentualPescado[
    tabela_pesca_ph$FaixaPH == faixa_ph_map
  ]
  
  # C) Preparação da Simulação
  populacao <- peixes_iniciais
  registro <- data.frame(dias = 0, peixes = ceiling(populacao))
  dia_max_capacidade <- NA # Variável para armazenar o dia que atinge a capacidade
  
  # 2. Loop de Simulação Diária
  for (dia in 1:dias) {
    
    # 2.1. PARAR se atingir a capacidade máxima (a menos que já tenha sido registrado)
    if (populacao >= CAPACIDADE_MAXIMA) {
      if (is.na(dia_max_capacidade)) {
        dia_max_capacidade <- dia - 1 # Se atingiu no dia anterior
      }
      # O número de peixes nunca pode exceder a capacidade máxima
      populacao <- CAPACIDADE_MAXIMA
      
    } else { # Se ainda não atingiu a capacidade, calcular o próximo dia
      
      # 2.2. Cálculo de Peixes Pescados
      # Peixes pescados = Peixes atuais * percentagem
      peixes_pescados <- populacao * percentual_pescado
      
      # 2.3. Cálculo do Próximo Dia
      # Peixes no próximo dia = Peixes atuais * (1 + taxa reprod. ajustada) - peixes pescados
      populacao_proximo_dia <- populacao * (1 + taxa_reproducao_ajustada) - peixes_pescados
      
      # Atualizar a população
      populacao <- populacao_proximo_dia
      
      # Regra de Guard: O número de peixes nunca pode exceder a capacidade máxima
      if (populacao > CAPACIDADE_MAXIMA) {
        if (is.na(dia_max_capacidade)) {
          dia_max_capacidade <- dia # O dia que atingiu (ou ultrapassou)
        }
        populacao <- CAPACIDADE_MAXIMA
      }
    }
    
    # 2.4. REGISTRO (só registra até o dia 1000, conforme enunciado)
    if (dia <= MAX_DIAS_REGISTRO) {
      registro <- rbind(registro, data.frame(
        dias = dia, 
        peixes = ceiling(populacao) # Regra: Arredondar para cima
      ))
    }
    
  } # Fim do loop for
  
  # 3. Retorno da Função
  return(list(
    registro = registro,
    dias_max_capacidade = dia_max_capacidade
  ))
}


resultado1 <- simular_lago(
  dias = 21, 
  peixes_iniciais = 50000, 
  estacao = "Verao", 
  ph = 7.0
)


resultado2 <- simular_lago(
  dias = 1000, 
  peixes_iniciais = 50000, 
  estacao = "Verao", 
  ph = 7.0
)
resultado2


resultado3 <- simular_lago(
  dias = 59, 
  peixes_iniciais = 50000, 
  estacao = "Inverno", 
  ph = 7.1
)
peixes_apos_59_dias <- resultado3$registro$peixes[
  resultado3$registro$dias == 59
]

peixes_apos_59_dias


resultado4 <- simular_lago(
  dias = 1000, 
  peixes_iniciais = 50000, 
  estacao = "Inverno", 
  ph = 7.1
)
dias_para_capacidade4 <- resultado4$dias_max_capacidade

dias_para_capacidade4




# -----------------------------------------------------
# CONFIGURAÇÃO E CARREGAMENTO DE DADOS
# -----------------------------------------------------

# Define a localização do arquivo para o R
# michelin <- read.csv("michelin.csv") 
# (Substitua a linha acima pelo seu path, se necessário)

# Usando o data frame 'michelin' carregado no ambiente
# (Assumindo que michelin.csv foi carregado com sucesso)

# Coordenadas do Restaurante Pfefferschiff (P1)
lat1_pfefferschiff <- 47.8379197
lon1_pfefferschiff <- 13.0790652
cidade_inicial <- "Salzburg"
cidade_inicial_regex <- paste0(".*", cidade_inicial, ".*")


# -----------------------------------------------------
# FUNÇÕES DE CONVERSÃO E CÁLCULO
# -----------------------------------------------------

# Função para converter graus para radianos
radian <- function(deg) {
  return(deg * (pi / 180))
}

# Função Haversine (Recebe Lat/Lon de 1 ponto e compara com o ponto inicial fixo)
haversine_distance <- function(lat2_deg, lon2_deg, lat1_deg = lat1_pfefferschiff, lon1_deg = lon1_pfefferschiff) {
  R <- 6371 # Raio da Terra em km
  
  # Conversão para radianos
  lat1_rad <- radian(lat1_deg)
  lon1_rad <- radian(lon1_deg)
  lat2_rad <- radian(lat2_deg)
  lon2_rad <- radian(lon2_deg)
  
  # Diferenças
  dlat <- lat2_rad - lat1_rad
  dlon <- lon2_rad - lon1_rad
  
  # Fórmula Haversine
  a <- sin(dlat / 2)^2 + cos(lat1_rad) * cos(lat2_rad) * sin(dlon / 2)^2
  c <- 2 * asin(sqrt(a))
  
  distance <- R * c
  return(distance)
}

# Função para extrair Estrelas (simples: 3 Stars -> 3, 1 Star -> 1)
extract_stars <- function(award_string) {
  if (grepl("3 Stars", award_string, ignore.case = TRUE)) return(3)
  if (grepl("2 Stars", award_string, ignore.case = TRUE)) return(2)
  if (grepl("1 Star", award_string, ignore.case = TRUE)) return(1)
  return(0)
}

# Função para mapear o Preço para "Dinheiros" (Comprimento da string)
price_to_dinheiros <- function(price_string) {
  if (is.na(price_string)) return(999) # NA é caro
  return(nchar(price_string))
}


# -----------------------------------------------------
# PREPARAÇÃO DOS DADOS
# -----------------------------------------------------

# 1. Calcular a distância para todos os restaurantes
michelin$Distance_km <- haversine_distance(michelin$Latitude, michelin$Longitude)

# 2. Extrair o número de estrelas
michelin$Stars <- sapply(michelin$Award, extract_stars)

# 3. Mapear o preço para "Dinheiros"
michelin$Dinheiros <- sapply(michelin$Price, price_to_dinheiros)

# Data frame sem o restaurante inicial para comparações de distância mínima
michelin_filtered <- michelin[michelin$Name != "Pfefferschiff", ]


# -----------------------------------------------------
# RESOLUÇÃO DAS QUESTÕES
# -----------------------------------------------------

# Q1: Distância mínima para o próximo restaurante com 1 Star.
# Filtra por 1 estrela e encontra a distância mínima (excluindo o inicial)
q1_df <- michelin_filtered[michelin_filtered$Stars == 1, ]
min_dist_q1 <- min(q1_df$Distance_km, na.rm = TRUE)


# Q2: Contagem de restaurantes (1, 2 ou 3 estrelas) a uma distância de 100 km.
# Filtra por >= 1 estrela e distância <= 100 km (incluindo o inicial na contagem se for o caso)
q2_df <- michelin[michelin$Stars >= 1 & michelin$Distance_km <= 100, ]
count_q2 <- nrow(q2_df)


# Q3: Escolha de aniversário
# Condições: >= 1 estrela, Dinheiros <= 3, Distância <= 1500 km, Fora da cidade inicial.
q3_df <- michelin_filtered[
  michelin_filtered$Stars >= 1 & 
    michelin_filtered$Dinheiros <= 3 &
    michelin_filtered$Distance_km <= 1500 &
    !grepl(cidade_inicial_regex, michelin_filtered$Location, ignore.case = TRUE)
  , ]
count_q3 <- nrow(q3_df)


# Q4: Distância mínima para a culinária 'Country cooking'
# Filtra pela culinária 'Country cooking' e encontra a distância mínima (excluindo o inicial)
q4_df <- michelin_filtered[grepl("Country cooking", michelin_filtered$Cuisine, ignore.case = TRUE), ]
min_dist_q4 <- min(q4_df$Distance_km, na.rm = TRUE)


# -----------------------------------------------------
# IMPRESSÃO DOS RESULTADOS FINAIS
# -----------------------------------------------------

cat("\n--- Resultados das Questões --- \n")
cat("1. Distância mínima para o próximo 1 Star (km):", round(min_dist_q1, 2), "km\n")
cat("2. Total de restaurantes 1, 2 ou 3 estrelas a 100 km:", count_q2, "\n")
cat("3. Número de restaurantes elegíveis para o aniversário:", count_q3, "\n")
cat("4. Distância mínima para 'Country cooking' (km):", round(min_dist_q4, 2), "km\n")