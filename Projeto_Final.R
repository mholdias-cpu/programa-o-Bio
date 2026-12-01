#O objetivo do código é ler uma sequência que represente uma cadeia de aminoácidos. Cada aminoácido é polar ou apolar. O Código relaciona a informação de polaridade a letra digitada e retorna a 
#informação junto com quanto dessa suposta proteína é apolar (em %) ou polar. O código também retorna a posição de cada aminoácido. Além disso, modifiquei o código para que retorne também a quantidade de alguns
#aminoácidos de importância em bioquimica estrutural


# Tabela dos aminoácidos

codigo <- c("A", "R", "N", "D", "C", "Q", "E", "G",
            "H", "I", "L", "K", "M", "F", "P", "S",
            "T", "W", "Y", "V")

polaridade <- c("Apolar", "Polar", "Polar", "Polar",
                "Polar", "Polar", "Polar", "Apolar",
                "Polar", "Apolar", "Apolar", "Polar",
                "Apolar", "Apolar", "Apolar", "Polar",
                "Polar", "Apolar", "Polar", "Apolar")


# Solicitar a sequência
sequencia <- readline("Digite a sequência de aminoácidos: ")

# Separar os aminoácidos
residuos <- strsplit(toupper(sequencia), "")[[1]]

# Verificar se os aminoácidos são válidos
if (length(residuos) == 0 || any(!residuos %in% codigo)) {

  print("ERRO: aminoácido não encontrado.")

} else {

  # Identificar a polaridade
  resultado <- polaridade[match(residuos, codigo)]

  # Criar tabela com posição, aminoácido e polaridade
  tabela_residuos <- data.frame(
    Posicao = seq_along(residuos),
    Aminoacido = residuos,
    Polaridade = resultado
  )

  # Exibir tabela dos resíduos
  print("Tabela de aminoácidos:")
  print(tabela_residuos)


  # Calcular porcentagens
  total <- length(residuos)

  porcentagem_apolar <- sum(resultado == "Apolar") / total * 100

  porcentagem_polar <- sum(resultado == "Polar") / total * 100


  # Contar aminoácidos específicos
  quantidade_cisteina <- sum(residuos == "C")
  quantidade_prolina <- sum(residuos == "P")
  quantidade_triptofano <- sum(residuos == "W")


  # Criar tabela com os dados como foi proposto em aula - agora com a modificação o código cria uma tabela para organizar os dados de saida
    
  tabela_resumo <- data.frame(
    Caracteristica = c(
      "Total de aminoácidos",
      "Aminoácidos apolares (%)",
      "Aminoácidos polares (%)",
      "Quantidade de cisteínas (C)",
      "Quantidade de prolinas (P)",
      "Quantidade de triptofanos (W)"
    ),

    Valor = c(
      total,
      porcentagem_apolar,
      porcentagem_polar,
      quantidade_cisteina,
      quantidade_prolina,
      quantidade_triptofano
    )
  )

  # Exibir tabela 
    
  print("Resumo da sequência:")
  print(tabela_resumo)


  # Identificar polaridade predominante
    
  if (porcentagem_apolar > porcentagem_polar) {

    print("A sequência apresenta predominância de aminoácidos apolares.")

   } else if (porcentagem_polar > porcentagem_apolar) {

    print("A sequência apresenta predominância de aminoácidos polares.")

  } else {

    print("A sequência apresenta proporções iguais de aminoácidos polares e apolares.")
  }
}



# ANALISADOR DE POLARIDADE DE PEPTÍDEOS E PROTÉINAS - TESTE!!  ###############################################################################################################################################################


# Tabela dos aminoácidos

codigo <- c("A", "R", "N", "D", "C", "Q", "E", "G",
            "H", "I", "L", "K", "M", "F", "P", "S",
            "T", "W", "Y", "V")

polaridade <- c("Apolar", "Polar", "Polar", "Polar",
                "Polar", "Polar", "Polar", "Apolar",
                "Polar", "Apolar", "Apolar", "Polar",
                "Apolar", "Apolar", "Apolar", "Polar",
                "Polar", "Apolar", "Polar", "Apolar")



# SEQUÊNCIA DE TESTE DA GELEÍNA-I


sequencia <- "PFKISIHL" #utilizei um peptídeo que trabalho (Geleína-I)

# Separar os aminoácidos

residuos <- strsplit(toupper(sequencia), "")[[1]]

# VALIDAR A SEQUÊNCIA

if (length(residuos) == 0 || any(!residuos %in% codigo)) {

  print("ERRO: aminoácido não encontrado.")

} else {

  # Identificar a polaridade
  resultado <- polaridade[match(residuos, codigo)]


  # TABELA DOS RESÍDUOS
 
  tabela_residuos <- data.frame(
    Posicao = seq_along(residuos),
    Aminoacido = residuos,
    Polaridade = resultado
  )

  print("CLASSIFICAÇÃO DOS AMINOÁCIDOS")
  print(tabela_residuos)
 
  # CÁLCULO DAS PORCENTAGENS
  

  total <- length(residuos)

  porcentagem_apolar <- sum(resultado == "Apolar") / total * 100

  porcentagem_polar <- sum(resultado == "Polar") / total * 100

  # CONTAGEM DE AMINOÁCIDOS ESPECÍFICOS
  

  quantidade_cisteina <- sum(residuos == "C")
  quantidade_prolina <- sum(residuos == "P")
  quantidade_triptofano <- sum(residuos == "W")

  # TABELA DE RESUMO - Aqui utilizeis além da polaridade a quantidade de alguns aminoácidos importantes em proteômica (Triptofano (aminoácido muito grande), Cisteína (pode formar pontes dissulfeto) e Prolina (confere rigidez a proteína))
  
  tabela_resumo <- data.frame(
    Caracteristica = c(
      "Total de aminoácidos",
      "Aminoácidos apolares (%)",
      "Aminoácidos polares (%)",
      "Cisteínas (C)",
      "Prolinas (P)",
      "Triptofanos (W)"
    ),

    Valor = c(
      total,
      porcentagem_apolar,
      porcentagem_polar,
      quantidade_cisteina,
      quantidade_prolina,
      quantidade_triptofano
    )
  )

  print("RESUMO DA SEQUÊNCIA")
  print(tabela_resumo)

  # POLARIDADE PREDOMINANTE
 

  if (porcentagem_apolar > porcentagem_polar) {

    print("Predominância de aminoácidos apolares.")

  } else if (porcentagem_polar > porcentagem_apolar) {

    print("Predominância de aminoácidos polares.")

  } else {

    print("Proporções iguais de aminoácidos polares e apolares.")
  }
}




