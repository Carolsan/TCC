library(chromote)
library(jsonlite)

# =========================================================
# PEGAR CÓDIGOS ÚNICOS DAS ESCOLAS
# =========================================================

escolas_pb <- unique(
  as.character(inse_2023_pb$ID_ESCOLA)
)

# remover NA e vazios
escolas_pb <- escolas_pb[
  !is.na(escolas_pb) &
    escolas_pb != ""
]


# =========================================================
# TOTAL DE ESCOLAS
# =========================================================

total <- length(escolas_pb)


# =========================================================
# PERCORRER TODAS AS ESCOLAS
# =========================================================

for (i in seq_along(escolas_pb)) {
  
  id_escola <- escolas_pb[i]
  
  
  # =======================================================
  # PROGRESSO
  # =======================================================
  
  processadas <- i - 1
  
  faltam <- total - processadas
  
  percentual <- (
    processadas / total
  ) * 100
  
  
  cat("\n==============================\n")
  cat("PROGRESSO\n")
  cat("==============================\n")
  
  cat(
    "Total de escolas:",
    total,
    "\n"
  )
  
  cat(
    "Processadas:",
    processadas,
    "\n"
  )
  
  cat(
    "Faltam:",
    faltam,
    "\n"
  )
  
  cat(
    "Progresso:",
    round(percentual, 2),
    "%\n"
  )
  
  cat("==============================\n")
  
  
  cat(
    "\nProcessando escola:",
    id_escola,
    "\n"
  )
  
  
  tryCatch(
    
    {
      
      extrair_e_salvar_saeb_pb(
        id_escola = id_escola
      )
      
    },
    
    error = function(e) {
      
      cat(
        "\nERRO NA ESCOLA:",
        id_escola,
        "\n"
      )
      
      cat(
        "Mensagem:",
        conditionMessage(e),
        "\n"
      )
      
    }
    
  )
  
}
  # =========================================================
  # ABRIR NAVEGADOR
  # =========================================================
  
  navegador <- ChromoteSession$new()
  navegador$default_timeout <- 60
  
  on.exit(
    try(navegador$close(), silent = TRUE),
    add = TRUE
  )
  
  
  # =========================================================
  # URL
  # =========================================================
  
  url <- paste0(
    "https://saeb.inep.gov.br/saeb/resultado-final-externo/boletim",
    "?anoProjeto=2023&coEscola=",
    id_escola
  )
  
  cat("URL:", url, "\n")
  
  navegador$go_to(
    url,
    delay = 5,
    timeout_ = 60
  )
  
  Sys.sleep(5)
  
  
  # =========================================================
  # FUNÇÃO: CLICAR NA DISCIPLINA
  # =========================================================
  
  clicar_disciplina <- function(nome_disciplina) {
    
    js <- sprintf(
      "
(() => {

  function limpar(texto) {

    return (texto || '')
      .normalize('NFD')
      .replace(/[\\u0300-\\u036f]/g, '')
      .replace(/\\s+/g, ' ')
      .trim()
      .toLowerCase();

  }

  const elementos = Array.from(
    document.querySelectorAll(
      '.mat-tab-label-content, [role=\"tab\"]'
    )
  );

  const alvo = elementos.find(el =>
    limpar(el.textContent) === limpar('%s')
  );

  if (!alvo) {
    return false;
  }

  const clicavel =
    alvo.closest('[role=\"tab\"]') ||
    alvo.closest('.mat-tab-label') ||
    alvo;

  clicavel.click();

  return true;

})()
",
      nome_disciplina
    )
    
    navegador$Runtime$evaluate(
      js,
      returnByValue = TRUE,
      timeout_ = 60
    )$result$value
  }
  
  
  # =========================================================
  # FUNÇÃO: CLICAR NA ETAPA
  # =========================================================
  
  clicar_etapa <- function(etapa) {
    
    js <- sprintf(
      "
(() => {

  const abas = Array.from(
    document.querySelectorAll('[role=\"tab\"]')
  );

  const aba = abas.find(el =>
    el.offsetParent !== null &&
    (el.textContent || '')
      .replace(/\\s+/g, ' ')
      .trim()
      .includes('%s')
  );

  if (!aba) {
    return false;
  }

  if (
    aba.getAttribute('aria-selected') !== 'true'
  ) {

    aba.click();

  }

  return true;

})()
",
      etapa
    )
    
    navegador$Runtime$evaluate(
      js,
      returnByValue = TRUE,
      timeout_ = 60
    )$result$value
  }
  
  
  # =========================================================
  # FUNÇÃO: EXTRAIR ANO + PROFICIÊNCIA
  # =========================================================
  
  extrair_dados_pb <- function() {
    
    resultado <- navegador$Runtime$evaluate(
      "
(() => {

  const graficos = Array.from(
    document.querySelectorAll(
      '#desempenho-escola, .desempenho-escola'
    )
  );

  const grafico = graficos.find(
    el => el.offsetParent !== null
  );

  if (!grafico) {

    return {
      erro: 'Gráfico não encontrado'
    };

  }

  const barras = Array.from(
    grafico.querySelectorAll(
      'path.bar:not(.hidden)[aria-label]'
    )
  );

  const dados = barras
    .map(barra => {

      const texto =
        barra
          .getAttribute('aria-label')
          .trim();

      const encontrado =
        texto.match(
          /^(\\d{4})\\s+([0-9]+(?:[.,][0-9]+)?)$/
        );

      if (!encontrado) {
        return null;
      }

      return {

        ano:
          parseInt(encontrado[1]),

        proficiencia:
          parseFloat(
            encontrado[2].replace(',', '.')
          )

      };

    })

    .filter(x => x !== null)

    .sort((a, b) =>
      a.ano - b.ano
    );

  return {
    dados: dados
  };

})()
",
      returnByValue = TRUE,
      timeout_ = 60
    )$result$value
    
    
    if (
      !is.null(resultado$erro) ||
      length(resultado$dados) == 0
    ) {
      
      return(NULL)
      
    }
    
    
    data.frame(
      
      ano = sapply(
        resultado$dados,
        function(x) x$ano
      ),
      
      proficiencia = sapply(
        resultado$dados,
        function(x) x$proficiencia
      )
      
    )
  }
  
  
  # =========================================================
  # FUNÇÃO: CRIAR ESTRUTURA PARA O JSON
  # =========================================================
  
  criar_registro_pb <- function(
    disciplina,
    etapa,
    dados
  ) {
    
    # -------------------------------------------------------
    # NÃO ENCONTROU DADOS
    # -------------------------------------------------------
    
    if (
      is.null(dados) ||
      nrow(dados) == 0
    ) {
      
      nova_escola_pb <- list(
        
        id_escola = id_escola,
        
        disciplina = disciplina,
        
        etapa = etapa,
        
        encontrado = FALSE,
        
        mensagem = "Dados não encontrados",
        
        dados = list()
        
      )
      
      
    } else {
      
      
      # -----------------------------------------------------
      # ENCONTROU DADOS
      # -----------------------------------------------------
      
      nova_escola_pb <- list(
        
        id_escola = id_escola,
        
        disciplina = disciplina,
        
        etapa = etapa,
        
        encontrado = TRUE,
        
        dados = lapply(
          seq_len(nrow(dados)),
          function(i) {
            
            list(
              
              ano =
                as.integer(
                  dados$ano[i]
                ),
              
              proficiencia =
                as.numeric(
                  dados$proficiencia[i]
                )
              
            )
            
          }
        )
        
      )
      
    }
    
    
    return(nova_escola_pb)
  }
  
  
  # =========================================================
  # LISTA DE REGISTROS
  # =========================================================
  
  registros <- list()
  
  
  # =========================================================
  # 1. LÍNGUA PORTUGUESA
  # =========================================================
  
  cat("\nLÍNGUA PORTUGUESA\n")
  
  clicou_portugues <- clicar_disciplina(
    "Língua Portuguesa"
  )
  
  
  if (isTRUE(clicou_portugues)) {
    
    Sys.sleep(4)
    
    
    # =======================================================
    # PORTUGUÊS - 9º ANO
    # =======================================================
    
    cat(
      "→ 9º ano de Ensino Fundamental\n"
    )
    
    clicou_pt_9 <- clicar_etapa(
      "9º ano de Ensino Fundamental"
    )
    
    
    if (isTRUE(clicou_pt_9)) {
      
      Sys.sleep(3)
      
      dados_pt_9 <- extrair_dados_pb()
      
    } else {
      
      dados_pt_9 <- NULL
      
    }
    
    
    registros[[length(registros) + 1]] <-
      criar_registro(
        disciplina = "Língua Portuguesa",
        etapa = "9º ano de Ensino Fundamental",
        dados = dados_pt_9
      )
    
    
    # =======================================================
    # PORTUGUÊS - ENSINO MÉDIO
    # =======================================================
    
    cat(
      "→ 3ª/4ª série do Ensino Médio\n"
    )
    
    clicou_pt_em <- clicar_etapa(
      "3ª/4ª série do Ensino Médio"
    )
    
    
    if (isTRUE(clicou_pt_em)) {
      
      Sys.sleep(3)
      
      dados_pt_em <- extrair_dados_pb()
      
    } else {
      
      dados_pt_em <- NULL
      
    }
    
    
    registros[[length(registros) + 1]] <-
      criar_registro(
        disciplina = "Língua Portuguesa",
        etapa = "3ª/4ª série do Ensino Médio",
        dados = dados_pt_em
      )
    
    
  } else {
    
    
    # =======================================================
    # PORTUGUÊS NÃO ENCONTRADO
    # =======================================================
    
    registros[[length(registros) + 1]] <-
      criar_registro(
        disciplina = "Língua Portuguesa",
        etapa = "9º ano de Ensino Fundamental",
        dados = NULL
      )
    
    
    registros[[length(registros) + 1]] <-
      criar_registro(
        disciplina = "Língua Portuguesa",
        etapa = "3ª/4ª série do Ensino Médio",
        dados = NULL
      )
    
  }
  
  
  # =========================================================
  # 2. MATEMÁTICA
  # =========================================================
  
  cat("\nMATEMÁTICA\n")
  
  clicou_matematica <- clicar_disciplina(
    "Matemática"
  )
  
  
  if (isTRUE(clicou_matematica)) {
    
    Sys.sleep(4)
    
    
    # =======================================================
    # MATEMÁTICA - 9º ANO
    # =======================================================
    
    cat(
      "→ 9º ano de Ensino Fundamental\n"
    )
    
    clicou_mt_9 <- clicar_etapa(
      "9º ano de Ensino Fundamental"
    )
    
    
    if (isTRUE(clicou_mt_9)) {
      
      Sys.sleep(3)
      
      dados_mt_9 <- extrair_dados_pb()
      
    } else {
      
      dados_mt_9 <- NULL
      
    }
    
    
    registros[[length(registros) + 1]] <-
      criar_registro(
        disciplina = "Matemática",
        etapa = "9º ano de Ensino Fundamental",
        dados = dados_mt_9
      )
    
    
    # =======================================================
    # MATEMÁTICA - ENSINO MÉDIO
    # =======================================================
    
    cat(
      "→ 3ª/4ª série do Ensino Médio\n"
    )
    
    clicou_mt_em <- clicar_etapa(
      "3ª/4ª série do Ensino Médio"
    )
    
    
    if (isTRUE(clicou_mt_em)) {
      
      Sys.sleep(3)
      
      dados_mt_em <- extrair_dados_pb()
      
    } else {
      
      dados_mt_em <- NULL
      
    }
    
    
    registros[[length(registros) + 1]] <-
      criar_registro(
        disciplina = "Matemática",
        etapa = "3ª/4ª série do Ensino Médio",
        dados = dados_mt_em
      )
    
    
  } else {
    
    
    # =======================================================
    # MATEMÁTICA NÃO ENCONTRADA
    # =======================================================
    
    registros[[length(registros) + 1]] <-
      criar_registro(
        disciplina = "Matemática",
        etapa = "9º ano de Ensino Fundamental",
        dados = NULL
      )
    
    
    registros[[length(registros) + 1]] <-
      criar_registro(
        disciplina = "Matemática",
        etapa = "3ª/4ª série do Ensino Médio",
        dados = NULL
      )
    
  }
  
  
  # =========================================================
  # MOSTRAR RESULTADOS
  # =========================================================
  
  cat("\n====================================\n")
  cat("RESULTADOS DA ESCOLA\n")
  cat("====================================\n")
  
  for (registro in registros) {
    
    cat(
      registro$disciplina,
      "-",
      registro$etapa,
      ":",
      ifelse(
        registro$encontrado,
        "ENCONTRADO",
        "NÃO ENCONTRADO"
      ),
      "\n"
    )
    
  }
  
  
  # =========================================================
  # LER JSON EXISTENTE
  # =========================================================
  
  if (
    file.exists(arquivo) &&
    file.info(arquivo)$size > 0
  ) {
    
    dados_antigos_pb <- tryCatch(
      
      jsonlite::fromJSON(
        arquivo,
        simplifyVector = FALSE
      ),
      
      error = function(e) {
        
        cat(
          "JSON existente inválido.",
          "Um novo será criado.\n"
        )
        
        list()
        
      }
      
    )
    
  } else {
    
    dados_antigos_pb <- list()
    
  }
  
  
  # =========================================================
  # REMOVER REGISTROS ANTIGOS DA MESMA ESCOLA
  # =========================================================
  
  if (length(dados_antigos_pb) > 0) {
    
    dados_antigos_pb <- Filter(
      
      function(x) {
        
        is.null(x$id_escola) ||
          as.character(x$id_escola) != id_escola
        
      },
      
      dados_antigos_pb
      
    )
    
  }
  
  
  # =========================================================
  # ADICIONAR OS 4 RESULTADOS
  # =========================================================
  
  dados_antigos_pb <- c(
    dados_antigos_pb,
    registros
  )
  
  
  # =========================================================
  # SALVAR JSON
  # =========================================================
  
  jsonlite::write_json(
    dados_antigos_pb,
    arquivo,
    pretty = TRUE,
    auto_unbox = TRUE,
    na = "null"
  )
  
  
  cat(
    "\nEscola",
    id_escola,
    "salva com sucesso.\n"
  )
  
  cat(
    "Arquivo:",
    arquivo,
    "\n"
  )
  
  
  return(registros)



# =========================================================
# PEGAR CÓDIGOS ÚNICOS DAS ESCOLAS
# =========================================================

escolas_pb <- unique(
  inse_2023_pb$ID_ESCOLA
)


# remover NA
escolas_pb <- escolas_pb[
  !is.na(escolas_pb)
]


# =========================================================
# PERCORRER TODAS AS ESCOLAS
# =========================================================

for (id_escola in escolas_pb) {
  
  cat(
    "\n\nProcessando escola:",
    id_escola,
    "\n"
  )
  
  
  tryCatch(
    
    {
      
      extrair_e_salvar_saeb_pb(
        id_escola = id_escola
      )
      
    },
    
    error = function(e) {
      
      cat(
        "\nERRO NA ESCOLA:",
        id_escola,
        "\n"
      )
      
      cat(
        "Mensagem:",
        conditionMessage(e),
        "\n"
      )
      
    }
    
  )
  
}
