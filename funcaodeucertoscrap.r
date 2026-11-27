library(chromote)
library(jsonlite)

extrair_e_salvar_saeb_pb <- function(
    co_escola,
    arquivo = "dados_saeb_mtpt_pb.json"
) {
  
  # Código da escola como texto
  co_escola <- as.character(co_escola)
  
  cat("\n====================================\n")
  cat("ESCOLA:", co_escola, "\n")
  cat("====================================\n")
  
  
  # =========================================================
  # ABRIR NAVEGADOR
  # =========================================================
  
  b <- ChromoteSession$new()
  b$default_timeout <- 60
  
  on.exit(
    try(b$close(), silent = TRUE),
    add = TRUE
  )
  
  
  # =========================================================
  # URL DINÂMICA
  # =========================================================
  
  url <- paste0(
    "https://saeb.inep.gov.br/saeb/resultado-final-externo/boletim",
    "?anoProjeto=2023&coEscola=",
    co_escola
  )
  
  cat("URL:", url, "\n")
  
  
  # =========================================================
  # ABRIR PÁGINA
  # =========================================================
  
  b$go_to(
    url,
    delay = 5,
    timeout_ = 60
  )
  
  Sys.sleep(5)
  
  
  # =========================================================
  # CLICAR EM MATEMÁTICA
  # =========================================================
  
  clicou_matematica <- b$Runtime$evaluate(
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

  const matematica = elementos.find(el =>
    limpar(el.textContent) === 'matematica'
  );

  if (!matematica) {
    return false;
  }

  const clicavel =
    matematica.closest('[role=\"tab\"]') ||
    matematica.closest('.mat-tab-label') ||
    matematica;

  clicavel.click();

  return true;

})()
",
    returnByValue = TRUE,
    timeout_ = 60
  )$result$value
  
  
  if (!isTRUE(clicou_matematica)) {
    
    cat("Matemática não encontrada para:", co_escola, "\n")
    return(NULL)
    
  }
  
  
  Sys.sleep(4)
  
  
  # =========================================================
  # CLICAR NO 9º ANO
  # =========================================================
  
  b$Runtime$evaluate(
    "
(() => {

  const temas = Array.from(
    document.querySelectorAll(
      '[data-theme=\"matematica\"]'
    )
  );

  if (temas.length === 0) {
    return false;
  }

  const tema = temas[temas.length - 1];

  const abas = Array.from(
    tema.querySelectorAll('[role=\"tab\"]')
  );

  const aba = abas.find(el =>
    (el.textContent || '')
      .replace(/\\s+/g, ' ')
      .trim()
      .includes('9º ano de Ensino Fundamental')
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
    returnByValue = TRUE,
    timeout_ = 60
  )
  
  
  Sys.sleep(3)
  
  
  # =========================================================
  # EXTRAIR ANO + PROFICIÊNCIA
  # =========================================================
  
  resultado <- b$Runtime$evaluate(
    "
(() => {

  const temas = Array.from(
    document.querySelectorAll(
      '[data-theme=\"matematica\"]'
    )
  );

  if (temas.length === 0) {

    return {
      erro: 'Matemática não encontrada'
    };

  }


  const tema = temas[temas.length - 1];


  const grafico =
    tema.querySelector('#desempenho-escola') ||
    tema.querySelector('.desempenho-escola');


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


      /*
        Exemplo:

        2011 221,05
      */

      const resultado =
        texto.match(
          /^(\\d{4})\\s+([0-9]+(?:[.,][0-9]+)?)$/
        );


      if (!resultado) {
        return null;
      }


      return {

        ano:
          parseInt(resultado[1]),

        proficiencia:
          parseFloat(
            resultado[2].replace(',', '.')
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
  
  
  # =========================================================
  # VERIFICAR SE ENCONTROU
  # =========================================================
  
  if (!is.null(resultado$erro)) {
    
    cat(
      "Erro:",
      resultado$erro,
      "\n"
    )
    
    return(NULL)
    
  }
  
  
  if (length(resultado$dados) == 0) {
    
    cat(
      "Nenhum dado encontrado para:",
      co_escola,
      "\n"
    )
    
    return(NULL)
    
  }
  
  
  # =========================================================
  # TRANSFORMAR EM DATA.FRAME
  # =========================================================
  
  desempenho_matematica <- data.frame(
    
    ano = sapply(
      resultado$dados,
      function(x) x$ano
    ),
    
    proficiencia = sapply(
      resultado$dados,
      function(x) x$proficiencia
    )
    
  )
  
  
  cat("\nDados encontrados:\n")
  
  print(desempenho_matematica)
  
  
  # =========================================================
  # CRIAR ESTRUTURA DA ESCOLA PARA O JSON
  # =========================================================
  
  nova_escola <- list(
    
    co_escola = co_escola,
    
    disciplina = "Matemática",
    
    etapa = "9º ano de Ensino Fundamental",
    
    dados = lapply(
      seq_len(nrow(desempenho_matematica)),
      function(i) {
        
        list(
          
          ano =
            as.integer(
              desempenho_matematica$ano[i]
            ),
          
          proficiencia =
            as.numeric(
              desempenho_matematica$proficiencia[i]
            )
          
        )
        
      }
    )
    
  )
  
  
  # =========================================================
  # LER JSON EXISTENTE
  # =========================================================
  
  if (
    file.exists(arquivo) &&
    file.info(arquivo)$size > 0
  ) {
    
    dados_antigos <- tryCatch(
      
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
    
    dados_antigos <- list()
    
  }
  
  
  # =========================================================
  # EVITAR DUPLICAR A MESMA ESCOLA
  # =========================================================
  
  if (length(dados_antigos) > 0) {
    
    dados_antigos <- Filter(
      function(x) {
        
        is.null(x$co_escola) ||
          as.character(x$co_escola) != co_escola
        
      },
      dados_antigos
    )
    
  }
  
  
  # =========================================================
  # ADICIONAR ESCOLA
  # =========================================================
  
  dados_antigos[[
    length(dados_antigos) + 1
  ]] <- nova_escola
  
  
  # =========================================================
  # SALVAR TODAS AS ESCOLAS
  # =========================================================
  
  jsonlite::write_json(
    dados_antigos,
    arquivo,
    pretty = TRUE,
    auto_unbox = TRUE,
    na = "null"
  )
  
  
  cat(
    "\nEscola",
    co_escola,
    "salva com sucesso.\n"
  )
  
  cat(
    "Arquivo:",
    arquivo,
    "\n"
  )
  
  
  return(desempenho_matematica)
  
}

#===============================================================================
# pegar os códigos únicos das escolas
escolas <- unique(inse_2023_pb$CO_ESCOLA)

# percorrer todas as escolas
for (co_escola in escolas) {
  
  cat("\nProcessando escola:", co_escola, "\n")
  
  extrair_e_salvar_saeb(
    co_escola = co_escola
  )
  
}