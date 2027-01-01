# Subfase 11A Auditoria cumulativa e preparação da versão candidata

Base 0.10.0.9004. Candidata 0.99.0.9001. Sem execução de R nesta etapa.

## Evidência estática

O checker foi executado após as alterações. O arquivo agriGLMflow_static_validation.txt contém a saída real. A comparação das exportações com o ZIP original 0.1.0 mostrou 66 símbolos originais preservados, 28 novos, 94 no total. As 94 exportações têm uma definição e uma entrada Rd encontradas pelo inventário; isto não valida assinaturas, exemplos ou métodos S3. Há 61 arquivos de testes e 283 ocorrências de test_that, não executadas. A busca lexical de chamadas qualificadas em R/ não apontou namespaces não declarados em DESCRIPTION; isso não é auditoria de todas as dependências dinâmicas, exemplos e versões.

A ferramenta release_inventory.py consolidou 212 registros de 26 arquivos de gates, todos pendentes. O inventário preserva a classificação original: 154 pending_local, 24 pending_local_R, 8 pending, 8 runner_written, 6 protocol_only, 5 test_written, 3 pending_protocol_extension, 2 pending_implementation e 2 pending_protocol_execution. Não são 212 testes independentes; há critérios sobrepostos.

## Correções

NEWS.md reintegrado ao build; referência a logotipo inexistente removida; instruções sobre tutoriais HTML corrigidas (compilados históricos, excluídos do build); versão da citação obtida dos metadados do pacote; autores reproduzidos de DESCRIPTION; caracteres não ASCII das mensagens Anodev representados por escapes Unicode; configuração básica pkgdown adicionada; repositório oficial adicional para gamlss2 declarado. Nenhum algoritmo estatístico foi alterado intencionalmente. O checker passou a incluir scripts de exemplo e ferramentas R. A verificação de referências históricas não foi refeita nesta subfase.

## Pendências priorizadas

| Prioridade | Pendência | Critério |
|---|---|---|
| Alta | Build, check, instalação, testthat e disponibilidade de todos os motores | Logs reais, versão e biblioteca verificadas, zero ERROR e WARNING, NOTES avaliadas |
| Alta | Simulações congeladas e protocolos complementares | Evidência por cenário e réplica, cobertura, FWER, FDR e incerteza Monte Carlo; inconclusivos não passam |
| Alta | Efeitos aleatórios distribucionais e modelos fora dos adaptadores | Manter bloqueio explícito ou implementar e calibrar; nunca remover estratos automaticamente |
| Alta | BCa paramétrico/multiestrato, wild cluster bootstrap, IC simultâneo bootstrap e cobertura BCa/mista | Manter limitações explícitas; validar apenas escopo implementado |
| Alta | Validação de identidade de linhas dos motores opcionais, DHARMa e inferência por categoria | Comparação com motor nativo e testes de permutação |
| Alta | Gates sem executor completo, inclusive multiplicidade planejada e cobertura simultânea | Complementar protocolo e coletar evidência; não aprovar pelo mero retorno do executor |
| Média | API, argumentos, defaults, documentação Rd e depreciações | Revisão semântica e testes de regressão além da presença de exportações |
| Média | vdiffr, gráficos, exportações e identidade agriExpFlow | Inspeção visual, snapshots aprovados, integridade dos documentos |
| Média | PSOCK e memória no Windows | Concordância serial/paralela e recursos medidos |
| Média | pkgdown, vinhetas e tutoriais compilados | Recompilar a partir do código candidato; revisão bilíngue |
| Baixa | Metadados e política de publicação | Confirmar autores, contatos e disponibilidade dos Suggests; publicação separada da versão local |

## Validador

Leia VALIDACAO_WINDOWS_11.md. Scripts tools/local_validate.R e tools/local_tasks.R foram escritos para isolar a biblioteca do candidato e coletar comandos, logs, versões, manifestos e resultados. Nenhum deles foi executado em R. Não há promoção automática. A execução completa não substitui a revisão de todos os gates e dos protocolos sem executor. O código-fonte e os relatórios anteriores foram preservados, exceto as mudanças registradas. Nenhuma figura ou documento compilado novo foi produzido.

Próxima subfase 11B: revisão do validador, cobertura dos gates sem executor e procedimento de correção local e promoção controlada a 1.0.0.
