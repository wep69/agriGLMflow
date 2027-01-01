# Validação local no Windows 11

Versão candidata 0.99.0.9004. Este procedimento coleta evidências; não publica, não altera automaticamente o código e não promove versões. Nenhum comando R foi executado no ambiente de preparação.

## Preparação

1. Extraia o ZIP em caminho curto, por exemplo `C:/agri/agriGLMflow`. Instale uma versão do R compatível com as dependências, Rtools correspondente se necessário, Pandoc, e distribuição TeX para o manual e testes de compilação. Utilize uma localidade UTF-8. Confirme que Rscript está no PATH ou use o caminho absoluto do executável. Crie `C:/agri` antes de executar o validador.
2. Em uma sessão R local, instale as dependências ausentes. Inspecione erros de instalação. Não confunda pacotes ausentes com testes aprovados.

```r
options(repos = c(CRAN = "https://cloud.r-project.org",
                  gamlssdev = "https://gamlss-dev.r-universe.dev"))
d <- read.dcf("C:/agri/agriGLMflow/DESCRIPTION")
p <- unique(trimws(sub("\\s*\\(.*", "", unlist(strsplit(d[1, c("Imports", "Suggests")], ",")))))
install.packages(setdiff(c(p, "pkgdown", "roxygen2"), rownames(installed.packages())))
```

Confirme requisitos de versão, inclusive DHARMa e gamlss2; o repositório oficial R-universe fornece gamlss2, cuja disponibilidade no CRAN não foi confirmada. Registre a versão instalada de cada dependência e sua origem. A instalação acima não constitui resolução de versões congeladas. Não misture bibliotecas de versões incompatíveis do R.

## Execução em PowerShell

```powershell
cd C:/agri/agriGLMflow
Rscript --vanilla tools/local_validate.R . C:/agri/evidence_smoke smoke core
Rscript --vanilla tools/local_validate.R . C:/agri/evidence_science_smoke smoke science
Rscript --vanilla tools/local_validate.R . C:/agri/evidence_full_core full core
Rscript --vanilla tools/local_validate.R . C:/agri/evidence_full_science full science
```

Use um diretório de evidência novo a cada execução, fora da árvore do pacote, com diretório pai já existente. `full all` inclui adicionalmente exemplos e pkgdown, mas repete os demais testes. A execução científica completa contém bootstrap aninhado e pode consumir recursos consideráveis. O modo smoke não permite aprovação científica. O modo full executa R CMD build com vinhetas, check com manual e força de Suggests, conforme o escopo. O validador utiliza biblioteca própria para o candidato e verifica o caminho e versão do pacote instalado. Ele não instala dependências automaticamente. O roteiro está escrito e ainda precisa ser testado no Windows.

## Evidências

Preserve `execution_manifest.csv`, `source_md5.csv`, `archive_md5.csv`, versões de dependências, comandos, logs, resultados testthat, 00check.log, resultados das simulações, arquivos de exemplos e site. MD5 é usado apenas para identificar arquivos e detectar alterações acidentais. Status de execução zero significa execução concluída, não gate aprovado. Confira resultados internos, falhas, skips, warnings, notes, cobertura, FDR/FWER e convergência. Os resultados dos cenários que falham ou são inconclusivos não podem ser contados como aprovação.

## Revisão e liberação

* `inst/metadata/release_gate_inventory_11A.csv` preserva os requisitos de cada registro anterior. O campo `release_status` começa pendente; referencie arquivo e linhas de evidência para cada decisão. O inventário não inclui automaticamente todas as restrições dos protocolos não denominados gates; consulte também as tabelas de benchmarks, Anodev e capacidades.
* Valide as funcionalidades ativas, incluindo as oito famílias distribucionais, DHARMa, contrastes, letras, Anodev, bootstrap e múltiplas respostas. Confirme bloqueios intencionais de funcionalidades indisponíveis. Revise separadamente os protocolos ainda sem executor ou com executor parcial. Não remova um gate apenas para liberar a versão.
* Revise os snapshots vdiffr antes de aceitá-los; confira símbolos gregos e colisões, PDF/SVG/PNG/TIFF, editabilidade DOCX, números no Excel, compilação LuaLaTeX/XeLaTeX e HTML. Os tutoriais compilados legados não são evidências desta versão. Compare convenções e aparência com agriExpFlow.
* Em caso de falha, preserve o diretório original, corrija em nova cópia/branch, documente justificativa, escreva teste de regressão e refaça a validação do pacote corrigido. Não altere testes ou tolerâncias pós-hoc para obter aprovação. Não promova somente por código de saída zero.
* A promoção a 1.0.0 requer revisão dos gates, R CMD check com zero ERROR e zero WARNING, NOTES avaliadas individualmente, cobertura e calibração adequadas no escopo declarado, revisão da documentação, conferência das dependências e das limitações, aprovação dos testes e revisão visual. Após alterar a versão para 1.0.0, reconstruir e repetir os checks e testes do artefato exato, guardando a ligação com a evidência científica do código equivalente. Se o código estatístico mudar, repita os gates afetados e a validação de regressão. Publicação no CRAN é uma decisão independente. Não há promoção automática nesta subfase.

Documentação oficial consultada em 12/12/2026:

- https://cran.r-project.org/doc/manuals/R-exts.html
- https://testthat.r-lib.org/reference/test_package.html
- https://pkgdown.r-lib.org/reference/build_site.html
- https://gamlss-dev.r-universe.dev/gamlss2/doc/gamlss2.html

## Complementação 11B

O lançador opcional `tools/validate_windows.ps1` verifica a integridade SHA-256 antes e depois do validador e propaga seu código de saída. Exemplo em PowerShell, dentro da raiz do pacote:

```powershell
& .\tools\validate_windows.ps1 -EvidenceDirectory C:/agri/evidence_11b_smoke -Mode smoke -Scope core
```

Se a política de execução impedir o script, use a chamada direta a Rscript documentada acima. Não altere políticas de segurança globalmente. O validador interrompe o fluxo quando a análise sintática falha, verifica manifestos internos, registra o resumo do check e compara hashes da fonte antes e depois da execução completa. Uma interrupção precoce pode impedir o hash final; preserve os logs existentes. O inventário original conserva os 212 registros. O cruzamento `inst/metadata/release_protocol_crosswalk_11B.csv` vincula 13 pendências históricas a caminhos de evidência e explicita cobertura parcial. Não é uma tabela de aprovação.

O escopo science inclui os executores `contrast_calibration` e `cluster_calibration`. O primeiro gera 40 configurações de dados e 13 combinações de método e ajuste por configuração (520 no total). O segundo avalia dez configurações com 24 combinações de esquema e intervalo. Usa o coeficiente de tratamento na escala de ligação, não média integrada sobre efeitos aleatórios. A simulação completa usa 2.000 réplicas externas por configuração e o bootstrap interno 2.000 réplicas. O custo de reajustes é elevado e pode exigir execução separada em infraestrutura adequada. O smoke é preliminar. As decisões usam limites binomiais exatos para indicadores e Hoeffding para FDP fracionário, incluindo limites de falhas; a margem conservadora pode tornar 2.000 réplicas insuficientes para concluir aprovação de FDR parcial. Nesse caso, predefina uma ampliação do orçamento antes de nova execução, registre a decisão, não flexibilize a tolerância. Não há garantia de calibração.

## Correção orientada

1. Preserve o ZIP de origem, a pasta de evidência e os logs. Classifique falhas de ambiente, sintaxe, API de dependência, inferência, documentação ou recursos computacionais. Não misture problemas de instalação com falhas científicas.
2. Reproduza o menor caso possível em uma nova cópia. Preencha `tools/CORRECOES_LOCAIS.csv`, incluindo gate, hash, comando, erro, causa e teste de regressão. Não edite a evidência original.
3. Corrija a causa, mantendo a família, os estratos e os estimandos declarados. Uma falha de calibração exige reavaliar o método ou restringir seu escopo de forma explícita. Não corrija apenas o resultado esperado dos testes nem reduza a quantidade de réplicas para obter aprovação.
4. Incremente a versão de desenvolvimento e execute novamente smoke e full para a fonte corrigida. Confira os 212 registros com evidência individual, incluindo revisão humana de formatos e notas. Não marque gates parciais como aprovados. O código de saída zero não promove a versão.

## Documentação 11C

O escopo `all` inclui a tarefa documental, que confere os argumentos da API instalada, analisa sintaticamente os trechos das 25 vinhetas e dois tutoriais atuais e, em modo full, exige os 25 HTML instalados. Ver `documentation/VALIDACAO_DOCUMENTAL.md`. A análise sintática não equivale à execução dos exemplos nem à inspeção visual.

## Integridade e reprodutibilidade 11D

Prefira o lançador PowerShell `tools/validate_windows.ps1`. Antes e depois da execução, ele verifica todos os arquivos da fonte contra `tools/source_sha256.csv`, exceto o próprio manifesto e metadados .git. Não regenere o manifesto original para contornar uma falha. Em uma nova cópia corrigida, incremente a versão e gere um novo manifesto com `python tools/source_integrity.py write` (Python 3), preservando a evidência anterior. A verificação independente pode ser feita com `& .\tools\verify_source.ps1` ou `python tools/source_integrity.py verify`. O SHA-256 detecta alterações, mas não é assinatura digital. Verifique também o hash do ZIP distribuído.

Os workers locais registram RNG, contrastes e bibliotecas e fixam Mersenne-Twister, Inversion e Rejection. O validador registra a dependência efetivamente escolhida pelo caminho de bibliotecas, ferramentas externas e localidade. O registro de versões não constitui lockfile nem garante resultados idênticos em diferentes plataformas ou versões. A chamada direta a Rscript mantém a verificação MD5 anterior, mas não executa automaticamente o verificador SHA-256. Os testes PowerShell e R permanecem pendentes. Consulte `documentation/RELEASE_LIMITATIONS_11D.md` e `inst/metadata/release_gate_review_11D.csv` antes de decidir a promoção.

Copie o ledger de revisão para o diretório de evidências antes de preencher decisões; não altere o CSV da fonte imutável. Execute `python tools/test_source_integrity.py` para repetir os testes independentes do verificador Python.

## Kit de promoção 11E

A versão candidata 0.99.0.9005 inclui `tools/release_promote.py`. Siga `documentation/PROMOCAO_LOCAL_11E.md` para o fluxo completo, revisão dos 224 gates e preparação condicionada da versão 1.0.0. A fonte 1.0.0 preparada não é uma versão liberada. A liberação local exige nova execução full core e revisão do artefato exato. A promoção não realiza publicação no CRAN ou GitHub. Os testes mecânicos Python não são evidência científica.
