# Validação e promoção local da versão 1.0.0

Candidata 0.99.0.9005. Nenhum resultado em R foi produzido na preparação desta fonte. A liberação local é independente de CRAN ou GitHub. Não há publicação automática.

## 1. Preparar o ambiente

Instale R, Rtools correspondente (quando necessário), Python 3, Pandoc, Quarto e TeX conforme VALIDACAO_WINDOWS_11.md. Use PowerShell e uma pasta curta. Extraia o ZIP para C:/agri/agriGLMflow. Crie C:/agri previamente. Instale as dependências descritas no DESCRIPTION; registre origem e versão, inclusive gamlss2. Não use a opção smoke para certificar o pacote. Não aceite redução de tolerâncias após observar resultados.

```powershell
cd C:/agri/agriGLMflow
python -B tools/source_integrity.py verify
python -B tools/test_source_integrity.py
python -B tools/test_release_promote.py
& .\tools\validate_windows.ps1 -EvidenceDirectory C:/agri/evidence_smoke -Mode smoke -Scope core
```

Se houver falha, preserve a evidência, reproduza o erro, registre em tools/CORRECOES_LOCAIS.csv, corrija a causa em uma nova cópia e execute novamente. Não modifique resultados esperados para fazer passar um teste. A promoção desta candidata exige o número 0.99.0.9005; se houver correções em nova versão de desenvolvimento, atualize o identificador CANDIDATE do promotor, documente a mudança e regenere o manifesto na nova cópia. Não altere a fonte durante a validação. Ajustes científicos exigem repetir os gates afetados e os testes de regressão; para promoção, execute novamente full all na fonte corrigida.

## 2. Validar a candidata completa

```powershell
& .\tools\validate_windows.ps1 -EvidenceDirectory C:/agri/evidence_full -Mode full -Scope all
python -B tools/release_promote.py template --source . --output C:/agri/review_candidate.csv
```

O modo full all inclui toda a bateria, os executores complementares, a verificação documental e pkgdown. É computacionalmente exigente; preserve os arquivos intermediários e os logs. A existência de um executor não significa calibração bem-sucedida. Não são aceitas execuções smoke nem resultados incompletos.

A planilha CSV de revisão tem 224 registros obrigatórios, 212 históricos e 12 complementares. Use editor UTF-8 que preserve o JSON em criterion e os cabeçalhos. Para cada registro, após conferir evidência real e critério, preencha status com pass apenas se aprovado, evidence_file com caminho relativo ao diretório de evidências (barras /), evidence_sha256 com o SHA-256 desse arquivo, reviewer com identificação e decision_reason com justificativa e referência a métricas/linhas. Gere relatórios de revisão dentro do diretório de evidências para decisões que exigem múltiplos arquivos, citando caminhos e hashes individuais. Exemplo de hash:

```powershell
(Get-FileHash -Algorithm SHA256 -LiteralPath C:/agri/evidence_full/check_status.txt).Hash.ToLowerInvariant()
```

Não marque pass para execução incompleta, falha, resultado inconclusivo, hipótese não estimável sem avaliação, ou procedimento ativo não testado. Gates sobre recursos intencionalmente bloqueados exigem demonstração do bloqueio e justificativa. Não existe dispensa automática. Revise NOTE, skips, calibração dos métodos, falhas de ajuste, limites de Monte Carlo, os formatos de publicação e a identidade visual. O script verifica o preenchimento e a integridade da evidência citada, não a correção científica da avaliação humana. A assinatura do revisor é declaratória, não criptográfica.

## 3. Preparar a fonte 1.0.0 sem liberar

```powershell
python -B tools/release_promote.py prepare --source . --evidence C:/agri/evidence_full --review C:/agri/review_candidate.csv --workspace C:/agri/stage_100
```

O comando exige os 224 registros aprovados, execução full all da candidata, check com zero ERROR e WARNING, testes sem falhas, erros ou warnings, dependências presentes e manifestos coerentes. Gera uma cópia em stage_100/agriGLMflow, altera exclusivamente o campo Version do DESCRIPTION e regenera o manifesto SHA-256. O arquivo preparation.json registra a ligação com as evidências e revisões. Esse estado é staged_not_released, não uma liberação. A fonte candidata não é modificada.

## 4. Validar o artefato exato 1.0.0

```powershell
& C:/agri/stage_100/agriGLMflow/tools/validate_windows.ps1 -EvidenceDirectory C:/agri/evidence_100 -Mode full -Scope core
python -B tools/release_promote.py template --source C:/agri/stage_100/agriGLMflow --output C:/agri/review_final.csv --final
```

Revise os três gates finais, NOTE, skips e artefato exato. O escopo core completo reconstrói as vinhetas, executa check com manual e testes instalados. A evidência científica da candidata pode ser reutilizada somente se a árvore permanecer idêntica exceto pelo campo Version e o manifesto, e se as versões das dependências e versão/plataforma R forem as mesmas. Revise manualmente bibliotecas, origens e ambiente. Se houver outra alteração, revalide a candidata. Nenhum cenário é considerado aprovado apenas pelo código de saída.

## 5. Liberar localmente

```powershell
python -B tools/release_promote.py finalize --source . --evidence C:/agri/evidence_full --review C:/agri/review_candidate.csv --workspace C:/agri/stage_100 --final-evidence C:/agri/evidence_100 --final-review C:/agri/review_final.csv --output C:/agri/release_100
```

O comando verifica novamente as evidências obrigatórias e os arquivos citados, as revisões, a preparação, a árvore e o artefato final. Se aprovado, copia agriGLMflow_1.0.0.tar.gz, os dois CSV de revisão e release_receipt.json para uma pasta nova. O recibo registra hashes e a decisão humana; preserve também as pastas completas de evidência. O mecanismo não autentica revisores nem assina artefatos. Se ocorrer falha de I/O após criar a pasta, não utilize a saída parcial e repita em nova pasta. Nenhuma instalação, publicação ou alteração remota é executada pelo promotor.

## 6. Limitações

O teste Python usa somente fixtures sintéticas para verificar bloqueios e o fluxo de cópia. Não certifica execução do R, PowerShell, testes científicos ou compatibilidade Windows. Os protocolos incompletos descritos em RELEASE_LIMITATIONS_11D.md continuam pendentes. O processo poderá permanecer bloqueado até complementação, correção ou delimitação formal do escopo ativo. Não há garantia de aprovação automática.
