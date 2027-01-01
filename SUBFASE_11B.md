# Subfase 11B Validação local e complementação de protocolos

Versão 0.99.0.9002. R não está instalado neste ambiente. Nenhuma execução numérica, compilação ou aprovação científica foi realizada.

A auditoria de `tools/local_validate.R` e `tools/local_tasks.R` identificou continuação após falha de parse, ausência de verificação de manifestos internos e ausência de verificação final de integridade da fonte. Foram adicionadas barreiras explícitas. O resumo do check deve existir e não pode conter ERROR ou WARNING. NOTES ainda exigem revisão. O script PowerShell propaga o código de saída sem alterar o pacote. O formulário CSV registra correções orientadas; não há correção automática nem promoção.

Dois executores complementares foram escritos. Contrastes: 2 famílias, 5 números de blocos, 2 efeitos de bloco, 2 hipóteses e 13 configurações inferenciais; 520 combinações. Bootstrap: 2 famílias, 5 números de blocos, 2 esquemas percentil e BCa adicional para cluster com 10 ou 20 blocos; 24 combinações. Preservam sementes, falhas e limites de Monte Carlo. Os coeficientes do modelo misto são na escala de ligação. As tolerâncias existentes não foram relaxadas. O FDR parcial usa Hoeffding; uma execução full pode permanecer inconclusiva. Os executores podem revelar falhas de calibração, especialmente com poucos blocos. Não substituem as simulações anteriores.

O cruzamento de 13 pendências identifica os protocolos complementados e aqueles com cobertura parcial. Permanecem pendentes a calibração de Anodev split plot, a verificação de identidade dos motores opcionais, a calibração diagnóstica externa completa e a inspeção visual. Nenhuma função pública ou código de modelagem em R/ foi alterado. Os testes novos são apenas escritos. A checagem estática original não substitui o parser de R.

Próxima subfase 11C: documentação, vinhetas e pkgdown, versão 0.99.0.9003. A promoção para 1.0.0 depende da validação local e não da publicação no CRAN.
