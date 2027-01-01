# Subfase 11D

Versão 0.99.0.9004. Auditoria final estática de integridade e reprodutibilidade. A versão de origem é 0.99.0.9003. Preservadas 94 exportações, incluindo as 66 originais. A comparação estática encontrou 53 assinaturas originais idênticas e 13 com argumentos adicionais ou defaults alterados, sem retirada ou alteração da ordem dos argumentos originais. Não certifica comportamento binário ou semântico.

Os registros originais scenario_grid.csv (188 cenários) e seeds.csv (12.000 sementes únicas) são idênticos byte a byte aos do ZIP 0.1.0. A grade científica complementar mantém 46 IDs e sementes únicos. O executor confere integridade estrutural das sementes. A simulação inversa gaussiana passa a falhar explicitamente quando statmod está ausente, em vez de retornar réplicas NULL. statmod e pkgdown foram declarados em Suggests. Os workers bootstrap passam a conferir a versão do pacote. O validador local registra o ambiente e fixa o gerador aleatório e contrastes em seus processos de análise; isso não constitui um lockfile.

O manifesto SHA-256 cobre a árvore da fonte, exceto o próprio manifesto e .git. O lançador PowerShell verifica antes e depois do processo. O verificador Python permite regeneração explícita em uma nova versão corrigida. O manifesto detecta mudanças, ausências e inclusões; não é assinatura digital.

Os 212 registros de gates permanecem pendentes, com os campos originais preservados no novo ledger. Consulte documentation/RELEASE_LIMITATIONS_11D.md. Nenhum teste em R, simulação, renderização, comando PowerShell ou publicação foi executado neste ambiente. A subfase 11E deverá definir a promoção condicionada, não automática a partir de um simples código de saída zero.
