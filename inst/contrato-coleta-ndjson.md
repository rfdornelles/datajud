# Contrato da coleta incremental NDJSON

Este documento descreve o esquema 1 da coleta criada por
`datajud_coletar_processos()`. O formato é interno ao pacote, mas é documentado
para permitir auditoria, retomada segura e evolução explícita do esquema.

## Por que NDJSON

Cada linha de um arquivo NDJSON é um hit Elasticsearch completo e independente.
Essa organização foi escolhida porque:

- permite gravar uma página de cada vez por tribunal, com um único escritor por diretório;
- evita formar um único objeto JSON proporcional ao tamanho total da coleta;
- permite leitura incremental e inspeção com ferramentas comuns;
- preserva `_source`, `sort` e outros campos brutos necessários à auditoria;
- não adiciona Arrow ou outro sistema de armazenamento como dependência
  obrigatória.

NDJSON não pretende substituir formatos colunares para análise intensiva. Ele é
o formato transacional da coleta: simples, portável e adequado à retomada. Uma
etapa posterior pode converter os arquivos para Parquet, banco de dados ou
tibbles sem alterar o protocolo de download.

## Arquivos

O coletor valida a resposta da API em R e usa RapidJSON via Rcpp para
converter os hits do corpo HTTP em linhas NDJSON. Um limite de registros
pode restringir a gravação aos primeiros hits da página. O cursor acompanha
o último hit gravado. A representação textual de números e escapes pode
variar entre versões. Cada checksum corresponde aos bytes do próprio arquivo.

- `manifesto.json`: estado e metadados da coleta;
- `manifesto.json.anterior`: backup transitório usado somente durante a troca
  atômica do manifesto;
- `pagina-000001.ndjson`, `pagina-000002.ndjson`, ...: páginas concluídas;
- arquivos iniciados por `.pagina-` ou `.manifesto-`: temporários, nunca são
  considerados páginas válidas.

Uma coleta de vários tribunais usa subdiretórios nomeados pela sigla do tribunal.
Cada subdiretório contém os arquivos deste esquema e possui cursor e manifesto
independentes. O diretório pai permite reabrir as coletas existentes como lista
nomeada por sigla.

Uma página só passa a existir depois que seu temporário é fechado e renomeado.
Se o processo for interrompido entre essa renomeação e a atualização do
manifesto, a próxima execução reconcilia a única página órfã sequencial antes
de acessar a rede.

Ao atualizar o manifesto, o pacote renomeia a versão vigente para
`manifesto.json.anterior` e só então promove o novo temporário. Assim não há
cópia parcial sobre o arquivo vigente, inclusive em sistemas nos quais uma
renomeação não substitui um destino existente. Se a execução parar entre as
duas renomeações, o backup é restaurado na retomada.

## Manifesto do esquema 1

Durante a coleta, o pacote mantém em memória o JSON de cada página confirmada
e um índice de cursores por tribunal. Cada atualização reescreve o manifesto
completo, reaproveitando o JSON das páginas anteriores. A retomada reconstrói
essas estruturas a partir do manifesto validado.

O manifesto contém:

- versão do esquema e versão do pacote;
- tribunal;
- consulta sanitizada e seu hash MD5;
- estado, limites vigentes e horários UTC;
- contagens de registros, páginas e requisições concluídas;
- próximo cursor;
- para cada página: número, arquivo, quantidade, primeiro e último `id`, cursor
  de entrada, cursor de saída, checksum MD5 e indicação de reconciliação;
- página e mensagem sanitizada quando ocorre uma falha.

Os estados possíveis são `em_andamento`, `parcial`, `completa`,
`limite_registros` e `limite_paginas`.

Os campos `limites.registros` e `limites.paginas` são gravados como `null`
quando o respectivo argumento é `Inf`. Esse é o padrão, que permite concluir
a coleta ao esgotar os resultados da API. Valores numéricos positivos
representam limites acumulados opcionais por tribunal. Manifestos existentes
com valores finitos continuam compatíveis com o esquema 1 e podem ser
retomados com os limites atuais da chamada.

## Compatibilidade e integridade

Uma retomada somente ocorre quando tribunal, hash da consulta e versão do
esquema são compatíveis. Antes de qualquer nova requisição, o pacote verifica a
numeração das páginas, a cadeia de cursores, as contagens e todos os checksums.
Nenhum arquivo incompatível é sobrescrito automaticamente.

O manifesto nunca armazena a chave pública, headers de autenticação ou o objeto
do cliente HTTP. Mensagens de falha também removem a chave antes da gravação.

## Abertura e materialização

`datajud_abrir_coleta()` lê o manifesto, valida sua estrutura, confirma a
existência dos arquivos referenciados e rejeita páginas NDJSON órfãs. Ela não
lê o conteúdo de todas as páginas nem recalcula todos os checksums. A abertura
percorre os metadados por página, mas não varre o volume de bytes dos hits. O
retorno contém apenas caminhos, consulta sanitizada e metadados.
`print.datajud_coleta()` opera exclusivamente sobre esses metadados e não abre
qualquer página NDJSON.

`datajud_ler_pagina()` é a fronteira explícita de validação do conteúdo e de
materialização: ela confere o checksum e lê somente o arquivo da página
solicitada. O retorno é um
`datajud_resultado`, portanto pode seguir para `tibble::as_tibble()`,
`datajud_ler_processo()` ou `datajud_ler_movimentacoes()` sem conversões
intermediárias. O pacote não fornece leitura implícita de todas as páginas; uma
iteração completa precisa declarar cada página e controlar o volume em memória.
