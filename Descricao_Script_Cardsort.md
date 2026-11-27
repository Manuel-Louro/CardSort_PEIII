# Descrição do script de análise do card sort

Este documento acompanha `CardSorting_Script_Final.R` e explica o que cada secção faz e as decisões usadas. A análise parte das respostas do Maze, calcula como os cartões foram agrupados e cria uma proposta plana para apoiar a preparação do tree test. A proposta não é um menu final: os grupos e os seus nomes devem ser revistos.

## pacotes

Carrega os pacotes usados no resto do script:

- `dplyr` para filtrar, resumir e juntar tabelas;
- `readr` para ler e escrever CSVs;
- `tidyr` para transformar dados, sobretudo no mapa de coocorrências;
- `stringdist` para comparar nomes de categorias;
- `cluster` para calcular a silhouette;
- `ggplot2` para criar gráficos.

## ler ficheiros

Lê os cinco ficheiros exportados do Maze:

- `CS_P1.csv`: cartões agrupados e respostas do card sort;
- `CS_Idade.csv`: idade;
- `CS_Genero.csv`: género;
- `CS_Dificuldade.csv`: resposta e sentimento sobre a dificuldade;
- `CS_comentario.csv`: comentário e sentimento.

Os ficheiros são lidos a partir da pasta de trabalho do R. Os nomes das colunas usados no código têm de corresponder aos nomes presentes nos CSVs.

## limpar cartoes

`limpar_cartao()` transforma o nome do cartão em texto, substitui quebras de linha e tabulações por espaços e remove espaços repetidos no início, no fim e entre palavras.

Depois, o script converte o `Tester ID` em texto e guarda o nome limpo do cartão na coluna `cartao`. O ID em texto evita problemas ao juntar tabelas em que o mesmo identificador possa ter sido lido com tipos diferentes.

O script interrompe a execução se não houver linhas, se algum nome de cartão ficar vazio ou se o mesmo participante tiver o mesmo cartão mais do que uma vez.

Para decidir que conjunto de cartões usar como referência, reúne os cartões distintos de cada participante e conta quantas vezes aparece cada conjunto. Usa o conjunto mais frequente, desde que tenha uma única maioria e apareça pelo menos duas vezes. Se houver empate ou nenhum conjunto repetido, a análise para, em vez de escolher uma referência arbitrária.

## limpar respostas

`parse_idade()` tenta extrair uma única idade numérica da resposta. Respostas vazias, que não tenham exatamente um número ou que indiquem uma idade superior a 100 ficam como `NA`.

As respostas de género, dificuldade e comentário são limpas de quebras de linha e espaços desnecessários. Respostas vazias são convertidas para `NA`. Os IDs destas tabelas também são tratados como texto para permitir as junções.

## juntar participantes

Cria uma lista única de IDs encontrados em qualquer um dos cinco ficheiros. Assim, também ficam registadas pessoas que responderam às perguntas demográficas ou abertas, mas não fizeram o card sort.

Para cada participante com registos de cartões, resume:

- o número de cartões distintos;
- o conjunto de cartões;
- a duração do estudo;
- a data de conclusão.

Se um participante tiver várias durações ou datas de conclusão diferentes, o script interrompe a execução, porque não há um valor único e consistente para usar.

Um participante é considerado completo quando o conjunto de cartões coincide exatamente com o conjunto de referência e existe uma data de conclusão. A coluna `usar` recebe esse resultado e determina quem entra na análise do card sort.

`estado_tempo` classifica a participação como sem card sort, incompleta, sem duração, demasiado longa (mais de 3600 segundos), demasiado rápida (menos de 45 segundos) ou `ok`. Estas classificações descrevem os dados; não excluem, por si só, participantes. A exclusão da análise do card sort depende da condição `completo`.

## resumir participantes

Conta os participantes excluídos por motivo e mostra esse resumo na consola

Calcula e mostra o número de participantes usados, a idade média e o desvio-padrão, e a distribuição por género. A tabela `feedback_qual` reúne, para todos os IDs, o estado de conclusão, duração, dados demográficos e respostas às perguntas de dificuldade e comentário. É guardada mais à frente.

## limpar categorias

`limpar_texto()` passa os rótulos para minúsculas, substitui quebras de linha, normaliza espaços e dá o rótulo `sem_rotulo` às respostas vazias.

Para cada cartão, usa `Participant typed` quando essa resposta não está vazia, caso contrário, usa `Grouped category`. Junta estas respostas à tabela de participantes e mantém apenas quem foi classificado como completo.

Rótulos com mais de 45 caracteres são substituídos por `indefinido_texto_longo`, devido a participantes que escreveram dúvidas e questões no nome das categorias (textos longos)

Depois, cada rótulo é classificado como:

- temático
- residual, se estiver vazio, indefinido ou demasiado longo
- `outros`, se o rótulo for “outro” ou “outros” ( inesperado :o )


## juntar categorias parecidas

`simplificar_rotulo()` cria uma versão temporária dos rótulos para comparação: remove acentos e pontuação, passa o texto para minúsculas, retira palavras comuns e normaliza plurais simples. Esta versão serve para comparar rótulos, não substitui diretamente o texto apresentado no resultado.

O script compara apenas categorias temáticas. Usa duas medidas diferentes:

- **Jaro-Winkler**, que compara os próprios textos dos rótulos depois de simplificados. A pontuação vai de 0 a 1: quanto mais parecidos forem os textos, mais perto de 1 fica o resultado. É tolerante a pequenas diferenças de escrita, como letras trocadas ou em falta.
- **Similaridade coseno**, que não compara palavras. O script representa cada rótulo como um vetor: cada posição corresponde a um cartão e o valor indica quantas vezes esse cartão foi agrupado com aquele rótulo. Compara o ângulo entre os dois vetores através do produto escalar dividido pelo comprimento de cada vetor. Como as contagens não são negativas, o resultado fica entre 0 e 1. Valores altos indicam que os rótulos foram usados para agrupar conjuntos de cartões parecidos.

Com estas medidas, duas categorias são juntadas quando:

- a pontuação Jaro-Winkler é pelo menos 0,88; ou
- a pontuação Jaro-Winkler é pelo menos 0,78 e a similaridade coseno dos seus vetores de cartões é pelo menos 0,60.

Ou seja, a segunda regra permite juntar rótulos que não são tão parecidos na escrita, mas que os participantes usaram para agrupar cartões semelhantes.

Antes de juntar grupos que já possam conter mais de uma categoria, exige que a pontuação Jaro-Winkler entre todos os rótulos dos grupos seja pelo menos 0,75. Esta condição reduz a possibilidade de formar cadeias de rótulos muito diferentes através de junções sucessivas.

O nome final de cada conjunto é o rótulo mais frequente. 

Jaro-Winkler: https://metricgate.com/docs/pt/text-similarity-jaro-winkler/


## calcular coocorrencias

Ordena os cartões e cria uma matriz quadrada. Para cada participante completo, soma um ponto a cada par de cartões que foi colocado na mesma categoria. Divide a matriz pelo número de participantes para obter a proporção de coocorrência entre cada par.


Assim, cartões sempre agrupados ficam próximos. Cartões raramente agrupados ficam mais distantes. A diagonal, que representa a distância de um cartão a si próprio, é definida como zero.


## escolher grupos

Testa três métodos de clustering hierárquico: `ward.D2`, `average` e `complete`. Para cada método, calcula soluções desde k=2 até k=X. X é o menor valor entre 10 e o número de cartões menos 1. Neste caso, com 39 cartões, testa valores de k de 2 a 10.

Para cada solução, calcula a silhouette média. O script ordena os resultados da maior para a menor e escolhe automaticamente a primeira como sugestão. 

Todas as soluções avaliadas são guardadas em `resultados_clustering.csv`. A consola mostra a solução escolhida e as cinco melhores alternativas. 


## medir estabilidade

Usa bootstrap para avaliar se os cartões de cada grupo tendem a continuar juntos quando se reamostram participantes:

1. Faz 200 reamostragens de participantes, com reposição.
2. Em cada reamostragem, recalcula coocorrências, distâncias e clusters usando o método e o número de grupos escolhidos.
3. Calcula, para cada par de cartões, a proporção de reamostragens em que ficaram no mesmo grupo.
4. Para cada grupo original, calcula a média dessas proporções entre os pares de cartões do grupo.

O valor é uma medida de estabilidade interna do grupo

## sugerir rotulos

Para cada cartão, encontra o rótulo mais frequente entre os participantes e guarda também a respetiva contagem face ao número de participantes válidos.

Para cada grupo, escolhe como nome sugerido o rótulo temático mais frequente entre os seus cartões.

Como grupos diferentes podem receber o mesmo rótulo, o campo `rever_rotulo` assinala os nomes repetidos. O script não tenta inventar nomes finais nem hierarquias: a revisão dos nomes é uma **decisão a tomar antes do tree test**.

O ficheiro da árvore inclui ainda:

- `grupo_id` e `n_cartoes_grupo`
- `no_tree_test`, o rótulo sugerido para o grupo
- `coesao`, a coocorrência média de cada cartão com os restantes cartões do seu grupo
- `estabilidade_grupo`, o resultado do bootstrap para esse grupo
- `rotulo_frequente`, o rótulo mais usado para aquele cartão
- `tipo_item`, uma classificação simples baseada em palavras no nome do cartão. Cartões com termos como “cookies”, “privacidade”, “legal”, “acessibilidade”, “mapa do site” ou “contacta” são marcados como `utilitario_ou_rodape`, os restantes ficam como `navegacao`. Trata-se de uma sugestão que pensei fazer sentido, em particular depois de ter ouvido o que foi dito pelos participantes do moderated.


## guardar resultados

Na execução habitual, o script cria três CSVs:

- `arvore_proposta_tree_test.csv`: um registo por cartão, com grupo sugerido, métricas e sinalização de rótulos repetidos
- `feedback_qualitativo_card_sort.csv`: estado, duração, dados demográficos e respostas abertas de todos os participantes encontrados
- `resultados_clustering.csv`: método, número de grupos, silhouette média e indicação da solução sugerida


## graficos

Cria `silhouette_clusters.png`, que mostra a silhouette média por número de grupos para cada método. Ajuda a comparar as soluções candidatas

Cria também `coocorrencia_cartoes.png`, um heatmap das proporções de coocorrência. Os cartões são ordenados segundo o dendrograma, para facilitar a leitura de padrões próximos


## desenhar dendrograma

Acrescenta ao nome de cada cartão o seu rótulo mais frequente e desenha o dendrograma do método escolhido. .

O gráfico é guardado como `dendrograma_clusters.png`

# decisões a ter em conta


- A solução de clustering é uma sugestão automática baseada na maior silhouette média entre os candidatos testados. Deve ser revista, sobretudo quando várias soluções têm valores próximos.
- A proposta é plana e não é ainda uma árvore final para o tree test. Os rótulos repetidos precisam de ser revistos em conjunto.
- A análise fatorial sugerida pelo professor foi ponderada, mas, devido à amostra tão pequena que temos, achámos melhor não seguir com esse teste. Tendo mais cards do que participantes, a AFE fica logo à partida impossibilitada, visto que acaba por ser gerada uma matriz não positiva definida.
