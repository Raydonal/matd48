# Princípios do delineamento de experimentos {#principios}



Um experimento bem desenhado responde a uma pergunta causal antes mesmo de qualquer dado ser
coletado — a análise estatística só formaliza uma conclusão que o desenho já tornou possível. Um
experimento mal desenhado, por outro lado, não é salvo por nenhuma técnica de análise, por mais
sofisticada que seja [@fisher1935design; @boxhunterhunter2005]. Este capítulo estabelece o
vocabulário e os três princípios estruturais — **repetição**, **aleatorização** e
**controle local (blocagem)** — que sustentam todo o resto do curso.


```{=html}
<div class="caixa-aviso">
<strong>O fio do livro: controlado × não controlado</strong><br>
A pergunta que organiza todo o livro é <strong>quem decidiu qual unidade recebe qual tratamento</strong>.
Num <strong>experimento controlado</strong>, o pesquisador atribui o tratamento, de preferência por
sorteio; num <strong>estudo não controlado</strong> (observacional), ele só registra o que aconteceu.
Este capítulo define os dois, mostra por que a confusão (<em>confounding</em>) é o que os separa e
prova, com o modelo de resultados potenciais, que o sorteio resolve o problema. Cada capítulo
seguinte retoma a mesma pergunta para o delineamento que apresenta e termina com uma seção que
simula a versão não controlada do seu exemplo.
</div>
```

## O método científico e o papel do delineamento experimental {#metodo-cientifico}

Antes de qualquer definição técnica, vale situar a pergunta que motiva a disciplina inteira: *por
que planejar um experimento é, em si, um problema estatístico?* A resposta passa pelo que se
entende por **método científico** — e por como a estatística, historicamente, deixou de ser só a
ferramenta que resume dados já coletados para se tornar parte do próprio desenho da investigação.

### O ciclo empírico: de observação a hipótese testável

Uma forma padrão de descrever a investigação científica é como um ciclo: observação de um
fenômeno $\rightarrow$ formulação de uma hipótese que o explica $\rightarrow$ dedução de uma
**predição testável** a partir dessa hipótese $\rightarrow$ coleta de dados desenhada para
confrontar a predição $\rightarrow$ confronto (a hipótese sobrevive, é refinada ou é descartada).
Popper [-@popper1959logic] insistiu num ponto que orienta todo o curso: uma hipótese só é
cientificamente informativa se for **falseável** — se existir, em princípio, algum resultado
observável que a contradiga. Uma alegação causal que "explica" qualquer padrão de dados possível
não é uma hipótese científica, é uma hipótese vazia.

<div class="figure" style="text-align: center">
<img src="../Aulas2026/assets/images/circular_flowchart.png" alt="O ciclo empírico: observação, hipótese, predição testável, coleta de dados desenhada para confrontar a predição, e confronto (a hipótese sobrevive, é refinada ou é descartada). O delineamento de experimentos atua na terceira e na quarta etapas." width="46%" />
<p class="caption">(\#fig:fig-ciclo-empirico)O ciclo empírico: observação, hipótese, predição testável, coleta de dados desenhada para confrontar a predição, e confronto (a hipótese sobrevive, é refinada ou é descartada). O delineamento de experimentos atua na terceira e na quarta etapas.</p>
</div>

O delineamento de experimentos entra exatamente nesse ponto do ciclo: ele é a engenharia de **como
coletar dados que de fato têm o poder de contradizer a hipótese**, caso ela seja falsa. Um
delineamento fraco (sem repetição, sem aleatorização, com fontes de confusão não controladas)
produz dados que "confirmam" a hipótese do pesquisador quase independentemente de ela ser
verdadeira — o oposto do que Popper pede. Um delineamento forte é desenhado precisamente para dar
à hipótese uma chance real de falhar o teste. Voltaremos a essa ideia de forma operacional na
Seção \@ref(tres-aspectos), onde repetição, aleatorização e controle local aparecem como as três
famílias de decisões que tornam um experimento capaz de refutar (ou não) a hipótese que o motivou.

### Observação vs. experimentação: por que "controlado" importa

Nem todo estudo empírico é um experimento. Um **estudo observacional** registra o que já aconteceu
ou aconteceria de qualquer forma — o pesquisador não decide quem recebe qual tratamento, só
observa e mede. Um **estudo experimental** é aquele em que o próprio pesquisador **atribui** o
tratamento às unidades, idealmente por sorteio. A diferença parece pequena, mas tem consequências
lógicas enormes: em um estudo observacional, qualquer diferença encontrada entre grupos pode ser
devida ao tratamento *ou* a alguma outra característica que levou aquelas unidades a receber
aquele tratamento (auto-seleção, viés de indicação clínica, tendência histórica). "Correlação não
implica causalidade" é o resumo popular desse problema. Em um estudo experimental bem desenhado, a
atribuição do tratamento é decidida pelo pesquisador (por sorteio), não pela unidade nem por
nenhuma característica dela — e é esse fato, formalizado com rigor na Seção \@ref(neyman-rubin),
que permite interpretar uma diferença observada como efeito causal.

Dados observacionais não são inúteis: eles costumam ser ótimos para mostrar **que existe** um
problema, e ruins para dizer **qual é a causa** [@dean2017design]. Imagine uma estufa em que as
mudas da bancada 3 crescem sistematicamente menos que as das outras. Os registros não distinguem
as explicações possíveis: a bancada recebe menos luz, a bandeja de substrato veio de um lote ruim,
ou o técnico responsável por aquela bancada rega de outra maneira. Um experimento resolve a
questão **movendo de propósito** cada candidato a causa: trocar as bandejas de bancada (se o
crescimento ruim acompanha a bandeja, a culpa é do substrato), trocar os técnicos entre bancadas
(se acompanha o técnico, é a rega), e sortear essas trocas para que nenhuma outra mudança ande
junto com elas. Por isso a **regra de atribuição** das unidades aos tratamentos é uma decisão de
planejamento, tomada antes da coleta, e não um detalhe de análise: é ela que transforma um registro
do que aconteceu numa comparação capaz de apontar causas.

### Uma nota histórica: quantificar, controlar, e só depois formalizar

Os ingredientes que compõem o delineamento experimental não nasceram juntos. Jan Baptist van
Helmont, no século XVII, pesou 90 kg de solo seco, plantou nele um salgueiro de 2,25 kg e o regou
apenas com água por cinco anos: ao final, o solo havia perdido pouco mais de 0,1 kg enquanto a
árvore ganhara quase 74 kg — evidência de que a massa da planta vinha majoritariamente da água, não
do solo (hoje sabemos que vem também do CO₂ do ar; o método de van Helmont, medir em vez de
especular, é o que importa reter). Um século depois, Joseph Priestley perguntou se uma planta
conseguiria "restaurar" o ar de uma câmara fechada em que uma vela já havia se apagado: sem planta,
uma vela nova não voltava a queimar; com planta, dias depois, voltava. A comparação entre os dois
cenários — não a simples observação de que "com planta funcionou" — é o que permitiu atribuir o
efeito à planta e não a alguma outra mudança concomitante (temperatura, tempo, luz). Van Helmont
contribuiu o primeiro ingrediente do delineamento moderno (quantificação precisa); Priestley, o
segundo (comparação contra um controle). Faltavam ainda repetição e aleatorização — e é exatamente
aí que entra Fisher.

<div class="figure" style="text-align: center">
<img src="../Aulas2026/assets/images/Van_Helmont_Experiment.jpg" alt="Os dois pioneiros. Esquerda: o experimento de van Helmont, um salgueiro plantado em solo previamente pesado e regado só com água por cinco anos; ao final, a árvore ganhou quase 74 kg e o solo perdeu cerca de 0,1 kg. Direita: os experimentos de Priestley com redomas de vidro: a vela sozinha apaga (1), o camundongo sozinho morre (2), a planta sozinha sobrevive (3), e, junto de uma planta, a vela queima por mais tempo (4) e o camundongo sobrevive (5)." width="48%" /><img src="../Aulas2026/assets/images/priestly.jpg" alt="Os dois pioneiros. Esquerda: o experimento de van Helmont, um salgueiro plantado em solo previamente pesado e regado só com água por cinco anos; ao final, a árvore ganhou quase 74 kg e o solo perdeu cerca de 0,1 kg. Direita: os experimentos de Priestley com redomas de vidro: a vela sozinha apaga (1), o camundongo sozinho morre (2), a planta sozinha sobrevive (3), e, junto de uma planta, a vela queima por mais tempo (4) e o camundongo sobrevive (5)." width="48%" />
<p class="caption">(\#fig:fig-pioneiros)Os dois pioneiros. Esquerda: o experimento de van Helmont, um salgueiro plantado em solo previamente pesado e regado só com água por cinco anos; ao final, a árvore ganhou quase 74 kg e o solo perdeu cerca de 0,1 kg. Direita: os experimentos de Priestley com redomas de vidro: a vela sozinha apaga (1), o camundongo sozinho morre (2), a planta sozinha sobrevive (3), e, junto de uma planta, a vela queima por mais tempo (4) e o camundongo sobrevive (5).</p>
</div>

Os números de van Helmont cabem em quatro linhas, e é justamente essa a lição: sem a medição, a
comparação nem existiria — "a árvore cresceu" não é uma afirmação testável; "a árvore ganhou
73,85 kg enquanto o solo perdeu 0,1 kg" é.


``` r
peso_inicial_arvore <- 2.25; peso_inicial_solo <- 90.0   # kg
peso_final_arvore   <- 76.1; peso_final_solo   <- 89.9
c(ganho_arvore_kg = peso_final_arvore - peso_inicial_arvore,
  perda_solo_kg   = peso_inicial_solo - peso_final_solo)
```

```
## ganho_arvore_kg   perda_solo_kg 
##           73.85            0.10
```

O painel de Priestley (Figura \@ref(fig:fig-pioneiros), à direita) mostra por que o controle é
indispensável: a observação isolada "com planta, a vela voltou a queimar" não distingue o efeito da
planta de qualquer outra mudança que aconteceria de todo modo com o passar dos dias; só a
comparação com a redoma **sem** planta, sob as mesmas condições, permite atribuir a diferença à
planta. Sem grupo controle, "funcionou" não quer dizer nada — funcionou *em relação a quê*?

A formalização estatística de repetição, aleatorização e blocagem como resposta metodológica ao
problema da causalidade nasce do trabalho de Ronald A. Fisher na estação agrícola experimental de
Rothamsted (Inglaterra), entre 1919 e 1933, sistematizado em @fisher1935design. Antes de Fisher, os
ensaios agrícolas comparavam parcelas de terra "parecidas" escolhidas por julgamento do
pesquisador — um procedimento vulnerável exatamente ao problema de confusão discutido acima: solo
mais fértil, mais exposto ao sol ou mais próximo de uma fonte de água não é escolhido ao acaso, e
qualquer diferença de produtividade entre parcelas "tratadas" e "controle" fica misturada com essas
diferenças pré-existentes. A contribuição de Fisher foi perceber que a *aleatorização deliberada*
resolve o problema de confusão de forma que nenhuma quantidade de julgamento cuidadoso do
pesquisador consegue igualar — porque neutraliza inclusive fontes de confusão que o pesquisador
nem sabe que existem (formalizaremos isso na Seção \@ref(neyman-rubin)). Dessa origem agrícola, o
delineamento experimental se espalhou para a indústria (Box, a partir dos anos 1960, com fatoriais
$2^{k-p}$ — Capítulo 6), para ensaios clínicos, e mais recentemente para testes A/B em produtos
digitais [@owen2020experimental] — o mesmo arcabouço lógico, aplicado a domínios muito diferentes,
é o fio que conecta os exemplos de psicologia, agricultura e ciência de dados usados ao longo deste
livro.

### Confusão (*confounding*): o problema que a aleatorização resolve

Já que a palavra vai reaparecer com frequência, vale uma definição precisa. Duas variáveis estão
**confundidas** quando seus efeitos sobre a resposta não podem ser separados a partir dos dados
observados — tipicamente porque uma delas determinou (ou influenciou fortemente) os valores da
outra. O exemplo clássico [@owen2020experimental]: se todas as unidades do grupo tratado são
medidas de manhã e todas as do grupo controle à tarde, qualquer diferença encontrada mistura o
efeito do tratamento com o efeito do horário do dia — os dois são **perfeitamente confundidos**, e
nenhuma análise estatística, por mais sofisticada, consegue desembaraçá-los a partir desses dados.
O mesmo acontece se tratamento e controle são medidos por instrumentos diferentes, em laboratórios
diferentes, ou — o caso mais comum em ciência de dados — quando se compara um grupo "tratado
agora" com um **controle histórico** ("como era antes"): qualquer tendência de fundo ao longo do
tempo (sazonalidade, aprendizado, mudança de público) fica confundida com o efeito do tratamento.

Confusão pode envolver uma variável **conhecida e medida** (nesse caso, ao menos em princípio, ela
poderia ser incluída no modelo como covariável — Seção \@ref(ancova) do Capítulo 3) ou uma variável
**desconhecida ou não medida** — o caso mais perigoso, porque não há como incluí-la em nenhum
modelo. É exatamente aqui que a aleatorização mostra sua força: ao sortear a atribuição do
tratamento, o pesquisador garante que *nenhuma* variável — medida ou não, conhecida ou não —
fica sistematicamente desbalanceada entre os grupos, em expectativa. A prova formal desse fato, via
o modelo de resultados potenciais, é o conteúdo da Seção \@ref(neyman-rubin) a seguir.

```{=html}
<div class="caixa-discussao">
<strong>Para discutir</strong>
<ol>
<li>Uma empresa de tecnologia observa que usuários que ativam uma nova funcionalidade têm
maior retenção do que os que não ativam, e conclui que a funcionalidade "causa" retenção. Que
variável não medida poderia estar confundida com a decisão de ativar a funcionalidade?</li>
<li>Em que sentido o critério de falseabilidade de Popper ajuda a distinguir um bom desenho
experimental (que arrisca refutar a hipótese do pesquisador) de um desenho "confirmatório" (que
tende a produzir evidência favorável à hipótese independentemente dela ser verdadeira)?</li>
</ol>
</div>
```

## Unidades experimentais e unidades amostrais {#unidades}

Duas ideias que se confundem com frequência, mas que têm papéis estatísticos muito diferentes:

- **Unidade experimental (UE):** a menor entidade a que um tratamento é atribuído de forma
  independente. É o nível em que a *aleatorização* acontece.
- **Unidade amostral (ou unidade de observação):** a entidade em que a variável resposta é
  efetivamente medida. Pode coincidir com a unidade experimental ou não.

Quando várias unidades amostrais vêm da mesma unidade experimental, dizemos que há
**subamostragem** (ou pseudorreplicação, se isso for ignorado na análise). Tratar subamostras como
se fossem repetições independentes do tratamento é um dos erros mais comuns — e mais graves — em
análise de experimentos, porque infla artificialmente o tamanho amostral e reduz erros-padrão de
forma não legítima.

```{=html}
<div class="caixa-aplicacao">
<strong>Aplicação — Psicologia: técnicas de estudo e desempenho em prova</strong><br>
Um professor quer comparar três técnicas de estudo — <em>releitura</em>, <em>flashcards</em> e
<em>teste-prática</em> — quanto ao desempenho em uma prova de vocabulário. Ele recruta 30
estudantes e atribui aleatoriamente cada um a uma das três técnicas (10 por grupo). Cada
estudante estuda uma lista de 40 palavras e depois responde a <strong>duas provas paralelas</strong>
(versões A e B, aplicadas em sequência) sobre o mesmo material.
</div>
```

Aqui, a **unidade experimental é o estudante** — é nele que a técnica de estudo (o tratamento) é
aplicada, e é impossível "sortear de novo" a técnica para uma prova sem sortear de novo o
estudante. A **unidade amostral é cada prova respondida**: há duas medições (subamostras) por
estudante. Se o pesquisador tratasse as 60 provas como 60 réplicas independentes do experimento,
estaria contando cada estudante duas vezes, ignorando que as duas notas de uma mesma pessoa são
correlacionadas — um erro clássico de pseudorreplicação (voltaremos a isso formalmente com
subamostragem no Capítulo 3, ao tratar do delineamento completamente aleatorizado, o DCA).

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — simulando a distinção UE vs. unidade amostral</div>
```


``` r
set.seed(2026)

tecnica <- c("Releitura", "Flashcards", "Teste-prática")
n_estudantes_por_grupo <- 10

# Nível 1: a unidade experimental (o estudante) recebe um efeito de tratamento + um
# desvio individual fixo (habilidade do estudante) que persiste nas duas provas.
dados_estudantes <- tibble(
  estudante  = 1:(3 * n_estudantes_por_grupo),
  tecnica    = factor(rep(tecnica, each = n_estudantes_por_grupo), levels = tecnica),
  habilidade = rnorm(3 * n_estudantes_por_grupo, mean = 0, sd = 6)
)

efeito_tecnica <- c("Releitura" = 0, "Flashcards" = 4, "Teste-prática" = 9)

# Nível 2: a unidade amostral (cada prova) soma um ruído de medição próprio.
dados_provas <- dados_estudantes %>%
  crossing(prova = c("A", "B")) %>%
  mutate(
    nota = 65 + efeito_tecnica[as.character(tecnica)] + habilidade +
      rnorm(n(), mean = 0, sd = 3)
  )

dados_provas %>%
  group_by(tecnica) %>%
  summarise(
    n_estudantes = n_distinct(estudante),
    n_provas     = n(),
    media_nota   = mean(nota),
    .groups = "drop"
  ) %>%
  kable(digits = 1, caption = "Estudantes (UE) vs. provas (unidade amostral) por técnica") %>%
  kable_styling(full_width = FALSE)
```

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:sim-ue-ua)Estudantes (UE) vs. provas (unidade amostral) por técnica</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> tecnica </th>
   <th style="text-align:right;"> n_estudantes </th>
   <th style="text-align:right;"> n_provas </th>
   <th style="text-align:right;"> media_nota </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> Releitura </td>
   <td style="text-align:right;"> 10 </td>
   <td style="text-align:right;"> 20 </td>
   <td style="text-align:right;"> 61.7 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Flashcards </td>
   <td style="text-align:right;"> 10 </td>
   <td style="text-align:right;"> 20 </td>
   <td style="text-align:right;"> 66.3 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Teste-prática </td>
   <td style="text-align:right;"> 10 </td>
   <td style="text-align:right;"> 20 </td>
   <td style="text-align:right;"> 78.2 </td>
  </tr>
</tbody>
</table>

O número de réplicas legítimo para inferência sobre o efeito da técnica é **10 por grupo** (o
número de estudantes), não 20 (o número de provas) — este é exatamente o ponto que retomaremos
com rigor ao estudar o desenho completamente aleatorizado com subamostragem.

### Quanto custa contar provas como estudantes {#pseudorreplicacao}

O que acontece se a análise de variância (ANOVA) for feita diretamente nas 60 notas, como se
cada prova fosse um estudante? Com o mesmo modelo gerador (habilidade com desvio-padrão 6, ruído da prova com desvio-padrão
3), mas com a hipótese nula **verdadeira** (a técnica não tem efeito nenhum), podemos simular 2.000
experimentos e contar quantas vezes cada análise rejeita $H_0$ ao nível de 5%.


``` r
set.seed(101)
tec30 <- factor(rep(1:3, each = 10)); tec60 <- rep(tec30, each = 2)
rej_pseudo <- replicate(2000, {
  hab  <- rnorm(30, 0, 6)                             # habilidade (fonte 2)
  nota <- 65 + rep(hab, each = 2) + rnorm(60, 0, 3)   # H0: a técnica não tem efeito
  med  <- colMeans(matrix(nota, nrow = 2))            # média das duas provas de cada estudante
  c(ingenua = anova(lm(nota ~ tec60))[1, 5] < 0.05,
    correta = anova(lm(med ~ tec30))[1, 5] < 0.05)
})
taxa_pseudo <- rowMeans(rej_pseudo)
taxa_pseudo
```

```
## ingenua correta 
##  0.2015  0.0475
```



A análise das 30 médias rejeita a hipótese nula verdadeira em 4,8%
dos experimentos, como deve; a análise ingênua das 60 notas, em 20,2%.
A conta que explica a diferença é curta. As duas provas de um estudante partilham a habilidade,
e a correlação entre elas (a **correlação intraclasse**) é
$\rho = \sigma^2_{\text{hab}}/(\sigma^2_{\text{hab}}+\sigma^2_{\text{prova}}) = 36/(36+9) = 0{,}80$.
A média de um grupo, calculada sobre 20 notas, tem variância verdadeira
$$\mathrm{Var}(\bar Y_{i\cdot}) = \frac{\sigma^2_{\text{hab}} + \sigma^2_{\text{prova}}/m}{n} = \frac{36 + 9/2}{10} = 4{,}05,$$
com $n=10$ estudantes e $m=2$ provas por estudante, enquanto a ANOVA ingênua a trata como média de
20 observações independentes, $(36+9)/20 = 2{,}25$. A razão entre as duas é o **efeito do
delineamento** (*design effect*),
$$\frac{\mathrm{Var}_{\text{verdadeira}}}{\mathrm{Var}_{\text{ingênua}}} = 1 + (m-1)\rho = 1{,}80,$$
e é por esse fator que o teste ingênuo subestima o erro e infla a estatística $F$. O fator cresce
com $m$: com 10 provas por estudante e a mesma $\rho$, seria 8{,}20. Mais
medições da mesma unidade experimental **não** são mais réplicas.

<div class="figure" style="text-align: center">
<img src="01-principios_files/figure-html/plot-submuestreo-1.png" alt="Duas notas (provas A e B) por estudante, uma linha ligando as duas subamostras da mesma unidade experimental. Cada cor é uma técnica de estudo; a forma do ponto (círculo vs. triângulo) distingue a prova A da prova B." width="75%" />
<p class="caption">(\#fig:plot-submuestreo)Duas notas (provas A e B) por estudante, uma linha ligando as duas subamostras da mesma unidade experimental. Cada cor é uma técnica de estudo; a forma do ponto (círculo vs. triângulo) distingue a prova A da prova B.</p>
</div>

O gráfico deixa visível, e não só conceitual, o que a distinção UE/unidade amostral significa: as
duas notas ligadas pela mesma linha (mesmo estudante) ficam sistematicamente mais próximas entre
si do que notas de estudantes diferentes dentro da mesma técnica — a variação *entre* linhas
(entre estudantes) é maior do que a variação *dentro* de cada linha (entre as duas provas do mesmo
estudante). É exatamente essa correlação dentro da unidade experimental que torna as 60 notas não
independentes entre si, e que a análise do Capítulo 3 (DCA com subamostragem) precisa levar em conta
para não superestimar o tamanho amostral efetivo.

## Fontes de variação {#fontes-variacao}

Toda variável resposta varia por múltiplas razões simultâneas. Organizar essas razões é o
primeiro passo do delineamento:

1. **Variação devida ao tratamento** — a diferença que o pesquisador quer detectar (efeito da
   técnica de estudo, da dose de fertilizante, do layout da página).
2. **Variação sistemática de unidades experimentais** — diferenças pré-existentes entre unidades
   (habilidade prévia do estudante, fertilidade do talhão, navegador do usuário) que não são o
   foco da pergunta, mas afetam a resposta.
3. **Erro experimental** — variação residual não explicada por (1) nem (2): tudo aquilo que
   permanece depois de contabilizarmos tratamento e fontes conhecidas de variação sistemática.

O delineamento experimental é, em essência, uma estratégia para **isolar (1)**, **remover ou
controlar (2)** e **estimar honestamente (3)**.

### Por que essa decomposição força a forma aditiva do modelo {#aditividade-aleatorizacao}

Vale insistir num ponto que costuma passar despercebido: a separação em três fontes acima **não**
é uma conveniência notacional escolhida porque "soma é mais fácil que produto" — é uma consequência
direta de o tratamento ter sido *aleatorizado*, e o Capítulo 2 vai construir toda a sua maquinaria
(matriz $\mathbf{X}$, modelo $\mathbf{Y}=\mathbf{X}\boldsymbol{\beta}+\boldsymbol{\varepsilon}$) em
cima exatamente dessa consequência, não de uma escolha de conveniência.

Comece pela observação puramente algébrica, sem nenhuma suposição estatística: para cada unidade
$i$ e cada tratamento $t$ que ela poderia receber, o resultado potencial $Y_i(t)$ (Seção
\@ref(neyman-rubin), adiante) pode **sempre** ser reescrito como

$$
Y_i(t) = \underbrace{\mu}_{\text{média geral}} + \underbrace{\tau_t}_{\text{desvio médio do tratamento } t}
+ \underbrace{\delta_i(t)}_{\text{o que sobra}},
$$

definindo $\mu$ como a média de $Y_i(t)$ sobre todas as unidades e todos os tratamentos, $\tau_t$
como o quanto a média do tratamento $t$ se afasta de $\mu$, e $\delta_i(t)$ como o resíduo que
sobra depois de subtrair os dois primeiros termos. Até aqui isso é uma tautologia — vale para
*qualquer* função $Y_i(t)$, sem nenhuma suposição sobre o mundo — e $\delta_i(t)$ pode, em
princípio, depender tanto da unidade $i$ quanto do tratamento $t$ de forma completamente livre
(inclusive carregando interações unidade$\times$tratamento arbitrárias). Nada nisso ainda parece o
modelo $Y_{ij}=\mu+\tau_i+\varepsilon_{ij}$ do Capítulo 3 (Seção \@ref(modelo-dca)), em que o erro
$\varepsilon_{ij}$ não depende de $t$ e se comporta como ruído aleatório de média zero.

A ponte entre as duas coisas é exatamente a aleatorização. O experimento não observa $\delta_i(t)$
para todo $t$ — só observa $\delta_i(T_i)$, o resíduo do tratamento $T_i$ efetivamente sorteado
para $i$. Se a atribuição $T_i$ fosse decidida por alguma característica da própria unidade
(autosseleção, julgamento do pesquisador, conveniência — o problema de confusão já discutido
acima), $\delta_i(T_i)$ carregaria, sistematicamente, um pedaço da **variação sistemática de
unidades experimentais** (fonte 2): unidades com $\delta_i(t)$ tipicamente maior para um certo $t$
tenderiam a ser justamente as que "escolhem" ou "recebem" aquele tratamento, e a fonte 2 vazaria
para dentro da fonte 1 — a diferença de médias entre grupos deixaria de isolar o efeito do
tratamento. É precisamente esse vazamento que a Seção \@ref(neyman-rubin) prova, com rigor, que a
aleatorização impede: como o mecanismo de sorteio decide $T_i$ *independentemente* dos valores
$\{Y_i(t)\}_t$ (e portanto de $\{\delta_i(t)\}_t$), o resíduo observado $\delta_i(T_i)$, olhado
através do subconjunto aleatoriamente sorteado para cada grupo, não difere sistematicamente de um
grupo para outro — ele se comporta, em relação ao rótulo de tratamento, como uma variável
**exógena**, exatamente o papel que $\varepsilon_{ij}$ desempenha no modelo linear. É só *depois*
dessa garantia que faz sentido escrever $\delta_i(T_i)$ simplesmente como $\varepsilon_{ij}$ — sem
o argumento $t$, tratado como ruído aleatório de média zero, não correlacionado com o tratamento
recebido.

Em suma: a fonte 1 (tratamento) e a fonte 3 (erro) só permanecem **separáveis** — a fonte 2 só
permanece **fora** da fonte 1 — porque a aleatorização garante que a atribuição de tratamento e a
heterogeneidade pré-existente das unidades são estatisticamente independentes. Um delineamento sem
aleatorização não invalida a *álgebra* da decomposição $Y_i(t)=\mu+\tau_t+\delta_i(t)$ (que, como
visto, vale sempre) — invalida a leitura de $\delta_i(T_i)$ como ruído aditivo e não correlacionado
com o tratamento, que é exatamente o que torna $Y_{ij}=\mu+\tau_i+\varepsilon_{ij}$ um *modelo*
estatístico útil, e não apenas uma reparametrização vazia dos dados. O Capítulo 2 (Seção
\@ref(modelo-geral)) retoma esse argumento em notação matricial, ao explicar por que
$\mathbf{Y}=\mathbf{X}\boldsymbol\beta+\boldsymbol\varepsilon$ — com $\mathbf{X}$ fixo pelo desenho
e $\boldsymbol\varepsilon$ não correlacionado com $\mathbf{X}$ — é a representação natural, não
arbitrária, de "efeito sistemático mais erro aleatório" sob aleatorização
[@fisher1935design; @cochran1957experimental; @kirk2012experimental].

### Fatores e níveis {#fatores-niveis}

- **Fator:** uma variável controlada (ou pelo menos categorizada) pelo pesquisador, que se
  hipotetiza afetar a resposta.
- **Níveis:** os valores específicos que um fator assume no experimento.
- **Tratamento:** uma combinação específica de níveis de um ou mais fatores, atribuída a uma
  unidade experimental.

Esse vocabulário — fator, nível, tratamento — é comum aos principais textos-base da disciplina
[@dean2017design; @montgomery2017design] e será usado sem redefinição nos capítulos seguintes.

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:tabela-fatores)Fator, níveis e unidade experimental em três domínios</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> Domínio </th>
   <th style="text-align:left;"> Fator </th>
   <th style="text-align:left;"> Níveis </th>
   <th style="text-align:left;"> Unidade experimental </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> Psicologia </td>
   <td style="text-align:left;"> Técnica de estudo </td>
   <td style="text-align:left;"> Releitura / Flashcards / Teste-prática </td>
   <td style="text-align:left;"> Estudante </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Agricultura </td>
   <td style="text-align:left;"> Dose de fertilizante </td>
   <td style="text-align:left;"> 0, 50, 100 kg/ha </td>
   <td style="text-align:left;"> Parcela de terra </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Ciência de dados </td>
   <td style="text-align:left;"> Layout da página </td>
   <td style="text-align:left;"> Lista / Grade </td>
   <td style="text-align:left;"> Usuário do site </td>
  </tr>
</tbody>
</table>

Quando dois ou mais fatores são cruzados (todas as combinações de níveis aparecem no
experimento), temos um **arranjo fatorial** — assunto dos Capítulos 5 e 6. Por ora, tratamos do
caso de um único fator.

## Os três aspectos do delineamento experimental {#tres-aspectos}

Seguindo a formalização clássica [@fisher1935design; @cochran1957experimental], todo desenho
experimental resolve simultaneamente três problemas, correspondentes a três famílias de decisões:

1. **Desenho de tratamentos** — *o quê* comparar: quais fatores, quantos níveis, se são
   cruzados ou aninhados.
2. **Desenho para controle do erro** — *como* atribuir tratamentos às unidades para que a
   comparação seja justa: aleatorização, blocagem, uso de covariáveis.
3. **Desenho amostral** — *quantas* unidades e *como* medir a resposta: número de réplicas,
   subamostragem, esquema de medição repetida.

Os três princípios abaixo pertencem sobretudo ao segundo aspecto, mas condicionam os outros dois.

### Repetição (replicação)

Repetir um tratamento em várias unidades experimentais **independentes** permite estimar a
variabilidade do erro experimental e, com isso, testar se a diferença observada entre
tratamentos é maior do que se esperaria só por acaso. Sem repetição genuína (não confundir com
subamostragem — Seção \@ref(unidades)), não há como estimar o erro e, portanto, não há inferência
válida.

### Aleatorização

Atribuir tratamentos às unidades experimentais por sorteio — e não por conveniência, ordem de
chegada ou julgamento do pesquisador — garante que, *em expectativa*, os grupos de tratamento
sejam comparáveis em todas as variáveis, observadas ou não. É a aleatorização que permite
interpretar uma diferença entre médias de grupo como *efeito causal* do tratamento, e não como
reflexo de alguma variável de confusão. Sem aleatorização, o grupo controle deixa de ser um
substituto crível do contrafactual do grupo tratado.

### Por que a aleatorização funciona: o modelo de resultados potenciais {#neyman-rubin}

A afirmação "a aleatorização elimina viés de confusão" costuma ser aceita por apelo intuitivo. Ela
também admite uma justificativa formal, devida a Neyman [-@neyman1923application] e depois
generalizada por Rubin [-@rubin1974estimating] — o chamado **modelo causal de Neyman-Rubin**, ou
modelo de resultados potenciais, que usaremos ao longo de todo o curso sempre que compararmos
tratamentos [ver @imbensrubin2015 para um tratamento completo].

Para cada unidade experimental $i = 1, \dots, N$ e cada tratamento $t$ que ela poderia receber,
postulamos a existência de um **resultado potencial** $Y_i(t)$: o valor que a resposta assumiria
*se* a unidade $i$ recebesse o tratamento $t$. Com dois tratamentos ($t \in \{0,1\}$), cada
unidade tem dois resultados potenciais, $Y_i(0)$ e $Y_i(1)$, mas o experimento só revela **um**
deles — o correspondente ao tratamento efetivamente sorteado para $i$. O outro é, por definição,
contrafactual: nunca observável. Esse é o *problema fundamental da inferência causal*.

A Tabela \@ref(tab:tabela-cientifica) concretiza a definição: é a chamada **tabela científica**
(*science table*), um recurso didático padrão na exposição do modelo de Neyman-Rubin. Ela lista os
dois resultados potenciais de cada unidade lado a lado — algo que **nenhum conjunto de dados real
exibe**, porque metade da tabela é, por construção, contrafactual. A coluna $Y_i^{\text{obs}}$
mostra o que o experimento de fato revela depois que $Z_i$ é sorteado: exatamente uma das duas
colunas anteriores, nunca as duas.

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:tabela-cientifica)Tabela científica (science table): apenas seis unidades ilustrativas. Cada linha tem dois resultados potenciais, mas só um é revelado ('?' marca o contrafactual). O ATE (efeito médio do tratamento, definido logo abaixo) é uma média sobre uma coluna que nunca existe inteira nos dados observados.</caption>
 <thead>
  <tr>
   <th style="text-align:center;"> Unidade </th>
   <th style="text-align:center;"> $Y_i(0)$ </th>
   <th style="text-align:center;"> $Y_i(1)$ </th>
   <th style="text-align:center;"> $Z_i$ </th>
   <th style="text-align:center;"> $Y_i^{\text{obs}}$ </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> $i=1$ </td>
   <td style="text-align:center;"> 18,2 </td>
   <td style="text-align:center;"> ? </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 18,2 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> $i=2$ </td>
   <td style="text-align:center;"> ? </td>
   <td style="text-align:center;"> 24,7 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 24,7 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> $i=3$ </td>
   <td style="text-align:center;"> 21,4 </td>
   <td style="text-align:center;"> ? </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 21,4 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> $i=4$ </td>
   <td style="text-align:center;"> ? </td>
   <td style="text-align:center;"> 27,1 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 27,1 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> $i=5$ </td>
   <td style="text-align:center;"> 16,9 </td>
   <td style="text-align:center;"> ? </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 16,9 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> $i=6$ </td>
   <td style="text-align:center;"> ? </td>
   <td style="text-align:center;"> 22,3 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 22,3 </td>
  </tr>
</tbody>
</table>

Duas suposições tornam o problema tratável:

- **SUTVA** (*Stable Unit Treatment Value Assumption*): o resultado potencial de $i$ depende só do
  tratamento atribuído a $i$, não do tratamento atribuído a outras unidades (sem interferência
  entre unidades) nem de "versões ocultas" do tratamento.
- O **estimando causal** de interesse é tipicamente o **efeito médio do tratamento**,
  $$
  \text{ATE} = \frac{1}{N}\sum_{i=1}^N \big[Y_i(1) - Y_i(0)\big] = \bar Y(1) - \bar Y(0),
  $$
  uma média sobre unidades de uma quantidade que, para cada unidade individualmente, nunca podemos
  calcular (porque exigiria observar os dois resultados potenciais da mesma unidade).

Seja $Z_i \in \{0,1\}$ o indicador de qual tratamento a unidade $i$ recebeu. O que o experimento
observa é $Y_i = Z_i Y_i(1) + (1-Z_i) Y_i(0)$. O estimador natural do ATE é a diferença de médias
observadas entre os grupos,
$$
\widehat{\text{ATE}} = \frac{1}{n_1}\sum_{i:\,Z_i=1} Y_i \;-\; \frac{1}{n_0}\sum_{i:\,Z_i=0} Y_i
= \bar Y_1^{\,obs} - \bar Y_0^{\,obs}.
$$

**Por que a aleatorização garante $E[\widehat{\text{ATE}}] = \text{ATE}$?** A chave é que os
$2N$ valores $\{Y_i(0), Y_i(1)\}_{i=1}^N$ são tratados como **fixos** (características das
unidades, não variáveis aleatórias) — a única aleatoriedade no experimento é *qual* subconjunto de
$n_1$ unidades, entre os $\binom{N}{n_1}$ possíveis, recebe $Z_i=1$. Sob esse mecanismo de
aleatorização (cada subconjunto igualmente provável), $Z_i$ é independente dos pares
$(Y_i(0), Y_i(1))$ para todo $i$, o que dá

$$
E\!\left[\bar Y_1^{\,obs}\right] = E\!\left[\frac{1}{n_1}\sum_{i:\,Z_i=1} Y_i(1)\right]
= \frac{1}{N}\sum_{i=1}^N Y_i(1) = \bar Y(1),
$$

e, simetricamente, $E[\bar Y_0^{\,obs}] = \bar Y(0)$ — porque, sob aleatorização, o subconjunto
sorteado para tratamento é uma amostra aleatória simples (sem reposição) do conjunto de todas as
unidades, e a média amostral de uma AAS é não-viesada para a média da população da qual foi
extraída, qualquer que seja essa população (aqui, a "população" dos $N$ valores fixos
$Y_i(1)$). Logo $E[\widehat{\text{ATE}}] = \bar Y(1) - \bar Y(0) = \text{ATE}$: a diferença de
médias observadas é não-viesada para o efeito causal médio, **sem nenhuma suposição sobre a
distribuição de $Y_i(t)$** — o mesmo espírito, aliás, do teste de aleatorização que
retomaremos com rigor no Capítulo 3.

```{=html}
<div class="caixa-aplicacao">
<strong>Aplicação — Agricultura: resultados potenciais de duas variedades de semente</strong><br>
$N=40$ parcelas de terra têm <strong>fertilidade</strong> heterogênea e fixa. Postulamos, para cada
parcela $i$, dois resultados potenciais de produtividade: $Y_i(0)$ sob a variedade V1 e $Y_i(1)$
sob a variedade V2 (com efeito heterogêneo, maior nas parcelas mais férteis). Simulamos os $2N=80$
valores fixos — nunca observados simultaneamente na prática — só para poder <em>verificar</em> a
demonstração acima por Monte Carlo.
</div>
```

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — verificando E[ATE-chapéu] = ATE por simulação</div>
```


``` r
set.seed(2026)
N <- 40
fertilidade <- runif(N, 0, 10)
Y0 <- 20 + 1.5 * fertilidade + rexp(N, rate = 0.3)   # potencial sob V1 — deliberadamente não normal
Y1 <- Y0 + 4 + 0.3 * fertilidade                     # potencial sob V2 — efeito heterogêneo (maior se fértil)

ATE_verdadeiro <- mean(Y1 - Y0)
ATE_verdadeiro
```

```
## [1] 5.12961
```


``` r
n1 <- 20        # metade das parcelas recebe V2
n_rep <- 5000   # numero de reamostragens do mecanismo de aleatorizacao

ate_hat <- replicate(n_rep, {
  idx_trat <- sample(N, n1)                                  # sorteio de qual subconjunto recebe V2
  mean(Y1[idx_trat]) - mean(Y0[-idx_trat])                   # so o potencial "revelado" e observado
})

c(ATE_verdadeiro = ATE_verdadeiro, media_simulada = mean(ate_hat),
  diferenca = mean(ate_hat) - ATE_verdadeiro)
```

```
## ATE_verdadeiro media_simulada      diferenca 
##     5.12961038     5.11388421    -0.01572617
```

<div class="figure" style="text-align: center">
<img src="01-principios_files/figure-html/plot-ate-mc-1.png" alt="Distribuição de Monte Carlo de ATE-chapéu sob 5.000 reamostragens independentes do mecanismo de aleatorização (quais 20 das 40 parcelas recebem a variedade V2), com o ATE verdadeiro (fixo, calculado sobre os 2N resultados potenciais) marcado pela linha tracejada." width="75%" />
<p class="caption">(\#fig:plot-ate-mc)Distribuição de Monte Carlo de ATE-chapéu sob 5.000 reamostragens independentes do mecanismo de aleatorização (quais 20 das 40 parcelas recebem a variedade V2), com o ATE verdadeiro (fixo, calculado sobre os 2N resultados potenciais) marcado pela linha tracejada.</p>
</div>

Cada uma das 5.000 barras do histograma corresponde a um sorteio *diferente* de quais 20 parcelas
recebem V2 — os $2N=80$ resultados potenciais nunca mudam entre reamostragens, só a atribuição
$Z_i$ muda, exatamente como a prova algébrica pressupõe. A distribuição de $\widehat{\text{ATE}}$
tem alguma dispersão (não é possível saber o ATE exatamente com uma única reamostragem de 40
parcelas), mas está **centrada exatamente na linha tracejada** — o ATE verdadeiro e fixo —, e não
em nenhum outro valor. Essa é a confirmação empírica, por simulação, de que
$E[\widehat{\text{ATE}}] = \text{ATE}$: nenhuma suposição de normalidade foi usada para gerar
$Y_i(0)$ (a distribuição exponencial deslocada foi escolhida de propósito, para deixar claro que o
resultado não depende de normalidade), e a média do histograma bate com o ATE verdadeiro de
qualquer forma.

Sem aleatorização — por exemplo, se as unidades se autosselecionam para o tratamento — $Z_i$ pode
depender de $(Y_i(0), Y_i(1))$ (unidades com $Y_i(1)$ potencialmente maior podem ser justamente as
que "escolhem" o tratamento), quebrando a igualdade $E[\bar Y_1^{\,obs}] = \bar Y(1)$: a diferença
de médias observadas deixa de estimar o ATE e passa a misturar o efeito causal com viés de
seleção — exatamente o que a simulação a seguir mostra com números.

#### O mesmo experimento, sem sorteio: o agricultor escolhe as parcelas {#cnc-cap1}

A demonstração acima diz o que o sorteio garante; falta ver, com os mesmos números, o que acontece
quando ele não existe. Esta é a pergunta que atravessa o livro inteiro: **todo capítulo termina com
uma seção "Controlado × não controlado"**, que pega o delineamento do capítulo e o compara com a
versão *observacional* da mesma pergunta, em que o pesquisador apenas registra o que aconteceu. A
verdade simulada é sempre a mesma nos dois regimes; muda só **quem decide** qual unidade recebe qual
tratamento. As funções que geram essas comparações estão em `controle_helpers.R`, compartilhado com
as aulas.

Voltemos às 40 parcelas, com exatamente os mesmos resultados potenciais $Y_i(0)$ e $Y_i(1)$ da
simulação anterior. No regime **controlado**, as 20 parcelas que recebem V2 são sorteadas. No regime
**não controlado**, quem escolhe é o agricultor, que conhece a própria terra e tende a plantar a
semente nova nas parcelas mais férteis: a probabilidade de a parcela $i$ ser escolhida é
proporcional a $e^{0{,}5\,\text{fertilidade}_i}$. Ele não está trapaceando; está fazendo o que
qualquer pessoa sensata faria com uma semente cara. É justamente isso que quebra a independência
entre $Z_i$ e $(Y_i(0), Y_i(1))$.


``` r
cnc1 <- cnc_cap1()           # 4.000 sorteios e 4.000 escolhas do agricultor
res1 <- resumo_estimador(cnc1$est, cnc1$ate)
res1
```

```
## # A tibble: 2 × 5
##   regime                               media    vies    dp  reqm
##   <fct>                                <dbl>   <dbl> <dbl> <dbl>
## 1 Controlado: sorteio                   5.09 -0.0348  1.66  1.66
## 2 Não controlado: o agricultor escolhe 10.7   5.52    1.02  5.62
```

<div class="figure" style="text-align: center">
<img src="01-principios_files/figure-html/cnc-cap1-graf-1.png" alt="Distribuição da diferença de médias observada nos dois regimes, sobre as mesmas 40 parcelas e os mesmos resultados potenciais. Azul: as 20 parcelas de V2 são sorteadas. Laranja: o agricultor escolhe as parcelas, preferindo as mais férteis. A linha tracejada preta é o ATE verdadeiro; as linhas cheias, a média de cada distribuição. O sorteio acerta em média; a escolha do agricultor erra sempre para o mesmo lado." width="75%" />
<p class="caption">(\#fig:cnc-cap1-graf)Distribuição da diferença de médias observada nos dois regimes, sobre as mesmas 40 parcelas e os mesmos resultados potenciais. Azul: as 20 parcelas de V2 são sorteadas. Laranja: o agricultor escolhe as parcelas, preferindo as mais férteis. A linha tracejada preta é o ATE verdadeiro; as linhas cheias, a média de cada distribuição. O sorteio acerta em média; a escolha do agricultor erra sempre para o mesmo lado.</p>
</div>

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:cnc-cap1-tab)Diferença de médias nos dois regimes. Viés = média menos o ATE verdadeiro; DP = desvio-padrão entre as repetições; REQM = raiz do erro quadrático médio, que soma viés e variabilidade.</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> Regime </th>
   <th style="text-align:right;"> Média </th>
   <th style="text-align:right;"> Viés </th>
   <th style="text-align:right;"> DP </th>
   <th style="text-align:right;"> REQM </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> Controlado: sorteio </td>
   <td style="text-align:right;"> 5,09 </td>
   <td style="text-align:right;"> -0,03 </td>
   <td style="text-align:right;"> 1,66 </td>
   <td style="text-align:right;"> 1,66 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Não controlado: o agricultor escolhe </td>
   <td style="text-align:right;"> 10,65 </td>
   <td style="text-align:right;"> 5,52 </td>
   <td style="text-align:right;"> 1,02 </td>
   <td style="text-align:right;"> 5,62 </td>
  </tr>
</tbody>
</table>

Três leituras da figura e da tabela:

1. **O viés não diminui com mais dados.** O ATE verdadeiro é 5,13; a escolha do
   agricultor estima, em média, 10,65,
   cerca de 2,1 vezes mais. Repetir o estudo observacional mil vezes só reproduz o mesmo erro com mais
   confiança: a parcela fértil seria produtiva com qualquer semente, e o estimador atribui à semente
   o que é da terra.
2. **O estudo observacional parece até mais preciso.** O desvio-padrão laranja é *menor* que o azul.
   Precisão não é exatidão: um estimador concentrado em torno do valor errado é pior do que um
   disperso em torno do certo, e a REQM mostra isso.
3. **Nada nos dados observacionais denuncia o problema.** Olhando só as 20 parcelas de V2 e as 20
   de V1, o agricultor vê duas amostras perfeitamente comuns. O viés vem do *mecanismo* que gerou
   $Z_i$, e esse mecanismo não está escrito em nenhuma coluna da planilha. É por isso que o
   delineamento é decidido **antes** da coleta.

```{=html}
<div class="caixa-discussao">
<strong>Para discutir — controlado × não controlado</strong>
<ol>
<li>Se o agricultor medisse a fertilidade de cada parcela, uma regressão da produtividade na
semente e na fertilidade corrigiria o viés? E se, além da fertilidade, ele também escolhesse pelas
parcelas que "parecem bem drenadas", sem medir a drenagem?</li>
<li>O sorteio é um procedimento, não uma propriedade dos dados. Explique por que duas planilhas
idênticas podem sustentar conclusões causais diferentes, dependendo de como a coluna $Z$ foi gerada.</li>
</ol>
</div>
```

#### Quão dispersa é $\widehat{\text{ATE}}$? A fórmula de variância de Neyman

Não-viés diz que o histograma da Figura \@ref(fig:plot-ate-mc) está centrado no lugar certo, mas
nada diz sobre sua largura. Neyman [-@neyman1923application] derivou a variância exata de
$\widehat{\text{ATE}}$ sob o mecanismo de aleatorização — tratando, como antes, os $2N$ resultados
potenciais como constantes fixas e a única fonte de aleatoriedade sendo *qual* subconjunto de
tamanho $n_1$ recebe $Z_i=1$ (amostragem sem reposição de um total de $N$ unidades). Sejam
$$
S_1^2 = \frac{1}{N-1}\sum_{i=1}^N \big(Y_i(1) - \bar Y(1)\big)^2, \qquad
S_0^2 = \frac{1}{N-1}\sum_{i=1}^N \big(Y_i(0) - \bar Y(0)\big)^2
$$
as variâncias populacionais (finitas, sobre as $N$ unidades) dos dois resultados potenciais, e
$$
S_{01}^2 = \frac{1}{N-1}\sum_{i=1}^N \Big[\big(Y_i(1)-Y_i(0)\big) - \text{ATE}\Big]^2
$$
a variância populacional dos **efeitos individuais de tratamento** $\tau_i = Y_i(1) - Y_i(0)$.
O resultado de Neyman é
$$
\text{Var}\big(\widehat{\text{ATE}}\big) = \frac{S_1^2}{n_1} + \frac{S_0^2}{n_0} - \frac{S_{01}^2}{N}.
$$
A intuição: os dois primeiros termos são exatamente o que se esperaria de duas médias amostrais
independentes (como em um teste $t$ de duas amostras usual); o terceiro termo, negativo, é uma
correção que só existe porque, aqui, as duas "amostras" ($n_1$ e $n_0$) vêm de **particionar a
mesma população finita de $N$ unidades** em vez de duas populações infinitas separadas — quanto
mais heterogêneo o efeito individual $\tau_i$ entre unidades, maior $S_{01}^2$ e menor a variância
do estimador.

O caso extremo é instrutivo e vale explicitar, porque a intuição costuma errar o sinal. Se o
efeito for **constante**, $\tau_i \equiv \tau$ para toda unidade, então $S_{01}^2$ — que é a
variância dos $\tau_i$ — vale **zero**, não $S_1^2$; e, como $Y_i(1)=Y_i(0)+\tau$, tem-se
$S_1^2=S_0^2=S^2$. A fórmula então **não** se reduz, ela atinge seu valor **máximo**:

$$
\mathrm{Var}(\widehat{\text{ATE}}) \;=\; S^2\left(\frac{1}{n_1}+\frac{1}{n_0}\right).
$$

Efeito homogêneo é, portanto, o pior caso para a precisão — e não o melhor. Como $Y_i(1)$ e $Y_i(0)$ nunca são observados na mesma unidade,
$S_{01}^2$ não é identificável a partir dos dados — por isso a prática usual estima a variância de
forma conservadora, substituindo o termo $-S_{01}^2/N$ por zero (Capítulo 3 retoma essa mesma ideia
ao tratar da variância do estimador em desenhos completamente aleatorizados).

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — verificando a fórmula de Neyman contra a variância empírica de Monte Carlo</div>
```


``` r
S1_sq   <- var(Y1)          # variância amostral (denominador N-1) de Y_i(1) nas N=40 parcelas
S0_sq   <- var(Y0)          # idem para Y_i(0)
S01_sq  <- var(Y1 - Y0)     # variância dos efeitos individuais tau_i = Y_i(1) - Y_i(0)

var_neyman <- S1_sq / n1 + S0_sq / (N - n1) - S01_sq / N
var_mc     <- var(ate_hat)  # variância empírica das 5.000 reamostragens já geradas acima

c(var_formula_Neyman = var_neyman, var_Monte_Carlo = var_mc,
  razao = var_mc / var_neyman)
```

```
## var_formula_Neyman    var_Monte_Carlo              razao 
##          2.7895207          2.6881325          0.9636539
```

A variância empírica das 5000 reamostragens (a dispersão real do histograma) e a fórmula
fechada de Neyman batem a menos do ruído de simulação esperado — confirmando que a fórmula não é
só uma aproximação assintótica, mas a variância **exata** do desenho completamente aleatorizado
para qualquer $N$ finito.

#### Todos os sorteios possíveis: seis estudantes {#neyman-enumeracao}

Com $N$ pequeno não é preciso simular: dá para listar **todos** os sorteios. Tome seis estudantes
com os resultados potenciais da Tabela \@ref(tab:c1-seis-tab), em que todos melhoram com o
teste-prática ($Z_i=1$) em relação à releitura ($Z_i=0$), e sorteie 3 para o teste-prática.

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:c1-seis-tab)Resultados potenciais de seis estudantes (nota sob releitura e sob teste-prática). Uma tabela que nenhum experimento real mostra inteira.</caption>
 <thead>
  <tr>
   <th style="text-align:center;"> Estudante </th>
   <th style="text-align:center;"> Y(0) </th>
   <th style="text-align:center;"> Y(1) </th>
   <th style="text-align:center;"> Y(1) − Y(0) </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 62 </td>
   <td style="text-align:center;"> 70 </td>
   <td style="text-align:center;"> 8 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 75 </td>
   <td style="text-align:center;"> 79 </td>
   <td style="text-align:center;"> 4 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 58 </td>
   <td style="text-align:center;"> 69 </td>
   <td style="text-align:center;"> 11 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 80 </td>
   <td style="text-align:center;"> 82 </td>
   <td style="text-align:center;"> 2 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 66 </td>
   <td style="text-align:center;"> 75 </td>
   <td style="text-align:center;"> 9 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> 71 </td>
   <td style="text-align:center;"> 77 </td>
   <td style="text-align:center;"> 6 </td>
  </tr>
</tbody>
</table>


``` r
sorteios6 <- combn(6, 3)                  # os 20 sorteios: quais 3 recebem teste-prática
ate6 <- apply(sorteios6, 2, function(tr) mean(y1s[tr]) - mean(y0s[-tr]))
v_enum6   <- mean((ate6 - mean(ate6))^2)  # variância exata sobre os 20 sorteios
v_neyman6 <- var(y1s) / 3 + var(y0s) / 3 - var(y1s - y0s) / 6
c(ATE = mean(y1s - y0s), media_20_sorteios = mean(ate6),
  var_enumerada = v_enum6, var_Neyman = v_neyman6)
```

```
##               ATE media_20_sorteios     var_enumerada        var_Neyman 
##          6.666667          6.666667         29.400000         29.400000
```

<div class="figure" style="text-align: center">
<img src="01-principios_files/figure-html/c1-seis-graf-1.png" alt="As estimativas do efeito médio do tratamento nos 20 sorteios possíveis de 3 entre 6 estudantes. A linha tracejada é o ATE verdadeiro; a média dos 20 pontos coincide com ele, mas vários sorteios dão estimativa negativa." width="75%" />
<p class="caption">(\#fig:c1-seis-graf)As estimativas do efeito médio do tratamento nos 20 sorteios possíveis de 3 entre 6 estudantes. A linha tracejada é o ATE verdadeiro; a média dos 20 pontos coincide com ele, mas vários sorteios dão estimativa negativa.</p>
</div>

A média dos 20 valores é exatamente 6,67, o ATE, e a variância sobre os 20 sorteios,
29,40, coincide com a fórmula de Neyman sem nenhum erro de simulação. Mas
2 dos 20 sorteios dão estimativa **negativa**, embora os seis estudantes melhorem
com o teste-prática, e o desvio-padrão do estimador (5,42) é da ordem do próprio
efeito. Não-viés é uma propriedade da média sobre os sorteios, não de cada sorteio: o sorteio
protege contra o **viés**, não contra o **azar**. Contra o azar agem os outros dois pilares: a
repetição reduz os termos $S^2/n$, e o controle local (blocos, Capítulo 4) simplesmente proíbe os
sorteios mais desequilibrados.

### Um terceiro domínio: resultados potenciais binários em um teste A/B {#ate-binario}

Os dois exemplos anteriores (técnicas de estudo, variedades de semente) têm resposta contínua. O
mesmo arcabouço de resultados potenciais vale, sem alteração nenhuma, quando a resposta é
**binária** — o caso mais comum em experimentação de produtos digitais.

```{=html}
<div class="caixa-aplicacao">
<strong>Aplicação — Ciência de dados: teste A/B de layout de página</strong><br>
Uma loja <em>online</em> testa dois layouts da página de produto — <strong>A</strong> (lista) e
<strong>B</strong> (grade) — quanto à conversão em checkout. A unidade experimental é a
<strong>sessão de usuário</strong>: cada sessão é sorteada para ver o layout A ou o B, nunca os
dois. Para cada sessão $i$, os resultados potenciais são indicadores binários
$Y_i(0), Y_i(1) \in \{0,1\}$ — converteria (1) ou não (0) sob cada layout — e o estimando de
interesse é $\text{ATE} = p_B - p_A$, a mesma definição já usada nos exemplos anteriores, agora
com uma diferença de proporções em vez de uma diferença de médias contínuas.
</div>
```


``` r
set.seed(2026)
n_por_grupo <- 8000
taxa_A <- 0.052   # taxa de conversao real sob o layout A (Lista) -- desconhecida na pratica
taxa_B <- 0.061   # taxa de conversao real sob o layout B (Grade) -- desconhecida na pratica

dados_ab <- tibble(
  layout    = factor(rep(c("A (lista)", "B (grade)"), each = n_por_grupo)),
  converteu = c(rbinom(n_por_grupo, 1, taxa_A), rbinom(n_por_grupo, 1, taxa_B))
)

resumo_ab <- dados_ab %>%
  group_by(layout) %>%
  summarise(sessoes = n(), conversoes = sum(converteu),
            taxa = mean(converteu), .groups = "drop")

teste_ab <- prop.test(x = resumo_ab$conversoes, n = resumo_ab$sessoes)

resumo_ab %>%
  kable(digits = 4, caption = "Sessões, conversões e taxa observada por layout") %>%
  kable_styling(full_width = FALSE)
```

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:sim-ab-binario)Sessões, conversões e taxa observada por layout</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> layout </th>
   <th style="text-align:right;"> sessoes </th>
   <th style="text-align:right;"> conversoes </th>
   <th style="text-align:right;"> taxa </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> A (lista) </td>
   <td style="text-align:right;"> 8000 </td>
   <td style="text-align:right;"> 406 </td>
   <td style="text-align:right;"> 0.0508 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> B (grade) </td>
   <td style="text-align:right;"> 8000 </td>
   <td style="text-align:right;"> 517 </td>
   <td style="text-align:right;"> 0.0646 </td>
  </tr>
</tbody>
</table>

<div class="figure" style="text-align: center">
<img src="01-principios_files/figure-html/plot-ab-binario-1.png" alt="Taxa de conversão observada por layout, com intervalo de confiança de 95% (teste de duas proporções). O intervalo de B não sobrepõe o de A, consistente com o p-valor da diferença." width="75%" />
<p class="caption">(\#fig:plot-ab-binario)Taxa de conversão observada por layout, com intervalo de confiança de 95% (teste de duas proporções). O intervalo de B não sobrepõe o de A, consistente com o p-valor da diferença.</p>
</div>

O estimador do ATE é a diferença de proporções observadas,
$\widehat{\text{ATE}} = \hat p_B - \hat p_A \approx 0,0139$, com intervalo de confiança (IC) de
95% que **não inclui zero**, [0,0065; 0,0212]
(o `prop.test()` acima compara A com B, então o intervalo de $p_B-p_A$ é o simétrico do que ele
imprime), e valor-*p* < 0,001.
Em linguagem simples: o layout em grade aumentou a conversão em
1,4 pontos percentuais nesta amostra de sessões — efeito
pequeno em magnitude absoluta, mas real e estatisticamente detectável com $n=$
16.000 sessões, exatamente porque a
variância de uma proporção com $n$ na casa dos milhares é pequena. Validade interna: alta, pela
mesma aleatorização por sessão que garante $E[\widehat{\text{ATE}}]=\text{ATE}$ na demonstração
geral acima. Validade externa: restrita aos usuários deste site, neste período — a Seção
\@ref(validade-externa), a seguir, formaliza exatamente essa distinção. O Capítulo 8 retoma este
mesmo tipo de experimento (conversão binária em produto digital) para tratar dos riscos de checar
o resultado repetidamente antes do fim planejado do experimento (*peeking*).

#### Detectável não é o mesmo que importante {#ab-tamanho}


``` r
lift_rel <- diff(resumo_ab$taxa) / resumo_ab$taxa[1]          # ganho relativo
pod_8000 <- power.prop.test(n = n_por_grupo, p1 = taxa_A, p2 = taxa_B)$power
n_09 <- power.prop.test(p1 = taxa_A, p2 = taxa_B, power = 0.8)$n           # 0,9 p.p.
n_03 <- power.prop.test(p1 = taxa_A, p2 = taxa_A + 0.003, power = 0.8)$n   # 0,3 p.p.
c(lift_relativo = lift_rel, poder_com_8000 = pod_8000, n_para_0.9pp = n_09, n_para_0.3pp = n_03)
```

```
##  lift_relativo poder_com_8000   n_para_0.9pp   n_para_0.3pp 
##   2.733990e-01   6.933873e-01   1.032984e+04   8.832096e+04
```

O ganho estimado, 1,4 pontos percentuais (p.p.), é
27% da taxa de A: pequeno em termos absolutos, grande em termos relativos.
O valor-*p* não diz se ele **importa**; o que importa é comparar o intervalo, e em particular o seu
**limite inferior** (0,7 p.p.), com o ganho mínimo que pagaria
o custo da mudança. Note também o planejamento: com 8.000 sessões por braço, o
poder para detectar a diferença verdadeira de 0,9 p.p. era de 69%. Para
80% bastariam 10.330 sessões por braço; para um efeito de 0,3 p.p., seriam
88.321. O tamanho do experimento decide-se **antes**, a partir do menor efeito
que importa; decidi-lo depois, olhando o valor-*p* a cada dia e parando quando ele cai abaixo de
5%, destrói o nível do teste (Capítulo 8).

### Validade interna e validade externa {#validade-externa}

A demonstração acima garante **validade interna**: dentro da amostra de $N$ unidades efetivamente
estudadas, a diferença de médias observadas é não-viesada para o ATE *dessa amostra*. Isso é uma
afirmação sobre o mecanismo de atribuição do tratamento (a aleatorização), não sobre quem são as
$N$ unidades. Uma pergunta logicamente separada — e igualmente importante — é a de **validade
externa** [@owen2020experimental]: o efeito estimado nessas $N$ unidades se generaliza para outras
unidades, fora do estudo?

Validade interna alta não implica validade externa alta. Um experimento pode ter aleatorização
impecável (validade interna máxima) e ainda assim dizer pouco sobre uma população mais ampla, se a
amostra estudada não for representativa dela. Voluntários que se inscrevem para um "programa beta"
de um site (Questão 3 da caixa de discussão da Seção \@ref(unidades)) podem diferir sistematicamente
dos usuários em geral — mais tolerantes a instabilidade, mais engajados, mais jovens — e o efeito
do novo layout *entre eles* pode não valer para o público inteiro. Estudantes de graduação em
psicologia, o pool mais comum de sujeitos de pesquisa em experimentos de laboratório
[@kirk2012experimental], não são uma amostra aleatória da população humana. Parcelas de uma única
estação experimental não representam todos os tipos de solo de uma região.

#### O programa beta em números {#programa-beta}

O argumento pode ser posto em números com uma população simulada em que os resultados potenciais
são conhecidos. O layout B ajuda muito mais quem já é engajado (2,5 p.p. contra 0,2 p.p.), e os
engajados se voluntariam para o beta dez vezes mais. O teste A/B é então feito, com sorteio
impecável, **só entre os voluntários**.


``` r
set.seed(7)
N_pop <- 200000
engajado <- rbinom(N_pop, 1, 0.2)
p_A0  <- ifelse(engajado == 1, 0.10, 0.04)     # conversão sob o layout A
tau_i <- ifelse(engajado == 1, 0.025, 0.002)   # efeito individual de B
u  <- runif(N_pop)
Y0b <- as.integer(u < p_A0); Y1b <- as.integer(u < p_A0 + tau_i)   # resultados potenciais
volunt <- rbinom(N_pop, 1, ifelse(engajado == 1, 0.30, 0.03)) == 1
ate_pop <- mean(Y1b - Y0b)                     # ATE da população inteira
ate_vol <- mean(Y1b[volunt] - Y0b[volunt])     # ATE dos voluntários
iv <- which(volunt); zb <- sample(rep(0:1, length.out = length(iv)))   # A/B sorteado
yb <- ifelse(zb == 1, Y1b[iv], Y0b[iv])
tb <- prop.test(c(sum(yb[zb == 1]), sum(yb[zb == 0])), c(sum(zb == 1), sum(zb == 0)))
est_vol <- mean(yb[zb == 1]) - mean(yb[zb == 0])
```

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:c1-beta-tab)Validade interna sem validade externa: o teste A/B feito só com os voluntários estima bem o efeito médio dos voluntários, que não é o da população.</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> Quantidade </th>
   <th style="text-align:center;"> Pontos percentuais </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> ATE na população inteira </td>
   <td style="text-align:center;"> 0,65 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ATE entre os voluntários do beta </td>
   <td style="text-align:center;"> 1,95 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Teste A/B sorteado só entre voluntários (IC 95%) </td>
   <td style="text-align:center;"> 1,67  [0,79; 2,55] </td>
  </tr>
</tbody>
</table>

O intervalo cobre o ATE **dos voluntários** (1,95 p.p.): a validade interna está
intacta, exatamente como a demonstração de Neyman garante. Mas quem lançar o layout B para todos
os usuários com base nesse teste esperará um ganho de 1,67 p.p. e obterá
0,65 p.p., 2,6 vezes menos. A validade externa foi
perdida, e nenhum número do próprio teste avisa disso: o problema está em **quem entrou** no
experimento, não em como o tratamento foi atribuído.

Não há solução puramente estatística para a validade externa — ela depende de julgamento sobre o
domínio, não de mais uma fórmula. O que o delineamento experimental pode e deve fazer é **deixar
explícito o alcance da conclusão**: a que população a amostra estudada pertence, e sob quais
condições (local, época, instrumentos, tipo de unidade) o resultado foi obtido. Esse cuidado
reaparecerá em cada capítulo aplicado do livro, sempre que uma recomendação prática for extraída de
uma análise — e é um dos pontos avaliados nos projetos-desafio do curso (ver a seção final deste
capítulo).

### O elo entre amostragem e planejamento de experimentos {#amostragem-e-desenho}

A distinção entre validade interna e externa aponta para um fato que costuma passar despercebido:
**existem duas aleatorizações logicamente distintas em jogo**, respondendo a duas perguntas
diferentes, e a **teoria de amostragem** (*survey sampling*, [@kish1965survey]) formaliza a
primeira delas com o mesmo rigor com que o Capítulo 2 em diante formaliza a segunda.

1. **Amostragem aleatória**: *quem entra no estudo?* Sorteia-se um subconjunto de $n$ unidades a
   partir de uma população maior de $N_{\text{pop}}$ unidades, para que a amostra observada seja
   representativa da população — o problema clássico da amostragem, com sua própria teoria de
   variância (estratificação, alocação ótima, correção para população finita). É essa
   aleatorização, ou a falta dela, que determina a **validade externa** discutida acima: testadores
   beta *auto-selecionados* não são uma amostragem aleatória da população de usuários.
2. **Atribuição aleatória (aleatorização)**: *quem recebe qual tratamento?* Sorteia-se, entre as
   unidades já presentes no estudo, qual recebe qual nível do fator — o problema deste capítulo,
   formalizado na Seção \@ref(neyman-rubin). É essa aleatorização que determina a **validade
   interna**: garante $E[\widehat{\text{ATE}}]=\text{ATE}$ *dentro* da amostra, qualquer que seja
   essa amostra.

As duas são independentes: um experimento pode ter atribuição aleatória impecável sobre uma amostra
de conveniência (validade interna alta, externa baixa — o caso mais comum na prática de laboratório
e o cenário da Questão 7 de `Listas2026/Lista01`), ou usar uma amostra probabilística cuidadosamente
desenhada da população, mas deixar os próprios participantes escolherem seu tratamento (validade
externa alta, interna baixa — o desenho observacional que o Capítulo 1 vem, desde o início,
alertando contra). Um levantamento (*survey*) bem feito e sem nenhum tratamento manipulado tem só a
primeira aleatorização; um experimento de laboratório com voluntários tem tipicamente só a segunda;
poucos estudos têm as duas ao mesmo tempo — e são, por isso, os mais caros e mais raros de conduzir
[@kish1965survey].

O elo entre os dois campos não é só conceitual. A fórmula de variância de Neyman para
$\widehat{\text{ATE}}$ (acima) tem a mesma anatomia de uma variância de **amostragem sem
reposição de duas amostras independentes** de uma população finita — divide-se cada $S_t^2$ pelo
respectivo tamanho de grupo e desconta-se um termo de covariância por causa da restrição de que
$n_1+n_0=N$ é fixo. Isso não é coincidência: **o mesmo Neyman** que formalizou, em 1923, a
inferência sob aleatorização de tratamentos em experimentos agrícolas é também um dos fundadores
da teoria moderna de amostragem em populações finitas [@neyman1923application; @kish1965survey], e
tratou as duas aleatorizações — de amostra e de tratamento — com o mesmo formalismo combinatório de
"qual subconjunto foi sorteado, entre todos os subconjuntos igualmente prováveis". O
**subamostragem**, que o Capítulo 3 formaliza em detalhe (\@ref(dca-submuestreo)), é o ponto em que
as duas ideias se encontram dentro de um único experimento: a atribuição do tratamento acontece na
unidade experimental, mas a *amostragem* de quantas e quais subamostras medir dentro de cada
unidade é, literalmente, um problema de desenho amostral aninhado dentro do desenho experimental.

### Controle local (blocagem)

Quando se sabe de antemão que as unidades experimentais não são homogêneas (turmas diferentes,
talhões com fertilidade diferente, dias diferentes de coleta), é possível agrupá-las em
**blocos** internamente homogêneos e aleatorizar os tratamentos *dentro* de cada bloco. A
blocagem não elimina a necessidade de aleatorização — ela a torna mais eficiente, retirando uma
fonte de variação conhecida do erro experimental antes mesmo da análise. O Capítulo 4 formaliza
blocagem em delineamentos com uma ou mais fontes de bloqueio.

```{=html}
<div class="caixa-discussao">
<strong>Para discutir</strong>
<ol>
<li>No exemplo das técnicas de estudo, suponha que o professor tivesse deixado os alunos
escolherem livremente qual técnica usar, em vez de sortear. Quais variáveis de confusão
plausíveis poderiam contaminar a comparação entre técnicas?</li>
<li>Em um experimento agrícola em que cada bloco é um dia de plantio diferente (com chuva,
temperatura e luminosidade distintas), o que a blocagem por dia consegue — e o que ela
<em>não</em> consegue — controlar?</li>
<li>Um time de produto testa um novo layout de site apenas com usuários que se voluntariam para
o "programa beta". Isso é aleatorização? Que população é representada pela conclusão do teste?
(A seção "O programa beta em números", acima, faz essa conta.)</li>
</ol>
</div>
```

### Os três pilares num só experimento: a senhora que toma chá {#senhora-cha}

O exemplo com que Fisher abre o seu livro [@fisher1935design] mostra os três pilares funcionando
juntos, num experimento de cozinha. Em Cambridge, nos anos 1920, a algologista Muriel Bristol
afirmava distinguir, pelo sabor, se o leite havia sido posto na xícara antes ou depois do chá.
Fisher propôs testá-la com **8 xícaras, 4 de cada tipo, apresentadas em ordem aleatória**; ela
deveria separá-las em dois grupos de 4.

- **Repetição:** 8 xícaras, não uma — com uma só, acertar por sorte teria probabilidade $1/2$.
- **Aleatorização:** a ordem sorteada é o que **cria** a distribuição de referência do teste e
  protege contra pistas involuntárias (a xícara que sempre vem primeiro, o lote preparado antes).
- **Controle local:** mesma xícara, mesma temperatura, mesma quantidade de açúcar; a única diferença
  deliberada entre as xícaras é a ordem do leite.

A pergunta de Fisher não é "ela acertou?", e sim: **se ela estivesse apenas adivinhando, com que
frequência acertaria tudo?** Sob $H_0$ (adivinhação), escolher 4 xícaras entre 8 é escolher uma das
$\binom84 = 70$ partições possíveis, todas igualmente prováveis, e o número $X$ de xícaras "leite
primeiro" corretamente identificadas tem distribuição hipergeométrica:

$$P(X = k \mid H_0) = \frac{\binom4k\binom4{4-k}}{\binom84}, \qquad k = 0,\ldots,4, \qquad P(X=4\mid H_0) = \frac1{70} \approx 0{,}0143.$$

<div class="figure" style="text-align: center">
<img src="01-principios_files/figure-html/cha-dist-1.png" alt="Distribuição exata do número de xícaras corretamente identificadas quando a provadora apenas adivinha (hipergeométrica, 8 xícaras, 4 de cada tipo); a barra vermelha é o acerto total, com probabilidade 1/70." width="75%" />
<p class="caption">(\#fig:cha-dist)Distribuição exata do número de xícaras corretamente identificadas quando a provadora apenas adivinha (hipergeométrica, 8 xícaras, 4 de cada tipo); a barra vermelha é o acerto total, com probabilidade 1/70.</p>
</div>


``` r
cha <- matrix(c(4, 0, 0, 4), nrow = 2,
              dimnames = list(Palpite = c("leite 1º", "chá 1º"),
                              Real    = c("leite 1º", "chá 1º")))
fisher.test(cha, alternative = "greater")$p.value   # = 1/70
```

```
## [1] 0.01428571
```

Não há aproximação, nem normalidade, nem "$n$ grande": a distribuição de referência **é** o
conjunto das 70 aleatorizações possíveis, todas igualmente prováveis porque foram sorteadas. Esse é
o germe do **teste de aleatorização** que o Capítulo 3 desenvolve
(Seção \@ref(principios-aleatorizacao)): a validade do teste vem do mecanismo de sorteio usado no
desenho, não de suposições sobre a distribuição dos dados. Note também a natureza dos dados: a
matriz `cha` é uma **tabela de contingência** — cada célula conta xícaras —, enquanto nos
experimentos dos próximos capítulos cada célula de uma tabela de tratamentos guardará **medidas**
de uma unidade experimental; a lógica do sorteio é a mesma, mas o modelo estatístico muda.

#### Quantas xícaras? O desenho decide o que se pode concluir {#quantas-xicaras}

A distribuição de referência também mostra o que o experimento **pode** concluir antes de ele ser
feito. Com $2k$ xícaras, $k$ de cada tipo, o acerto total tem valor-*p* $1/\binom{2k}{k}$, e trocar
um único par (acertar $k-1$) tem valor-*p* $P(X\ge k-1) = (1+k^2)/\binom{2k}{k}$, porque há
$\binom{k}{k-1}\binom{k}{1}=k^2$ maneiras de errar exatamente um par.

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:c1-cha-tamanho)Valor-p do teste exato de Fisher em função do número de xícaras: acerto total e erro de um único par.</caption>
 <thead>
  <tr>
   <th style="text-align:center;"> k (de cada tipo) </th>
   <th style="text-align:center;"> Xícaras </th>
   <th style="text-align:center;"> Partições </th>
   <th style="text-align:center;"> p se acertar tudo </th>
   <th style="text-align:center;"> p se errar um par </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> 0,1667 </td>
   <td style="text-align:center;"> 0,8333 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> 20 </td>
   <td style="text-align:center;"> 0,0500 </td>
   <td style="text-align:center;"> 0,5000 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 8 </td>
   <td style="text-align:center;"> 70 </td>
   <td style="text-align:center;"> 0,0143 </td>
   <td style="text-align:center;"> 0,2429 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 10 </td>
   <td style="text-align:center;"> 252 </td>
   <td style="text-align:center;"> 0,0040 </td>
   <td style="text-align:center;"> 0,1032 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> 12 </td>
   <td style="text-align:center;"> 924 </td>
   <td style="text-align:center;"> 0,0011 </td>
   <td style="text-align:center;"> 0,0400 </td>
  </tr>
</tbody>
</table>

Com 6 xícaras, nem o acerto perfeito chega a $p<0{,}05$: esse experimento não poderia convencer
ninguém, qualquer que fosse o resultado. Com as 8 de Fisher, um único par trocado dá
$p = 17/70 = 0{,}243$: o desenho exige perfeição da provadora. Com 12 xícaras, um erro
ainda dá $p = 37/924 = 0{,}040$. Repetição compra **tolerância a erro**, a mesma conta
que o Capítulo 3 faz com o poder do teste $F$. A distribuição, de novo, sai da simples enumeração
dos sorteios possíveis:


``` r
leite_1o <- 1:4                      # xícaras que de fato tinham leite primeiro
escolhas <- combn(8, 4)              # as 70 escolhas possíveis da provadora
acertos  <- apply(escolhas, 2, function(e) sum(e %in% leite_1o))
table(acertos)                       # 1, 16, 36, 16, 1: a hipergeométrica
```

```
## acertos
##  0  1  2  3  4 
##  1 16 36 16  1
```

``` r
mean(acertos >= 3)                   # valor-p de errar um par = 17/70
```

```
## [1] 0.2428571
```

## Do princípio ao processo: o ciclo QPDAC {#qpdac}

Tudo o que este capítulo apresentou (quantificar, controlar, os três pilares, os resultados
potenciais) se organiza, na prática, num roteiro de cinco passos, conhecido pela sigla em inglês
QPDAC (*Question, Plan, Data, Analysis, Conclusion*: questão, plano, dados, análise, conclusão):

1. **Questão:** qual pergunta causal, precisa e mensurável? Não "o tratamento funciona?", e sim
   "qual o efeito médio do tratamento (ATE, *average treatment effect*) de X sobre a resposta Y,
   na população Z?".
2. **Plano:** o desenho de tratamentos (fatores e níveis), o desenho para controle do erro
   (repetição, aleatorização e controle local) e o desenho amostral: quantas unidades
   experimentais, se haverá subamostragem, se haverá blocos.
3. **Dados:** a coleta segue exatamente o plano, sem desvio *ad hoc* do sorteio. Cada unidade
   experimental recebe um identificador único e explícito na planilha, que é o que permite, na
   análise, agregar as unidades amostrais da mesma unidade experimental (Seção \@ref(unidades)).

   O próprio sorteio é feito e guardado antes da coleta, com a semente registrada no protocolo,
   para que possa ser auditado:
   
   ``` r
   set.seed(48)
   plano <- tibble(estudante = 1:30,
                   tecnica = sample(rep(c("Releitura", "Flashcards", "Teste-prática"), each = 10)))
   count(plano, tecnica)
   ```
   
   ```
   ## # A tibble: 3 × 2
   ##   tecnica           n
   ##   <chr>         <int>
   ## 1 Flashcards       10
   ## 2 Releitura        10
   ## 3 Teste-prática    10
   ```
4. **Análise:** a ferramenta estatística certa para a estrutura de dados que o plano gerou, e não
   o inverso. É o plano que diz, por exemplo, que o $n$ do teste é o número de estudantes, não o de
   provas.
5. **Conclusão:** a interpretação em linguagem simples, com a validade interna **e** a validade
   externa (Seção \@ref(validade-externa)) explicitadas.

O passo que mais distingue um experimento de um estudo observacional é o segundo: é no plano que
se decide quem atribui o tratamento. Os exemplos dos próximos capítulos (as técnicas de estudo,
o tempo de reação sob distração, o feijão, a tilápia) seguem esse roteiro, e cada capítulo
termina perguntando o que aconteceria se o passo 2 tivesse sido pulado.

## Resumo do capítulo

- O delineamento experimental é a tradução operacional do método científico: desenhar a coleta de
  dados para que uma hipótese causal tenha, de fato, chance de ser refutada (Popper), em vez de
  ser "confirmada" por um estudo incapaz de contradizê-la.
- Confusão (*confounding*) é o problema central que separa estudo observacional de experimental —
  variáveis medidas ou não podem se misturar ao efeito do tratamento; a aleatorização, formalizada
  por Fisher e generalizada pelo modelo de Neyman-Rubin, é a única ferramenta que neutraliza
  confusão de fontes conhecidas *e* desconhecidas simultaneamente.
- Validade interna (a estimativa é não-viesada para o ATE da amostra estudada) e validade externa
  (o resultado generaliza para outras unidades/populações) são perguntas logicamente separadas —
  boa aleatorização garante a primeira, não a segunda.
- Unidade experimental é onde o tratamento é sorteado; unidade amostral é onde a resposta é
  medida — quando diferem, há subamostragem, e o tamanho amostral relevante para inferência é o
  número de unidades experimentais, não o de observações.
- Toda resposta varia por efeito do tratamento, por diferenças sistemáticas entre unidades e por
  erro experimental — o delineamento organiza essas três fontes.
- Fator, nível e tratamento formam o vocabulário do desenho de tratamentos; os princípios de
  repetição, aleatorização e controle local formam o desenho para controle do erro.
- O ciclo QPDAC (questão, plano, dados, análise, conclusão) põe esses princípios em ordem de
  execução; é no plano que se decide quem atribui o tratamento.
- **Controlado × não controlado:** com as mesmas 40 parcelas e os mesmos resultados potenciais,
  o sorteio estima o efeito médio do tratamento sem viés, e a escolha do agricultor o superestima
  em mais do que o dobro. O viés vem do mecanismo que gerou $Z_i$, que nenhuma planilha registra.

O Capítulo 2 introduz a maquinaria formal — o modelo linear — que usaremos para expressar
precisamente essas ideias e estimar seus parâmetros a partir de dados.

