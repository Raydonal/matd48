# Delineamentos com arranjos fatoriais {#fatoriais}






Até aqui, cada capítulo tratou de **um único fator de tratamento** — a técnica de estudo, o
método de ensino, o algoritmo de recomendação — ainda que sob desenhos crescentemente
sofisticados para controlar o erro experimental (blocos, quadrados latinos). Mas a maioria das
perguntas de pesquisa interessantes envolve *várias* variáveis que podem afetar a resposta
simultaneamente, e frequentemente o interesse não está apenas em cada uma isoladamente, mas em
**como elas interagem**. Este capítulo introduz o **arranjo fatorial**: em vez de rodar um
experimento por fator, cruzamos todos os níveis de todos os fatores em um único desenho.

**Uma nota sobre notação.** Os Capítulos 3 e 4 escreveram o efeito de tratamento como $\tau_i$,
porque havia apenas **um** fator em jogo. A partir daqui, com múltiplos fatores cruzados, trocamos
essa notação por $\alpha_i, \beta_j, \gamma_k, \dots$ — uma letra grega por fator — seguindo a
convenção usual para desenhos fatoriais [@montgomery2017design; @dean2017design]: $\tau$ seria
ambíguo assim que há mais de um fator, porque não indicaria a qual deles o índice pertence. A
mudança é só de rótulo, não de conceito — $\alpha_i$ desempenha, para o fator $A$, exatamente o
mesmo papel que $\tau_i$ desempenhava no Capítulo 3 para o único fator do delineamento completamente aleatorizado (DCA). A sistematização
completa desse arranjo — o que hoje chamamos de "delineamento fatorial" — é obra de Fisher e,
sobretudo, de Yates, que formalizou a análise e a notação de sinais $(1), a, b, ab, \dots$ que
usaremos ao longo deste capítulo e do próximo [@yates1937design].


```{=html}
<div class="caixa-aviso">
<strong>O que este capítulo controla, e o que não controla</strong><br>
Um fatorial é uma decisão sobre <strong>quais combinações de níveis serão observadas</strong>. Ele
controla o cruzamento: cada nível de um fator aparece com cada nível dos outros, o mesmo número de
vezes, as colunas de $\mathbf X$ ficam ortogonais e a interação se torna estimável. Com o sorteio
da combinação de cada unidade, a interação estimada é causal. O fatorial não controla as
combinações que ficaram de fora nem os fatores que não foram variados. Nos dados que um processo
produz sozinho, os fatores andam juntos, e o cruzamento simplesmente não existe.
</div>
```

## Por que cruzar fatores? {#por-que-fatorial}

Suponha que uma equipe queira saber se a viscosidade de um solvente e a salinidade de uma solução
afetam a recuperação de um composto volátil em um processo de extração de laboratório. A
estratégia ingênua — "um fator de cada vez" (*one factor at a time*, OFAT) — fixaria a salinidade
em um valor de referência, variaria só a viscosidade, escolheria o "melhor" nível, e só depois
variaria a salinidade mantendo fixa a viscosidade "vencedora". Essa estratégia tem dois problemas
sérios [@boxhunterhunter2005; @montgomery2017design]:

1. **Não detecta interação.** Se o efeito da viscosidade depende do nível de salinidade (e
   vice-versa), o OFAT pode convergir para uma combinação que está longe do ótimo real, porque
   nunca observa as combinações que revelariam a dependência mútua.
2. **É estatisticamente ineficiente.** Um fatorial completo com o mesmo número total de unidades
   experimentais estima os efeitos de **todos** os fatores com a mesma precisão que um
   experimento de um único fator dedicado inteiramente a cada um — sem custo adicional. Esse é,
   literalmente, o argumento com que Fisher introduziu o desenho fatorial: cada unidade
   experimental participa, ao mesmo tempo, de uma comparação de $A$ e de uma comparação de $B$, de
   modo que o fatorial produz o equivalente a uma "réplica oculta" de cada fator dentro do
   experimento do outro [@fisher1935design].

```{=html}
<div class="caixa-aplicacao">
<strong>Aplicação — Agricultura: irrigação e silício na altura do pepino</strong><br>
Um experimento agronômico testa dois fatores sobre a altura de plantas de pepino (<em>Cucumis
sativus</em>): a lâmina de <strong>irrigação</strong> (<code>riego</code>, dois níveis: 0,5 e 1,0,
em unidades relativas da lâmina de referência) e a <strong>dose de silício</strong> aplicada ao
solo (<code>silicio</code>, quatro níveis: 0, 500, 1000 e 1500 mL de solução por parcela). Todas
as $2 \times 4 = 8$ combinações de níveis foram testadas, com três repetições cada
(24 parcelas ao todo).
</div>
```

As oito combinações irrigação × silício têm três parcelas cada, com o tratamento de cada parcela
sorteado. Em registros de produtores, quem irriga mais tende a usar mais insumos, inclusive
silício: haveria muitas parcelas com os dois em nível alto e poucas, ou nenhuma, com irrigação
baixa e silício alto, e a interação ficaria mal estimada ou não estimável.

### Estruturas fatoriais e vocabulário {#fatorial-vocabulario}

#### Estruturas fatoriais de tratamentos: de onde vêm

Em muitos problemas a pergunta envolve **vários fatores ao mesmo tempo** sobre **uma** resposta:

**Química.** Um químico quer saber como **temperatura** e **pressão** afetam o rendimento de uma reação — e se a melhor temperatura é a mesma em qualquer pressão.

**Agronomia.** Um agrônomo compara **método de irrigação**, **tipo** e **dose** de fertilizante para maximizar a produção de uma cultivar.
**Psicologia.** Tipo de instrução (exemplo resolvido × problema aberto) e tempo de estudo sobre o desempenho numa prova.

**Ciência de dados.** Cor do botão × layout × texto do CTA (*call to action*, o botão que convida à ação) sobre a taxa de conversão de um site.

A pergunta aqui **não** é "que delineamento uso" (DCA — delineamento completamente casualizado —, blocos, quadrado latino), e sim:

> como investigar, de forma **eficiente**, o efeito de **todos** esses fatores — e de suas combinações — sobre a mesma resposta?

#### Vocabulário: fator, nível, tratamento, célula

- **Fator:** variável controlada pelo experimentador (temperatura, dose, layout). Pode ser **qualitativo** (catalisador A ou B) ou **quantitativo** (160 °C, 180 °C).
- **Nível:** cada valor que o fator assume no experimento.
- **Tratamento:** uma **combinação** de níveis — um de cada fator. Com $A$ em $a$ níveis e $B$ em $b$ níveis, há $ab$ tratamentos.
- **Célula** (ou casela): o conjunto de unidades que recebeu um mesmo tratamento; $r$ réplicas por célula.

**Estrutura fatorial ≠ delineamento.** "Fatorial" diz **quais tratamentos** existem (todas as combinações). O **delineamento** diz **como** os tratamentos são sorteados às unidades:

- "experimento fatorial", sem mais nada, significa estrutura fatorial em **DCA**;
- quando o sorteio é restrito, diz-se explicitamente: *fatorial em blocos* (o pepino deste capítulo), *fatorial em parcelas subdivididas* (Capítulo 4, Seção \@ref(split-plot)).

### O OFAT na prática: uma simulação {#ofat-simulacao}

#### O OFAT na prática: um rendimento com interação



Temperatura ($A$) e tempo ($B$), 5 níveis cada; a média verdadeira (que o experimentador **não** conhece) é $\mu(a,b) = 50 + 3(a+b) - 2{,}5\,(a-b)^2$ — uma **crista diagonal**: o termo $(a-b)^2$ contém $-5ab$, uma interação.

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/c5-ofat-graf-1.png" alt="Superfície verdadeira do rendimento em função da temperatura (A) e do tempo (B), com interação: as 9 corridas do OFAT (×) andam pelos eixos e param numa crista errada, enquanto as 9 corridas do fatorial 3 × 3 (quadrados) cobrem a região inteira." width="88%" />
<p class="caption">(\#fig:c5-ofat-graf)Superfície verdadeira do rendimento em função da temperatura (A) e do tempo (B), com interação: as 9 corridas do OFAT (×) andam pelos eixos e param numa crista errada, enquanto as 9 corridas do fatorial 3 × 3 (quadrados) cobrem a região inteira.</p>
</div>

#### O que o OFAT encontrou

**Passo 1:** fixa $B=1$ (o "padrão" do laboratório) e varia $A$ de 1 a 5 → melhor $A$ = 2 (média 56,5).

**Passo 2:** fixa $A$ = 2 e varia $B$ → melhor $B$ = 3 (média 62,5).

O OFAT **para** em $(A,B)$ = (2, 3) com rendimento 62,5. O ótimo real é $(5,5)$ com 80,0 — **17,5 unidades** acima.

**Por quê?** Na presença de interação, "o melhor $A$" **depende de $B$**. O passo 1 escolheu o melhor $A$ *para $B=1$*, e o passo 2 nunca volta a mexer em $A$. O OFAT sobe a crista na direção dos eixos, mas a crista é **diagonal**.

O fatorial $3\times3$ (quadrados azuis) gasta as **mesmas 9 corridas**, mas espalhadas em grade: ele vê o canto $(5,5)$ e, mais importante, vê que o efeito de $A$ muda de sinal conforme $B$ — isto é, **vê a interação**.

#### Com ruído: 4 000 repetições dos dois planos

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Plano </th>
   <th style="text-align:center;"> Rendimento verdadeiro médio no ponto escolhido </th>
   <th style="text-align:center;"> % de vezes que achou o ótimo (5,5) </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> OFAT (5 + 4 corridas) </td>
   <td style="text-align:center;"> 59,7 </td>
   <td style="text-align:center;"> 0,0 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Fatorial 3×3 (9 corridas) </td>
   <td style="text-align:center;"> 80,0 </td>
   <td style="text-align:center;"> 99,9 </td>
  </tr>
</tbody>
</table>

Cada corrida tem erro $N(0;\ 2{,}5^2)$; o "vencedor" de cada plano é o ponto com maior valor **observado**, e anotamos o rendimento **verdadeiro** desse ponto.

- O OFAT termina, em média, em 59,7 e **nunca** chega ao ótimo: o defeito é **estrutural**, não falta de réplica. Mais corridas OFAT não resolvem.
- O fatorial, com o mesmo orçamento, acha o ótimo em 99,9% das vezes.

Moral: com interação, **variar um fator por vez é olhar o problema por uma fresta**.

#### O segundo defeito: eficiência

Dois fatores de 2 níveis, $N$ corridas no total, efeito = diferença de duas médias.

**OFAT** usa 3 combinações, $N/3$ corridas cada:
$(-,-)$, $(+,-)$, $(-,+)$.

Efeito de $A$ = $\bar y_{(+,-)} - \bar y_{(-,-)}$:
$$\text{Var} = \frac{\sigma^2}{N/3}+\frac{\sigma^2}{N/3} = \frac{6\sigma^2}{N}$$
E a interação **não é estimável** — falta $(+,+)$.
**Fatorial** usa 4 combinações, $N/4$ cada.

Efeito de $A$ = média das $N/2$ corridas com $A{+}$ menos média das $N/2$ com $A{-}$:
$$\text{Var} = \frac{\sigma^2}{N/2}+\frac{\sigma^2}{N/2} = \frac{4\sigma^2}{N}$$
**Todas** as $N$ corridas servem para $A$ **e** para $B$ **e** para $AB$.

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> k fatores </th>
   <th style="text-align:center;"> Var(efeito) OFAT </th>
   <th style="text-align:center;"> Var(efeito) fatorial 2^k </th>
   <th style="text-align:center;"> Eficiência relativa </th>
   <th style="text-align:center;"> Interações estimáveis no fatorial </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 6σ²/N </td>
   <td style="text-align:center;"> 4σ²/N </td>
   <td style="text-align:center;"> 1,5 </td>
   <td style="text-align:center;"> 1 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 8σ²/N </td>
   <td style="text-align:center;"> 4σ²/N </td>
   <td style="text-align:center;"> 2,0 </td>
   <td style="text-align:center;"> 4 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 10σ²/N </td>
   <td style="text-align:center;"> 4σ²/N </td>
   <td style="text-align:center;"> 2,5 </td>
   <td style="text-align:center;"> 11 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 12σ²/N </td>
   <td style="text-align:center;"> 4σ²/N </td>
   <td style="text-align:center;"> 3,0 </td>
   <td style="text-align:center;"> 26 </td>
  </tr>
</tbody>
</table>

Com $k$ fatores, o OFAT precisa de $(k+1)/2$ vezes mais corridas para a mesma precisão — e ainda não estima nenhuma interação.

## O fatorial A×B: efeitos principais e interação {#modelo-axb}

Sejam dois fatores, $A$ com $a$ níveis e $B$ com $b$ níveis, cruzados em um desenho balanceado com
$r$ repetições por combinação. O modelo de efeitos fixos é

$$
y_{ijk} = \mu + \alpha_i + \beta_j + (\alpha\beta)_{ij} + \varepsilon_{ijk}, \qquad
\begin{aligned}
&i = 1, \dots, a,\\
&j = 1, \dots, b,\\
&k = 1, \dots, r,
\end{aligned}
$$

com $\varepsilon_{ijk} \stackrel{iid}{\sim} N(0, \sigma^2)$ (independentes e identicamente distribuídos) e as restrições usuais de
identificabilidade $\sum_i \alpha_i = 0$, $\sum_j \beta_j = 0$, $\sum_i (\alpha\beta)_{ij} = 0$
para todo $j$, e $\sum_j (\alpha\beta)_{ij} = 0$ para todo $i$. Os termos têm interpretação direta:

- $\alpha_i$: **efeito principal** de $A$ — o desvio médio do nível $i$ de $A$ em relação à média
  geral, calculado *marginalizando* sobre todos os níveis de $B$.
- $\beta_j$: efeito principal de $B$, analogamente.
- $(\alpha\beta)_{ij}$: **efeito de interação** — o quanto a combinação $(i,j)$ se desvia do que
  se esperaria apenas somando os efeitos principais $\alpha_i + \beta_j$. Interação diferente de
  zero significa que **o efeito de $A$ muda conforme o nível de $B$** (e vice-versa): as retas que
  ligam as médias de $A$ dentro de cada nível de $B$ deixam de ser paralelas.

**Uma leitura causal.** Sob a estrutura potencial-outcomes [@imbensrubin2015], e sob a restrição
soma-zero $\sum_i \alpha_i = 0$, o parâmetro $\alpha_i$ é o **desvio** do nível $i$ de $A$ em
relação à média sobre os níveis de $A$ — não, por si só, um efeito causal. O objeto causal é o
**contraste** entre dois níveis:
$$
\text{ATE}(i,i') \;=\; E\!\left[Y_u(i) - Y_u(i')\right] \;=\; \alpha_i - \alpha_{i'},
$$
o efeito causal médio (ATE, *average treatment effect*) de receber o nível $i$ em vez do nível $i'$, *marginalizado* sobre a
distribuição de níveis de $B$ presente no experimento — uma média do efeito de $A$ que "soma
sobre" todas as condições de $B$ observadas. A distinção importa: $\alpha_i$ depende de qual
restrição de identificação se adotou (com casela de referência, $\alpha_i$ já *seria* um contraste
contra o nível de referência), ao passo que $\alpha_i - \alpha_{i'}$ é invariante — é estimável no
sentido da Seção \@ref(estimabilidade), e é por isso que o objeto causal é ele. A interação $(\alpha\beta)_{ij}$, por sua vez,
é exatamente o objeto que a literatura de inferência causal moderna chama de **heterogeneidade de
efeito de tratamento** (*treatment effect heterogeneity*, ou interação trata-tratamento quando
ambos $A$ e $B$ são manipuláveis): ela mede o quanto o efeito causal de $A$ *difere* conforme o
nível de $B$ em que é avaliado. Um efeito principal significativo com interação nula diz "o
tratamento funciona, e funciona igual em todos os subgrupos definidos por $B$"; um efeito
principal com interação forte diz "o tratamento funciona, mas seu tamanho depende de $B$" —
duas conclusões científicas e práticas muito diferentes, ainda que ambas comecem no mesmo modelo
fatorial.

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — ajustando o fatorial A×B (ignorando o bloco por
ora)</div>
```


``` r
pepino <- read_csv("data/pepino.csv", show_col_types = FALSE) %>%
  mutate(
    riego   = factor(riego, labels = c("Lâmina baixa (0,5)", "Lâmina alta (1,0)")),
    silicio = factor(silicio, levels = c("0 ml", "500 ml", "1000 ml", "1500 ml")),
    bloque  = factor(bloque)
  )

modelo_axb <- aov(altura ~ riego * silicio, data = pepino)
summary(modelo_axb)
```

```
##               Df Sum Sq Mean Sq F value   Pr(>F)    
## riego          1 0.2604  0.2604   5.283 0.035355 *  
## silicio        3 1.3872  0.4624   9.380 0.000819 ***
## riego:silicio  3 0.3883  0.1294   2.626 0.086050 .  
## Residuals     16 0.7887  0.0493                     
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/pepino-interacao-1.png" alt="Gráfico de interação do fatorial irrigação × silício do pepino: altura média em cada dose de silício, com uma linha por lâmina de irrigação. As linhas são quase paralelas, o que corresponde a uma interação fraca (p ≈ 0,09 na análise de variância)." width="80%" />
<p class="caption">(\#fig:pepino-interacao)Gráfico de interação do fatorial irrigação × silício do pepino: altura média em cada dose de silício, com uma linha por lâmina de irrigação. As linhas são quase paralelas, o que corresponde a uma interação fraca (p ≈ 0,09 na análise de variância).</p>
</div>

As retas são quase paralelas — sinal de que a interação, embora presente na tabela ($p \approx
0{,}09$), é discreta perto do nível de significância usual de 5%: o efeito da dose de silício
sobre a altura parece semelhante nas duas lâminas de irrigação, e o efeito da irrigação parece
semelhante nas quatro doses.

### Construindo a intuição num 2×2 {#intuicao-2x2}

#### Construindo a intuição num 2×2: os números

Exemplo do engenheiro químico (a Seção \@ref(fatorial-quimico) o acompanha inteiro): produção em função da **temperatura** $T$ (160 ou 180 °C) e do **catalisador** $K$ (A ou B). Cada média abaixo resume 4 corridas.



<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/c5-tk-quadrado-1.png" alt="O 2 × 2 do engenheiro químico (temperatura × catalisador): à esquerda, as quatro médias de célula no quadrado; à direita, o gráfico de perfil, em que as retas não paralelas mostram a interação." width="96%" />
<p class="caption">(\#fig:c5-tk-quadrado)O 2 × 2 do engenheiro químico (temperatura × catalisador): à esquerda, as quatro médias de célula no quadrado; à direita, o gráfico de perfil, em que as retas não paralelas mostram a interação.</p>
</div>

Nos vértices, as médias; nas arestas (fundo escuro), as **diferenças** ao longo de cada aresta.

#### Construindo a intuição num 2×2: as contas

**Efeito de $T$ dentro de cada catalisador** (arestas horizontais):

- com A: 70,0 − 57,0 = **13,0**;  com B: 81,5 − 48,5 = **33,0**.

**Efeito principal de $T$** = a média dos dois: $(13{,}0 + 33{,}0)/2 =$ **23,0**. É também "média das 8 corridas a 180 °C menos média das 8 a 160 °C".

**Efeito principal de $K$** = $(-8{,}5 + 11{,}5)/2 =$ **1,5** — quase nulo... mas só **em média**.

**Interação $TK$** = metade da **diferença** entre os dois efeitos de $T$:
$$TK = \tfrac12\left[\text{efeito de }T\text{ com B} - \text{efeito de }T\text{ com A}\right] = \tfrac12(33{,}0 - 13{,}0) = 10{,}0.$$
Trocar os papéis dá o mesmo número: $\tfrac12(11{,}5 - (-8{,}5)) = 10{,}0$. A interação é **simétrica**.

**Leitura:** "o catalisador não importa" (efeito principal 1,5) é **falso**. A 160 °C o catalisador B **piora** a produção em 8,5; a 180 °C ele **melhora** em 11,5. As retas do perfil não são paralelas: é isso, e só isso, que a interação mede.

### Do 2×2 ao $a\times b$: médias, efeitos e interação como desvios {#efeitos-desvios}

#### Do 2×2 ao $a \times b$: médias de célula e marginais

No 2×2 os efeitos eram diferenças. Com mais níveis, a mesma ideia vira **desvios em torno da média geral**. Exemplo real (Seção \@ref(fatorial-pepino)): altura de pepino (cm), irrigação $A$ ($a=2$) × silício $B$ ($b=4$ doses, mL), $r=3$.

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;">  </th>
   <th style="text-align:center;"> Si 0 </th>
   <th style="text-align:center;"> Si 500 </th>
   <th style="text-align:center;"> Si 1000 </th>
   <th style="text-align:center;"> Si 1500 </th>
   <th style="text-align:center;"> Média de A </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> Lâmina 0,5 </td>
   <td style="text-align:center;"> 4,243 </td>
   <td style="text-align:center;"> 5,097 </td>
   <td style="text-align:center;"> 4,637 </td>
   <td style="text-align:center;"> 4,597 </td>
   <td style="text-align:center;font-weight: bold;background-color: rgba(238, 243, 248, 1) !important;"> 4,643 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Lâmina 1,0 </td>
   <td style="text-align:center;"> 4,490 </td>
   <td style="text-align:center;"> 4,930 </td>
   <td style="text-align:center;"> 4,840 </td>
   <td style="text-align:center;"> 5,147 </td>
   <td style="text-align:center;font-weight: bold;background-color: rgba(238, 243, 248, 1) !important;"> 4,852 </td>
  </tr>
  <tr>
   <td style="text-align:left;font-weight: bold;background-color: rgba(238, 243, 248, 1) !important;"> Média de B </td>
   <td style="text-align:center;font-weight: bold;background-color: rgba(238, 243, 248, 1) !important;"> 4,367 </td>
   <td style="text-align:center;font-weight: bold;background-color: rgba(238, 243, 248, 1) !important;"> 5,013 </td>
   <td style="text-align:center;font-weight: bold;background-color: rgba(238, 243, 248, 1) !important;"> 4,738 </td>
   <td style="text-align:center;font-weight: bold;background-color: rgba(238, 243, 248, 1) !important;"> 4,872 </td>
   <td style="text-align:center;font-weight: bold;background-color: rgba(238, 243, 248, 1) !important;font-weight: bold;background-color: rgba(238, 243, 248, 1) !important;"> 4,748 </td>
  </tr>
</tbody>
</table>

- $\bar y_{ij\cdot}$: **média de célula** (miolo da tabela);
- $\bar y_{i\cdot\cdot}$, $\bar y_{\cdot j\cdot}$: **médias marginais** (última coluna, última linha);
- $\bar y_{\cdot\cdot\cdot}$ = 4,748: **média geral** (canto).

#### Efeitos principais = desvios das marginais

$$\hat\alpha_i = \bar y_{i\cdot\cdot} - \bar y_{\cdot\cdot\cdot}, \qquad \hat\beta_j = \bar y_{\cdot j\cdot} - \bar y_{\cdot\cdot\cdot}$$

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Termo </th>
   <th style="text-align:center;"> Estimativa </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> α̂ (Lâmina 0,5) </td>
   <td style="text-align:center;"> -0,104 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> α̂ (Lâmina 1,0) </td>
   <td style="text-align:center;"> 0,104 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> β̂ (Si 0) </td>
   <td style="text-align:center;"> -0,381 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> β̂ (Si 500) </td>
   <td style="text-align:center;"> 0,266 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> β̂ (Si 1000) </td>
   <td style="text-align:center;"> -0,009 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> β̂ (Si 1500) </td>
   <td style="text-align:center;"> 0,124 </td>
  </tr>
</tbody>
</table>

- A lâmina 1,0 está 0,104 cm **acima** da média geral, a 0,5 o mesmo tanto abaixo: $\sum_i\hat\alpha_i = 0$ **por construção**.
- A dose 500 é a mais alta (0,266 cm acima da média); a dose 0, a mais baixa (-0,381). Também $\sum_j \hat\beta_j = 0$.

Cada efeito principal **marginaliza** o outro fator: $\hat\alpha_i$ é o desvio da lâmina $i$ **em média sobre as 4 doses**, com peso igual para cada dose.

#### Interação = o que sobra

Se $A$ e $B$ fossem **aditivos**, cada célula seria $\bar y_{\cdot\cdot\cdot} + \hat\alpha_i + \hat\beta_j$. A interação é o **resíduo da célula** em relação a essa previsão aditiva:

$$\widehat{(\alpha\beta)}_{ij} = \bar y_{ij\cdot} - (\bar y_{\cdot\cdot\cdot}+\hat\alpha_i+\hat\beta_j) = \bar y_{ij\cdot}-\bar y_{i\cdot\cdot}-\bar y_{\cdot j\cdot}+\bar y_{\cdot\cdot\cdot}$$

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> (αβ)̂ </th>
   <th style="text-align:center;"> Si 0 </th>
   <th style="text-align:center;"> Si 500 </th>
   <th style="text-align:center;"> Si 1000 </th>
   <th style="text-align:center;"> Si 1500 </th>
   <th style="text-align:center;"> Soma </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> Lâmina 0,5 </td>
   <td style="text-align:center;"> -0,019 </td>
   <td style="text-align:center;"> 0,188 </td>
   <td style="text-align:center;"> 0,003 </td>
   <td style="text-align:center;"> -0,171 </td>
   <td style="text-align:center;font-style: italic;color: rgba(102, 102, 102, 1) !important;"> 0,000 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Lâmina 1,0 </td>
   <td style="text-align:center;"> 0,019 </td>
   <td style="text-align:center;"> -0,188 </td>
   <td style="text-align:center;"> -0,002 </td>
   <td style="text-align:center;"> 0,171 </td>
   <td style="text-align:center;font-style: italic;color: rgba(102, 102, 102, 1) !important;"> 0,000 </td>
  </tr>
  <tr>
   <td style="text-align:left;font-style: italic;color: rgba(102, 102, 102, 1) !important;"> Soma </td>
   <td style="text-align:center;font-style: italic;color: rgba(102, 102, 102, 1) !important;"> 0,000 </td>
   <td style="text-align:center;font-style: italic;color: rgba(102, 102, 102, 1) !important;"> 0,000 </td>
   <td style="text-align:center;font-style: italic;color: rgba(102, 102, 102, 1) !important;"> 0,000 </td>
   <td style="text-align:center;font-style: italic;color: rgba(102, 102, 102, 1) !important;"> 0,000 </td>
   <td style="text-align:center;font-style: italic;color: rgba(102, 102, 102, 1) !important;font-style: italic;color: rgba(102, 102, 102, 1) !important;"> 0,000 </td>
  </tr>
</tbody>
</table>

Somas de linha e de coluna **zeram**: das 8 caselas, só $(a-1)(b-1) = 3$ são livres. É a contagem de graus de liberdade (gl) da interação, saindo da própria tabela.

#### Uma célula, termo a termo



Célula (Lâmina 1,0; Si 1500): média observada $\bar y_{24\cdot}$ = 5,147 cm.

$$\underbrace{5{,}147}_{\bar y_{24\cdot}} = \underbrace{4{,}748}_{\hat\mu} \;+\; \underbrace{(0{,}104)}_{\hat\alpha_2} \;+\; \underbrace{(0{,}124)}_{\hat\beta_4} \;+\; \underbrace{(0{,}171)}_{\widehat{(\alpha\beta)}_{24}}$$

- A previsão **aditiva** seria 4,976 cm; a célula ficou 0,171 cm **acima** disso.
- Leitura agronômica: na dose mais alta de silício, a lâmina maior rende **mais do que a soma** dos dois efeitos isolados prevê — uma sinergia.
- Se essa sobra é **sinal** ou **ruído** é a pergunta do teste F da interação: comparamos o tamanho dessas sobras com a variação **dentro** das células.

#### Duas parametrizações, o mesmo modelo

**Médias de célula**
$$y_{ijk} = \mu_{ij} + \varepsilon_{ijk}$$
- $ab$ parâmetros, posto completo;
- $\mathbf X$ = indicadoras das $ab$ células;
- $\hat\mu_{ij} = \bar y_{ij\cdot}$;
- é o DCA com $ab$ tratamentos.
**Efeitos**
$$\mu_{ij} = \mu + \alpha_i + \beta_j + (\alpha\beta)_{ij}$$
- reescreve as **mesmas** $ab$ médias;
- com soma zero: $\mu = \bar\mu_{\cdot\cdot}$, $\alpha_i = \bar\mu_{i\cdot} - \bar\mu_{\cdot\cdot}$,
- $(\alpha\beta)_{ij} = \mu_{ij} - \bar\mu_{i\cdot} - \bar\mu_{\cdot j} + \bar\mu_{\cdot\cdot}$.

Os dois geram o **mesmo espaço-coluna** $\mathcal C(\mathbf X)$, logo os mesmos valores ajustados, o mesmo $SQ_E$ e o mesmo $\hat\sigma^2$. A parametrização de efeitos não acrescenta informação: ela **organiza** as $ab - 1$ comparações entre células em blocos com significado — $a-1$ de $A$, $b-1$ de $B$, $(a-1)(b-1)$ de interação.

Consequência prática: **toda** pergunta sobre um fatorial pode ser escrita como um contraste $\sum c_{ij}\mu_{ij}$ das médias de célula. É exatamente o que o `emmeans` faz na Seção \@ref(fatorial-pepino).

### Gráficos de perfil e o que eles dizem sobre a interação {#graficos-perfil}

#### Gráficos de perfil: três cenários

O gráfico de perfil (ou de interação) põe as médias de célula com um fator no eixo e uma linha por nível do outro. Três situações idealizadas (droga × dieta, pressão arterial reduzida, mmHg):

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/c5-perfis-cenarios-1.png" alt="Gráficos de perfil em três cenários simulados de droga × dieta: sem interação (retas paralelas), interação quantitativa (mesmo sinal, tamanhos diferentes) e interação qualitativa (o efeito da droga troca de sinal)." width="100%" />
<p class="caption">(\#fig:c5-perfis-cenarios)Gráficos de perfil em três cenários simulados de droga × dieta: sem interação (retas paralelas), interação quantitativa (mesmo sinal, tamanhos diferentes) e interação qualitativa (o efeito da droga troca de sinal).</p>
</div>

#### Lendo os perfis

| Cenário | Efeito da droga B (dieta normal) | (dieta hipercalórica) | **Efeito principal** |
|:--|:-:|:-:|:-:|
| 1. Paralelas | 10 | 10 | 10 |
| 2. Ordinal | 8 | 16 | 12 |
| 3. Disordinal | 12 | -12 | 0 |

1. **Paralelas:** o efeito da droga é o mesmo nas duas dietas; o efeito principal (10) resume **tudo**.
2. **Ordinal:** as linhas não se cruzam **na faixa estudada**. B é sempre melhor, mas o **tamanho** muda (8 vs. 16). O efeito principal (12) é uma média honesta de efeitos de mesmo sinal — útil, mas incompleto.
3. **Disordinal:** as linhas se **cruzam**: B é melhor numa dieta e **pior** na outra. O efeito principal é **0** — e seria absurdo concluir que "a droga não importa". A droga importa muito; o que não existe é **um** efeito da droga.

#### Efeito principal na presença de interação

O efeito principal é uma **média ponderada** de efeitos simples — com peso **igual** para cada nível do outro fator (é o desenho que fixa esses pesos):

$$\alpha_i - \alpha_{i'} = \frac1b\sum_{j=1}^b(\mu_{ij}-\mu_{i'j}).$$

Consequências:

- Se a população-alvo tem **outra** composição de $B$ (90% de pacientes em dieta hipercalórica, por exemplo), o efeito médio **para ela** é outro: $\sum_j w_j(\mu_{ij}-\mu_{i'j})$ com os pesos $w_j$ da população. O efeito principal do experimento é o ATE de uma população **fictícia** com $B$ uniforme.
- Com interação disordinal, nenhuma ponderação resume a decisão: reporte os **efeitos simples** (o efeito de $A$ em cada nível de $B$).
- Por isso a convenção: **olhe a interação primeiro**. Efeito principal só se lê sozinho quando a interação é desprezível — ou ordinal e com pesos que fazem sentido para a pergunta.

#### Interação e escala de medida

Interação **ordinal** pode ser artefato da escala. No cenário 2, as médias $10, 14, 18, 30$ não são aditivas, mas uma resposta **multiplicativa** ($\mu_{ij} = \mu\cdot\tau_i\cdot\delta_j$) vira aditiva em $\log$:

$$\log \mu_{ij} = \log\mu + \log\tau_i + \log\delta_j \quad\Rightarrow\quad (\alpha\beta)_{ij}=0 \text{ na escala log}.$$

- **Removível:** interação ordinal que some com uma transformação monótona (log, raiz). Sinal de que os fatores atuam **proporcionalmente** — uma informação científica, não um defeito.
- **Não removível:** interação disordinal. Nenhuma transformação monótona descruza retas que se cruzam (a **ordem** das células muda).
- Na prática: antes de interpretar uma interação ordinal pequena, pergunte se a escala de medida é a natural para o problema (rendimento em %, tempo em log, contagem em raiz).

## Tabela de análise de variância (ANOVA) para o fatorial A×B balanceado {#anova-axb}

### Médias parciais admissíveis: da estrutura à tabela {#medias-admissiveis}

Antes de escrever qualquer soma de quadrados, cabe uma pergunta de **estrutura**: quais médias
parciais fazem sentido? Uma média parcial é **admissível** quando, sempre que o índice de um fator
está presente, os índices de todos os fatores que o **embutem** (os que estão acima dele no
diagrama de Hasse, Seção \@ref(hasse)) também estão. Com fatores cruzados, como irrigação e
silício, todas são admissíveis: $\bar y_{ij\cdot}$, $\bar y_{i\cdot\cdot}$, $\bar y_{\cdot j\cdot}$
e $\bar y_{\cdot\cdot\cdot}$. Se o segundo fator fosse uma turma **aninhada** na escola $i$,
$\bar y_{\cdot j\cdot}$ seria a "média da turma 1 sobre todas as escolas", e não existe uma turma 1
comum às escolas: o R calcula esse número sem reclamar, mas ele não quer dizer nada. A regra de
admissibilidade é a estrutura do experimento impondo limite à aritmética.

Dado o diagrama de Hasse, a decomposição da observação sai por um algoritmo de quatro passos:
(1) listar todas as médias parciais admissíveis, da média geral até a observação; (2) em cada
uma, localizar os índices de fatores que não embutem nenhum outro fator presente; (3) para cada
média, somar os termos obtidos eliminando subconjuntos desses índices, com sinal negativo quando
o número de índices eliminados é ímpar; (4) somar as parcelas. No fatorial A×B com $r$ réplicas,
o resultado é a identidade

$$y_{ijk}=\bar y_{\cdot\cdot\cdot}+\underbrace{(\bar y_{i\cdot\cdot}-\bar y_{\cdot\cdot\cdot})}_{A}+\underbrace{(\bar y_{\cdot j\cdot}-\bar y_{\cdot\cdot\cdot})}_{B}+\underbrace{(\bar y_{ij\cdot}-\bar y_{i\cdot\cdot}-\bar y_{\cdot j\cdot}+\bar y_{\cdot\cdot\cdot})}_{AB}+\underbrace{(y_{ijk}-\bar y_{ij\cdot})}_{\text{Erro}},$$

e cada parcela, elevada ao quadrado e somada sobre todas as observações, já é uma linha da
ANOVA. Nos dados do pepino:


``` r
comp_axb <- pepino %>%
  group_by(riego, silicio) %>% mutate(m_ij = mean(altura)) %>%
  group_by(riego)          %>% mutate(m_i  = mean(altura)) %>%
  group_by(silicio)        %>% mutate(m_j  = mean(altura)) %>%
  ungroup() %>% mutate(m = mean(altura)) %>%
  transmute(A = m_i - m, B = m_j - m, AB = m_ij - m_i - m_j + m,
            Erro = altura - m_ij, recomposto = m + A + B + AB + Erro, altura)

max(abs(comp_axb$recomposto - comp_axb$altura))     # a identidade fecha (zero numérico)
```

```
## [1] 0
```

``` r
sq_mao <- colSums(comp_axb[, c("A", "B", "AB", "Erro")]^2)
sq_mao
```

```
##         A         B        AB      Erro 
## 0.2604167 1.3872167 0.3882833 0.7887333
```

As quatro somas, 0.26; 1.39; 0.39; 0.79, são exatamente as da coluna
`Sum Sq` de `summary(modelo_axb)` (0.26; 1.39; 0.39; 0.79).
Papel e lápis e a função do R chegam ao mesmo lugar, mas o caminho pelo diagrama também funciona
para delineamentos que nenhuma função pronta cobre.

### A decomposição em geral

A soma de quadrados total se decompõe exatamente em quatro parcelas ortogonais:

$$SQ_{Total} = SQ_A + SQ_B + SQ_{AB} + SQ_E,$$

com

$$
SQ_A = rb\sum_i (\bar{y}_{i..} - \bar{y}_{...})^2, \quad
SQ_B = ra\sum_j (\bar{y}_{.j.} - \bar{y}_{...})^2,
$$
$$
SQ_{AB} = r\sum_{i,j} (\bar{y}_{ij.} - \bar{y}_{i..} - \bar{y}_{.j.} + \bar{y}_{...})^2, \quad
SQ_E = \sum_{i,j,k} (y_{ijk} - \bar{y}_{ij.})^2.
$$

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:tabela-anova-axb)ANOVA do fatorial A×B balanceado</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> Fonte de variação </th>
   <th style="text-align:left;"> Graus de liberdade </th>
   <th style="text-align:left;"> Soma de quadrados </th>
   <th style="text-align:left;"> Quadrado médio </th>
   <th style="text-align:left;"> F </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> Fator A </td>
   <td style="text-align:left;"> $a-1$ </td>
   <td style="text-align:left;"> $SQ_A$ </td>
   <td style="text-align:left;"> $QM_A = SQ_A/(a-1)$ </td>
   <td style="text-align:left;"> $QM_A/QM_E$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Fator B </td>
   <td style="text-align:left;"> $b-1$ </td>
   <td style="text-align:left;"> $SQ_B$ </td>
   <td style="text-align:left;"> $QM_B = SQ_B/(b-1)$ </td>
   <td style="text-align:left;"> $QM_B/QM_E$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Interação A×B </td>
   <td style="text-align:left;"> $(a-1)(b-1)$ </td>
   <td style="text-align:left;"> $SQ_{AB}$ </td>
   <td style="text-align:left;"> $QM_{AB} = SQ_{AB}/[(a-1)(b-1)]$ </td>
   <td style="text-align:left;"> $QM_{AB}/QM_E$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Erro </td>
   <td style="text-align:left;"> $ab(r-1)$ </td>
   <td style="text-align:left;"> $SQ_E$ </td>
   <td style="text-align:left;"> $QM_E = SQ_E/[ab(r-1)]$ </td>
   <td style="text-align:left;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Total </td>
   <td style="text-align:left;"> $abr-1$ </td>
   <td style="text-align:left;"> $SQ_{Total}$ </td>
   <td style="text-align:left;">  </td>
   <td style="text-align:left;">  </td>
  </tr>
</tbody>
</table>

**Por que o teste $F$ funciona: valor esperado dos quadrados médios.** O Capítulo 2 (Seção
\@ref(formas-quadraticas)) mostrou que uma forma quadrática $\mathbf{Y}'\mathbf{A}\mathbf{Y}$, com
$\mathbf{A}$ idempotente de posto $r$, é $\sigma^2$ vezes uma qui-quadrado com $r$ graus de
liberdade e parâmetro de não centralidade $\boldsymbol{\mu}'\mathbf{A}\boldsymbol{\mu}/\sigma^2$.
Cada uma das quatro somas de quadrados acima ($SQ_A, SQ_B, SQ_{AB}, SQ_E$) é exatamente uma forma
quadrática desse tipo — a soma de quadrados de $A$, por exemplo, usa a matriz idempotente que
projeta sobre a direção dos efeitos de $A$ dentro do espaço-coluna de $\mathbf{X}$ (Seção
\@ref(matriz-axb)). Isso permite calcular o valor esperado de cada quadrado médio sem depender de
nenhuma simulação:

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:tabela-eqm-axb)Esperança dos quadrados médios do fatorial A×B (efeitos fixos)</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> Quadrado médio </th>
   <th style="text-align:left;"> Valor esperado </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> $QM_A$ </td>
   <td style="text-align:left;"> $\sigma^2 + \dfrac{rb\sum_i \alpha_i^2}{a-1}$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> $QM_B$ </td>
   <td style="text-align:left;"> $\sigma^2 + \dfrac{ra\sum_j \beta_j^2}{b-1}$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> $QM_{AB}$ </td>
   <td style="text-align:left;"> $\sigma^2 + \dfrac{r\sum_{i,j} (\alpha\beta)_{ij}^2}{(a-1)(b-1)}$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> $QM_E$ </td>
   <td style="text-align:left;"> $\sigma^2$ </td>
  </tr>
</tbody>
</table>

Cada linha tem a mesma estrutura: $\sigma^2$ (o que $QM_E$ estima sozinho) mais um termo
não negativo que só se anula quando o efeito correspondente é identicamente zero. É exatamente
essa estrutura que justifica usar $QM_E$ como denominador comum dos três testes $F$: sob
$H_0: \alpha_i = 0\ \forall i$, por exemplo, $E[QM_A] = E[QM_E] = \sigma^2$ e a razão $QM_A/QM_E$
segue uma $F$ central; sob a alternativa, o numerador de $E[QM_A]$ cresce com a soma dos quadrados
dos $\alpha_i$, deslocando a distribuição de $F$ para a direita (não centralidade) e aumentando a
chance de rejeitar $H_0$ — a mesma lógica de poder já usada no Capítulo 3 (Seção
\@ref(numero-replicas-dca)), agora com três parâmetros de não centralidade em jogo simultaneamente
em vez de um só.

Note que, diferentemente de um DCA de um único fator, o fatorial A×B testa **três hipóteses**
com um único conjunto de dados: $H_0: \alpha_i = 0\ \forall i$ (nenhum efeito de $A$),
$H_0: \beta_j = 0\ \forall j$ (nenhum efeito de $B$) e $H_0: (\alpha\beta)_{ij} = 0\ \forall i,j$
(nenhuma interação) — todas usando o mesmo $QM_E$ como denominador, o que é exatamente a
eficiência estatística mencionada na Seção \@ref(por-que-fatorial). Na prática, a convenção é
examinar primeiro a interação: se ela for relevante, interpretar os efeitos principais isolados
pode ser enganoso, e a análise deve reportar as médias de célula (combinação $i,j$) diretamente.

### A identidade nos dados e o diagrama de Hasse do A×B {#hasse-axb}

#### A identidade, conferida nos dados


``` r
d <- pep12 %>%
  group_by(riego, silicio) %>% mutate(m_ij = mean(altura)) %>%
  group_by(riego)   %>% mutate(m_i = mean(altura)) %>%
  group_by(silicio) %>% mutate(m_j = mean(altura)) %>%
  ungroup() %>% mutate(m = mean(altura))

comp <- d %>% transmute(
  A     = m_i - m,
  B     = m_j - m,
  AB    = m_ij - m_i - m_j + m,
  Erro  = altura - m_ij,
  recomposto = m + A + B + AB + Erro)

c(max_diferenca = max(abs(comp$recomposto - d$altura)))   # a identidade fecha?
```

```
## max_diferenca 
##             0
```

``` r
colSums(comp[, c("A","B","AB","Erro")]^2)                 # = somas de quadrados
```

```
##         A         B        AB      Erro 
## 0.2604167 1.3872167 0.3882833 0.7887333
```

Os quatro números da segunda linha são **exatamente** as somas de quadrados que `anova()` devolve (Seção \@ref(fatorial-pepino)). Papel e lápis e a função do R chegam ao mesmo lugar — mas o caminho pelo diagrama funciona para delineamentos que nenhuma função pronta cobre.

#### O diagrama de Hasse do fatorial A×B

<div class="figure" style="text-align: center">
<img src="figuras/hasse/c5-12-axb.svg" alt="Diagrama de Hasse do fatorial A × B do pepino (a = 2, b = 4, r = 3, N = 24): A e B logo abaixo da média, a interação A × B abaixo dos dois e o erro na base; os graus de liberdade saem da contagem de classes." width="56%" />
<p class="caption">(\#fig:c5-hasse-axb-12)Diagrama de Hasse do fatorial A × B do pepino (a = 2, b = 4, r = 3, N = 24): A e B logo abaixo da média, a interação A × B abaixo dos dois e o erro na base; os graus de liberdade saem da contagem de classes.</p>
</div>

Cada nó mostra **classes** (quantos grupos distintos o termo separa) e **gl**. Cores: cinza = média, azul = fatores de tratamento, roxo = interação, vermelho = erro.

#### Classes → gl, nó a nó

A regra: $\text{gl}(v) = \text{classes}(v) - \sum_{u \prec v}\text{gl}(u)$ — o que o termo separa **menos** o que os termos acima dele já separaram.

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Termo </th>
   <th style="text-align:center;"> Classes </th>
   <th style="text-align:left;"> Termos acima </th>
   <th style="text-align:center;"> Conta </th>
   <th style="text-align:center;"> gl </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> Média </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:left;"> — </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 1 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Irrigação (A) </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:left;"> Média </td>
   <td style="text-align:center;"> 2 − 1 </td>
   <td style="text-align:center;"> 1 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Silício (B) </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:left;"> Média </td>
   <td style="text-align:center;"> 4 − 1 </td>
   <td style="text-align:center;"> 3 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> A×B </td>
   <td style="text-align:center;"> 8 </td>
   <td style="text-align:left;"> Média, A, B </td>
   <td style="text-align:center;"> 8 − 1 − 1 − 3 </td>
   <td style="text-align:center;"> 3 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Erro </td>
   <td style="text-align:center;"> 24 </td>
   <td style="text-align:left;"> Média, A, B, A×B </td>
   <td style="text-align:center;"> 24 − 1 − 1 − 3 − 3 </td>
   <td style="text-align:center;"> 16 </td>
  </tr>
</tbody>
</table>

- `Irrigação` e `Silício` ficam no **mesmo nível**, sem aresta entre eles: são **cruzados**, nenhum refina o outro. Ambos se reencontram em `A×B`, que refina os dois.
- A interação separa as 8 células, mas 1 + 1 + 3 = 5 dessas distinções já pertencem à média e aos efeitos principais: sobram $3 = (a-1)(b-1)$.
- O erro separa as 24 parcelas: $24 - 8 = 16 = ab(r-1)$. Soma dos gl: $1+1+3+3+16 = 24 = N$.

#### ANOVA do fatorial A×B balanceado (efeitos fixos)

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Fonte </th>
   <th style="text-align:left;"> gl </th>
   <th style="text-align:left;"> SQ </th>
   <th style="text-align:left;"> E[QM] </th>
   <th style="text-align:left;"> F </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> A </td>
   <td style="text-align:left;"> $a-1$ </td>
   <td style="text-align:left;"> $br\sum_i\hat\alpha_i^2$ </td>
   <td style="text-align:left;"> $\sigma^2 + \frac{br}{a-1}\sum_i\alpha_i^2$ </td>
   <td style="text-align:left;"> $QM_A/QM_E$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> B </td>
   <td style="text-align:left;"> $b-1$ </td>
   <td style="text-align:left;"> $ar\sum_j\hat\beta_j^2$ </td>
   <td style="text-align:left;"> $\sigma^2 + \frac{ar}{b-1}\sum_j\beta_j^2$ </td>
   <td style="text-align:left;"> $QM_B/QM_E$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> A×B </td>
   <td style="text-align:left;"> $(a-1)(b-1)$ </td>
   <td style="text-align:left;"> $r\sum_{ij}\widehat{(\alpha\beta)}_{ij}^2$ </td>
   <td style="text-align:left;"> $\sigma^2 + \frac{r}{(a-1)(b-1)}\sum_{ij}(\alpha\beta)_{ij}^2$ </td>
   <td style="text-align:left;"> $QM_{AB}/QM_E$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Erro </td>
   <td style="text-align:left;"> $ab(r-1)$ </td>
   <td style="text-align:left;"> $\sum_{ijk}(y_{ijk}-\bar y_{ij\cdot})^2$ </td>
   <td style="text-align:left;"> $\sigma^2$ </td>
   <td style="text-align:left;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Total </td>
   <td style="text-align:left;"> $abr-1$ </td>
   <td style="text-align:left;"> $\sum_{ijk}(y_{ijk}-\bar y_{\cdot\cdot\cdot})^2$ </td>
   <td style="text-align:left;">  </td>
   <td style="text-align:left;">  </td>
  </tr>
</tbody>
</table>

- E[QM] = valor esperado do quadrado médio. Sob $H_0$ de cada linha, o termo extra é zero e o QM estima $\sigma^2$, como o $QM_E$: a razão $F$ fica perto de 1.
- Cada SQ é $\|\cdot\|^2$ da projeção de $\mathbf Y$ num subespaço ortogonal (balanceado): as SQ somam o total e são **independentes**.
- Convenção: examine a interação **primeiro**. Se relevante, efeitos principais isolados podem enganar — reporte médias de célula e efeitos simples.

### Um fator aleatório: E[QM] no modelo misto {#axb-misto}

#### E se um fator for aleatório? E[QM] no modelo misto

Se os níveis de $B$ são uma **amostra** de uma população (locais, lotes, operadores), $\beta_j \sim N(0,\sigma^2_\beta)$ e $(\alpha\beta)_{ij}\sim N(0,\sigma^2_{\alpha\beta})$. Com $A$ fixo (modelo misto restrito; Montgomery, 2017):

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Fonte </th>
   <th style="text-align:left;"> E[QM] </th>
   <th style="text-align:left;"> F correto </th>
   <th style="text-align:left;"> Ambos aleatórios </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> A (fixo) </td>
   <td style="text-align:left;"> $\sigma^2 + r\sigma^2_{\alpha\beta} + \frac{br}{a-1}\sum_i\alpha_i^2$ </td>
   <td style="text-align:left;"> $QM_A/QM_{AB}$ </td>
   <td style="text-align:left;"> $QM_A/QM_{AB}$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> B (aleatório) </td>
   <td style="text-align:left;"> $\sigma^2 + ar\sigma^2_\beta$ </td>
   <td style="text-align:left;"> $QM_B/QM_E$ </td>
   <td style="text-align:left;"> $QM_B/QM_{AB}$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> A×B (aleatório) </td>
   <td style="text-align:left;"> $\sigma^2 + r\sigma^2_{\alpha\beta}$ </td>
   <td style="text-align:left;"> $QM_{AB}/QM_E$ </td>
   <td style="text-align:left;"> $QM_{AB}/QM_E$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Erro </td>
   <td style="text-align:left;"> $\sigma^2$ </td>
   <td style="text-align:left;">  </td>
   <td style="text-align:left;">  </td>
  </tr>
</tbody>
</table>



**Por que o denominador muda:** se $B$ é aleatório, o efeito de $A$ que queremos generalizar vale **para outros níveis de $B$**; a variação do efeito de $A$ entre os níveis de $B$ ($\sigma^2_{\alpha\beta}$) entra no ruído. Exemplo hipotético: se as 4 doses de silício fossem 4 **locais** sorteados, o $F$ da irrigação seria $QM_A/QM_{AB}$ = 2,01 com só **3** gl no denominador ($p$ = 0,251), em vez de $QM_A/QM_E$ com 16 gl.

#### O Hasse do modelo misto

<div class="figure" style="text-align: center">
<img src="figuras/hasse/c5-12-axb-misto.svg" alt="Diagrama de Hasse do fatorial com A fixo e B aleatório (a = 2, b = 4, r = 3): a borda tracejada marca os termos aleatórios, B e A × B, que mudam o denominador do teste F de A." width="55%" />
<p class="caption">(\#fig:c5-hasse-misto)Diagrama de Hasse do fatorial com A fixo e B aleatório (a = 2, b = 4, r = 3): a borda tracejada marca os termos aleatórios, B e A × B, que mudam o denominador do teste F de A.</p>
</div>

Mesmas classes, mesmos gl — a **estrutura** não muda. Muda o **status** dos termos: borda tracejada e nome sublinhado = efeito aleatório. A regra prática para achar o denominador de $F$: para testar um termo, use o termo aleatório **imediatamente abaixo** dele no diagrama. Abaixo de `Irrigação` está `A×Local` (aleatório) → $QM_A/QM_{AB}$; abaixo de `Local` e de `A×Local` está o `Erro`.

### Quando as células não têm o mesmo tamanho: somas de quadrados Tipo I, II e III {#tipos-sq}

A decomposição exata $SQ_{Total} = SQ_A+SQ_B+SQ_{AB}+SQ_E$ da seção anterior depende de uma
suposição que ficou implícita: **o mesmo número $r$ de réplicas em toda casela** $(i,j)$. Sob
balanceamento, as colunas de $\mathbf{X}$ associadas a $A$, a $B$ e à interação são ortogonais
entre si (a mesma ideia da Seção \@ref(matriz-axb) do fatorial $2^k$, agora para um A×B geral) —
$SQ_A$ mede exatamente a mesma coisa, seja $A$ ajustado sozinho ou na presença de $B$. Quando as
caselas têm tamanhos diferentes — a norma, não a exceção, em dados que não vêm de um experimento
de campo cuidadosamente balanceado (tráfego real de um teste A/B, perda de observações,
inscrição voluntária) —, essa ortogonalidade se perde: as colunas de $A$ e de $B$ passam a ser
correlacionadas, e "o quanto $A$ explica" passa a depender de **o que mais já está no modelo**
[@speedhockinghackney1978]. Três convenções resolvem essa ambiguidade de formas diferentes:

- **Tipo I (sequencial):** cada termo é testado ajustado só pelos termos que entraram **antes**
  dele no modelo, na ordem em que foram escritos. $SQ_A$ ignora $B$; $SQ_B$ já ajusta para $A$;
  $SQ_{AB}$ ajusta para ambos. Consequência direta: **a ordem em que os fatores são escritos na
  fórmula muda o resultado** — `aov(y ~ A*B)` e `aov(y ~ B*A)` dão $SQ_A$ e $SQ_B$ diferentes
  (a soma dos quatro termos continua igual a $SQ_{Total}$ em qualquer ordem, só a divisão entre
  $A$ e $B$ muda). É o padrão de `aov()`/`anova()` no R.
- **Tipo II:** cada efeito principal é ajustado pelo **outro** efeito principal, mas não pela
  interação — simétrico em $A$ e $B$ (não depende de ordem), sob a suposição de que a interação
  é desprezível o bastante para não "roubar" variação dos efeitos principais.
- **Tipo III (marginal):** cada termo é ajustado por **todos** os outros, incluindo a interação —
  a mais conservadora e a única que testa exatamente as mesmas hipóteses
  $H_0: \alpha_i=0\ \forall i$ etc. do caso balanceado, mesmo com interação presente. Exige
  **contrastes de soma zero** (`options(contrasts = c("contr.sum", "contr.poly"))` no R) — com a
  parametrização padrão do R (`contr.treatment`), o teste Tipo III do "efeito principal" testa uma
  combinação que depende de qual nível é a referência, não o que o pesquisador normalmente quer
  dizer por "efeito de $A$".

```{=html}
<div class="caixa-aplicacao">
<strong>Aplicação — Ciência de dados: teste A/B/n com tráfego desigual</strong><br>
Uma loja testa <strong>layout</strong> (Lista/Grade) × <strong>desconto exibido</strong>
(Sim/Não) sobre o tempo de permanência na página (s). Diferente de um experimento de campo, o
tráfego real não se divide em partes iguais entre as quatro combinações — a tabela abaixo mostra
tamanhos de casela desiguais (30 a 70 sessões), a situação típica de um teste A/B em produção.
</div>
```


``` r
set.seed(2026)
n_celula <- c(Lista_Nao = 40, Lista_Sim = 55, Grade_Nao = 30, Grade_Sim = 70)
media_celula <- c(Lista_Nao = 42, Lista_Sim = 47, Grade_Nao = 44, Grade_Sim = 53)

dados_desbal <- map2_dfr(n_celula, media_celula, ~ tibble(tempo = rnorm(.x, .y, 8)),
                         .id = "celula") %>%
  separate(celula, into = c("layout", "desconto"), sep = "_") %>%
  mutate(layout = factor(layout, labels = c("Grade", "Lista")),
         desconto = factor(desconto, labels = c("Nao", "Sim")))

table(dados_desbal$layout, dados_desbal$desconto)
```

```
##        
##         Nao Sim
##   Grade  30  70
##   Lista  40  55
```


``` r
summary(aov(tempo ~ layout * desconto, data = dados_desbal))   # layout primeiro
```

```
##                  Df Sum Sq Mean Sq F value   Pr(>F)    
## layout            1   2332  2332.0  37.974 4.16e-09 ***
## desconto          1   2511  2510.8  40.886 1.21e-09 ***
## layout:desconto   1    451   450.9   7.342  0.00735 ** 
## Residuals       191  11729    61.4                     
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

``` r
summary(aov(tempo ~ desconto * layout, data = dados_desbal))   # desconto primeiro
```

```
##                  Df Sum Sq Mean Sq F value   Pr(>F)    
## desconto          1   3114  3113.5  50.700 2.13e-11 ***
## layout            1   1729  1729.3  28.159 3.08e-07 ***
## desconto:layout   1    451   450.9   7.342  0.00735 ** 
## Residuals       191  11729    61.4                     
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

$SQ_{\text{layout}}$ e $SQ_{\text{desconto}}$ mudam de fato conforme a ordem — exatamente o
sintoma da falta de ortogonalidade. Nos dois casos, $SQ_{AB}$ (a interação) é idêntico, porque a
interação é sempre o último termo a entrar, ajustado por tudo o resto em qualquer ordem.

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — Tipo II e Tipo III com <code>car::Anova()</code></div>
```


``` r
contrastes_originais <- options("contrasts")           # preserva o default do capitulo
options(contrasts = c("contr.sum", "contr.poly"))      # exigido para Tipo III fazer sentido
modelo_desbal <- lm(tempo ~ layout * desconto, data = dados_desbal)

car::Anova(modelo_desbal, type = "II")
```

```
## Anova Table (Type II tests)
## 
## Response: tempo
##                  Sum Sq  Df F value    Pr(>F)    
## layout           1729.3   1 28.1595 3.079e-07 ***
## desconto         2510.8   1 40.8856 1.210e-09 ***
## layout:desconto   450.9   1  7.3418   0.00735 ** 
## Residuals       11729.4 191                      
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

``` r
car::Anova(modelo_desbal, type = "III")
```

```
## Anova Table (Type III tests)
## 
## Response: tempo
##                 Sum Sq  Df   F value    Pr(>F)    
## (Intercept)     380434   1 6194.9229 < 2.2e-16 ***
## layout            1143   1   18.6178 2.560e-05 ***
## desconto          2610   1   42.4968 6.153e-10 ***
## layout:desconto    451   1    7.3418   0.00735 ** 
## Residuals        11729 191                        
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

``` r
options(contrastes_originais)   # restaura imediatamente -- nao deve vazar para as secoes seguintes
```

O Tipo II dá exatamente $SQ_{\text{layout}}=$ 1729.3
(o mesmo valor de quando `layout` entra **depois** de `desconto` no Tipo I) e
$SQ_{\text{desconto}}=$ 2510.8
— cada um ajustado pelo outro, nenhum pela interação, e por isso independente da ordem de escrita.
O Tipo III muda de novo (ajusta também pela interação), e é o único dos três cuja soma de
quadrados de `layout`/`desconto` não bate com nenhuma das duas linhas de Tipo I acima.

Recomendação prática, seguindo a literatura sobre o tema [@langsrud2003]: olhar a interação
primeiro; se ela for desprezível, o Tipo II é preferível ao III (mais poder, mesma interpretação
de "efeito principal médio"); se a interação for relevante, nenhum teste de efeito principal —
de nenhum tipo — costuma responder a pergunta certa, e a análise deve reportar as médias de
célula diretamente (a mesma recomendação da seção anterior, agora reforçada pelo caso
desbalanceado). Delineamentos de campo bem balanceados evitam esse problema por construção — mais
uma razão prática para preferir balanceamento sempre que o custo do experimento permitir.

### Exemplo: teste A/B com tráfego desigual {#tipos-sq-ab}

**Ciência de dados:** layout (Lista/Grade) × desconto (Sim/Não), tempo na página — células de
30 a 70 sessões, tráfego real.


``` r
set.seed(2026)
n_celula <- c(Lista_Nao = 40, Lista_Sim = 55, Grade_Nao = 30, Grade_Sim = 70)
media_celula <- c(Lista_Nao = 42, Lista_Sim = 47, Grade_Nao = 44, Grade_Sim = 53)
dados_ab12 <- map2_dfr(n_celula, media_celula, ~ tibble(tempo = rnorm(.x, .y, 8)), .id = "celula") %>%
  separate(celula, into = c("layout", "desconto"), sep = "_") %>%
  mutate(layout = factor(layout), desconto = factor(desconto))

summary(aov(tempo ~ layout * desconto, data = dados_ab12))[[1]][1:2, "Sum Sq"]   # layout, desconto: Tipo I
```

```
## [1] 2331.995 2510.805
```

``` r
summary(aov(tempo ~ desconto * layout, data = dados_ab12))[[1]][1:2, "Sum Sq"]   # ordem trocada
```

```
## [1] 3113.51 1729.29
```

$SQ_{\text{layout}}$ muda de fato com a ordem — o sintoma exato da falta de ortogonalidade. O
Tipo II dá o mesmo valor não importa a ordem (é o segundo número de cada linha acima); o Tipo III
muda de novo, ajustando também pela interação (a seguir).

#### Tipos II e III com `car::Anova`


``` r
fit_ab12 <- lm(tempo ~ layout * desconto, data = dados_ab12,
               contrasts = list(layout = "contr.sum", desconto = "contr.sum"))
Anova(fit_ab12, type = 2)
```

```
## Anova Table (Type II tests)
## 
## Response: tempo
##                  Sum Sq  Df F value    Pr(>F)    
## layout           1729.3   1 28.1595 3.079e-07 ***
## desconto         2510.8   1 40.8856 1.210e-09 ***
## layout:desconto   450.9   1  7.3418   0.00735 ** 
## Residuals       11729.4 191                      
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

``` r
Anova(fit_ab12, type = 3)
```

```
## Anova Table (Type III tests)
## 
## Response: tempo
##                 Sum Sq  Df   F value    Pr(>F)    
## (Intercept)     380434   1 6194.9229 < 2.2e-16 ***
## layout            1143   1   18.6178 2.560e-05 ***
## desconto          2610   1   42.4968 6.153e-10 ***
## layout:desconto    451   1    7.3418   0.00735 ** 
## Residuals        11729 191                        
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```



Layout: SQ tipo II = 1729,3, tipo III = 1143,3. A interação ($p$ = 0,007) é a mesma nos dois — é o último termo em qualquer ordem. Se a interação for desprezível, Tipo II > Tipo III (Langsrud, 2003) — mais poder, mesma interpretação de efeito principal médio. Se ela importa, nenhum dos dois "efeitos principais" responde à pergunta: vá para os efeitos simples.

## Notação matricial do fatorial A×B {#matriz-axb}

O Capítulo 2 escreveu todo modelo linear como $\mathbf{Y} = \mathbf{X}\boldsymbol{\beta} +
\boldsymbol{\varepsilon}$ e definiu a matriz de projeção $\mathbf{P}_X =
\mathbf{X}(\mathbf{X}'\mathbf{X})^{-1}\mathbf{X}'$ (Seção \@ref(matriz-projecao)). O fatorial A×B
é um caso particular dessa estrutura geral, e vale a pena tornar explícito **como** a matriz
$\mathbf{X}$ se monta a partir dos dois fatores. Usando **codificação de casela de referência**
(`contr.treatment`, o padrão do R: colunas indicadoras de cada fator com um nível omitido, que
passa a ser a referência — não confundir com a **codificação de efeito**, `contr.sum`, o esquema
$\pm1$ soma-zero que corresponde às restrições de identificação da Seção \@ref(modelo-axb)),
sejam $\mathbf{X}_A$ (dimensão $n \times
(a-1)$) e $\mathbf{X}_B$ (dimensão $n \times (b-1)$) as submatrizes que codificam os efeitos
principais de $A$ e $B$. A matriz completa do fatorial A×B é o bloco

$$
\mathbf{X} = \big[\, \mathbf{1} \ \big|\ \mathbf{X}_A \ \big|\ \mathbf{X}_B \ \big|\
\mathbf{X}_A \odot \mathbf{X}_B \,\big],
$$

em que $\mathbf{X}_A \odot \mathbf{X}_B$ denota a matriz cujas colunas são **todos os produtos
elemento a elemento** (produto de Hadamard) entre uma coluna de $\mathbf{X}_A$ e uma coluna de
$\mathbf{X}_B$ — exatamente $(a-1)(b-1)$ colunas, o mesmo número de graus de liberdade da
interação na Seção \@ref(anova-axb). Esta não é uma analogia: é **literalmente** como
`model.matrix()` constrói uma coluna de interação no R.

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — a coluna de interação é o produto das colunas
principais</div>
```


``` r
X <- model.matrix(~ riego * silicio, data = pepino)
colnames(X)
```

```
## [1] "(Intercept)"                          
## [2] "riegoLâmina alta (1,0)"               
## [3] "silicio500 ml"                        
## [4] "silicio1000 ml"                       
## [5] "silicio1500 ml"                       
## [6] "riegoLâmina alta (1,0):silicio500 ml" 
## [7] "riegoLâmina alta (1,0):silicio1000 ml"
## [8] "riegoLâmina alta (1,0):silicio1500 ml"
```

``` r
# A coluna de interação é, por construção, o produto elemento a elemento
# das duas colunas principais correspondentes:
identical(
  X[, "riegoLâmina alta (1,0):silicio500 ml"],
  X[, "riegoLâmina alta (1,0)"] * X[, "silicio500 ml"]
)
```

```
## [1] TRUE
```

Essa forma de bloco tem uma consequência importante para a Seção \@ref(anova-axb): o teste de
interação é, em termos do Capítulo 2 (Seção \@ref(modelo-particionado)), exatamente a comparação
entre o modelo reduzido $\mathbf{X}_1 = [\mathbf{1}\ |\ \mathbf{X}_A\ |\ \mathbf{X}_B]$ (só efeitos
principais) e o modelo completo $\mathbf{X} = [\mathbf{X}_1\ |\ \mathbf{X}_2]$, com
$\mathbf{X}_2 = \mathbf{X}_A \odot \mathbf{X}_B$ — a mesma lógica de $F = \dfrac{(SQE_{reduzido} -
SQE_{completo})/p_2}{QM_{E,\,completo}}$ usada para testar qualquer bloco de colunas em um modelo
linear geral, agora aplicada especificamente ao bloco de colunas de interação.

### A matriz passo a passo: posto, contrastes soma-zero e o teste de interação {#matriz-axb-passos}

#### Notação matricial: $\mathbf{X} = [\mathbf{1}\ |\ \mathbf{X}_A\ |\ \mathbf{X}_B\ |\ \mathbf{X}_A \odot \mathbf{X}_B]$

Do Capítulo 2: $\mathbf{Y}=\mathbf{X}\boldsymbol\beta+\boldsymbol\varepsilon$,
$\mathbf{P}_X = \mathbf{X}(\mathbf{X}'\mathbf{X})^{-1}\mathbf{X}'$, com $\boldsymbol\beta' = (\mu,\ \boldsymbol\alpha',\ \boldsymbol\beta',\ (\boldsymbol{\alpha\beta})')$ particionado como as colunas.

A coluna de interação é o produto de Hadamard ($\odot$, elemento a elemento) de cada coluna de
$\mathbf{X}_A$ com cada coluna de $\mathbf{X}_B$ — exatamente como `model.matrix()` monta um
termo de interação.


``` r
X <- model.matrix(~ riego * silicio, data = pep12)       # casela de referência (padrão do R)
colnames(X)
```

```
## [1] "(Intercept)"                 "riegoLâmina 1,0"            
## [3] "silicio500"                  "silicio1000"                
## [5] "silicio1500"                 "riegoLâmina 1,0:silicio500" 
## [7] "riegoLâmina 1,0:silicio1000" "riegoLâmina 1,0:silicio1500"
```

``` r
identical(X[, "riegoLâmina 1,0:silicio1500"], X[, "riegoLâmina 1,0"] * X[, "silicio1500"])
```

```
## [1] TRUE
```

A coluna de interação **é** o produto das principais correspondentes.

#### Superparametrizado × com restrição: o posto


``` r
X_super <- cbind(1, model.matrix(~ riego - 1, pep12), model.matrix(~ silicio - 1, pep12),
                 model.matrix(~ riego:silicio - 1, pep12))
c(colunas = ncol(X_super), posto = qr(X_super)$rank)       # 15 colunas, posto 8
```

```
## colunas   posto 
##      15       8
```

``` r
X_soma <- model.matrix(~ riego * silicio, pep12,
                       contrasts.arg = list(riego = "contr.sum", silicio = "contr.sum"))
c(colunas = ncol(X_soma), posto = qr(X_soma)$rank)         # 8 colunas, posto completo
```

```
## colunas   posto 
##       8       8
```

A matriz com **todas** as indicadoras tem 15 colunas mas posto 8 = $ab$: sete colunas são combinações lineares das outras (a soma das indicadoras de $A$ é a coluna de uns, etc.). $\mathbf X'\mathbf X$ é **singular** e $\hat{\boldsymbol\beta}$ não é único.

Impor as restrições soma-zero equivale a **reescrever** as colunas como contrastes (`contr.sum`): 8 colunas, posto 8, $\mathbf X'\mathbf X$ inversível — e o mesmo $\mathcal C(\mathbf X)$.

#### A matriz $\mathbf X$ com contrastes soma-zero, linha a linha


``` r
X_soma_df <- as.data.frame(X_soma)
colnames(X_soma_df) <- c("1", "A1", "B1", "B2", "B3", "A1:B1", "A1:B2", "A1:B3")
cbind(pep12[, c("riego", "silicio")], X_soma_df)
```

```
##         riego silicio 1 A1 B1 B2 B3 A1:B1 A1:B2 A1:B3
## 1  Lâmina 0,5       0 1  1  1  0  0     1     0     0
## 2  Lâmina 0,5     500 1  1  0  1  0     0     1     0
## 3  Lâmina 0,5    1000 1  1  0  0  1     0     0     1
## 4  Lâmina 0,5    1500 1  1 -1 -1 -1    -1    -1    -1
## 5  Lâmina 1,0       0 1 -1  1  0  0    -1     0     0
## 6  Lâmina 1,0     500 1 -1  0  1  0     0    -1     0
## 7  Lâmina 1,0    1000 1 -1  0  0  1     0     0    -1
## 8  Lâmina 1,0    1500 1 -1 -1 -1 -1     1     1     1
## 9  Lâmina 0,5       0 1  1  1  0  0     1     0     0
## 10 Lâmina 0,5     500 1  1  0  1  0     0     1     0
## 11 Lâmina 0,5    1000 1  1  0  0  1     0     0     1
## 12 Lâmina 0,5    1500 1  1 -1 -1 -1    -1    -1    -1
## 13 Lâmina 1,0       0 1 -1  1  0  0    -1     0     0
## 14 Lâmina 1,0     500 1 -1  0  1  0     0    -1     0
## 15 Lâmina 1,0    1000 1 -1  0  0  1     0     0    -1
## 16 Lâmina 1,0    1500 1 -1 -1 -1 -1     1     1     1
## 17 Lâmina 0,5       0 1  1  1  0  0     1     0     0
## 18 Lâmina 0,5     500 1  1  0  1  0     0     1     0
## 19 Lâmina 0,5    1000 1  1  0  0  1     0     0     1
## 20 Lâmina 0,5    1500 1  1 -1 -1 -1    -1    -1    -1
## 21 Lâmina 1,0       0 1 -1  1  0  0    -1     0     0
## 22 Lâmina 1,0     500 1 -1  0  1  0     0    -1     0
## 23 Lâmina 1,0    1000 1 -1  0  0  1     0     0    -1
## 24 Lâmina 1,0    1500 1 -1 -1 -1 -1     1     1     1
```

Lâmina 0,5 → $+1$ na coluna `A1`, lâmina 1,0 → $-1$ (a soma dos $\alpha$ é zero, então $\alpha_2 = -\alpha_1$). Dose 1500 → $-1$ nas três colunas de $B$ ($\beta_4 = -\beta_1-\beta_2-\beta_3$). As colunas `A1:Bj` são produtos elemento a elemento. Toda coluna, exceto a de uns, **soma zero**.

#### Os coeficientes `contr.sum` são os efeitos que calculamos à mão


``` r
fit_soma <- lm(altura ~ riego * silicio, data = pep12,
               contrasts = list(riego = "contr.sum", silicio = "contr.sum"))
round(coef(fit_soma), 4)
```

```
##     (Intercept)          riego1        silicio1        silicio2        silicio3 
##          4.7475         -0.1042         -0.3808          0.2658         -0.0092 
## riego1:silicio1 riego1:silicio2 riego1:silicio3 
##         -0.0192          0.1875          0.0025
```



- `(Intercept)` = $\hat\mu$ = 4,7475 = a média geral da tabela de marginais;
- `riego1` = $\hat\alpha_1$ = -0,1042; `silicio1..3` = $\hat\beta_1,\hat\beta_2,\hat\beta_3$;
- `riego1:silicio1..3` = $\widehat{(\alpha\beta)}_{11}, \widehat{(\alpha\beta)}_{12}, \widehat{(\alpha\beta)}_{13}$.

Maior diferença entre estes coeficientes e os desvios calculados à mão nas seções anteriores: 1,2e-15 — zero numérico. Os que faltam ($\hat\alpha_2$, $\hat\beta_4$, ...) saem das restrições.

#### Da matriz ao teste de interação

O teste de $H_0:(\alpha\beta)_{ij}=0\ \forall i,j$ (seção "O modelo linear particionado" do livro) é a
comparação de modelos encaixados entre

$$\mathbf{X}_1 = [\mathbf{1}\ |\ \mathbf{X}_A\ |\ \mathbf{X}_B] \quad \text{vs.} \quad \mathbf{X} = [\mathbf{X}_1\ |\ \mathbf{X}_A \odot \mathbf{X}_B],$$

$$F = \frac{(SQE_{reduzido} - SQE_{completo})/(a-1)(b-1)}{QM_{E,\ completo}} \sim F_{(a-1)(b-1),\ ab(r-1)} \text{ sob } H_0.$$

Pelo teorema de Frisch-Waugh-Lovell (FWL), o numerador é a norma da projeção de $\mathbf Y$ sobre a parte de $\mathbf X_A\odot\mathbf X_B$ **ortogonal** a $\mathbf X_1$: $SQ_{AB} = \|(\mathbf P_X - \mathbf P_{X_1})\mathbf Y\|^2$. No caso balanceado, as colunas de interação **já são** ortogonais a $\mathbf X_1$ (com `contr.sum`), e $SQ_{AB}$ sai sem ajuste nenhum.

Mesma lógica do F-teste geral do Capítulo 2 — só que aplicada ao bloco de colunas de interação.

## Fatoriais A×B×C: interações duplas e tripla {#axbxc}

Com três fatores $A$, $B$, $C$ (níveis $a$, $b$, $c$) e $r$ repetições, o modelo se estende
naturalmente:

$$
y_{ijkl} = \mu + \alpha_i + \beta_j + \gamma_k
+ (\alpha\beta)_{ij} + (\alpha\gamma)_{ik} + (\beta\gamma)_{jk}
+ (\alpha\beta\gamma)_{ijk} + \varepsilon_{ijkl}.
$$

Surge um novo tipo de termo: a **interação tripla** $(\alpha\beta\gamma)_{ijk}$. Sua
interpretação é um nível acima da interação dupla — ela mede se **a interação entre dois fatores
muda conforme o nível do terceiro**. Por exemplo, se a interação viscosidade×salinidade for forte
quando o tempo de exposição é curto, mas quase nula quando o tempo é longo, há interação tripla.
Interações triplas costumam ser mais difíceis de interpretar e, na prática, mais raras de serem
grandes o suficiente para serem detectadas — mas ignorá-las sem testar é um erro de análise.

### O $2^3$ do engenheiro químico: ordem de Yates, contrastes e o cubo {#cubo-quimico}

$$y_{ijkl} = \mu + \alpha_i + \beta_j + \gamma_k + (\alpha\beta)_{ij} + (\alpha\gamma)_{ik} + (\beta\gamma)_{jk} + (\alpha\beta\gamma)_{ijk} + \varepsilon_{ijkl}$$

Em forma matricial: $\mathbf X = [\mathbf 1\,|\,\mathbf X_A\,|\,\mathbf X_B\,|\,\mathbf X_C\,|\,\mathbf X_{AB}\,|\,\mathbf X_{AC}\,|\,\mathbf X_{BC}\,|\,\mathbf X_{ABC}]$, cada bloco de interação feito de produtos de Hadamard; no balanceado, os 8 blocos são mutuamente ortogonais (com `contr.sum`).

| Termo | gl | Termo | gl |
|:--|:-:|:--|:-:|
| $A$, $B$, $C$ | $a-1$, $b-1$, $c-1$ | $AB$, $AC$, $BC$ | $(a-1)(b-1)$, ... |
| $ABC$ | $(a-1)(b-1)(c-1)$ | Erro | $abc(r-1)$ |

**Interação tripla:** mede se a interação $A{\times}B$ **muda** com o nível de $C$. No $2^3$:
$$ABC = \tfrac12\left[\,AB \text{ calculada em } C{+} \;-\; AB \text{ calculada em } C{-}\right].$$
Difícil de interpretar, rara de ser grande — mas nunca deve ser ignorada sem ser testada. **Graficamente:** desenhe o perfil $A\times B$ **em cada nível de $C$**; se os painéis têm o mesmo "padrão de não paralelismo", não há tripla.

#### O $2^3$ e a ordem de Yates

Com três fatores de 2 níveis há $2^3 = 8$ tratamentos. Notação: a letra minúscula do fator aparece quando ele está no nível **alto**; $(1)$ = todos baixos. Exemplo químico: $T$ (temperatura), $C$ (concentração), $K$ (catalisador).

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Tratamento </th>
   <th style="text-align:center;"> T </th>
   <th style="text-align:center;"> C </th>
   <th style="text-align:center;"> K </th>
   <th style="text-align:center;"> TC </th>
   <th style="text-align:center;"> TK </th>
   <th style="text-align:center;"> CK </th>
   <th style="text-align:center;"> TCK </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> (1) </td>
   <td style="text-align:center;font-weight: bold;"> − </td>
   <td style="text-align:center;font-weight: bold;"> − </td>
   <td style="text-align:center;font-weight: bold;"> − </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> + </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> + </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> + </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> − </td>
  </tr>
  <tr>
   <td style="text-align:center;"> t </td>
   <td style="text-align:center;font-weight: bold;"> + </td>
   <td style="text-align:center;font-weight: bold;"> − </td>
   <td style="text-align:center;font-weight: bold;"> − </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> − </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> − </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> + </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> + </td>
  </tr>
  <tr>
   <td style="text-align:center;"> c </td>
   <td style="text-align:center;font-weight: bold;"> − </td>
   <td style="text-align:center;font-weight: bold;"> + </td>
   <td style="text-align:center;font-weight: bold;"> − </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> − </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> + </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> − </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> + </td>
  </tr>
  <tr>
   <td style="text-align:center;"> tc </td>
   <td style="text-align:center;font-weight: bold;"> + </td>
   <td style="text-align:center;font-weight: bold;"> + </td>
   <td style="text-align:center;font-weight: bold;"> − </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> + </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> − </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> − </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> − </td>
  </tr>
  <tr>
   <td style="text-align:center;"> k </td>
   <td style="text-align:center;font-weight: bold;"> − </td>
   <td style="text-align:center;font-weight: bold;"> − </td>
   <td style="text-align:center;font-weight: bold;"> + </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> + </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> − </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> − </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> + </td>
  </tr>
  <tr>
   <td style="text-align:center;"> tk </td>
   <td style="text-align:center;font-weight: bold;"> + </td>
   <td style="text-align:center;font-weight: bold;"> − </td>
   <td style="text-align:center;font-weight: bold;"> + </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> − </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> + </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> − </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> − </td>
  </tr>
  <tr>
   <td style="text-align:center;"> ck </td>
   <td style="text-align:center;font-weight: bold;"> − </td>
   <td style="text-align:center;font-weight: bold;"> + </td>
   <td style="text-align:center;font-weight: bold;"> + </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> − </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> − </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> + </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> − </td>
  </tr>
  <tr>
   <td style="text-align:center;"> tck </td>
   <td style="text-align:center;font-weight: bold;"> + </td>
   <td style="text-align:center;font-weight: bold;"> + </td>
   <td style="text-align:center;font-weight: bold;"> + </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> + </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> + </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> + </td>
   <td style="text-align:center;color: rgba(106, 63, 160, 1) !important;"> + </td>
  </tr>
</tbody>
</table>

**Ordem de Yates:** $T$ alterna a cada linha, $C$ a cada duas, $K$ a cada quatro. Colunas de interação = **produtos** das principais; as 7 colunas são mutuamente ortogonais.

#### Cada efeito é um contraste

Com $N$ corridas, $N/2$ com sinal $+$ e $N/2$ com sinal $-$ em cada coluna, o **efeito** de qualquer coluna é

$$\text{Efeito} = \bar y_{+} - \bar y_{-} = \frac{2}{N}\sum_{u=1}^N s_u\, y_u, \qquad s_u = \pm 1,$$

e, como cada efeito é diferença de duas médias de $N/2$ observações independentes,

$$\text{Var}(\text{Efeito}) = \frac{\sigma^2}{N/2} + \frac{\sigma^2}{N/2} = \frac{4\sigma^2}{N}\quad\text{— a mesma para todos os 7 efeitos.}$$

- **Efeito principal de $T$:** média das 4 células com $T{+}$ menos média das 4 com $T{-}$.
- **Interação $TK$:** média das células em que $T$ e $K$ **concordam** (coluna $TK = +$) menos a média das que **discordam** — é a mesma $\tfrac12$[efeito de $T$ em $K{+}$ − efeito de $T$ em $K{-}$] do 2×2.
- **Relação com a regressão:** com fatores codificados $\pm1$, o coeficiente de `lm()` é **metade** do efeito ($\hat\beta = \text{Efeito}/2$), porque $x$ varia 2 unidades de $-1$ a $+1$.

#### O cubo do 2³ (gire com o mouse na versão HTML)

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-19e1a0ba6a05e56840c2" style="width:80%;height:410px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-19e1a0ba6a05e56840c2">{"x":{"visdat":{"1bd6636ceac3e":["function () ","plotlyVisDat"]},"cur_data":"1bd6636ceac3e","attrs":{"1bd6636ceac3e":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":4},"hoverinfo":"skip","showlegend":false,"inherit":true},"1bd6636ceac3e.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,-1,1,-1,1,-1,1],"y":[-1,-1,1,1,-1,-1,1,1],"z":[-1,-1,-1,-1,1,1,1,1],"type":"scatter3d","mode":"markers+text","text":["(1): 60.0","t: 72.0","c: 54.0","tc: 68.0","k: 52.0","tk: 83.0","ck: 45.0","tck: 80.0"],"textposition":"top center","textfont":{"size":13},"hovertext":["<b>(1)<\/b><br>Temperatura = -1, Concentração = -1, Catalisador = -1<br>média = 60 (n = 2)","<b>t<\/b><br>Temperatura = +1, Concentração = -1, Catalisador = -1<br>média = 72 (n = 2)","<b>c<\/b><br>Temperatura = -1, Concentração = +1, Catalisador = -1<br>média = 54 (n = 2)","<b>tc<\/b><br>Temperatura = +1, Concentração = +1, Catalisador = -1<br>média = 68 (n = 2)","<b>k<\/b><br>Temperatura = -1, Concentração = -1, Catalisador = +1<br>média = 52 (n = 2)","<b>tk<\/b><br>Temperatura = +1, Concentração = -1, Catalisador = +1<br>média = 83 (n = 2)","<b>ck<\/b><br>Temperatura = -1, Concentração = +1, Catalisador = +1<br>média = 45 (n = 2)","<b>tck<\/b><br>Temperatura = +1, Concentração = +1, Catalisador = +1<br>média = 80 (n = 2)"],"hoverinfo":"text","showlegend":false,"marker":{"size":11,"color":[60,72,54,68,52,83,45,80],"colorscale":"Viridis","showscale":true,"colorbar":{"title":"y","len":0.59999999999999998},"line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":410,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"Temperatura","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"Concentração","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"Catalisador","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"hovermode":"closest","showlegend":false},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false},"data":[{"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":4},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[-1,1,-1,1,-1,1,-1,1],"y":[-1,-1,1,1,-1,-1,1,1],"z":[-1,-1,-1,-1,1,1,1,1],"type":"scatter3d","mode":"markers+text","text":["(1): 60.0","t: 72.0","c: 54.0","tc: 68.0","k: 52.0","tk: 83.0","ck: 45.0","tck: 80.0"],"textposition":["top center","top center","top center","top center","top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["<b>(1)<\/b><br>Temperatura = -1, Concentração = -1, Catalisador = -1<br>média = 60 (n = 2)","<b>t<\/b><br>Temperatura = +1, Concentração = -1, Catalisador = -1<br>média = 72 (n = 2)","<b>c<\/b><br>Temperatura = -1, Concentração = +1, Catalisador = -1<br>média = 54 (n = 2)","<b>tc<\/b><br>Temperatura = +1, Concentração = +1, Catalisador = -1<br>média = 68 (n = 2)","<b>k<\/b><br>Temperatura = -1, Concentração = -1, Catalisador = +1<br>média = 52 (n = 2)","<b>tk<\/b><br>Temperatura = +1, Concentração = -1, Catalisador = +1<br>média = 83 (n = 2)","<b>ck<\/b><br>Temperatura = -1, Concentração = +1, Catalisador = +1<br>média = 45 (n = 2)","<b>tck<\/b><br>Temperatura = +1, Concentração = +1, Catalisador = +1<br>média = 80 (n = 2)"],"hoverinfo":["text","text","text","text","text","text","text","text"],"showlegend":false,"marker":{"color":[60,72,54,68,52,83,45,80],"size":11,"colorscale":"Viridis","showscale":true,"colorbar":{"title":"y","len":0.59999999999999998},"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c5-cubo3d-quimico)O fatorial 2³ do engenheiro químico como cubo interativo: cada vértice é uma combinação de temperatura, concentração e catalisador, rotulada na notação de Yates e com a produção média.</p>
</div>

**Arraste** para girar e ponha a face "Temperatura = +1" de frente: os 4 vértices dela (cores claras, 68 a 83) contra os 4 da face oposta (45 a 60). **Passe o mouse** num vértice para ver a média e o $n$.

#### Efeitos principais: faces opostas do cubo



<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/c5-cubo-principais-1.png" alt="Efeitos principais do 2³ do engenheiro químico como faces opostas do cubo: cada efeito é a média da face +1 menos a média da face −1." width="80%" />
<p class="caption">(\#fig:c5-cubo-principais)Efeitos principais do 2³ do engenheiro químico como faces opostas do cubo: cada efeito é a média da face +1 menos a média da face −1.</p>
</div>

Face vermelha (nível alto) menos face azul (nível baixo) — literalmente $\bar y(x_j{=}{+}1) - \bar y(x_j{=}{-}1)$. A temperatura domina (23,0); a concentração **reduz** a produção em 5,0; o catalisador, em média, quase nada (1,5).

#### O efeito de $T$ aresta por aresta



O cubo tem 4 arestas na direção de $T$, uma para cada combinação de $(C, K)$. Em cada uma, o efeito de $T$ **com os outros fatores fixos**:

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Aresta (C, K) </th>
   <th style="text-align:center;"> Efeito de T nessa aresta </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> C−, K− </td>
   <td style="text-align:center;"> 12,0 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> C−, K+ </td>
   <td style="text-align:center;"> 31,0 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> C+, K− </td>
   <td style="text-align:center;"> 14,0 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> C+, K+ </td>
   <td style="text-align:center;"> 35,0 </td>
  </tr>
</tbody>
</table>

- O efeito principal $T$ = 23,0 é a **média** dessas 4 diferenças.
- As arestas com $K{+}$ (31 e 35) são muito maiores que as com $K{-}$ (12 e 14): o efeito de $T$ **depende** de $K$. Já variar $C$ quase não muda o efeito de $T$.
- É a geometria da interação: $TK$ grande, $TC$ pequena. Cada observação entra em **uma** dessas arestas, e todas as 16 corridas informam sobre $T$ — a "réplica escondida" de Fisher.

#### Interações duplas: planos diagonais que se cruzam

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/c5-cubo-duplas-1.png" alt="Interações duplas do 2³ do engenheiro químico como dois planos diagonais do cubo: cada interação é a média de um plano menos a média do outro." width="80%" />
<p class="caption">(\#fig:c5-cubo-duplas)Interações duplas do 2³ do engenheiro químico como dois planos diagonais do cubo: cada interação é a média de um plano menos a média do outro.</p>
</div>

Plano vermelho = vértices onde os dois fatores **concordam** (sinal do produto $+$), azul = onde **discordam**. Quando os dois planos coloridos se cruzam no meio do cubo (em vez de serem faces paralelas), não dá para separar o efeito de um fator sem saber o nível do outro. Aqui só $TK$ = 10,0 é grande.

#### Interação tripla: dois tetraedros entrelaçados

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/c5-cubo-tripla-1.png" alt="A interação tripla TCK do 2³ do engenheiro químico: os oito vértices divididos em dois tetraedros alternados, e o efeito é a diferença entre as médias dos dois." width="80%" />
<p class="caption">(\#fig:c5-cubo-tripla)A interação tripla TCK do 2³ do engenheiro químico: os oito vértices divididos em dois tetraedros alternados, e o efeito é a diferença entre as médias dos dois.</p>
</div>

Sem um plano único para representar a tripla: os 8 vértices se dividem em dois **tetraedros** alternados (vizinhos sempre em tetraedros diferentes). Aqui ela é pequena (0,5): a interação $TK$ é a mesma nas duas concentrações. No biodiesel (Seção \@ref(fatorial-biodiesel)) veremos uma tripla **grande**.


A seguir, a mesma geometria com outro conjunto de dados: o biodiesel, em que a interação tripla é grande.

### O cubo do $2^3$: visualizando efeitos principais, duplos e triplo {#cubo-2x2x2}

Antes de tratar o fatorial $3\times3\times3$ completo da próxima aplicação, vale construir
intuição geométrica com o caso mais simples possível de três fatores cruzados: um $2\times2\times2$
($2^3$), em que cada fator tem só dois níveis. Cada um dos $2^3=8$ tratamentos corresponde a um
**vértice de um cubo** — os três eixos do cubo são os três fatores, e cada aresta liga dois
tratamentos que diferem em exatamente um fator. O Capítulo 6 (Seção \@ref(fatoriais-2k)) trata
fatoriais $2^k$ em profundidade; aqui adiantamos só a leitura geométrica, com dados reais. A
representação do $2^k$ como um cubo (ou hipercubo, para $k>3$) cujos vértices são os tratamentos é
o dispositivo visual clássico da literatura de fatoriais [@boxhunterhunter2005; @yates1937design],
e a notação de cada vértice — $(1)$ para a combinação de níveis baixos, letras minúsculas para
indicar quais fatores estão no nível alto — é exatamente a notação de sinais introduzida por Yates.

Em vez de simular dados fictícios, recortamos um sub-desenho real de dentro do fatorial $2^4$ de
biodiesel que será analisado por completo no Capítulo 6: fixamos o agente de purificação
(`Agente`) no nível baixo e mantemos os outros três fatores — razão molar ($A$ = `Relacion`),
catalisador ($B$ = `Catalizador`) e temperatura ($C$ = `Temperatura`) — com suas duas repetições
cada, totalizando 16 corridas.



<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/cubo-base-1.png" alt="O fatorial 2³ desenhado como um cubo: cada vértice é uma combinação de níveis (notação de Yates) com o rendimento médio das duas repetições. Os vértices não seguem um padrão aditivo simples; por exemplo, b é bem mais alto que seus vizinhos (1) e ab." width="80%" />
<p class="caption">(\#fig:cubo-base)O fatorial 2³ desenhado como um cubo: cada vértice é uma combinação de níveis (notação de Yates) com o rendimento médio das duas repetições. Os vértices não seguem um padrão aditivo simples; por exemplo, b é bem mais alto que seus vizinhos (1) e ab.</p>
</div>

Cada vértice mostra o tratamento (notação de Yates [@yates1937design]) e o rendimento médio
observado nas duas repetições. Já dá para notar, a olho, que os vértices não seguem um padrão simples: o vértice `b`
(91,7) é bem mais alto que seus vizinhos `(1)` (73,5) e `ab` (66,7) — um primeiro sinal visual de
que a superfície de resposta sobre o cubo não é "plana" (efeitos puramente aditivos).

**Efeitos principais como faces do cubo.** O efeito principal de um fator é a diferença entre a
média da face "alta" e da face "baixa" desse fator — geometricamente, as duas faces retangulares
opostas do cubo:

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/cubo-principais-1.png" alt="Efeitos principais do 2³ como faces opostas do cubo: em cada painel, a face do nível alto do fator e a do nível baixo, com o efeito estimado (diferença entre as médias das duas faces) no título." width="80%" />
<p class="caption">(\#fig:cubo-principais)Efeitos principais do 2³ como faces opostas do cubo: em cada painel, a face do nível alto do fator e a do nível baixo, com o efeito estimado (diferença entre as médias das duas faces) no título.</p>
</div>

**Interações duplas como planos diagonais.** A interação $AB$ compara a diferença $B_+-B_-$
calculada dentro de $A_+$ com a mesma diferença dentro de $A_-$ — geometricamente, dois planos
diagonais que cruzam o cubo (cada um ligando quatro vértices alternados):

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/cubo-duplas-1.png" alt="Interações duplas do 2³ como dois planos diagonais que cruzam o cubo, cada um ligando quatro vértices alternados; o efeito de interação estimado (diferença entre as médias dos dois planos) está no título de cada painel." width="80%" />
<p class="caption">(\#fig:cubo-duplas)Interações duplas do 2³ como dois planos diagonais que cruzam o cubo, cada um ligando quatro vértices alternados; o efeito de interação estimado (diferença entre as médias dos dois planos) está no título de cada painel.</p>
</div>

Os dois planos de cada painel se cruzam no centro do cubo — visualmente, é exatamente essa
sobreposição que corresponde a um efeito de interação não nulo: se as duas faixas coloridas
fossem, em vez disso, faces opostas e paralelas (como nos efeitos principais acima), a interação
seria zero por construção.

**A interação tripla.** Não existe mais um "plano" simples de duas cores para representar $ABC$
— em vez disso, os oito vértices se dividem em dois grupos de quatro, alternados, que formam dois
tetraedros entrelaçados dentro do cubo:

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/cubo-tripla-1.png" alt="A interação tripla ABC: os oito vértices se dividem em dois tetraedros entrelaçados, de quatro vértices cada, e o efeito é a diferença entre as médias dos dois grupos." width="80%" />
<p class="caption">(\#fig:cubo-tripla)A interação tripla ABC: os oito vértices se dividem em dois tetraedros entrelaçados, de quatro vértices cada, e o efeito é a diferença entre as médias dos dois grupos.</p>
</div>

Neste sub-desenho real, a interação tripla ($8.91$) já é **maior em
magnitude** do que qualquer um dos seis efeitos principais e duplos — um preview exato do que a
ANOVA completa do fatorial $2^4$ vai confirmar formalmente no Capítulo 6 (Seção
\@ref(fatoriais-2k)), com os quatro fatores e teste de significância. A leitura geométrica não
substitui o teste formal, mas explica *por que* uma interação tripla grande é, à primeira vista,
contraintuitiva: não há uma única "direção" no cubo — como uma face ou um plano diagonal — que a
represente sozinha, só a alternância entre os dois tetraedros.

```{=html}
<div class="caixa-aplicacao">
<strong>Aplicação — Ciência de dados/Engenharia: otimizando um processo de extração como um
teste A/B/n de três fatores</strong><br>
Uma equipe de laboratório trata a otimização de um processo de recuperação de um composto
volátil exatamente como uma equipe de produto trataria um teste A/B/n multivariado (também
chamado teste fatorial online; Kohavi, Tang &amp; Xu, 2020): em vez de dois braços
(A vs. B), há <strong>três fatores de configuração</strong> cruzados, cada um com três níveis —
viscosidade do solvente (<code>baixa</code>/<code>média</code>/<code>alta</code>), salinidade da
solução (<code>baixa</code>/<code>média</code>/<code>alta</code>) e tempo de exposição
(<code>curto</code>/<code>médio</code>/<code>longo</code>) — totalizando
$3\times3\times3=27$ combinações, cada uma executada em duas injeções independentes
(repetições), 54 corridas ao todo. A resposta é a proporção do composto recuperado.
</div>
```

As 27 combinações de viscosidade, salinidade e tempo foram todas rodadas, duas vezes cada. Num
histórico de produção, os operadores ajustam o tempo conforme a viscosidade da carga, e as três
variáveis viriam correlacionadas; as conclusões sobre aditividade (nenhuma interação
significativa) só são possíveis porque o desenho cruzou os fatores.

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — ANOVA do fatorial 3×3×3 com repetição</div>
```


``` r
acuosas <- read_csv("data/acuosas.csv", show_col_types = FALSE) %>%
  transmute(
    viscosidade = factor(Viscosidad, labels = c("baixa", "média", "alta")),
    salinidade  = factor(Salinidad,  labels = c("baixa", "média", "alta")),
    tempo       = factor(Tiempo,     labels = c("curto", "médio", "longo")),
    injecao     = factor(inyeccion),
    recuperacao = recupera
  )

modelo_axbxc <- aov(recuperacao ~ viscosidade * salinidade * tempo, data = acuosas)
summary(modelo_axbxc)
```

```
##                              Df Sum Sq Mean Sq F value   Pr(>F)    
## viscosidade                   2 0.4981 0.24906  34.680 3.47e-08 ***
## salinidade                    2 0.0986 0.04930   6.865  0.00389 ** 
## tempo                         2 0.0751 0.03757   5.231  0.01202 *  
## viscosidade:salinidade        4 0.0388 0.00969   1.350  0.27736    
## viscosidade:tempo             4 0.0048 0.00119   0.166  0.95404    
## salinidade:tempo              4 0.0501 0.01252   1.743  0.16974    
## viscosidade:salinidade:tempo  8 0.0753 0.00941   1.311  0.28001    
## Residuals                    27 0.1939 0.00718                     
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

Os três efeitos principais são estatisticamente significativos ($p < 0{,}05$ para os três), mas
**nenhuma das interações — duplas ou tripla — é significativa** neste conjunto de dados. Isso é
uma conclusão substantiva importante, não um resultado "nulo" sem interesse: significa que os
três fatores atuam de forma aproximadamente **aditiva** sobre a recuperação, e que otimizar cada
um isoladamente (ao contrário do que a Seção \@ref(por-que-fatorial) alertou em geral) levaria,
neste caso específico, a uma conclusão muito parecida com a do fatorial completo — algo que só
podemos afirmar com confiança *depois* de testar a interação, nunca antes.

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:acuosas-medias)Médias marginais por fator (fatorial 3×3×3 do processo de extração)</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> fator </th>
   <th style="text-align:left;"> nível </th>
   <th style="text-align:right;"> recuperação_média </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;vertical-align: top !important;" rowspan="3"> Viscosidade </td>
   <td style="text-align:left;"> baixa </td>
   <td style="text-align:right;"> 0.712 </td>
  </tr>
  <tr>
   
   <td style="text-align:left;"> média </td>
   <td style="text-align:right;"> 0.583 </td>
  </tr>
  <tr>
   
   <td style="text-align:left;"> alta </td>
   <td style="text-align:right;"> 0.477 </td>
  </tr>
  <tr>
   <td style="text-align:left;vertical-align: top !important;" rowspan="3"> Salinidade </td>
   <td style="text-align:left;"> baixa </td>
   <td style="text-align:right;"> 0.550 </td>
  </tr>
  <tr>
   
   <td style="text-align:left;"> média </td>
   <td style="text-align:right;"> 0.572 </td>
  </tr>
  <tr>
   
   <td style="text-align:left;"> alta </td>
   <td style="text-align:right;"> 0.650 </td>
  </tr>
  <tr>
   <td style="text-align:left;vertical-align: top !important;" rowspan="3"> Tempo </td>
   <td style="text-align:left;"> curto </td>
   <td style="text-align:right;"> 0.543 </td>
  </tr>
  <tr>
   
   <td style="text-align:left;"> médio </td>
   <td style="text-align:right;"> 0.595 </td>
  </tr>
  <tr>
   
   <td style="text-align:left;"> longo </td>
   <td style="text-align:right;"> 0.634 </td>
  </tr>
</tbody>
</table>

A recuperação **diminui** com o aumento da viscosidade (0,712 → 0,477) — solventes mais viscosos
dificultam a transferência de massa — e **aumenta** discretamente com salinidade e tempo de
exposição. Como as interações não são relevantes, essas três tendências marginais já resumem bem
o comportamento do processo.

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/plot-acuosas-marginais-1.png" alt="Recuperação média marginal de cada fator do fatorial 3x3x3, com barra de erro-padrão. Como nenhuma interação é significativa, estas três tendências isoladas já descrevem quase todo o comportamento do processo." width="80%" />
<p class="caption">(\#fig:plot-acuosas-marginais)Recuperação média marginal de cada fator do fatorial 3x3x3, com barra de erro-padrão. Como nenhuma interação é significativa, estas três tendências isoladas já descrevem quase todo o comportamento do processo.</p>
</div>

O painel deixa visível, lado a lado, o que a tabela de médias descreveu em prosa: a reta de
viscosidade cai monotonicamente, enquanto salinidade e tempo sobem de forma mais discreta e quase
linear. As barras de erro-padrão são pequenas em relação às diferenças entre níveis — consistente
com os três efeitos principais significativos da ANOVA — e a ausência de qualquer "dobra" abrupta
dentro de cada painel é o retrato visual da aditividade: cada fator parece empurrar a recuperação
na mesma direção, ao longo de toda a faixa observada, independentemente do nível dos outros dois.

### O diagrama de Hasse do fatorial 3×3×3 {#hasse-axbxc}

A Seção \@ref(hasse) (Capítulo 2) introduziu o diagrama de Hasse para um DCA de um fator e para um
fatorial $A{\times}B$ de dois fatores; o desenho de extração acima — três fatores cruzados, cada um
com $3$ níveis, $r=2$ injeções por combinação, $N = 3\times3\times3\times2 = 54$ — é o primeiro
exemplo deste livro com **três** fatores cruzados, e vale formalizar sua estrutura antes de seguir
para os fatoriais $2^k$ do Capítulo 6, em que diagramas com quatro e mais fatores serão a norma.

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — diagrama de Hasse do fatorial 3×3×3 de extração</div>
```


``` r
nos_axbxc <- tibble(
  termo   = c("Média", "Viscosidade", "Salinidade", "Tempo",
              "Visc.×Sal.", "Visc.×Tempo", "Sal.×Tempo",
              "Visc.×Sal.×Tempo", "Erro"),
  # classes = numero de combinacoes distintas que o termo distingue
  classes = c(1, 3, 3, 3,
              3 * 3, 3 * 3, 3 * 3,
              3 * 3 * 3, 54)
)

arestas_axbxc <- tibble(
  de   = c("Média", "Média", "Média",
           "Viscosidade", "Salinidade",
           "Viscosidade", "Tempo",
           "Salinidade", "Tempo",
           "Visc.×Sal.", "Visc.×Tempo", "Sal.×Tempo",
           "Visc.×Sal.×Tempo"),
  para = c("Viscosidade", "Salinidade", "Tempo",
           "Visc.×Sal.", "Visc.×Sal.",
           "Visc.×Tempo", "Visc.×Tempo",
           "Sal.×Tempo", "Sal.×Tempo",
           "Visc.×Sal.×Tempo", "Visc.×Sal.×Tempo", "Visc.×Sal.×Tempo",
           "Erro")
)

knitr::include_graphics(
  hasse_svg(nos_axbxc, arestas_axbxc,
            arquivo = "figuras/hasse/axbxc.svg",
            titulo  = "Fatorial 3&#215;3&#215;3: viscosidade, salinidade, tempo, r=2 (N=54)")
)
```

<div class="figure" style="text-align: center">
<img src="figuras/hasse/axbxc.svg" alt="Diagrama de Hasse do fatorial 3x3x3 de extração (viscosidade, salinidade, tempo, r=2 injeções, N=54). Os três fatores ocupam o mesmo nível (cruzados entre si); as três interações duplas refinam exatamente o par de fatores que as compõe; a interação tripla refina as três duplas simultaneamente; o Erro, na base, recebe o que sobra depois de toda a estrutura de tratamento." width="92%" />
<p class="caption">(\#fig:hasse-axbxc)Diagrama de Hasse do fatorial 3x3x3 de extração (viscosidade, salinidade, tempo, r=2 injeções, N=54). Os três fatores ocupam o mesmo nível (cruzados entre si); as três interações duplas refinam exatamente o par de fatores que as compõe; a interação tripla refina as três duplas simultaneamente; o Erro, na base, recebe o que sobra depois de toda a estrutura de tratamento.</p>
</div>

Os três fatores (Viscosidade, Salinidade, Tempo) aparecem lado a lado no mesmo nível do diagrama,
sem aresta entre nenhum par deles — a assinatura de fatores **cruzados**, já vista no Capítulo 2
para dois fatores e agora estendida a três. Cada interação dupla refina exatamente os dois fatores
que a compõem (Visc.×Sal. desce de Viscosidade *e* de Salinidade, nunca de Tempo), e a interação
tripla é o único nó que desce simultaneamente das três duplas — geometricamente, o único ponto do
diagrama "abaixo" de toda a estrutura de tratamento, exatamente como o cubo do $2^3$
(Seção \@ref(cubo-2x2x2)) tampouco tem uma única face ou plano que represente $ABC$ sozinho.
Aplicando a regra de subtração da Seção \@ref(hasse) ao nó da tripla: ela distingue $3\times3\times3=27$
caselas, das quais $1+2+2+2+4+4+4=19$ graus de liberdade já foram "gastos" pelos termos acima dela
no diagrama, sobrando $27-19=8=(3-1)^3$ — a mesma fórmula da interação tripla escrita algebricamente
na Seção \@ref(axbxc). Somando todos os nós, $1+2+2+2+4+4+4+8+27=54=N$: os graus de liberdade do
diagrama esgotam exatamente as $54$ observações, sem sobra e sem falta — a mesma verificação de
contabilidade que a Seção \@ref(hasse) fez para o DCA e o fatorial $A{\times}B$, agora com uma
estrutura de árvore em vez de uma cadeia ou um losango simples.

```{=html}
<div class="caixa-discussao">
<strong>Para discutir</strong>
<ol>
<li>Se a interação viscosidade×salinidade tivesse sido significativa, por que reportar apenas as
médias marginais da Tabela acima seria enganoso? O que deveria ser reportado no lugar?</li>
<li>O desenho usa duas injeções por combinação de níveis (repetição verdadeira, não subamostragem —
ver a seção sobre unidades experimentais e amostrais do Capítulo 1). O que mudaria na análise, e por que ela deixaria de ser válida, se
houvesse apenas uma corrida por combinação?</li>
<li>Uma equipe de produto testando cor do botão × layout × texto do CTA (<em>call to action</em>, o botão que convida à ação) sobre a taxa de conversão
está, estruturalmente, no mesmo desenho A×B×C. Que cuidado adicional um teste A/B/n online exige
que um experimento de bancada, como este, controla mais facilmente (aleatorização, ausência de
interferência entre unidades)?</li>
</ol>
</div>
```

## Fatoriais de dois fatores em blocos completos {#fatoriais-blocos}

A Seção \@ref(modelo-axb) analisou o experimento do pepino **como se** as 24 parcelas fossem
completamente intercambiáveis — mas a variável `bloque` (três blocos de terreno) foi ignorada de
propósito, para isolar o modelo A×B primeiro. Se os blocos capturam uma fonte real e conhecida de
variação (fertilidade do solo, posição no terreno), ignorá-los desperdiça informação: a variação
entre blocos permanece dentro do erro experimental, inflando $QM_E$ e reduzindo o poder dos testes
de $A$, $B$ e $A{\times}B$ — exatamente o problema que a blocagem foi criada para resolver
(Capítulo 4).

O modelo correto para um fatorial de dois fatores em **blocos completos** (cada bloco contém
todas as $ab$ combinações de tratamento, uma vez) acrescenta um termo aditivo de bloco:

$$
y_{ijk} = \mu + \alpha_i + \beta_j + (\alpha\beta)_{ij} + \rho_k + \varepsilon_{ijk}, \qquad
k = 1, \dots, r,
$$

com $\rho_k$ o efeito fixo do $k$-ésimo bloco ($\sum_k \rho_k = 0$) e a suposição usual de que o
bloco **não interage** com os fatores de tratamento (a mesma suposição de aditividade do
delineamento em blocos completos aleatorizados do Capítulo 4). Tratar cada combinação de
tratamento do fatorial como uma "unidade de tratamento" única e blocá-la exatamente como no
Capítulo 4 é a extensão natural do delineamento em blocos completos aleatorizados (DBCA) a mais de um fator [@oehlert2010first]. A soma de quadrados
do erro perde $r-1$ graus de liberdade, que passam a ser explicados pelo termo de bloco:

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — o mesmo fatorial, agora com o bloco</div>
```


``` r
modelo_blocos <- aov(altura ~ bloque + riego * silicio, data = pepino)
summary(modelo_blocos)
```

```
##               Df Sum Sq Mean Sq F value  Pr(>F)   
## bloque         2 0.0128  0.0064   0.116 0.89158   
## riego          1 0.2604  0.2604   4.699 0.04791 * 
## silicio        3 1.3872  0.4624   8.343 0.00199 **
## riego:silicio  3 0.3883  0.1294   2.335 0.11807   
## Residuals     14 0.7759  0.0554                   
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:comparacao-qme)Efeito de incluir o bloco sobre o quadrado médio do erro</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> Modelo </th>
   <th style="text-align:right;"> QM do erro </th>
   <th style="text-align:right;"> gl do erro </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> Sem bloco (Seção 5.2) </td>
   <td style="text-align:right;"> 0.0493 </td>
   <td style="text-align:right;"> 16 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Com bloco (Seção 5.5) </td>
   <td style="text-align:right;"> 0.0554 </td>
   <td style="text-align:right;"> 14 </td>
  </tr>
</tbody>
</table>

Neste conjunto de dados específico, o bloco explica muito pouco ($SQ_{bloco} \approx 0{,}013$,
$p \approx 0{,}89$): os três blocos de terreno acabaram sendo bastante homogêneos entre si, então
"gastar" 2 graus de liberdade com eles não trouxe ganho de precisão — o $QM_E$ com bloco é, na
verdade, ligeiramente **maior** do que sem ele. Isso ilustra um ponto importante que vale a pena
enfatizar: **blocar é uma decisão que deve ser tomada a partir do conhecimento do delineamento,
antes de ver os dados**, e não uma garantia automática de ganho de precisão. Quando os blocos
correspondem a uma fonte real de heterogeneidade, o ganho costuma ser substancial (como visto no
Capítulo 4); quando não, o custo em graus de liberdade é pequeno, mas não nulo.

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/plot-qme-bloco-axb-1.png" alt="Quadrado médio do erro do fatorial pepino, com e sem o termo de bloco. A diferença mínima entre as duas barras é o retrato visual de um bloco que captura pouca heterogeneidade real." width="80%" />
<p class="caption">(\#fig:plot-qme-bloco-axb)Quadrado médio do erro do fatorial pepino, com e sem o termo de bloco. A diferença mínima entre as duas barras é o retrato visual de um bloco que captura pouca heterogeneidade real.</p>
</div>

As duas barras são quase idênticas — ao contrário do ganho de eficiência claro que a blocagem
trouxe em outros exemplos do Capítulo 4, aqui incluir o bloco não reduziu (e, por este critério
ingênuo, até aumentou ligeiramente) o quadrado médio do erro, confirmando numericamente, e agora
visualmente, que os três blocos de terreno deste experimento específico não carregavam heterogeneidade
suficiente para compensar os graus de liberdade gastos com eles.

## Exemplos completos {#fatoriais-exemplos}

Os quatro exemplos a seguir percorrem o fatorial do começo ao fim: dados, modelo, Hasse, ANOVA, comparações, diagnóstico e o que a conclusão permite afirmar.

### Irrigação × silício no pepino: fatorial 2×4 em blocos {#fatorial-pepino}

#### Irrigação × silício na altura do pepino: contexto

**Pergunta causal:** a altura de plantas de pepino (*Cucumis sativus*) muda com a **lâmina de irrigação** (0,5 ou 1,0 da lâmina de referência) e com a **dose de silício** no solo (0, 500, 1000, 1500 mL de solução)? O efeito do silício é o mesmo nas duas lâminas?

- **Fatores:** `riego` ($A$, $a=2$) × `silicio` ($B$, $b=4$) → 8 tratamentos;
- **Delineamento:** 3 blocos no campo, cada um com as 8 combinações sorteadas às suas 8 parcelas → fatorial em DBCA (delineamento em blocos completos casualizados), $N = 24$;
- **Resposta:** altura da planta (cm).

O fatorial responde **três** perguntas com as mesmas 24 parcelas: a irrigação importa? o silício importa? o efeito de um depende do outro? Um experimento só de irrigação e outro só de silício precisariam do dobro de parcelas e não responderiam à terceira.

#### Os dados, no formato do experimento

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Irrigação </th>
   <th style="text-align:left;"> Silício (mL) </th>
   <th style="text-align:center;"> Bloco 1 </th>
   <th style="text-align:center;"> Bloco 2 </th>
   <th style="text-align:center;"> Bloco 3 </th>
   <th style="text-align:center;"> Média </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> Lâmina 0,5 </td>
   <td style="text-align:left;"> 0 </td>
   <td style="text-align:center;"> 4,26 </td>
   <td style="text-align:center;"> 4,07 </td>
   <td style="text-align:center;"> 4,40 </td>
   <td style="text-align:center;font-weight: bold;"> 4,243 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Lâmina 0,5 </td>
   <td style="text-align:left;"> 500 </td>
   <td style="text-align:center;"> 4,91 </td>
   <td style="text-align:center;"> 5,21 </td>
   <td style="text-align:center;"> 5,17 </td>
   <td style="text-align:center;font-weight: bold;"> 5,097 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Lâmina 0,5 </td>
   <td style="text-align:left;"> 1000 </td>
   <td style="text-align:center;"> 4,35 </td>
   <td style="text-align:center;"> 4,95 </td>
   <td style="text-align:center;"> 4,61 </td>
   <td style="text-align:center;font-weight: bold;"> 4,637 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Lâmina 0,5 </td>
   <td style="text-align:left;"> 1500 </td>
   <td style="text-align:center;"> 4,44 </td>
   <td style="text-align:center;"> 4,55 </td>
   <td style="text-align:center;"> 4,80 </td>
   <td style="text-align:center;font-weight: bold;"> 4,597 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Lâmina 1,0 </td>
   <td style="text-align:left;"> 0 </td>
   <td style="text-align:center;"> 4,72 </td>
   <td style="text-align:center;"> 4,55 </td>
   <td style="text-align:center;"> 4,20 </td>
   <td style="text-align:center;font-weight: bold;"> 4,490 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Lâmina 1,0 </td>
   <td style="text-align:left;"> 500 </td>
   <td style="text-align:center;"> 5,22 </td>
   <td style="text-align:center;"> 4,69 </td>
   <td style="text-align:center;"> 4,88 </td>
   <td style="text-align:center;font-weight: bold;"> 4,930 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Lâmina 1,0 </td>
   <td style="text-align:left;"> 1000 </td>
   <td style="text-align:center;"> 4,62 </td>
   <td style="text-align:center;"> 5,12 </td>
   <td style="text-align:center;"> 4,78 </td>
   <td style="text-align:center;font-weight: bold;"> 4,840 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Lâmina 1,0 </td>
   <td style="text-align:left;"> 1500 </td>
   <td style="text-align:center;"> 5,25 </td>
   <td style="text-align:center;"> 5,08 </td>
   <td style="text-align:center;"> 5,11 </td>
   <td style="text-align:center;font-weight: bold;"> 5,147 </td>
  </tr>
</tbody>
</table>

Cada linha é um tratamento; cada coluna, um bloco. Cada bloco contém **todas** as 8 combinações (bloco completo). É desta tabela que saem as médias do gráfico de perfil e todas as somas de quadrados.

#### O que o desenho fatorial garantiu aqui

As 8 combinações irrigação × silício têm **3 parcelas cada** (uma em cada bloco do campo), com o tratamento de cada parcela sorteado. Por isso:

- a interação `riego:silicio` é estimável, porque nenhuma combinação ficou vazia;
- as SQ (somas de quadrados) de irrigação e de silício não dependem da ordem em que entram no modelo;
- e as diferenças entre células têm leitura **causal**: o sorteio equilibrou, em média, tudo o que não foi controlado (solo, sombra, vizinhança).

**A versão não controlada:** registros de produtores. Quem irriga mais tende a usar mais insumos, inclusive silício. Haveria muitas parcelas "irrigação alta + silício alto", poucas ou nenhuma "irrigação baixa + silício alto", e a interação ficaria mal estimada ou não estimável.

#### Exploração: cada parcela e cada média

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/c5-pepino-explor-1.png" alt="Altura de cada uma das 24 plantas de pepino por dose de silício e lâmina de irrigação (forma = bloco), com as médias de célula ± 1 erro-padrão ligadas por lâmina." width="100%" />
<p class="caption">(\#fig:c5-pepino-explor)Altura de cada uma das 24 plantas de pepino por dose de silício e lâmina de irrigação (forma = bloco), com as médias de célula ± 1 erro-padrão ligadas por lâmina.</p>
</div>

Pontos pequenos: as 24 parcelas (forma = bloco). Losangos e linhas: média de célula ± 1 erro-padrão (EP). A dose 0 é a mais baixa nas duas lâminas; a lâmina 1,0 fica acima **exceto** em 500 mL, onde as linhas se cruzam. A dispersão dentro de cada célula (≈ 0,2 cm) é comparável às diferenças entre lâminas: a interação, se existir, será modesta.

#### O modelo do pepino: escalar e matricial

O delineamento tem blocos, então o modelo que **segue o sorteio** é

$$y_{ijk} = \mu + \rho_k + \alpha_i + \beta_j + (\alpha\beta)_{ij} + \varepsilon_{ijk},\qquad k = 1,2,3 \text{ (bloco)},$$

com $\sum_k\rho_k = 0$ e as restrições de sempre. O bloco entra **aditivo**: supõe-se que ele desloca as 8 parcelas por igual (sem interação bloco × tratamento — ela é o próprio erro).

$$\mathbf Y = [\mathbf 1\,|\,\mathbf X_\rho\,|\,\mathbf X_A\,|\,\mathbf X_B\,|\,\mathbf X_A\odot\mathbf X_B]\,\boldsymbol\beta + \boldsymbol\varepsilon, \qquad \mathbf X:\ 24\times(1+2+1+3+3) = 24\times 10.$$


``` r
X_bl <- model.matrix(~ bloque + riego * silicio, data = pep12)
c(linhas = nrow(X_bl), colunas = ncol(X_bl), posto = qr(X_bl)$rank)
```

```
##  linhas colunas   posto 
##      24      10      10
```

``` r
round(crossprod(scale(X_bl[, -1], scale = FALSE))[1:2, 3:4], 10)   # blocos ⟂ tratamentos
```

```
##         riegoLâmina 1,0 silicio500
## bloque2               0          0
## bloque3               0          0
```

Blocos completos ⇒ colunas de bloco (centradas) **ortogonais** às de tratamento: incluir o bloco não altera as SQ de $A$, $B$, $AB$ — só retira variação do erro.

#### O diagrama de Hasse do fatorial em blocos

<div class="figure" style="text-align: center">
<img src="figuras/hasse/c5-12-pep12-blocos.svg" alt="Diagrama de Hasse do fatorial 2 × 4 do pepino em 3 blocos (N = 24): o bloco entra cruzado com a estrutura de tratamentos, e seus 2 graus de liberdade saem do erro." width="62%" />
<p class="caption">(\#fig:c5-hasse-blocos)Diagrama de Hasse do fatorial 2 × 4 do pepino em 3 blocos (N = 24): o bloco entra cruzado com a estrutura de tratamentos, e seus 2 graus de liberdade saem do erro.</p>
</div>

`Bloco` (laranja) está cruzado com toda a estrutura de tratamento e desce direto ao `Erro`. Classes → gl: Bloco $3-1=2$; Erro $24 - 1 - 2 - 1 - 3 - 3 = 14$. Comparado ao fatorial sem bloco, o erro **perde 2 gl** — o preço de blocar.

#### A ANOVA sem bloco (o fatorial puro)


``` r
modelo_axb <- aov(altura ~ riego * silicio, data = pep12)
summary(modelo_axb)
```

```
##               Df Sum Sq Mean Sq F value   Pr(>F)    
## riego          1 0.2604  0.2604   5.283 0.035355 *  
## silicio        3 1.3872  0.4624   9.380 0.000819 ***
## riego:silicio  3 0.3883  0.1294   2.626 0.086050 .  
## Residuals     16 0.7887  0.0493                     
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```



Leia de baixo para cima: primeiro a **interação** (`riego:silicio`, $F$ = 2,63, $p$ = 0,086). Só depois dela os efeitos principais têm leitura simples: irrigação $p$ = 0,035, silício $p$ < 0,001. Erro com $ab(r-1)=16$ graus de liberdade (gl) e $QM_E$ = 0,0493, isto é, $\hat\sigma$ = 0,222 cm.

Confira: as SQ são exatamente as de `colSums(comp^2)` calculadas à mão na Seção \@ref(efeitos-desvios).

#### A ANOVA com bloco (o modelo do delineamento)


``` r
modelo_blocos <- aov(altura ~ bloque + riego * silicio, data = pep12)
summary(modelo_blocos)
```

```
##               Df Sum Sq Mean Sq F value  Pr(>F)   
## bloque         2 0.0128  0.0064   0.116 0.89158   
## riego          1 0.2604  0.2604   4.699 0.04791 * 
## silicio        3 1.3872  0.4624   8.343 0.00199 **
## riego:silicio  3 0.3883  0.1294   2.335 0.11807   
## Residuals     14 0.7759  0.0554                   
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```



As SQ de `riego`, `silicio` e `riego:silicio` são **idênticas** às da ANOVA sem bloco (ortogonalidade). O bloco explica pouco (SQ = 0,0128, $p$ = 0,892), e o erro perde 2 gl: $QM_E$ passa de 0,0493 para 0,0554, ligeiramente **maior**. A interação vai a $p$ = 0,118; irrigação $p$ = 0,048; silício $p$ = 0,002.

#### Blocar valeu a pena?

A eficiência relativa do DBCA em relação a um DCA hipotético estima quanto de $\sigma^2$ um DCA teria tido:

$$\widehat{\text{ER}} = \frac{\widehat{QM}_{E,\text{DCA}}}{QM_{E,\text{DBCA}}}, \qquad \widehat{QM}_{E,\text{DCA}} = \frac{gl_{bl}\,QM_{bl} + (gl_{trat}+gl_{E})\,QM_{E}}{gl_{bl}+gl_{trat}+gl_{E}}$$

Aqui $\widehat{\text{ER}}$ = 0,92: um DCA teria tido **praticamente o mesmo** erro. O campo era homogêneo na direção em que os blocos foram traçados.

**Qual análise reportar?** A que **segue o sorteio**: o sorteio foi feito dentro de blocos, então o modelo com bloco é o correto — mesmo que o bloco "não tenha dado nada". Retirá-lo depois de ver o $p$ é escolher a análise pelo resultado. Blocar é decisão de desenho, não garantia automática de ganho; o custo aqui foram 2 gl, pequeno.

Daqui em diante, usamos `modelo_blocos`.

#### O gráfico de perfil, discutido

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/c5-pepino-plot-1.png" alt="Gráfico de perfil do pepino: altura média (± 1 erro-padrão) por dose de silício, com uma linha por lâmina de irrigação. As linhas se cruzam entre as doses." width="90%" />
<p class="caption">(\#fig:c5-pepino-plot)Gráfico de perfil do pepino: altura média (± 1 erro-padrão) por dose de silício, com uma linha por lâmina de irrigação. As linhas se cruzam entre as doses.</p>
</div>



Diferença (lâmina 1,0 − 0,5) em cada dose: 0,25 (0 mL); -0,17 (500 mL); 0,20 (1000 mL); 0,55 (1500 mL). As linhas **não** são paralelas — cruzam-se em 500 mL —, mas o teste não detecta interação ($p$ = 0,118): com $r=3$ e $\hat\sigma \approx$ 0,24 cm, desvios de 0,2 cm estão dentro do ruído. "Não detectada" **não** é "ausente": o poder para uma interação deste tamanho é baixo.

#### Médias marginais estimadas (`emmeans`)


``` r
emm_si <- emmeans(modelo_blocos, ~ silicio)    # média sobre as 2 lâminas e os 3 blocos
emm_si
```

```
##  silicio emmean     SE df lower.CL upper.CL
##  0         4.37 0.0961 14     4.16     4.57
##  500       5.01 0.0961 14     4.81     5.22
##  1000      4.74 0.0961 14     4.53     4.94
##  1500      4.87 0.0961 14     4.67     5.08
## 
## Results are averaged over the levels of: bloque, riego 
## Confidence level used: 0.95
```



Cada linha é $\hat\mu + \hat\beta_j$: a altura média na dose $j$, **com peso igual** para as duas lâminas. Os intervalos de confiança (IC) de 95% usam $\hat\sigma$ do modelo, com 14 gl. A dose 500 (5,01 cm) e a dose 0 (4,37 cm) são os extremos. Como a interação não foi detectada, a média sobre lâminas é um resumo razoável — mas lembre da discussão do efeito principal na presença de interação (Seção \@ref(graficos-perfil)): ela vale para uma população com as duas lâminas em proporção igual.

#### Comparações múltiplas entre doses (Tukey)


``` r
pares_si <- pairs(emm_si, adjust = "tukey")
pares_si
```

```
##  contrast                  estimate    SE df t.ratio p.value
##  silicio0 - silicio500       -0.647 0.136 14  -4.758  0.0015
##  silicio0 - silicio1000      -0.372 0.136 14  -2.734  0.0683
##  silicio0 - silicio1500      -0.505 0.136 14  -3.715  0.0109
##  silicio500 - silicio1000     0.275 0.136 14   2.023  0.2260
##  silicio500 - silicio1500     0.142 0.136 14   1.042  0.7283
##  silicio1000 - silicio1500   -0.133 0.136 14  -0.981  0.7623
## 
## Results are averaged over the levels of: bloque, riego 
## P value adjustment: tukey method for comparing a family of 4 estimates
```



Com controle da FWER (*family-wise error rate*, a probabilidade de ao menos um falso positivo entre as 6 comparações) pelo método de Tukey: 2 pares diferem a 5% — silicio0 - silicio500 (-0,65 cm, p = = 0,002); silicio0 - silicio1500 (-0,50 cm, p = = 0,011). A dose 0 é inferior às demais; entre 500, 1000 e 1500 mL não há diferença detectável.

#### Silício é quantitativo: contrastes polinomiais

As doses são **igualmente espaçadas** (0, 500, 1000, 1500), então os 3 gl de silício se decompõem em tendência linear, quadrática e cúbica:


``` r
contrast(emm_si, "poly")
```

```
##  contrast  estimate    SE df t.ratio p.value
##  linear       1.240 0.430 14   2.885  0.0120
##  quadratic   -0.513 0.192 14  -2.671  0.0183
##  cubic        1.330 0.430 14   3.094  0.0079
## 
## Results are averaged over the levels of: bloque, riego
```



Linear $p$ , quadrático $p$ , cúbico $p$ . O padrão "sobe de 0 para 500 e depois se estabiliza/oscila" aparece nos termos de ordem maior — é a forma da curva, não só uma reta. Com 4 doses, não dá para afirmar mais do que isso; para achar uma dose ótima seria preciso uma superfície de resposta (Capítulo 7).

#### Efeitos simples: a irrigação em cada dose

Mesmo sem interação significativa, vale ver o que ela esconderia. **Efeito simples** = efeito de um fator **fixado** o nível do outro (fatiar, *slicing*):


``` r
emm_cel <- emmeans(modelo_blocos, ~ riego | silicio)
pairs(emm_cel, reverse = TRUE)        # (lâmina 1,0) − (lâmina 0,5), dose a dose
```

```
## silicio = 0:
##  contrast                estimate    SE df t.ratio p.value
##  Lâmina 1,0 - Lâmina 0,5    0.247 0.192 14   1.283  0.2202
## 
## silicio = 500:
##  contrast                estimate    SE df t.ratio p.value
##  Lâmina 1,0 - Lâmina 0,5   -0.167 0.192 14  -0.867  0.4005
## 
## silicio = 1000:
##  contrast                estimate    SE df t.ratio p.value
##  Lâmina 1,0 - Lâmina 0,5    0.203 0.192 14   1.058  0.3080
## 
## silicio = 1500:
##  contrast                estimate    SE df t.ratio p.value
##  Lâmina 1,0 - Lâmina 0,5    0.550 0.192 14   2.861  0.0126
## 
## Results are averaged over the levels of: bloque
```



#### Efeitos simples: leitura

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Dose (mL) </th>
   <th style="text-align:center;"> Efeito da lâmina 1,0 vs 0,5 (cm) </th>
   <th style="text-align:center;"> EP </th>
   <th style="text-align:center;"> p </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 0,247 </td>
   <td style="text-align:center;"> 0,192 </td>
   <td style="text-align:center;"> 0,220 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 500 </td>
   <td style="text-align:center;"> -0,167 </td>
   <td style="text-align:center;"> 0,192 </td>
   <td style="text-align:center;"> 0,401 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 1000 </td>
   <td style="text-align:center;"> 0,203 </td>
   <td style="text-align:center;"> 0,192 </td>
   <td style="text-align:center;"> 0,308 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 1500 </td>
   <td style="text-align:center;"> 0,550 </td>
   <td style="text-align:center;"> 0,192 </td>
   <td style="text-align:center;"> 0,013 </td>
  </tr>
</tbody>
</table>

- O efeito da irrigação vai de -0,17 cm (dose 500) a 0,55 cm (dose 1500). É essa **variação** que a interação mede; os 3 gl dela testam se essas 4 diferenças são iguais.
- O efeito principal da irrigação (0,208 cm) é a média das 4 linhas.
- Cuidado com o **fatiamento seletivo**: 4 testes sem ajuste e "achar" a dose em que a irrigação é significativa é pesca. Com interação não detectada, a resposta principal é o efeito médio.

#### Testes F por fatia (`joint_tests`)


``` r
joint_tests(modelo_blocos, by = "silicio")
```

```
## silicio = 0:
##  model term df1 df2 F.ratio p.value
##  bloque       2  14   0.116  0.8916
##  riego        1  14   1.647  0.2202
## 
## silicio = 500:
##  model term df1 df2 F.ratio p.value
##  bloque       2  14   0.116  0.8916
##  riego        1  14   0.752  0.4005
## 
## silicio = 1000:
##  model term df1 df2 F.ratio p.value
##  bloque       2  14   0.116  0.8916
##  riego        1  14   1.119  0.3080
## 
## silicio = 1500:
##  model term df1 df2 F.ratio p.value
##  bloque       2  14   0.116  0.8916
##  riego        1  14   8.187  0.0126
```



Cada linha testa "irrigação não tem efeito **nesta** dose", com 1 e 14 gl, usando o $QM_E$ do modelo completo. São os quadrados dos $t$ dos efeitos simples acima. O padrão "efeito em 1500 ($p$ ), nada nas outras" **sugere** que o benefício da lâmina maior aparece com dose alta de silício — uma hipótese para um próximo experimento, não uma conclusão deste.

#### Diagnóstico dos resíduos

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/c5-pepino-diag-1.png" alt="Diagnóstico dos resíduos padronizados do fatorial do pepino em blocos: resíduo contra ajustado, gráfico quantil-quantil normal e resíduo por bloco." width="100%" />
<p class="caption">(\#fig:c5-pepino-diag)Diagnóstico dos resíduos padronizados do fatorial do pepino em blocos: resíduo contra ajustado, gráfico quantil-quantil normal e resíduo por bloco.</p>
</div>



Sem funil no resíduo × ajustado, pontos próximos da reta no QQ, blocos com resíduos semelhantes. Shapiro-Wilk $p$ = 0,418; Levene (homogeneidade entre as 8 células) $p$ = 0,927. Com $r=3$ por célula esses testes têm pouco poder — por isso o gráfico vem primeiro.

#### Conclusões do pepino (e o que não podemos dizer)

**Podemos afirmar** (efeito causal, pelo sorteio):

- O silício aumenta a altura: a dose 0 fica abaixo das três outras (Tukey); o efeito principal de silício tem $p$ = 0,002.
- A lâmina 1,0 aumenta a altura em média 0,21 cm sobre a 0,5 ($p$ = 0,048), **média sobre as 4 doses**.

**Não podemos afirmar:**

- que "não há interação": com 3 réplicas, uma interação do tamanho observada passa despercebida; os efeitos simples sugerem que a irrigação importa mais em dose alta.
- nada fora das doses e lâminas testadas, nem para outro solo/cultivar (validade externa).
- uma dose "ótima": 4 doses discretas não estimam uma curva.

### O engenheiro químico: um $2^3$ com réplicas {#fatorial-quimico}

#### Contexto e dados

Um engenheiro químico investiga os efeitos de **temperatura** ($T$: 160 °C × 180 °C), **concentração** ($C$: 20% × 40%) e **catalisador** ($K$: A × B) sobre a **produção** de uma substância. Cada um dos 8 tratamentos foi corrido **duas vezes**, em ordem sorteada: $N=16$.

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Tratamento </th>
   <th style="text-align:center;"> T (°C) </th>
   <th style="text-align:center;"> C (%) </th>
   <th style="text-align:center;"> K </th>
   <th style="text-align:center;"> Réplica I </th>
   <th style="text-align:center;"> Réplica II </th>
   <th style="text-align:center;"> Média </th>
   <th style="text-align:center;"> d = I − II </th>
   <th style="text-align:center;"> s² = d²/2 </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> (1) </td>
   <td style="text-align:center;"> 160 </td>
   <td style="text-align:center;"> 20 </td>
   <td style="text-align:center;"> A </td>
   <td style="text-align:center;"> 59 </td>
   <td style="text-align:center;"> 61 </td>
   <td style="text-align:center;font-weight: bold;"> 60,0 </td>
   <td style="text-align:center;"> -2 </td>
   <td style="text-align:center;"> 2 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> t </td>
   <td style="text-align:center;"> 180 </td>
   <td style="text-align:center;"> 20 </td>
   <td style="text-align:center;"> A </td>
   <td style="text-align:center;"> 74 </td>
   <td style="text-align:center;"> 70 </td>
   <td style="text-align:center;font-weight: bold;"> 72,0 </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 8 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> c </td>
   <td style="text-align:center;"> 160 </td>
   <td style="text-align:center;"> 40 </td>
   <td style="text-align:center;"> A </td>
   <td style="text-align:center;"> 50 </td>
   <td style="text-align:center;"> 58 </td>
   <td style="text-align:center;font-weight: bold;"> 54,0 </td>
   <td style="text-align:center;"> -8 </td>
   <td style="text-align:center;"> 32 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> tc </td>
   <td style="text-align:center;"> 180 </td>
   <td style="text-align:center;"> 40 </td>
   <td style="text-align:center;"> A </td>
   <td style="text-align:center;"> 69 </td>
   <td style="text-align:center;"> 67 </td>
   <td style="text-align:center;font-weight: bold;"> 68,0 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 2 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> k </td>
   <td style="text-align:center;"> 160 </td>
   <td style="text-align:center;"> 20 </td>
   <td style="text-align:center;"> B </td>
   <td style="text-align:center;"> 50 </td>
   <td style="text-align:center;"> 54 </td>
   <td style="text-align:center;font-weight: bold;"> 52,0 </td>
   <td style="text-align:center;"> -4 </td>
   <td style="text-align:center;"> 8 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> tk </td>
   <td style="text-align:center;"> 180 </td>
   <td style="text-align:center;"> 20 </td>
   <td style="text-align:center;"> B </td>
   <td style="text-align:center;"> 81 </td>
   <td style="text-align:center;"> 85 </td>
   <td style="text-align:center;font-weight: bold;"> 83,0 </td>
   <td style="text-align:center;"> -4 </td>
   <td style="text-align:center;"> 8 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> ck </td>
   <td style="text-align:center;"> 160 </td>
   <td style="text-align:center;"> 40 </td>
   <td style="text-align:center;"> B </td>
   <td style="text-align:center;"> 46 </td>
   <td style="text-align:center;"> 44 </td>
   <td style="text-align:center;font-weight: bold;"> 45,0 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 2 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> tck </td>
   <td style="text-align:center;"> 180 </td>
   <td style="text-align:center;"> 40 </td>
   <td style="text-align:center;"> B </td>
   <td style="text-align:center;"> 79 </td>
   <td style="text-align:center;"> 81 </td>
   <td style="text-align:center;font-weight: bold;"> 80,0 </td>
   <td style="text-align:center;"> -2 </td>
   <td style="text-align:center;"> 2 </td>
  </tr>
</tbody>
</table>

**Pergunta causal:** como cada fator, e cada combinação deles, muda a produção esperada? Os dados vêm em ordem de Yates; as duas réplicas permitem estimar $\sigma^2$ sem supor nada sobre interações.

#### Exploração: perfis de $T$ em cada combinação

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/c5-quimico-explor-1.png" alt="Produção do 2³ do engenheiro químico: um painel por concentração, temperatura no eixo horizontal e uma linha por catalisador (média das réplicas; pontos = corridas)." width="100%" />
<p class="caption">(\#fig:c5-quimico-explor)Produção do 2³ do engenheiro químico: um painel por concentração, temperatura no eixo horizontal e uma linha por catalisador (média das réplicas; pontos = corridas).</p>
</div>

Em cada painel (nível de $C$), o perfil $T\times K$: as linhas laranja (catalisador B) sobem **muito mais** que as azuis — interação $TK$. Os **dois painéis têm o mesmo desenho**, só deslocado para baixo em 40%: efeito de $C$ sem interação com os outros, e **sem tripla**. As duas réplicas (pontos) estão sempre próximas: o ruído é pequeno.

#### A estimativa do erro: variância combinada

Cada tratamento dá uma estimativa de $\sigma^2$ com 1 gl: com 2 réplicas, $s_i^2 = d_i^2/2$. Combinando os $g=8$:

$$S^2 = \frac{\sum_i \nu_i s_i^2}{\sum_i \nu_i} = \frac{\sum_{i=1}^{8} d_i^2}{2\cdot 8} = \frac{2 + 8 + 32 + 2 + 8 + 8 + 2 + 2}{8} = 8,$$

com $\nu = 8$ gl. Logo $S$ = 2,83.



**Variância de cada efeito:** $\text{Var}(\text{Efeito}) = \left(\frac18 + \frac18\right)\sigma^2 = \frac{4\sigma^2}{N}$, estimada por $\frac{4\cdot 8}{16}$ = 2. **Erro-padrão** de todo efeito: $\sqrt{2}$ = **1,41**.

Esse é o "fiel da balança": um efeito só é distinguível do ruído se for algumas vezes maior que 1,4.

#### O Hasse do $2^3$ com réplicas

<div class="figure" style="text-align: center">
<img src="figuras/hasse/c5-12-2a3.svg" alt="Diagrama de Hasse do fatorial 2³ com 2 réplicas (N = 16): cada efeito principal, cada interação dupla e a tripla com 1 grau de liberdade, e 8 graus de liberdade de erro." width="72%" />
<p class="caption">(\#fig:c5-hasse-23)Diagrama de Hasse do fatorial 2³ com 2 réplicas (N = 16): cada efeito principal, cada interação dupla e a tripla com 1 grau de liberdade, e 8 graus de liberdade de erro.</p>
</div>

Fatores de 2 níveis: cada termo de tratamento tem **1 gl** ($2-1$; $4-1-1-1$; $8-1-1-1-1-1-1-1$). Erro: $16 - 8 = 8$ gl — exatamente os 8 gl da variância combinada calculada acima. O diagrama e a conta à mão dizem a mesma coisa.

#### Todos os efeitos: a tabela de sinais em ação

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Efeito </th>
   <th style="text-align:center;"> Estimativa ± EP </th>
   <th style="text-align:center;"> t (8 gl) </th>
   <th style="text-align:center;"> p </th>
   <th style="text-align:center;"> IC 95% </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;font-weight: bold;color: rgba(16, 58, 94, 1) !important;"> T </td>
   <td style="text-align:center;font-weight: bold;color: rgba(16, 58, 94, 1) !important;"> 23,0 ± 1,41 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(16, 58, 94, 1) !important;"> 16,26 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(16, 58, 94, 1) !important;"> &lt; 0,001 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(16, 58, 94, 1) !important;"> [19,7; 26,3] </td>
  </tr>
  <tr>
   <td style="text-align:left;font-weight: bold;color: rgba(16, 58, 94, 1) !important;"> C </td>
   <td style="text-align:center;font-weight: bold;color: rgba(16, 58, 94, 1) !important;"> -5,0 ± 1,41 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(16, 58, 94, 1) !important;"> -3,54 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(16, 58, 94, 1) !important;"> 0,008 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(16, 58, 94, 1) !important;"> [-8,3; -1,7] </td>
  </tr>
  <tr>
   <td style="text-align:left;"> K </td>
   <td style="text-align:center;"> 1,5 ± 1,41 </td>
   <td style="text-align:center;"> 1,06 </td>
   <td style="text-align:center;"> 0,320 </td>
   <td style="text-align:center;"> [-1,8; 4,8] </td>
  </tr>
  <tr>
   <td style="text-align:left;"> TC </td>
   <td style="text-align:center;"> 1,5 ± 1,41 </td>
   <td style="text-align:center;"> 1,06 </td>
   <td style="text-align:center;"> 0,320 </td>
   <td style="text-align:center;"> [-1,8; 4,8] </td>
  </tr>
  <tr>
   <td style="text-align:left;font-weight: bold;color: rgba(16, 58, 94, 1) !important;"> TK </td>
   <td style="text-align:center;font-weight: bold;color: rgba(16, 58, 94, 1) !important;"> 10,0 ± 1,41 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(16, 58, 94, 1) !important;"> 7,07 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(16, 58, 94, 1) !important;"> &lt; 0,001 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(16, 58, 94, 1) !important;"> [6,7; 13,3] </td>
  </tr>
  <tr>
   <td style="text-align:left;"> CK </td>
   <td style="text-align:center;"> 0,0 ± 1,41 </td>
   <td style="text-align:center;"> 0,00 </td>
   <td style="text-align:center;"> 1,000 </td>
   <td style="text-align:center;"> [-3,3; 3,3] </td>
  </tr>
  <tr>
   <td style="text-align:left;"> TCK </td>
   <td style="text-align:center;"> 0,5 ± 1,41 </td>
   <td style="text-align:center;"> 0,35 </td>
   <td style="text-align:center;"> 0,733 </td>
   <td style="text-align:center;"> [-2,8; 3,8] </td>
  </tr>
</tbody>
</table>

Média geral = 64,25. Cada estimativa é $\frac{2}{8}\sum s_i\bar y_i$ (sinais da tabela de Yates × médias); $t$ = estimativa / EP; IC = estimativa $\pm t_{0,975;\,8}\cdot$EP = estimativa ± 3,3. Em negrito, os efeitos com $p < 0{,}05$: $T$, $C$ e $TK$. Os demais têm IC contendo o zero.

#### Efeitos contra a distribuição de referência

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/c5-quimico-ref-1.png" alt="Os sete efeitos estimados do 2³ do engenheiro químico contra a distribuição de referência de um efeito nulo (t com 8 graus de liberdade escalado pelo erro-padrão); em laranja, os efeitos significativos a 5%." width="96%" />
<p class="caption">(\#fig:c5-quimico-ref)Os sete efeitos estimados do 2³ do engenheiro químico contra a distribuição de referência de um efeito nulo (t com 8 graus de liberdade escalado pelo erro-padrão); em laranja, os efeitos significativos a 5%.</p>
</div>

Em cinza, a distribuição de referência de um efeito **nulo**: $t$ com 8 gl, escalada pelo EP = 1,41. Tracejado: ± 3,3. $TCK$, $CK$, $TC$ e $K$ caem no miolo — compatíveis com ruído; $C$ fica na cauda esquerda; $TK$ e, sobretudo, $T$ estão **muito** fora. Mesma lógica do gráfico de Daniel (meio-normal) do Capítulo 6, que dispensa as réplicas.

#### A mesma análise via `lm()` (codificação ±1)


``` r
fit_q <- lm(y ~ T * C * K, data = quimico)   # T, C, K numéricos em -1/+1
summary(fit_q)
```

```
## 
## Call:
## lm(formula = y ~ T * C * K, data = quimico)
## 
## Residuals:
##    Min     1Q Median     3Q    Max 
##  -4.00  -1.25   0.00   1.25   4.00 
## 
## Coefficients:
##               Estimate Std. Error t value Pr(>|t|)    
## (Intercept)  6.425e+01  7.071e-01  90.863 2.40e-13 ***
## T            1.150e+01  7.071e-01  16.263 2.06e-07 ***
## C           -2.500e+00  7.071e-01  -3.536 0.007670 ** 
## K            7.500e-01  7.071e-01   1.061 0.319813    
## T:C          7.500e-01  7.071e-01   1.061 0.319813    
## T:K          5.000e+00  7.071e-01   7.071 0.000105 ***
## C:K          9.784e-16  7.071e-01   0.000 1.000000    
## T:C:K        2.500e-01  7.071e-01   0.354 0.732810    
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Residual standard error: 2.828 on 8 degrees of freedom
## Multiple R-squared:  0.9763,	Adjusted R-squared:  0.9555 
## F-statistic: 47.05 on 7 and 8 DF,  p-value: 7.071e-06
```



Cada coeficiente é **metade** do efeito: `T` = 11,50 → efeito 23,0; `T:K` = 5,00 → efeito 10,0. O EP do coeficiente (0,707) é metade do EP do efeito, e os $t$ e $p$ são **idênticos** aos da tabela feita à mão. $\hat\sigma$ = 2,828 = $S$.

#### E a ANOVA?


``` r
summary(aov(y ~ factor(T) * factor(C) * factor(K), data = quimico))
```

```
##                               Df Sum Sq Mean Sq F value   Pr(>F)    
## factor(T)                      1   2116    2116 264.500 2.06e-07 ***
## factor(C)                      1    100     100  12.500 0.007670 ** 
## factor(K)                      1      9       9   1.125 0.319813    
## factor(T):factor(C)            1      9       9   1.125 0.319813    
## factor(T):factor(K)            1    400     400  50.000 0.000105 ***
## factor(C):factor(K)            1      0       0   0.000 1.000000    
## factor(T):factor(C):factor(K)  1      1       1   0.125 0.732810    
## Residuals                      8     64       8                     
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

No $2^k$ cada termo tem 1 gl e $SQ = N\cdot(\text{Efeito})^2/4$: $SQ_T = 16\cdot 23^2/4$ = 2116. Os $F$ são os $t^2$ da tabela de efeitos. A ANOVA, a tabela de efeitos e o `lm()` são **três vistas da mesma decomposição ortogonal**.

#### A interação $T\times K$ como torção de um plano (gire com o mouse na versão HTML)

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-36663e5dc74d1a66d39f" style="width:80%;height:400px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-36663e5dc74d1a66d39f">{"x":{"visdat":{"1bd665c250f82":["function () ","plotlyVisDat"]},"cur_data":"1bd665c250f82","attrs":{"1bd665c250f82":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"z":[[57,57.541666666666671,58.083333333333329,58.625,59.166666666666664,59.708333333333329,60.25,60.791666666666664,61.333333333333329,61.875,62.416666666666671,62.958333333333329,63.5,64.041666666666657,64.583333333333343,65.125,65.666666666666657,66.208333333333343,66.75,67.291666666666657,67.833333333333343,68.375,68.916666666666657,69.458333333333329,70],[56.645833333333336,57.222222222222221,57.798611111111107,58.375,58.951388888888886,59.527777777777779,60.104166666666664,60.68055555555555,61.256944444444443,61.833333333333336,62.409722222222221,62.986111111111107,63.5625,64.138888888888886,64.715277777777786,65.291666666666671,65.868055555555557,66.444444444444457,67.020833333333329,67.597222222222214,68.173611111111114,68.75,69.326388888888886,69.902777777777771,70.479166666666671],[56.291666666666664,56.902777777777779,57.513888888888886,58.125,58.736111111111107,59.347222222222221,59.958333333333336,60.569444444444443,61.180555555555557,61.791666666666664,62.402777777777779,63.013888888888886,63.625,64.2361111111111,64.847222222222229,65.458333333333329,66.069444444444443,66.680555555555557,67.291666666666671,67.902777777777771,68.5138888888889,69.125,69.7361111111111,70.347222222222214,70.958333333333329],[55.9375,56.583333333333336,57.229166666666664,57.875,58.520833333333329,59.166666666666664,59.8125,60.458333333333329,61.104166666666664,61.75,62.395833333333336,63.041666666666664,63.6875,64.333333333333329,64.979166666666671,65.625,66.270833333333329,66.916666666666671,67.5625,68.208333333333329,68.854166666666671,69.5,70.145833333333329,70.791666666666657,71.4375],[55.583333333333336,56.263888888888893,56.944444444444443,57.625,58.30555555555555,58.986111111111107,59.666666666666664,60.347222222222221,61.027777777777779,61.708333333333336,62.388888888888893,63.069444444444443,63.75,64.430555555555557,65.111111111111114,65.791666666666671,66.472222222222214,67.152777777777786,67.833333333333329,68.513888888888886,69.194444444444443,69.875,70.555555555555557,71.2361111111111,71.916666666666671],[55.229166666666664,55.94444444444445,56.659722222222221,57.375,58.090277777777771,58.80555555555555,59.520833333333336,60.236111111111107,60.951388888888886,61.666666666666664,62.38194444444445,63.097222222222221,63.8125,64.527777777777771,65.243055555555557,65.958333333333329,66.6736111111111,67.3888888888889,68.104166666666671,68.819444444444443,69.534722222222229,70.25,70.965277777777771,71.680555555555543,72.395833333333329],[54.875,55.625,56.375,57.125,57.874999999999993,58.625,59.375,60.124999999999993,60.875,61.625,62.375,63.125,63.875,64.625,65.375,66.125,66.875,67.625,68.375,69.125,69.875,70.625,71.375,72.124999999999986,72.875],[54.520833333333336,55.305555555555557,56.090277777777779,56.875,57.659722222222214,58.444444444444443,59.229166666666664,60.013888888888886,60.798611111111107,61.583333333333336,62.368055555555557,63.152777777777779,63.9375,64.722222222222214,65.506944444444443,66.291666666666671,67.076388888888886,67.861111111111114,68.645833333333329,69.430555555555557,70.215277777777786,71,71.784722222222214,72.569444444444429,73.354166666666671],[54.166666666666664,54.986111111111114,55.80555555555555,56.625,57.444444444444443,58.263888888888886,59.083333333333336,59.902777777777771,60.722222222222221,61.541666666666664,62.361111111111114,63.18055555555555,64,64.819444444444443,65.6388888888889,66.458333333333329,67.277777777777771,68.097222222222229,68.916666666666671,69.7361111111111,70.555555555555557,71.375,72.194444444444443,73.013888888888886,73.833333333333329],[53.8125,54.666666666666671,55.520833333333329,56.375,57.229166666666664,58.083333333333329,58.9375,59.791666666666664,60.645833333333329,61.5,62.354166666666671,63.208333333333329,64.0625,64.916666666666657,65.770833333333343,66.625,67.479166666666657,68.333333333333343,69.1875,70.041666666666657,70.895833333333343,71.75,72.604166666666657,73.458333333333329,74.3125],[53.458333333333336,54.347222222222221,55.236111111111107,56.125,57.013888888888886,57.902777777777779,58.791666666666664,59.68055555555555,60.569444444444443,61.458333333333336,62.347222222222221,63.236111111111107,64.125,65.013888888888886,65.902777777777786,66.791666666666671,67.680555555555557,68.569444444444443,69.458333333333329,70.347222222222214,71.236111111111114,72.125,73.013888888888886,73.902777777777771,74.791666666666671],[53.104166666666664,54.027777777777779,54.951388888888886,55.875,56.798611111111107,57.722222222222221,58.645833333333336,59.569444444444443,60.49305555555555,61.416666666666664,62.340277777777779,63.263888888888886,64.1875,65.1111111111111,66.034722222222229,66.958333333333329,67.881944444444443,68.805555555555557,69.729166666666671,70.652777777777771,71.5763888888889,72.5,73.4236111111111,74.347222222222214,75.270833333333329],[52.75,53.708333333333336,54.666666666666664,55.625,56.583333333333329,57.541666666666664,58.5,59.458333333333329,60.416666666666664,61.375,62.333333333333336,63.291666666666664,64.25,65.208333333333329,66.166666666666671,67.125,68.083333333333329,69.041666666666671,70,70.958333333333329,71.916666666666671,72.875,73.833333333333329,74.791666666666657,75.75],[52.395833333333336,53.388888888888893,54.381944444444443,55.375,56.36805555555555,57.361111111111107,58.354166666666664,59.347222222222214,60.340277777777779,61.333333333333336,62.326388888888893,63.319444444444443,64.3125,65.305555555555557,66.298611111111114,67.291666666666671,68.284722222222214,69.277777777777786,70.270833333333329,71.263888888888886,72.256944444444443,73.25,74.243055555555557,75.2361111111111,76.229166666666671],[52.041666666666664,53.06944444444445,54.097222222222221,55.125,56.152777777777771,57.180555555555557,58.208333333333336,59.236111111111107,60.263888888888886,61.291666666666664,62.31944444444445,63.347222222222221,64.375,65.402777777777771,66.430555555555557,67.458333333333329,68.4861111111111,69.5138888888889,70.541666666666671,71.569444444444443,72.597222222222229,73.625,74.652777777777771,75.680555555555543,76.708333333333329],[51.6875,52.75,53.8125,54.875,55.937499999999993,57,58.0625,59.124999999999993,60.1875,61.25,62.3125,63.375,64.4375,65.5,66.5625,67.625,68.6875,69.75,70.8125,71.875,72.9375,74,75.0625,76.124999999999986,77.1875],[51.333333333333336,52.430555555555557,53.527777777777779,54.625,55.722222222222214,56.819444444444443,57.916666666666664,59.013888888888886,60.111111111111107,61.208333333333336,62.305555555555557,63.402777777777779,64.5,65.597222222222214,66.694444444444443,67.791666666666671,68.888888888888886,69.986111111111114,71.083333333333329,72.180555555555557,73.277777777777786,74.375,75.472222222222214,76.569444444444429,77.666666666666671],[50.979166666666664,52.111111111111114,53.243055555555557,54.375,55.506944444444443,56.638888888888886,57.770833333333336,58.902777777777771,60.034722222222221,61.166666666666664,62.298611111111114,63.43055555555555,64.5625,65.694444444444443,66.8263888888889,67.958333333333329,69.090277777777771,70.222222222222229,71.354166666666671,72.4861111111111,73.618055555555557,74.75,75.881944444444443,77.013888888888872,78.145833333333329],[50.625,51.791666666666671,52.958333333333329,54.125,55.291666666666664,56.458333333333329,57.625,58.791666666666664,59.958333333333329,61.125,62.291666666666671,63.458333333333329,64.625,65.791666666666657,66.958333333333343,68.125,69.291666666666657,70.458333333333343,71.625,72.791666666666657,73.958333333333343,75.125,76.291666666666657,77.458333333333329,78.625],[50.270833333333336,51.472222222222229,52.673611111111107,53.875,55.076388888888886,56.277777777777779,57.479166666666664,58.68055555555555,59.881944444444443,61.083333333333336,62.284722222222221,63.486111111111107,64.6875,65.888888888888886,67.090277777777786,68.291666666666671,69.493055555555557,70.694444444444443,71.895833333333329,73.097222222222214,74.298611111111114,75.5,76.701388888888886,77.902777777777771,79.104166666666671],[49.916666666666664,51.152777777777779,52.388888888888886,53.625,54.861111111111107,56.097222222222221,57.333333333333336,58.569444444444443,59.80555555555555,61.041666666666664,62.277777777777779,63.513888888888886,64.75,65.9861111111111,67.222222222222229,68.458333333333329,69.694444444444443,70.930555555555557,72.166666666666671,73.402777777777771,74.638888888888886,75.875,77.1111111111111,78.347222222222214,79.583333333333329],[49.5625,50.833333333333336,52.104166666666664,53.375,54.645833333333329,55.916666666666664,57.1875,58.458333333333329,59.729166666666664,61,62.270833333333336,63.541666666666664,64.8125,66.083333333333329,67.354166666666671,68.625,69.895833333333329,71.166666666666671,72.4375,73.708333333333329,74.979166666666671,76.25,77.520833333333329,78.791666666666657,80.0625],[49.208333333333336,50.513888888888893,51.819444444444443,53.125,54.43055555555555,55.736111111111107,57.041666666666664,58.347222222222214,59.652777777777779,60.958333333333336,62.263888888888893,63.569444444444443,64.875,66.180555555555557,67.486111111111114,68.791666666666671,70.097222222222214,71.402777777777786,72.708333333333329,74.013888888888886,75.319444444444443,76.625,77.930555555555543,79.2361111111111,80.541666666666671],[48.854166666666671,50.19444444444445,51.534722222222221,52.875,54.215277777777771,55.55555555555555,56.895833333333336,58.236111111111107,59.576388888888886,60.916666666666664,62.25694444444445,63.597222222222221,64.9375,66.277777777777771,67.618055555555557,68.958333333333329,70.2986111111111,71.638888888888886,72.979166666666671,74.319444444444443,75.659722222222229,77,78.340277777777771,79.680555555555543,81.020833333333329],[48.5,49.875,51.25,52.625,53.999999999999993,55.375,56.75,58.124999999999993,59.5,60.875,62.25,63.624999999999993,65,66.375,67.75,69.125,70.5,71.875,73.25,74.625,76,77.375,78.75,80.124999999999986,81.5]],"type":"surface","x":[-1,-0.91666666666666663,-0.83333333333333337,-0.75,-0.66666666666666674,-0.58333333333333337,-0.5,-0.41666666666666674,-0.33333333333333337,-0.25,-0.16666666666666674,-0.08333333333333337,0,0.083333333333333259,0.16666666666666652,0.25,0.33333333333333326,0.41666666666666652,0.5,0.58333333333333326,0.66666666666666652,0.75,0.83333333333333326,0.91666666666666652,1],"y":[-1,-0.91666666666666663,-0.83333333333333337,-0.75,-0.66666666666666674,-0.58333333333333337,-0.5,-0.41666666666666674,-0.33333333333333337,-0.25,-0.16666666666666674,-0.08333333333333337,0,0.083333333333333259,0.16666666666666652,0.25,0.33333333333333326,0.41666666666666652,0.5,0.58333333333333326,0.66666666666666652,0.75,0.83333333333333326,0.91666666666666652,1],"colorscale":"Viridis","opacity":0.90000000000000002,"contours":{"z":{"show":true,"usecolormap":true,"project":{"z":true}}},"colorbar":{"title":"Produção","len":0.59999999999999998},"hovertemplate":"Temperatura = %{x:.2f}<br>Catalisador = %{y:.2f}<br>Produção = %{z:.2f}<extra><\/extra>","inherit":true},"1bd665c250f82.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,-1,1,1],"y":[-1,1,-1,1],"z":[57,48.5,70,81.5],"type":"scatter3d","mode":"markers","name":"Médias de célula","marker":{"size":5,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":400,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"Temperatura"},"yaxis":{"title":"Catalisador"},"zaxis":{"title":"Produção"},"camera":{"eye":{"x":1.6000000000000001,"y":-1.6000000000000001,"z":1}}},"legend":{"orientation":"h","y":-0.02,"yanchor":"top"},"hovermode":"closest","showlegend":false},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false},"data":[{"colorbar":{"title":"Produção","ticklen":2,"len":0.59999999999999998,"lenmode":"fraction","y":1,"yanchor":"top"},"colorscale":"Viridis","showscale":true,"z":[[57,57.541666666666671,58.083333333333329,58.625,59.166666666666664,59.708333333333329,60.25,60.791666666666664,61.333333333333329,61.875,62.416666666666671,62.958333333333329,63.5,64.041666666666657,64.583333333333343,65.125,65.666666666666657,66.208333333333343,66.75,67.291666666666657,67.833333333333343,68.375,68.916666666666657,69.458333333333329,70],[56.645833333333336,57.222222222222221,57.798611111111107,58.375,58.951388888888886,59.527777777777779,60.104166666666664,60.68055555555555,61.256944444444443,61.833333333333336,62.409722222222221,62.986111111111107,63.5625,64.138888888888886,64.715277777777786,65.291666666666671,65.868055555555557,66.444444444444457,67.020833333333329,67.597222222222214,68.173611111111114,68.75,69.326388888888886,69.902777777777771,70.479166666666671],[56.291666666666664,56.902777777777779,57.513888888888886,58.125,58.736111111111107,59.347222222222221,59.958333333333336,60.569444444444443,61.180555555555557,61.791666666666664,62.402777777777779,63.013888888888886,63.625,64.2361111111111,64.847222222222229,65.458333333333329,66.069444444444443,66.680555555555557,67.291666666666671,67.902777777777771,68.5138888888889,69.125,69.7361111111111,70.347222222222214,70.958333333333329],[55.9375,56.583333333333336,57.229166666666664,57.875,58.520833333333329,59.166666666666664,59.8125,60.458333333333329,61.104166666666664,61.75,62.395833333333336,63.041666666666664,63.6875,64.333333333333329,64.979166666666671,65.625,66.270833333333329,66.916666666666671,67.5625,68.208333333333329,68.854166666666671,69.5,70.145833333333329,70.791666666666657,71.4375],[55.583333333333336,56.263888888888893,56.944444444444443,57.625,58.30555555555555,58.986111111111107,59.666666666666664,60.347222222222221,61.027777777777779,61.708333333333336,62.388888888888893,63.069444444444443,63.75,64.430555555555557,65.111111111111114,65.791666666666671,66.472222222222214,67.152777777777786,67.833333333333329,68.513888888888886,69.194444444444443,69.875,70.555555555555557,71.2361111111111,71.916666666666671],[55.229166666666664,55.94444444444445,56.659722222222221,57.375,58.090277777777771,58.80555555555555,59.520833333333336,60.236111111111107,60.951388888888886,61.666666666666664,62.38194444444445,63.097222222222221,63.8125,64.527777777777771,65.243055555555557,65.958333333333329,66.6736111111111,67.3888888888889,68.104166666666671,68.819444444444443,69.534722222222229,70.25,70.965277777777771,71.680555555555543,72.395833333333329],[54.875,55.625,56.375,57.125,57.874999999999993,58.625,59.375,60.124999999999993,60.875,61.625,62.375,63.125,63.875,64.625,65.375,66.125,66.875,67.625,68.375,69.125,69.875,70.625,71.375,72.124999999999986,72.875],[54.520833333333336,55.305555555555557,56.090277777777779,56.875,57.659722222222214,58.444444444444443,59.229166666666664,60.013888888888886,60.798611111111107,61.583333333333336,62.368055555555557,63.152777777777779,63.9375,64.722222222222214,65.506944444444443,66.291666666666671,67.076388888888886,67.861111111111114,68.645833333333329,69.430555555555557,70.215277777777786,71,71.784722222222214,72.569444444444429,73.354166666666671],[54.166666666666664,54.986111111111114,55.80555555555555,56.625,57.444444444444443,58.263888888888886,59.083333333333336,59.902777777777771,60.722222222222221,61.541666666666664,62.361111111111114,63.18055555555555,64,64.819444444444443,65.6388888888889,66.458333333333329,67.277777777777771,68.097222222222229,68.916666666666671,69.7361111111111,70.555555555555557,71.375,72.194444444444443,73.013888888888886,73.833333333333329],[53.8125,54.666666666666671,55.520833333333329,56.375,57.229166666666664,58.083333333333329,58.9375,59.791666666666664,60.645833333333329,61.5,62.354166666666671,63.208333333333329,64.0625,64.916666666666657,65.770833333333343,66.625,67.479166666666657,68.333333333333343,69.1875,70.041666666666657,70.895833333333343,71.75,72.604166666666657,73.458333333333329,74.3125],[53.458333333333336,54.347222222222221,55.236111111111107,56.125,57.013888888888886,57.902777777777779,58.791666666666664,59.68055555555555,60.569444444444443,61.458333333333336,62.347222222222221,63.236111111111107,64.125,65.013888888888886,65.902777777777786,66.791666666666671,67.680555555555557,68.569444444444443,69.458333333333329,70.347222222222214,71.236111111111114,72.125,73.013888888888886,73.902777777777771,74.791666666666671],[53.104166666666664,54.027777777777779,54.951388888888886,55.875,56.798611111111107,57.722222222222221,58.645833333333336,59.569444444444443,60.49305555555555,61.416666666666664,62.340277777777779,63.263888888888886,64.1875,65.1111111111111,66.034722222222229,66.958333333333329,67.881944444444443,68.805555555555557,69.729166666666671,70.652777777777771,71.5763888888889,72.5,73.4236111111111,74.347222222222214,75.270833333333329],[52.75,53.708333333333336,54.666666666666664,55.625,56.583333333333329,57.541666666666664,58.5,59.458333333333329,60.416666666666664,61.375,62.333333333333336,63.291666666666664,64.25,65.208333333333329,66.166666666666671,67.125,68.083333333333329,69.041666666666671,70,70.958333333333329,71.916666666666671,72.875,73.833333333333329,74.791666666666657,75.75],[52.395833333333336,53.388888888888893,54.381944444444443,55.375,56.36805555555555,57.361111111111107,58.354166666666664,59.347222222222214,60.340277777777779,61.333333333333336,62.326388888888893,63.319444444444443,64.3125,65.305555555555557,66.298611111111114,67.291666666666671,68.284722222222214,69.277777777777786,70.270833333333329,71.263888888888886,72.256944444444443,73.25,74.243055555555557,75.2361111111111,76.229166666666671],[52.041666666666664,53.06944444444445,54.097222222222221,55.125,56.152777777777771,57.180555555555557,58.208333333333336,59.236111111111107,60.263888888888886,61.291666666666664,62.31944444444445,63.347222222222221,64.375,65.402777777777771,66.430555555555557,67.458333333333329,68.4861111111111,69.5138888888889,70.541666666666671,71.569444444444443,72.597222222222229,73.625,74.652777777777771,75.680555555555543,76.708333333333329],[51.6875,52.75,53.8125,54.875,55.937499999999993,57,58.0625,59.124999999999993,60.1875,61.25,62.3125,63.375,64.4375,65.5,66.5625,67.625,68.6875,69.75,70.8125,71.875,72.9375,74,75.0625,76.124999999999986,77.1875],[51.333333333333336,52.430555555555557,53.527777777777779,54.625,55.722222222222214,56.819444444444443,57.916666666666664,59.013888888888886,60.111111111111107,61.208333333333336,62.305555555555557,63.402777777777779,64.5,65.597222222222214,66.694444444444443,67.791666666666671,68.888888888888886,69.986111111111114,71.083333333333329,72.180555555555557,73.277777777777786,74.375,75.472222222222214,76.569444444444429,77.666666666666671],[50.979166666666664,52.111111111111114,53.243055555555557,54.375,55.506944444444443,56.638888888888886,57.770833333333336,58.902777777777771,60.034722222222221,61.166666666666664,62.298611111111114,63.43055555555555,64.5625,65.694444444444443,66.8263888888889,67.958333333333329,69.090277777777771,70.222222222222229,71.354166666666671,72.4861111111111,73.618055555555557,74.75,75.881944444444443,77.013888888888872,78.145833333333329],[50.625,51.791666666666671,52.958333333333329,54.125,55.291666666666664,56.458333333333329,57.625,58.791666666666664,59.958333333333329,61.125,62.291666666666671,63.458333333333329,64.625,65.791666666666657,66.958333333333343,68.125,69.291666666666657,70.458333333333343,71.625,72.791666666666657,73.958333333333343,75.125,76.291666666666657,77.458333333333329,78.625],[50.270833333333336,51.472222222222229,52.673611111111107,53.875,55.076388888888886,56.277777777777779,57.479166666666664,58.68055555555555,59.881944444444443,61.083333333333336,62.284722222222221,63.486111111111107,64.6875,65.888888888888886,67.090277777777786,68.291666666666671,69.493055555555557,70.694444444444443,71.895833333333329,73.097222222222214,74.298611111111114,75.5,76.701388888888886,77.902777777777771,79.104166666666671],[49.916666666666664,51.152777777777779,52.388888888888886,53.625,54.861111111111107,56.097222222222221,57.333333333333336,58.569444444444443,59.80555555555555,61.041666666666664,62.277777777777779,63.513888888888886,64.75,65.9861111111111,67.222222222222229,68.458333333333329,69.694444444444443,70.930555555555557,72.166666666666671,73.402777777777771,74.638888888888886,75.875,77.1111111111111,78.347222222222214,79.583333333333329],[49.5625,50.833333333333336,52.104166666666664,53.375,54.645833333333329,55.916666666666664,57.1875,58.458333333333329,59.729166666666664,61,62.270833333333336,63.541666666666664,64.8125,66.083333333333329,67.354166666666671,68.625,69.895833333333329,71.166666666666671,72.4375,73.708333333333329,74.979166666666671,76.25,77.520833333333329,78.791666666666657,80.0625],[49.208333333333336,50.513888888888893,51.819444444444443,53.125,54.43055555555555,55.736111111111107,57.041666666666664,58.347222222222214,59.652777777777779,60.958333333333336,62.263888888888893,63.569444444444443,64.875,66.180555555555557,67.486111111111114,68.791666666666671,70.097222222222214,71.402777777777786,72.708333333333329,74.013888888888886,75.319444444444443,76.625,77.930555555555543,79.2361111111111,80.541666666666671],[48.854166666666671,50.19444444444445,51.534722222222221,52.875,54.215277777777771,55.55555555555555,56.895833333333336,58.236111111111107,59.576388888888886,60.916666666666664,62.25694444444445,63.597222222222221,64.9375,66.277777777777771,67.618055555555557,68.958333333333329,70.2986111111111,71.638888888888886,72.979166666666671,74.319444444444443,75.659722222222229,77,78.340277777777771,79.680555555555543,81.020833333333329],[48.5,49.875,51.25,52.625,53.999999999999993,55.375,56.75,58.124999999999993,59.5,60.875,62.25,63.624999999999993,65,66.375,67.75,69.125,70.5,71.875,73.25,74.625,76,77.375,78.75,80.124999999999986,81.5]],"type":"surface","x":[-1,-0.91666666666666663,-0.83333333333333337,-0.75,-0.66666666666666674,-0.58333333333333337,-0.5,-0.41666666666666674,-0.33333333333333337,-0.25,-0.16666666666666674,-0.08333333333333337,0,0.083333333333333259,0.16666666666666652,0.25,0.33333333333333326,0.41666666666666652,0.5,0.58333333333333326,0.66666666666666652,0.75,0.83333333333333326,0.91666666666666652,1],"y":[-1,-0.91666666666666663,-0.83333333333333337,-0.75,-0.66666666666666674,-0.58333333333333337,-0.5,-0.41666666666666674,-0.33333333333333337,-0.25,-0.16666666666666674,-0.08333333333333337,0,0.083333333333333259,0.16666666666666652,0.25,0.33333333333333326,0.41666666666666652,0.5,0.58333333333333326,0.66666666666666652,0.75,0.83333333333333326,0.91666666666666652,1],"opacity":0.90000000000000002,"contours":{"z":{"show":true,"usecolormap":true,"project":{"z":true}}},"hovertemplate":"Temperatura = %{x:.2f}<br>Catalisador = %{y:.2f}<br>Produção = %{z:.2f}<extra><\/extra>","frame":null},{"x":[-1,-1,1,1],"y":[-1,1,-1,1],"z":[57,48.5,70,81.5],"type":"scatter3d","mode":"markers","name":"Médias de célula","marker":{"color":"#1f6fb2","size":5,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c5-superficie-tk)Superfície ajustada da produção em função da temperatura e do catalisador (codificados em ±1), com as médias de célula: a interação T × K aparece como a torção do plano.</p>
</div>

Superfície $\hat y = b_0 + b_T T + b_K K + b_{TK}\,T K$ pelas 4 médias (pontos). Gire até olhar **ao longo** do eixo do catalisador: a borda da frente ($K=-1$) e a de trás ($K=+1$) têm **inclinações diferentes** — a superfície é **torcida** (paraboloide hiperbólico): $b_{TK} \neq 0$ ⇔ superfície torcida.

#### Sem interação: $T\times C$ é (quase) um plano (gire com o mouse na versão HTML)

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-1e34398b2928b62f6a08" style="width:80%;height:400px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-1e34398b2928b62f6a08">{"x":{"visdat":{"1bd6625aedb1f":["function () ","plotlyVisDat"]},"cur_data":"1bd6625aedb1f","attrs":{"1bd6625aedb1f":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"z":[[56,56.895833333333336,57.791666666666664,58.6875,59.583333333333329,60.479166666666664,61.375,62.270833333333329,63.166666666666664,64.0625,64.958333333333343,65.854166666666657,66.75,67.645833333333329,68.541666666666671,69.4375,70.333333333333329,71.229166666666671,72.125,73.020833333333329,73.916666666666671,74.8125,75.708333333333329,76.604166666666657,77.5],[55.729166666666664,56.630208333333336,57.531249999999993,58.432291666666664,59.333333333333329,60.234374999999993,61.135416666666664,62.036458333333329,62.937499999999993,63.838541666666664,64.739583333333329,65.640625,66.541666666666671,67.442708333333329,68.343750000000014,69.244791666666671,70.145833333333329,71.046875000000014,71.947916666666671,72.848958333333329,73.750000000000014,74.651041666666671,75.552083333333329,76.453125,77.354166666666671],[55.458333333333336,56.364583333333336,57.270833333333336,58.177083333333336,59.083333333333329,59.989583333333336,60.895833333333336,61.802083333333329,62.708333333333336,63.614583333333336,64.520833333333343,65.427083333333329,66.333333333333329,67.239583333333329,68.145833333333329,69.052083333333329,69.958333333333329,70.864583333333329,71.770833333333329,72.677083333333329,73.583333333333329,74.489583333333329,75.395833333333329,76.302083333333314,77.208333333333329],[55.1875,56.098958333333336,57.010416666666664,57.921875,58.833333333333329,59.744791666666664,60.65625,61.567708333333329,62.479166666666664,63.390625,64.302083333333343,65.213541666666657,66.125,67.036458333333329,67.947916666666671,68.859375,69.770833333333329,70.682291666666671,71.59375,72.505208333333329,73.416666666666671,74.328125,75.239583333333329,76.151041666666657,77.0625],[54.916666666666664,55.833333333333336,56.749999999999993,57.666666666666664,58.583333333333329,59.499999999999993,60.416666666666664,61.333333333333329,62.249999999999993,63.166666666666664,64.083333333333329,65,65.916666666666671,66.833333333333329,67.750000000000014,68.666666666666671,69.583333333333329,70.500000000000014,71.416666666666671,72.333333333333329,73.250000000000014,74.166666666666671,75.083333333333329,76,76.916666666666671],[54.645833333333336,55.567708333333336,56.489583333333336,57.411458333333336,58.333333333333329,59.255208333333336,60.177083333333336,61.098958333333329,62.020833333333336,62.942708333333336,63.864583333333336,64.786458333333329,65.708333333333329,66.630208333333329,67.552083333333329,68.473958333333329,69.395833333333329,70.317708333333329,71.239583333333329,72.161458333333329,73.083333333333329,74.005208333333329,74.927083333333329,75.848958333333314,76.770833333333329],[54.375,55.302083333333336,56.229166666666664,57.15625,58.083333333333329,59.010416666666664,59.9375,60.864583333333329,61.791666666666664,62.71875,63.645833333333336,64.572916666666657,65.5,66.427083333333329,67.354166666666671,68.28125,69.208333333333329,70.135416666666671,71.0625,71.989583333333329,72.916666666666671,73.84375,74.770833333333329,75.697916666666657,76.625],[54.104166666666664,55.036458333333336,55.968749999999993,56.901041666666664,57.833333333333329,58.765624999999993,59.697916666666664,60.630208333333329,61.562499999999993,62.494791666666664,63.427083333333336,64.359375,65.291666666666671,66.223958333333329,67.156250000000014,68.088541666666671,69.020833333333329,69.953125000000014,70.885416666666671,71.817708333333329,72.750000000000014,73.682291666666671,74.614583333333329,75.546875,76.479166666666671],[53.833333333333336,54.770833333333336,55.708333333333336,56.645833333333336,57.583333333333329,58.520833333333336,59.458333333333336,60.395833333333329,61.333333333333336,62.270833333333336,63.208333333333336,64.145833333333329,65.083333333333329,66.020833333333329,66.958333333333329,67.895833333333329,68.833333333333329,69.770833333333329,70.708333333333329,71.645833333333329,72.583333333333329,73.520833333333329,74.458333333333329,75.395833333333314,76.333333333333329],[53.5625,54.505208333333336,55.447916666666664,56.390625,57.333333333333329,58.276041666666664,59.21875,60.161458333333329,61.104166666666664,62.046875,62.989583333333336,63.932291666666664,64.875,65.817708333333329,66.760416666666671,67.703125,68.645833333333329,69.588541666666671,70.53125,71.473958333333329,72.416666666666671,73.359375,74.302083333333329,75.244791666666657,76.1875],[53.291666666666664,54.239583333333336,55.187499999999993,56.135416666666664,57.083333333333329,58.031249999999993,58.979166666666664,59.927083333333329,60.874999999999993,61.822916666666664,62.770833333333336,63.718749999999993,64.666666666666671,65.614583333333329,66.562500000000014,67.510416666666671,68.458333333333329,69.406250000000014,70.354166666666671,71.302083333333329,72.250000000000014,73.197916666666671,74.145833333333329,75.09375,76.041666666666671],[53.020833333333336,53.973958333333336,54.927083333333336,55.880208333333336,56.833333333333329,57.786458333333336,58.739583333333336,59.692708333333329,60.645833333333336,61.598958333333336,62.552083333333336,63.505208333333336,64.458333333333329,65.411458333333329,66.364583333333329,67.317708333333329,68.270833333333329,69.223958333333329,70.177083333333329,71.130208333333329,72.083333333333329,73.036458333333329,73.989583333333329,74.942708333333314,75.895833333333329],[52.75,53.708333333333336,54.666666666666664,55.625,56.583333333333329,57.541666666666664,58.5,59.458333333333329,60.416666666666664,61.375,62.333333333333336,63.291666666666664,64.25,65.208333333333329,66.166666666666671,67.125,68.083333333333329,69.041666666666671,70,70.958333333333329,71.916666666666671,72.875,73.833333333333329,74.791666666666657,75.75],[52.479166666666664,53.442708333333336,54.406249999999993,55.369791666666664,56.333333333333329,57.296874999999993,58.260416666666664,59.223958333333329,60.187499999999993,61.151041666666664,62.114583333333336,63.078124999999993,64.041666666666671,65.005208333333329,65.968750000000014,66.932291666666671,67.895833333333329,68.859375000000014,69.822916666666671,70.786458333333329,71.750000000000014,72.713541666666671,73.677083333333329,74.640625,75.604166666666671],[52.208333333333336,53.177083333333336,54.145833333333336,55.114583333333336,56.083333333333329,57.052083333333336,58.020833333333336,58.989583333333329,59.958333333333336,60.927083333333336,61.895833333333336,62.864583333333336,63.833333333333336,64.802083333333329,65.770833333333329,66.739583333333329,67.708333333333329,68.677083333333329,69.645833333333329,70.614583333333329,71.583333333333329,72.552083333333329,73.520833333333329,74.489583333333314,75.458333333333329],[51.9375,52.911458333333336,53.885416666666664,54.859375,55.833333333333329,56.807291666666664,57.78125,58.755208333333329,59.729166666666664,60.703125,61.677083333333336,62.651041666666664,63.625,64.598958333333329,65.572916666666671,66.546875,67.520833333333329,68.494791666666671,69.46875,70.442708333333329,71.416666666666671,72.390625,73.364583333333329,74.338541666666657,75.3125],[51.666666666666664,52.645833333333336,53.624999999999993,54.604166666666664,55.583333333333329,56.562499999999993,57.541666666666664,58.520833333333329,59.499999999999993,60.479166666666664,61.458333333333336,62.437499999999993,63.416666666666664,64.395833333333329,65.375000000000014,66.354166666666671,67.333333333333329,68.312500000000014,69.291666666666671,70.270833333333329,71.250000000000014,72.229166666666671,73.208333333333329,74.1875,75.166666666666671],[51.395833333333336,52.380208333333336,53.364583333333336,54.348958333333336,55.333333333333329,56.317708333333336,57.302083333333336,58.286458333333329,59.270833333333336,60.255208333333336,61.239583333333336,62.223958333333336,63.208333333333336,64.192708333333329,65.177083333333329,66.161458333333329,67.145833333333329,68.130208333333329,69.114583333333329,70.098958333333329,71.083333333333329,72.067708333333329,73.052083333333329,74.036458333333314,75.020833333333329],[51.125,52.114583333333336,53.104166666666664,54.09375,55.083333333333329,56.072916666666664,57.0625,58.052083333333329,59.041666666666664,60.03125,61.020833333333336,62.010416666666664,63,63.989583333333329,64.979166666666671,65.96875,66.958333333333329,67.947916666666671,68.9375,69.927083333333329,70.916666666666671,71.90625,72.895833333333329,73.885416666666657,74.875],[50.854166666666664,51.848958333333336,52.843749999999993,53.838541666666664,54.833333333333329,55.828124999999993,56.822916666666664,57.817708333333329,58.812499999999993,59.807291666666664,60.802083333333336,61.796874999999993,62.791666666666664,63.786458333333329,64.781250000000014,65.776041666666671,66.770833333333329,67.765625000000014,68.760416666666671,69.755208333333329,70.750000000000014,71.744791666666671,72.739583333333329,73.734375,74.729166666666671],[50.583333333333336,51.583333333333336,52.583333333333336,53.583333333333336,54.583333333333329,55.583333333333336,56.583333333333336,57.583333333333329,58.583333333333336,59.583333333333336,60.583333333333336,61.583333333333336,62.583333333333336,63.583333333333329,64.583333333333329,65.583333333333329,66.583333333333329,67.583333333333329,68.583333333333329,69.583333333333329,70.583333333333329,71.583333333333329,72.583333333333329,73.583333333333314,74.583333333333329],[50.3125,51.317708333333336,52.322916666666664,53.328125,54.333333333333329,55.338541666666664,56.34375,57.348958333333329,58.354166666666664,59.359375,60.364583333333336,61.369791666666664,62.375,63.380208333333329,64.385416666666671,65.390625,66.395833333333329,67.401041666666671,68.40625,69.411458333333329,70.416666666666671,71.421875,72.427083333333329,73.432291666666657,74.4375],[50.041666666666664,51.052083333333336,52.062499999999993,53.072916666666664,54.083333333333329,55.093749999999993,56.104166666666664,57.114583333333329,58.124999999999993,59.135416666666664,60.145833333333336,61.156249999999993,62.166666666666664,63.177083333333329,64.187500000000014,65.197916666666671,66.208333333333329,67.218750000000014,68.229166666666671,69.239583333333329,70.250000000000014,71.260416666666671,72.270833333333329,73.28125,74.291666666666671],[49.770833333333336,50.786458333333336,51.802083333333336,52.817708333333336,53.833333333333329,54.848958333333336,55.864583333333336,56.880208333333329,57.895833333333336,58.911458333333336,59.927083333333336,60.942708333333336,61.958333333333336,62.973958333333329,63.989583333333343,65.005208333333329,66.020833333333329,67.036458333333329,68.052083333333329,69.067708333333329,70.083333333333329,71.098958333333329,72.114583333333329,73.130208333333314,74.145833333333329],[49.5,50.520833333333336,51.541666666666664,52.5625,53.583333333333329,54.604166666666664,55.625,56.645833333333329,57.666666666666664,58.6875,59.708333333333336,60.729166666666664,61.75,62.770833333333329,63.791666666666671,64.8125,65.833333333333329,66.854166666666671,67.875,68.895833333333329,69.916666666666671,70.9375,71.958333333333329,72.979166666666657,74]],"type":"surface","x":[-1,-0.91666666666666663,-0.83333333333333337,-0.75,-0.66666666666666674,-0.58333333333333337,-0.5,-0.41666666666666674,-0.33333333333333337,-0.25,-0.16666666666666674,-0.08333333333333337,0,0.083333333333333259,0.16666666666666652,0.25,0.33333333333333326,0.41666666666666652,0.5,0.58333333333333326,0.66666666666666652,0.75,0.83333333333333326,0.91666666666666652,1],"y":[-1,-0.91666666666666663,-0.83333333333333337,-0.75,-0.66666666666666674,-0.58333333333333337,-0.5,-0.41666666666666674,-0.33333333333333337,-0.25,-0.16666666666666674,-0.08333333333333337,0,0.083333333333333259,0.16666666666666652,0.25,0.33333333333333326,0.41666666666666652,0.5,0.58333333333333326,0.66666666666666652,0.75,0.83333333333333326,0.91666666666666652,1],"colorscale":"Viridis","opacity":0.90000000000000002,"contours":{"z":{"show":true,"usecolormap":true,"project":{"z":true}}},"colorbar":{"title":"Produção","len":0.59999999999999998},"hovertemplate":"Temperatura = %{x:.2f}<br>Concentração = %{y:.2f}<br>Produção = %{z:.2f}<extra><\/extra>","inherit":true},"1bd6625aedb1f.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,-1,1,1],"y":[-1,1,-1,1],"z":[56,49.5,77.5,74],"type":"scatter3d","mode":"markers","name":"Médias de célula","marker":{"size":5,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":400,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"Temperatura"},"yaxis":{"title":"Concentração"},"zaxis":{"title":"Produção"},"camera":{"eye":{"x":1.6000000000000001,"y":-1.6000000000000001,"z":1}}},"legend":{"orientation":"h","y":-0.02,"yanchor":"top"},"hovermode":"closest","showlegend":false},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false},"data":[{"colorbar":{"title":"Produção","ticklen":2,"len":0.59999999999999998,"lenmode":"fraction","y":1,"yanchor":"top"},"colorscale":"Viridis","showscale":true,"z":[[56,56.895833333333336,57.791666666666664,58.6875,59.583333333333329,60.479166666666664,61.375,62.270833333333329,63.166666666666664,64.0625,64.958333333333343,65.854166666666657,66.75,67.645833333333329,68.541666666666671,69.4375,70.333333333333329,71.229166666666671,72.125,73.020833333333329,73.916666666666671,74.8125,75.708333333333329,76.604166666666657,77.5],[55.729166666666664,56.630208333333336,57.531249999999993,58.432291666666664,59.333333333333329,60.234374999999993,61.135416666666664,62.036458333333329,62.937499999999993,63.838541666666664,64.739583333333329,65.640625,66.541666666666671,67.442708333333329,68.343750000000014,69.244791666666671,70.145833333333329,71.046875000000014,71.947916666666671,72.848958333333329,73.750000000000014,74.651041666666671,75.552083333333329,76.453125,77.354166666666671],[55.458333333333336,56.364583333333336,57.270833333333336,58.177083333333336,59.083333333333329,59.989583333333336,60.895833333333336,61.802083333333329,62.708333333333336,63.614583333333336,64.520833333333343,65.427083333333329,66.333333333333329,67.239583333333329,68.145833333333329,69.052083333333329,69.958333333333329,70.864583333333329,71.770833333333329,72.677083333333329,73.583333333333329,74.489583333333329,75.395833333333329,76.302083333333314,77.208333333333329],[55.1875,56.098958333333336,57.010416666666664,57.921875,58.833333333333329,59.744791666666664,60.65625,61.567708333333329,62.479166666666664,63.390625,64.302083333333343,65.213541666666657,66.125,67.036458333333329,67.947916666666671,68.859375,69.770833333333329,70.682291666666671,71.59375,72.505208333333329,73.416666666666671,74.328125,75.239583333333329,76.151041666666657,77.0625],[54.916666666666664,55.833333333333336,56.749999999999993,57.666666666666664,58.583333333333329,59.499999999999993,60.416666666666664,61.333333333333329,62.249999999999993,63.166666666666664,64.083333333333329,65,65.916666666666671,66.833333333333329,67.750000000000014,68.666666666666671,69.583333333333329,70.500000000000014,71.416666666666671,72.333333333333329,73.250000000000014,74.166666666666671,75.083333333333329,76,76.916666666666671],[54.645833333333336,55.567708333333336,56.489583333333336,57.411458333333336,58.333333333333329,59.255208333333336,60.177083333333336,61.098958333333329,62.020833333333336,62.942708333333336,63.864583333333336,64.786458333333329,65.708333333333329,66.630208333333329,67.552083333333329,68.473958333333329,69.395833333333329,70.317708333333329,71.239583333333329,72.161458333333329,73.083333333333329,74.005208333333329,74.927083333333329,75.848958333333314,76.770833333333329],[54.375,55.302083333333336,56.229166666666664,57.15625,58.083333333333329,59.010416666666664,59.9375,60.864583333333329,61.791666666666664,62.71875,63.645833333333336,64.572916666666657,65.5,66.427083333333329,67.354166666666671,68.28125,69.208333333333329,70.135416666666671,71.0625,71.989583333333329,72.916666666666671,73.84375,74.770833333333329,75.697916666666657,76.625],[54.104166666666664,55.036458333333336,55.968749999999993,56.901041666666664,57.833333333333329,58.765624999999993,59.697916666666664,60.630208333333329,61.562499999999993,62.494791666666664,63.427083333333336,64.359375,65.291666666666671,66.223958333333329,67.156250000000014,68.088541666666671,69.020833333333329,69.953125000000014,70.885416666666671,71.817708333333329,72.750000000000014,73.682291666666671,74.614583333333329,75.546875,76.479166666666671],[53.833333333333336,54.770833333333336,55.708333333333336,56.645833333333336,57.583333333333329,58.520833333333336,59.458333333333336,60.395833333333329,61.333333333333336,62.270833333333336,63.208333333333336,64.145833333333329,65.083333333333329,66.020833333333329,66.958333333333329,67.895833333333329,68.833333333333329,69.770833333333329,70.708333333333329,71.645833333333329,72.583333333333329,73.520833333333329,74.458333333333329,75.395833333333314,76.333333333333329],[53.5625,54.505208333333336,55.447916666666664,56.390625,57.333333333333329,58.276041666666664,59.21875,60.161458333333329,61.104166666666664,62.046875,62.989583333333336,63.932291666666664,64.875,65.817708333333329,66.760416666666671,67.703125,68.645833333333329,69.588541666666671,70.53125,71.473958333333329,72.416666666666671,73.359375,74.302083333333329,75.244791666666657,76.1875],[53.291666666666664,54.239583333333336,55.187499999999993,56.135416666666664,57.083333333333329,58.031249999999993,58.979166666666664,59.927083333333329,60.874999999999993,61.822916666666664,62.770833333333336,63.718749999999993,64.666666666666671,65.614583333333329,66.562500000000014,67.510416666666671,68.458333333333329,69.406250000000014,70.354166666666671,71.302083333333329,72.250000000000014,73.197916666666671,74.145833333333329,75.09375,76.041666666666671],[53.020833333333336,53.973958333333336,54.927083333333336,55.880208333333336,56.833333333333329,57.786458333333336,58.739583333333336,59.692708333333329,60.645833333333336,61.598958333333336,62.552083333333336,63.505208333333336,64.458333333333329,65.411458333333329,66.364583333333329,67.317708333333329,68.270833333333329,69.223958333333329,70.177083333333329,71.130208333333329,72.083333333333329,73.036458333333329,73.989583333333329,74.942708333333314,75.895833333333329],[52.75,53.708333333333336,54.666666666666664,55.625,56.583333333333329,57.541666666666664,58.5,59.458333333333329,60.416666666666664,61.375,62.333333333333336,63.291666666666664,64.25,65.208333333333329,66.166666666666671,67.125,68.083333333333329,69.041666666666671,70,70.958333333333329,71.916666666666671,72.875,73.833333333333329,74.791666666666657,75.75],[52.479166666666664,53.442708333333336,54.406249999999993,55.369791666666664,56.333333333333329,57.296874999999993,58.260416666666664,59.223958333333329,60.187499999999993,61.151041666666664,62.114583333333336,63.078124999999993,64.041666666666671,65.005208333333329,65.968750000000014,66.932291666666671,67.895833333333329,68.859375000000014,69.822916666666671,70.786458333333329,71.750000000000014,72.713541666666671,73.677083333333329,74.640625,75.604166666666671],[52.208333333333336,53.177083333333336,54.145833333333336,55.114583333333336,56.083333333333329,57.052083333333336,58.020833333333336,58.989583333333329,59.958333333333336,60.927083333333336,61.895833333333336,62.864583333333336,63.833333333333336,64.802083333333329,65.770833333333329,66.739583333333329,67.708333333333329,68.677083333333329,69.645833333333329,70.614583333333329,71.583333333333329,72.552083333333329,73.520833333333329,74.489583333333314,75.458333333333329],[51.9375,52.911458333333336,53.885416666666664,54.859375,55.833333333333329,56.807291666666664,57.78125,58.755208333333329,59.729166666666664,60.703125,61.677083333333336,62.651041666666664,63.625,64.598958333333329,65.572916666666671,66.546875,67.520833333333329,68.494791666666671,69.46875,70.442708333333329,71.416666666666671,72.390625,73.364583333333329,74.338541666666657,75.3125],[51.666666666666664,52.645833333333336,53.624999999999993,54.604166666666664,55.583333333333329,56.562499999999993,57.541666666666664,58.520833333333329,59.499999999999993,60.479166666666664,61.458333333333336,62.437499999999993,63.416666666666664,64.395833333333329,65.375000000000014,66.354166666666671,67.333333333333329,68.312500000000014,69.291666666666671,70.270833333333329,71.250000000000014,72.229166666666671,73.208333333333329,74.1875,75.166666666666671],[51.395833333333336,52.380208333333336,53.364583333333336,54.348958333333336,55.333333333333329,56.317708333333336,57.302083333333336,58.286458333333329,59.270833333333336,60.255208333333336,61.239583333333336,62.223958333333336,63.208333333333336,64.192708333333329,65.177083333333329,66.161458333333329,67.145833333333329,68.130208333333329,69.114583333333329,70.098958333333329,71.083333333333329,72.067708333333329,73.052083333333329,74.036458333333314,75.020833333333329],[51.125,52.114583333333336,53.104166666666664,54.09375,55.083333333333329,56.072916666666664,57.0625,58.052083333333329,59.041666666666664,60.03125,61.020833333333336,62.010416666666664,63,63.989583333333329,64.979166666666671,65.96875,66.958333333333329,67.947916666666671,68.9375,69.927083333333329,70.916666666666671,71.90625,72.895833333333329,73.885416666666657,74.875],[50.854166666666664,51.848958333333336,52.843749999999993,53.838541666666664,54.833333333333329,55.828124999999993,56.822916666666664,57.817708333333329,58.812499999999993,59.807291666666664,60.802083333333336,61.796874999999993,62.791666666666664,63.786458333333329,64.781250000000014,65.776041666666671,66.770833333333329,67.765625000000014,68.760416666666671,69.755208333333329,70.750000000000014,71.744791666666671,72.739583333333329,73.734375,74.729166666666671],[50.583333333333336,51.583333333333336,52.583333333333336,53.583333333333336,54.583333333333329,55.583333333333336,56.583333333333336,57.583333333333329,58.583333333333336,59.583333333333336,60.583333333333336,61.583333333333336,62.583333333333336,63.583333333333329,64.583333333333329,65.583333333333329,66.583333333333329,67.583333333333329,68.583333333333329,69.583333333333329,70.583333333333329,71.583333333333329,72.583333333333329,73.583333333333314,74.583333333333329],[50.3125,51.317708333333336,52.322916666666664,53.328125,54.333333333333329,55.338541666666664,56.34375,57.348958333333329,58.354166666666664,59.359375,60.364583333333336,61.369791666666664,62.375,63.380208333333329,64.385416666666671,65.390625,66.395833333333329,67.401041666666671,68.40625,69.411458333333329,70.416666666666671,71.421875,72.427083333333329,73.432291666666657,74.4375],[50.041666666666664,51.052083333333336,52.062499999999993,53.072916666666664,54.083333333333329,55.093749999999993,56.104166666666664,57.114583333333329,58.124999999999993,59.135416666666664,60.145833333333336,61.156249999999993,62.166666666666664,63.177083333333329,64.187500000000014,65.197916666666671,66.208333333333329,67.218750000000014,68.229166666666671,69.239583333333329,70.250000000000014,71.260416666666671,72.270833333333329,73.28125,74.291666666666671],[49.770833333333336,50.786458333333336,51.802083333333336,52.817708333333336,53.833333333333329,54.848958333333336,55.864583333333336,56.880208333333329,57.895833333333336,58.911458333333336,59.927083333333336,60.942708333333336,61.958333333333336,62.973958333333329,63.989583333333343,65.005208333333329,66.020833333333329,67.036458333333329,68.052083333333329,69.067708333333329,70.083333333333329,71.098958333333329,72.114583333333329,73.130208333333314,74.145833333333329],[49.5,50.520833333333336,51.541666666666664,52.5625,53.583333333333329,54.604166666666664,55.625,56.645833333333329,57.666666666666664,58.6875,59.708333333333336,60.729166666666664,61.75,62.770833333333329,63.791666666666671,64.8125,65.833333333333329,66.854166666666671,67.875,68.895833333333329,69.916666666666671,70.9375,71.958333333333329,72.979166666666657,74]],"type":"surface","x":[-1,-0.91666666666666663,-0.83333333333333337,-0.75,-0.66666666666666674,-0.58333333333333337,-0.5,-0.41666666666666674,-0.33333333333333337,-0.25,-0.16666666666666674,-0.08333333333333337,0,0.083333333333333259,0.16666666666666652,0.25,0.33333333333333326,0.41666666666666652,0.5,0.58333333333333326,0.66666666666666652,0.75,0.83333333333333326,0.91666666666666652,1],"y":[-1,-0.91666666666666663,-0.83333333333333337,-0.75,-0.66666666666666674,-0.58333333333333337,-0.5,-0.41666666666666674,-0.33333333333333337,-0.25,-0.16666666666666674,-0.08333333333333337,0,0.083333333333333259,0.16666666666666652,0.25,0.33333333333333326,0.41666666666666652,0.5,0.58333333333333326,0.66666666666666652,0.75,0.83333333333333326,0.91666666666666652,1],"opacity":0.90000000000000002,"contours":{"z":{"show":true,"usecolormap":true,"project":{"z":true}}},"hovertemplate":"Temperatura = %{x:.2f}<br>Concentração = %{y:.2f}<br>Produção = %{z:.2f}<extra><\/extra>","frame":null},{"x":[-1,-1,1,1],"y":[-1,1,-1,1],"z":[56,49.5,77.5,74],"type":"scatter3d","mode":"markers","name":"Médias de célula","marker":{"color":"#1f6fb2","size":5,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c5-superficie-tc)Superfície ajustada da produção em função da temperatura e da concentração (codificados em ±1), com as médias de célula: sem interação, a superfície é quase um plano.</p>
</div>

Compare com a figura anterior: aqui as bordas $C=-1$ e $C=+1$ são **paralelas** (coeficiente $T{:}C$ = 0,75). Subir a temperatura ganha o mesmo em qualquer concentração. Plano = aditividade; torção = interação.

#### Conclusões do experimento químico



1. **Concentração:** passar de 20% para 40% **reduz** a produção em cerca de 5 unidades (IC 95%: [-8,3; -1,7]), sem evidência de interação com os outros fatores — o único efeito que se lê **sozinho**.

2. **Temperatura e catalisador não se interpretam separadamente** ($TK$ = 10): com o catalisador A, subir a temperatura ganha 13 unidades; com o B, 33. O "efeito principal" 23 é só a média dessas duas situações.

3. **Decisão:** a melhor combinação observada é 180 °C, 20%, catalisador B (83). O catalisador B só vale a pena **a 180 °C** — a 160 °C ele é pior que o A.

Nenhuma dessas três frases sairia de um experimento OFAT: o 2 viria de mudar $T$ com o catalisador "padrão", e a conclusão sobre $T$ dependeria de qual catalisador estava na bancada naquele dia.

### Extração de composto volátil: um $3^3$ com duas injeções {#fatorial-extracao}

#### Contexto e pergunta

**Cenário:** recuperação (fração recuperada, 0 a 1) de um composto volátil numa extração de laboratório. Três fatores de configuração, **3 níveis cada** (codificados 0, 1, 2 para viscosidade e salinidade; 1, 2, 3 para tempo):

- **viscosidade** do solvente ($A$), **salinidade** da solução ($B$), **tempo** de extração ($C$);
- $3^3 = 27$ combinações × 2 injeções = $N = 54$ corridas.

**Pergunta causal:** como cada fator muda a recuperação esperada, e o efeito de um depende dos outros?

Estruturalmente é o mesmo desenho de um teste A/B/n online com três fatores de 3 níveis (cor do botão × layout × CTA): $A\times B\times C$ completo, com a combinação de cada unidade sorteada.

#### Os dados: a planilha do experimento

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Viscosidade </th>
   <th style="text-align:center;"> Salinidade </th>
   <th style="text-align:center;"> Tempo 1 </th>
   <th style="text-align:center;"> Tempo 2 </th>
   <th style="text-align:center;"> Tempo 3 </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 0,666 / 0,654 </td>
   <td style="text-align:center;"> 0,675 / 0,681 </td>
   <td style="text-align:center;"> 0,692 / 0,732 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 0,709 / 0,714 </td>
   <td style="text-align:center;"> 0,725 / 0,724 </td>
   <td style="text-align:center;"> 0,779 / 0,743 </td>
  </tr>
  <tr>
   <td style="text-align:center;border-bottom: 2px solid #888;"> 0 </td>
   <td style="text-align:center;border-bottom: 2px solid #888;"> 2 </td>
   <td style="text-align:center;border-bottom: 2px solid #888;"> 0,596 / 0,584 </td>
   <td style="text-align:center;border-bottom: 2px solid #888;"> 0,742 / 0,758 </td>
   <td style="text-align:center;border-bottom: 2px solid #888;"> 0,823 / 0,814 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 0,794 / 0,413 </td>
   <td style="text-align:center;"> 0,449 / 0,463 </td>
   <td style="text-align:center;"> 0,436 / 0,665 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 0,482 / 0,508 </td>
   <td style="text-align:center;"> 0,673 / 0,401 </td>
   <td style="text-align:center;"> 0,616 / 0,607 </td>
  </tr>
  <tr>
   <td style="text-align:center;border-bottom: 2px solid #888;"> 1 </td>
   <td style="text-align:center;border-bottom: 2px solid #888;"> 2 </td>
   <td style="text-align:center;border-bottom: 2px solid #888;"> 0,626 / 0,493 </td>
   <td style="text-align:center;border-bottom: 2px solid #888;"> 0,811 / 0,695 </td>
   <td style="text-align:center;border-bottom: 2px solid #888;"> 0,568 / 0,786 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 0,380 / 0,312 </td>
   <td style="text-align:center;"> 0,317 / 0,449 </td>
   <td style="text-align:center;"> 0,540 / 0,581 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 0,356 / 0,402 </td>
   <td style="text-align:center;"> 0,453 / 0,456 </td>
   <td style="text-align:center;"> 0,464 / 0,483 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 0,524 / 0,553 </td>
   <td style="text-align:center;"> 0,580 / 0,656 </td>
   <td style="text-align:center;"> 0,541 / 0,538 </td>
  </tr>
</tbody>
</table>

Cada célula: as **duas injeções** (I / II) daquela combinação. Já se vê o padrão grosso: as recuperações caem de ~0,7 (viscosidade 0) para ~0,45 (viscosidade 2).

#### As 27 combinações no espaço (gire com o mouse na versão HTML)

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-187c5111072321de7891" style="width:80%;height:400px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-187c5111072321de7891">{"x":{"visdat":{"1bd66dd5135c":["function () ","plotlyVisDat"]},"cur_data":"1bd66dd5135c","attrs":{"1bd66dd5135c":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":"skip","showlegend":false,"inherit":true},"1bd66dd5135c.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,0,1,-1,0,1,-1,0,1,-1,0,1,-1,0,1,-1,0,1,-1,0,1,-1,0,1,-1,0,1],"y":[-1,-1,-1,0,0,0,1,1,1,-1,-1,-1,0,0,0,1,1,1,-1,-1,-1,0,0,0,1,1,1],"z":[-1,-1,-1,-1,-1,-1,-1,-1,-1,0,0,0,0,0,0,0,0,0,1,1,1,1,1,1,1,1,1],"type":"scatter3d","mode":"markers","hovertext":["Viscosidade 0, Salinidade 0, Tempo 1<br><b>recuperação média = 0,660<\/b>","Viscosidade 1, Salinidade 0, Tempo 1<br><b>recuperação média = 0,604<\/b>","Viscosidade 2, Salinidade 0, Tempo 1<br><b>recuperação média = 0,346<\/b>","Viscosidade 0, Salinidade 1, Tempo 1<br><b>recuperação média = 0,711<\/b>","Viscosidade 1, Salinidade 1, Tempo 1<br><b>recuperação média = 0,495<\/b>","Viscosidade 2, Salinidade 1, Tempo 1<br><b>recuperação média = 0,379<\/b>","Viscosidade 0, Salinidade 2, Tempo 1<br><b>recuperação média = 0,590<\/b>","Viscosidade 1, Salinidade 2, Tempo 1<br><b>recuperação média = 0,560<\/b>","Viscosidade 2, Salinidade 2, Tempo 1<br><b>recuperação média = 0,539<\/b>","Viscosidade 0, Salinidade 0, Tempo 2<br><b>recuperação média = 0,678<\/b>","Viscosidade 1, Salinidade 0, Tempo 2<br><b>recuperação média = 0,456<\/b>","Viscosidade 2, Salinidade 0, Tempo 2<br><b>recuperação média = 0,383<\/b>","Viscosidade 0, Salinidade 1, Tempo 2<br><b>recuperação média = 0,724<\/b>","Viscosidade 1, Salinidade 1, Tempo 2<br><b>recuperação média = 0,537<\/b>","Viscosidade 2, Salinidade 1, Tempo 2<br><b>recuperação média = 0,455<\/b>","Viscosidade 0, Salinidade 2, Tempo 2<br><b>recuperação média = 0,750<\/b>","Viscosidade 1, Salinidade 2, Tempo 2<br><b>recuperação média = 0,753<\/b>","Viscosidade 2, Salinidade 2, Tempo 2<br><b>recuperação média = 0,618<\/b>","Viscosidade 0, Salinidade 0, Tempo 3<br><b>recuperação média = 0,712<\/b>","Viscosidade 1, Salinidade 0, Tempo 3<br><b>recuperação média = 0,550<\/b>","Viscosidade 2, Salinidade 0, Tempo 3<br><b>recuperação média = 0,560<\/b>","Viscosidade 0, Salinidade 1, Tempo 3<br><b>recuperação média = 0,761<\/b>","Viscosidade 1, Salinidade 1, Tempo 3<br><b>recuperação média = 0,611<\/b>","Viscosidade 2, Salinidade 1, Tempo 3<br><b>recuperação média = 0,473<\/b>","Viscosidade 0, Salinidade 2, Tempo 3<br><b>recuperação média = 0,819<\/b>","Viscosidade 1, Salinidade 2, Tempo 3<br><b>recuperação média = 0,677<\/b>","Viscosidade 2, Salinidade 2, Tempo 3<br><b>recuperação média = 0,540<\/b>"],"hoverinfo":"text","showlegend":false,"marker":{"size":[15.296805584937591,13.62788237782949,6,16.819124180241165,10.412946900782737,6.9847683520203088,13.235455891686058,12.329172836894434,11.707213877723717,15.840279246879627,9.2519568436640576,7.0884281785487637,17.202665538396442,11.659826528453564,9.2149354770467529,17.972709964036383,18.054156970594455,14.0617727945843,16.842817854876241,12.047810450602919,12.339538819547283,18.288132007615822,13.860376560186165,9.7672942669769416,20,15.80177702559763,11.730907552358788],"color":[0.65995000000000004,0.60360000000000003,0.34604999999999997,0.71134999999999993,0.49504999999999999,0.37929999999999997,0.59035000000000004,0.55974999999999997,0.53875000000000006,0.67830000000000001,0.45584999999999998,0.38280000000000003,0.72429999999999994,0.53715000000000002,0.4546,0.75029999999999997,0.75305,0.61824999999999997,0.71215000000000006,0.55025000000000002,0.56010000000000004,0.76095000000000002,0.61145000000000005,0.47325,0.81875000000000009,0.67700000000000005,0.53954999999999997],"colorscale":"Viridis","showscale":true,"colorbar":{"title":"recuperação","len":0.59999999999999998},"line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":400,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"Viscosidade","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"Salinidade","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"Tempo","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"hovermode":"closest","showlegend":false},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false},"data":[{"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[-1,0,1,-1,0,1,-1,0,1,-1,0,1,-1,0,1,-1,0,1,-1,0,1,-1,0,1,-1,0,1],"y":[-1,-1,-1,0,0,0,1,1,1,-1,-1,-1,0,0,0,1,1,1,-1,-1,-1,0,0,0,1,1,1],"z":[-1,-1,-1,-1,-1,-1,-1,-1,-1,0,0,0,0,0,0,0,0,0,1,1,1,1,1,1,1,1,1],"type":"scatter3d","mode":"markers","hovertext":["Viscosidade 0, Salinidade 0, Tempo 1<br><b>recuperação média = 0,660<\/b>","Viscosidade 1, Salinidade 0, Tempo 1<br><b>recuperação média = 0,604<\/b>","Viscosidade 2, Salinidade 0, Tempo 1<br><b>recuperação média = 0,346<\/b>","Viscosidade 0, Salinidade 1, Tempo 1<br><b>recuperação média = 0,711<\/b>","Viscosidade 1, Salinidade 1, Tempo 1<br><b>recuperação média = 0,495<\/b>","Viscosidade 2, Salinidade 1, Tempo 1<br><b>recuperação média = 0,379<\/b>","Viscosidade 0, Salinidade 2, Tempo 1<br><b>recuperação média = 0,590<\/b>","Viscosidade 1, Salinidade 2, Tempo 1<br><b>recuperação média = 0,560<\/b>","Viscosidade 2, Salinidade 2, Tempo 1<br><b>recuperação média = 0,539<\/b>","Viscosidade 0, Salinidade 0, Tempo 2<br><b>recuperação média = 0,678<\/b>","Viscosidade 1, Salinidade 0, Tempo 2<br><b>recuperação média = 0,456<\/b>","Viscosidade 2, Salinidade 0, Tempo 2<br><b>recuperação média = 0,383<\/b>","Viscosidade 0, Salinidade 1, Tempo 2<br><b>recuperação média = 0,724<\/b>","Viscosidade 1, Salinidade 1, Tempo 2<br><b>recuperação média = 0,537<\/b>","Viscosidade 2, Salinidade 1, Tempo 2<br><b>recuperação média = 0,455<\/b>","Viscosidade 0, Salinidade 2, Tempo 2<br><b>recuperação média = 0,750<\/b>","Viscosidade 1, Salinidade 2, Tempo 2<br><b>recuperação média = 0,753<\/b>","Viscosidade 2, Salinidade 2, Tempo 2<br><b>recuperação média = 0,618<\/b>","Viscosidade 0, Salinidade 0, Tempo 3<br><b>recuperação média = 0,712<\/b>","Viscosidade 1, Salinidade 0, Tempo 3<br><b>recuperação média = 0,550<\/b>","Viscosidade 2, Salinidade 0, Tempo 3<br><b>recuperação média = 0,560<\/b>","Viscosidade 0, Salinidade 1, Tempo 3<br><b>recuperação média = 0,761<\/b>","Viscosidade 1, Salinidade 1, Tempo 3<br><b>recuperação média = 0,611<\/b>","Viscosidade 2, Salinidade 1, Tempo 3<br><b>recuperação média = 0,473<\/b>","Viscosidade 0, Salinidade 2, Tempo 3<br><b>recuperação média = 0,819<\/b>","Viscosidade 1, Salinidade 2, Tempo 3<br><b>recuperação média = 0,677<\/b>","Viscosidade 2, Salinidade 2, Tempo 3<br><b>recuperação média = 0,540<\/b>"],"hoverinfo":["text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text"],"showlegend":false,"marker":{"color":[0.65995000000000004,0.60360000000000003,0.34604999999999997,0.71134999999999993,0.49504999999999999,0.37929999999999997,0.59035000000000004,0.55974999999999997,0.53875000000000006,0.67830000000000001,0.45584999999999998,0.38280000000000003,0.72429999999999994,0.53715000000000002,0.4546,0.75029999999999997,0.75305,0.61824999999999997,0.71215000000000006,0.55025000000000002,0.56010000000000004,0.76095000000000002,0.61145000000000005,0.47325,0.81875000000000009,0.67700000000000005,0.53954999999999997],"size":[15.296805584937591,13.62788237782949,6,16.819124180241165,10.412946900782737,6.9847683520203088,13.235455891686058,12.329172836894434,11.707213877723717,15.840279246879627,9.2519568436640576,7.0884281785487637,17.202665538396442,11.659826528453564,9.2149354770467529,17.972709964036383,18.054156970594455,14.0617727945843,16.842817854876241,12.047810450602919,12.339538819547283,18.288132007615822,13.860376560186165,9.7672942669769416,20,15.80177702559763,11.730907552358788],"colorscale":"Viridis","showscale":true,"colorbar":{"title":"recuperação","len":0.59999999999999998},"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c5-acuosas-3d)As 27 combinações do fatorial 3³ de extração (viscosidade, salinidade e tempo) no espaço, coloridas pela recuperação média.</p>
</div>

Cor e tamanho = recuperação média. **Gire** até ver o eixo da viscosidade de lado: as "camadas" de viscosidade mudam de cor (amarelo → roxo); as de salinidade e tempo mudam pouco. **Passe o mouse** para ler cada média.

#### Exploração: efeitos marginais

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/c5-acuosas-marginais-1.png" alt="Recuperação média (± 1 erro-padrão) em cada nível de viscosidade, salinidade e tempo; cada ponto resume 18 corridas." width="92%" />
<p class="caption">(\#fig:c5-acuosas-marginais)Recuperação média (± 1 erro-padrão) em cada nível de viscosidade, salinidade e tempo; cada ponto resume 18 corridas.</p>
</div>



Média de recuperação em cada nível de cada fator (barras: ± 1 EP, cada ponto resume 18 corridas). Viscosidade: de 0,712 a 0,477 — o maior efeito, decrescente. Salinidade: sobe de 0,550 a 0,650. Tempo: sobe de 0,543 a 0,634. Essas médias só **resumem** o processo se não houver interação, como se vê a seguir.

#### Perfis viscosidade × salinidade em cada tempo

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/c5-acuosas-perfis-1.png" alt="Perfis viscosidade × salinidade da recuperação média em cada nível de tempo: a forma dos perfis muda pouco entre os painéis, sinal de interações fracas." width="100%" />
<p class="caption">(\#fig:c5-acuosas-perfis)Perfis viscosidade × salinidade da recuperação média em cada nível de tempo: a forma dos perfis muda pouco entre os painéis, sinal de interações fracas.</p>
</div>

É a **leitura gráfica da interação tripla**: cada painel é o perfil $A\times B$ num nível de $C$. Se os três painéis mostram o **mesmo padrão** de (não) paralelismo, não há tripla. Aqui as linhas são aproximadamente paralelas e decrescentes em todos os painéis; a salinidade 2 fica um pouco acima, sobretudo em viscosidade 2. Os painéis diferem em detalhes (cruzamentos entre salinidade 0 e 1), da ordem do ruído de duas injeções.

#### O diagrama de Hasse do $3\times3\times3$

<div class="figure" style="text-align: center">
<img src="figuras/hasse/c5-12-axbxc.svg" alt="Diagrama de Hasse do fatorial 3 × 3 × 3 de extração com 2 injeções (N = 54): três efeitos principais com 2 graus de liberdade, três interações duplas com 4, a tripla com 8 e 27 graus de liberdade de erro." width="85%" />
<p class="caption">(\#fig:c5-hasse-axbxc)Diagrama de Hasse do fatorial 3 × 3 × 3 de extração com 2 injeções (N = 54): três efeitos principais com 2 graus de liberdade, três interações duplas com 4, a tripla com 8 e 27 graus de liberdade de erro.</p>
</div>

Três fatores no mesmo nível (cruzados); cada dupla desce exatamente dos **dois** fatores que a compõem; a tripla desce das **três** duplas.

#### Classes → gl no $3^3$

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Termo </th>
   <th style="text-align:center;"> Classes </th>
   <th style="text-align:center;"> Conta </th>
   <th style="text-align:center;"> gl </th>
   <th style="text-align:center;"> Fórmula </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> Média </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Viscosidade </td>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 3 − 1 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> $a-1$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Salinidade </td>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 3 − 1 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> $b-1$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Tempo </td>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 3 − 1 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> $c-1$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Visc.×Sal. </td>
   <td style="text-align:center;"> 9 </td>
   <td style="text-align:center;"> 9 − 1 − 2 − 2 </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> $(a-1)(b-1)$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Visc.×Tempo </td>
   <td style="text-align:center;"> 9 </td>
   <td style="text-align:center;"> 9 − 1 − 2 − 2 </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> $(a-1)(c-1)$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Sal.×Tempo </td>
   <td style="text-align:center;"> 9 </td>
   <td style="text-align:center;"> 9 − 1 − 2 − 2 </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> $(b-1)(c-1)$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Visc.×Sal.×Tempo </td>
   <td style="text-align:center;"> 27 </td>
   <td style="text-align:center;"> 27 − 1 − 2·3 − 4·3 </td>
   <td style="text-align:center;"> 8 </td>
   <td style="text-align:center;"> $(a-1)(b-1)(c-1)$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Erro </td>
   <td style="text-align:center;"> 54 </td>
   <td style="text-align:center;"> 54 − 27 </td>
   <td style="text-align:center;"> 27 </td>
   <td style="text-align:center;"> $abc(r-1)$ </td>
  </tr>
</tbody>
</table>

A tripla distingue 27 células, das quais $1 + 3\cdot2 + 3\cdot4 = 19$ distinções já foram usadas pelos termos acima dela: sobram $8 = (3-1)^3$. O erro: $54 - 27 = 27$ gl. Soma: $1+2+2+2+4+4+4+8+27 = 54 = N$.

#### A ANOVA do fatorial de três fatores


``` r
mod3 <- aov(recuperacao ~ viscosidade * salinidade * tempo, data = acu12)
summary(mod3)
```

```
##                              Df Sum Sq Mean Sq F value   Pr(>F)    
## viscosidade                   2 0.4981 0.24906  34.680 3.47e-08 ***
## salinidade                    2 0.0986 0.04930   6.865  0.00389 ** 
## tempo                         2 0.0751 0.03757   5.231  0.01202 *  
## viscosidade:salinidade        4 0.0388 0.00969   1.350  0.27736    
## viscosidade:tempo             4 0.0048 0.00119   0.166  0.95404    
## salinidade:tempo              4 0.0501 0.01252   1.743  0.16974    
## viscosidade:salinidade:tempo  8 0.0753 0.00941   1.311  0.28001    
## Residuals                    27 0.1939 0.00718                     
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```



#### Lendo a ANOVA de baixo para cima

1. **Tripla** (`viscosidade:salinidade:tempo`, 8 gl): $F$ = 1,31, $p$ = 0,280. A interação V×S **não muda** detectavelmente com o tempo — confirma os painéis parecidos.

2. **Duplas** (4 gl cada): V×S $p$ = 0,277, V×T $p$ = 0,954, S×T $p$ = 0,170. Nenhuma detectada.

3. **Principais** (2 gl cada): viscosidade $F$ = 34,7 ($p$ < 0,001), salinidade $p$ = 0,004, tempo $p$ = 0,012.

Como nada acima foi detectado, os efeitos principais **podem** ser lidos sozinhos: os fatores atuam de forma aproximadamente **aditiva**. Note a ordem lógica: só podemos afirmar aditividade **depois** de testar as interações, nunca antes.

$\hat\sigma = \sqrt{QM_E}$ = 0,085, com 27 gl. Quanto da variação os fatores explicam: $R^2$ = 0,81; só a viscosidade, 48% da SQ total.

#### Quanto pesa cada termo (a SQ como "fatia do bolo")

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/c5-acuosas-sq-1.png" alt="Soma de quadrados de cada termo da ANOVA do 3³ de extração, com a porcentagem da soma de quadrados total e os graus de liberdade: os efeitos principais dominam." width="92%" />
<p class="caption">(\#fig:c5-acuosas-sq)Soma de quadrados de cada termo da ANOVA do 3³ de extração, com a porcentagem da soma de quadrados total e os graus de liberdade: os efeitos principais dominam.</p>
</div>

As interações somam 16% da SQ total, usando 20 gl: em média, cada gl de interação explica **menos** que cada gl de erro faria por acaso. É o padrão de "efeitos esparsos" que justifica, no Capítulo 6, fatoriais sem réplica.

#### Comparações: em que níveis a viscosidade difere?


``` r
mod3_adit <- aov(recuperacao ~ viscosidade + salinidade + tempo, data = acu12)  # modelo aditivo
emm_v <- emmeans(mod3_adit, ~ viscosidade)
pairs(emm_v)
```

```
##  contrast                    estimate     SE df t.ratio p.value
##  viscosidade0 - viscosidade1    0.129 0.0293 47   4.413  0.0002
##  viscosidade0 - viscosidade2    0.235 0.0293 47   8.019 <0.0001
##  viscosidade1 - viscosidade2    0.106 0.0293 47   3.606  0.0021
## 
## Results are averaged over the levels of: salinidade, tempo 
## P value adjustment: tukey method for comparing a family of 3 estimates
```



Com interações não detectadas, usamos o modelo **aditivo** ($QM_E$ = 0,00772 com 47 gl, juntando o erro e as interações). Todas as três diferenças de viscosidade são detectadas: 0→1 perde 0,129, 0→2 perde 0,235, 1→2 perde 0,106 (Tukey, $p$: < 0,001; < 0,001; 0,002).

Juntar as interações ao erro é decisão **declarada antes** ou justificada pelo desenho; feita só porque os $p$ deram altos, inflaria os gl do erro de forma otimista. Aqui ela muda pouco: $QM_E$ do modelo completo era 0,00718.

#### Salinidade e tempo


``` r
pairs(emmeans(mod3_adit, ~ salinidade))
```

```
##  contrast                  estimate     SE df t.ratio p.value
##  salinidade0 - salinidade1  -0.0220 0.0293 47  -0.753  0.7336
##  salinidade0 - salinidade2  -0.0996 0.0293 47  -3.402  0.0039
##  salinidade1 - salinidade2  -0.0776 0.0293 47  -2.649  0.0290
## 
## Results are averaged over the levels of: viscosidade, tempo 
## P value adjustment: tukey method for comparing a family of 3 estimates
```

``` r
pairs(emmeans(mod3_adit, ~ tempo))
```

```
##  contrast        estimate     SE df t.ratio p.value
##  tempo1 - tempo2  -0.0523 0.0293 47  -1.785  0.1857
##  tempo1 - tempo3  -0.0910 0.0293 47  -3.108  0.0088
##  tempo2 - tempo3  -0.0388 0.0293 47  -1.324  0.3894
## 
## Results are averaged over the levels of: viscosidade, salinidade 
## P value adjustment: tukey method for comparing a family of 3 estimates
```



Salinidade: só o nível 2 se separa (2 − 0 = 0,100, $p$ ). Tempo: 3 − 1 = 0,091 ($p$ ); o passo intermediário não é detectado. **Recomendação:** viscosidade 0, salinidade 2, tempo 3 — e, como não há interação, cada escolha pode ser feita **separadamente**.

#### Diagnóstico: resíduos do modelo completo

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/c5-acuosas-diag-1.png" alt="Diagnóstico dos resíduos do modelo completo do 3³ de extração: resíduo contra ajustado (cor = injeção) e gráfico quantil-quantil normal." width="100%" />
<p class="caption">(\#fig:c5-acuosas-diag)Diagnóstico dos resíduos do modelo completo do 3³ de extração: resíduo contra ajustado (cor = injeção) e gráfico quantil-quantil normal.</p>
</div>



Com $r=2$, os dois resíduos de cada célula são **simétricos** ($\pm d/2$): o gráfico é espelhado por construção. Shapiro-Wilk $p$ < 0,001 — há caudas mais pesadas que a normal (alguns pares de injeções muito discrepantes).

#### Diagnóstico: o que fazer com isso

- **Levene com mediana** (o padrão do `car`) **não funciona** com 2 observações por célula: os dois desvios absolutos à mediana são iguais em cada célula, e o teste vira uma "regressão perfeita". Com a média (`center = mean`), $p$ < 0,001.
- A não normalidade vem de **poucas** células com injeções discrepantes. Com 27 gl de erro e desenho balanceado, o teste F é robusto para os efeitos principais grandes (viscosidade tem $p$ < 0,001); os $p$ das interações, perto de 0,2–0,3, mudariam pouco a conclusão.
- O que **vale checar** é o processo: as duas injeções de uma célula vêm de **extrações independentes** ou da mesma amostra? Se forem da mesma, são **subamostragem** (Capítulo 3), o "erro" de 27 gl mede só a variação de injeção, e todos os $F$ estão inflados.


``` r
tab_inj <- summary(aov(recuperacao ~ injecao + viscosidade * salinidade * tempo, data = acu12))[[1]]
tab_inj[trimws(rownames(tab_inj)) == "injecao", ]
```

```
##                              Df    Sum Sq   Mean Sq F value Pr(>F)
## injecao                       1 0.0004553 0.0004553  0.0612 0.8066
```

A ordem de injeção (1ª ou 2ª) não tem efeito sistemático. Isso não responde à pergunta acima — só o protocolo responde.

### Quando a interação tripla é grande: biodiesel {#fatorial-biodiesel}


#### Biodiesel: relação × catalisador em cada temperatura



<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/c5-bio-perfis-1.png" alt="Rendimento do biodiesel por relação metanol:óleo, com uma linha por nível de catalisador, em cada temperatura: o padrão dos perfis se inverte entre as temperaturas, a assinatura de uma interação tripla grande." width="100%" />
<p class="caption">(\#fig:c5-bio-perfis)Rendimento do biodiesel por relação metanol:óleo, com uma linha por nível de catalisador, em cada temperatura: o padrão dos perfis se inverte entre as temperaturas, a assinatura de uma interação tripla grande.</p>
</div>

Rendimento de biodiesel, agente de purificação fixo no nível baixo, 2 réplicas. **Os dois painéis contam histórias opostas:** a temperatura baixa, as linhas se cruzam em "X" (interação forte); a temperatura alta, ficam quase paralelas. A interação relação × catalisador **muda** com a temperatura — isso **é** a interação tripla.

#### A tripla em números

Interação relação × catalisador calculada **dentro** de cada temperatura (½ da diferença entre os efeitos da relação com catalisador alto e baixo):

- temperatura baixa: $AB$ = -14,73;  temperatura alta: $AB$ = 3{,}10.

$$ABC = \tfrac12\left[AB_{C+} - AB_{C-}\right] = \tfrac12\left[3{,}10 - (-14{,}73)\right] = 8{,}91.$$

ANOVA: tripla com $F$ = 13,9 e $p$ = 0,006 — o termo mais forte do experimento, maior que qualquer efeito principal (relação $p$ = 0,033, catalisador $p$ = 0,192, temperatura $p$ = 0,090).

**Consequência:** nenhum efeito principal e nenhuma dupla se lê sozinho. O relatório certo é a tabela das **8 médias de célula** (ou os perfis por temperatura) — o Capítulo 6 retoma com os 4 fatores.

#### O cubo do biodiesel (gire com o mouse na versão HTML)

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-57ee8780ec994f9d1386" style="width:80%;height:400px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-57ee8780ec994f9d1386">{"x":{"visdat":{"1bd665ae88832":["function () ","plotlyVisDat"]},"cur_data":"1bd665ae88832","attrs":{"1bd665ae88832":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":4},"hoverinfo":"skip","showlegend":false,"inherit":true},"1bd665ae88832.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,-1,1,-1,1,-1,1],"y":[-1,-1,1,1,-1,-1,1,1],"z":[-1,-1,-1,-1,1,1,1,1],"type":"scatter3d","mode":"markers+text","text":["(1): 73.5","r: 78.0","k: 91.7","rk: 66.7","t: 83.0","rt: 77.8","kt: 83.2","rkt: 84.3"],"textposition":"top center","textfont":{"size":13},"hovertext":["<b>(1)<\/b><br>Relação = -1, Catalisador = -1, Temperatura = -1<br>média = 73.5 (n = 2)","<b>r<\/b><br>Relação = +1, Catalisador = -1, Temperatura = -1<br>média = 78 (n = 2)","<b>k<\/b><br>Relação = -1, Catalisador = +1, Temperatura = -1<br>média = 91.65 (n = 2)","<b>rk<\/b><br>Relação = +1, Catalisador = +1, Temperatura = -1<br>média = 66.7 (n = 2)","<b>t<\/b><br>Relação = -1, Catalisador = -1, Temperatura = +1<br>média = 82.95 (n = 2)","<b>rt<\/b><br>Relação = +1, Catalisador = -1, Temperatura = +1<br>média = 77.8 (n = 2)","<b>kt<\/b><br>Relação = -1, Catalisador = +1, Temperatura = +1<br>média = 83.25 (n = 2)","<b>rkt<\/b><br>Relação = +1, Catalisador = +1, Temperatura = +1<br>média = 84.3 (n = 2)"],"hoverinfo":"text","showlegend":false,"marker":{"size":11,"color":[73.5,78,91.650000000000006,66.700000000000003,82.950000000000003,77.800000000000011,83.25,84.299999999999997],"colorscale":"Viridis","showscale":true,"colorbar":{"title":"Rendimiento","len":0.59999999999999998},"line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":400,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"Relação","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"Catalisador","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"Temperatura","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"hovermode":"closest","showlegend":false},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false},"data":[{"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":4},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[-1,1,-1,1,-1,1,-1,1],"y":[-1,-1,1,1,-1,-1,1,1],"z":[-1,-1,-1,-1,1,1,1,1],"type":"scatter3d","mode":"markers+text","text":["(1): 73.5","r: 78.0","k: 91.7","rk: 66.7","t: 83.0","rt: 77.8","kt: 83.2","rkt: 84.3"],"textposition":["top center","top center","top center","top center","top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["<b>(1)<\/b><br>Relação = -1, Catalisador = -1, Temperatura = -1<br>média = 73.5 (n = 2)","<b>r<\/b><br>Relação = +1, Catalisador = -1, Temperatura = -1<br>média = 78 (n = 2)","<b>k<\/b><br>Relação = -1, Catalisador = +1, Temperatura = -1<br>média = 91.65 (n = 2)","<b>rk<\/b><br>Relação = +1, Catalisador = +1, Temperatura = -1<br>média = 66.7 (n = 2)","<b>t<\/b><br>Relação = -1, Catalisador = -1, Temperatura = +1<br>média = 82.95 (n = 2)","<b>rt<\/b><br>Relação = +1, Catalisador = -1, Temperatura = +1<br>média = 77.8 (n = 2)","<b>kt<\/b><br>Relação = -1, Catalisador = +1, Temperatura = +1<br>média = 83.25 (n = 2)","<b>rkt<\/b><br>Relação = +1, Catalisador = +1, Temperatura = +1<br>média = 84.3 (n = 2)"],"hoverinfo":["text","text","text","text","text","text","text","text"],"showlegend":false,"marker":{"color":[73.5,78,91.650000000000006,66.700000000000003,82.950000000000003,77.800000000000011,83.25,84.299999999999997],"size":11,"colorscale":"Viridis","showscale":true,"colorbar":{"title":"Rendimiento","len":0.59999999999999998},"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c5-bio-cubo)O 2³ do biodiesel (relação, catalisador e temperatura) como cubo interativo, com o rendimento médio em cada vértice.</p>
</div>

Gire e compare a face **Temperatura = −1** (de baixo) com a de cima. Embaixo, os vértices de maior rendimento estão em diagonal (k: 91,7; r: 78,0) — padrão de "X"; em cima, os quatro vértices ficam entre 77,8 e 84,3, sem o "X". Os dois tetraedros da interação tripla (Seção \@ref(cubo-quimico)) são exatamente essa alternância.

## Controlado × não controlado: fatores que andam juntos {#cnc-cap5}

Um fatorial é, antes de tudo, uma decisão sobre **quais combinações de níveis serão observadas**: o
pesquisador garante que cada nível de $A$ apareça com cada nível de $B$, o mesmo número de vezes.
Nos dados que um processo industrial produz sozinho, isso quase nunca acontece. Os operadores têm
hábitos (usam temperatura alta com o catalisador novo, baixa com o antigo), e as combinações "fora
do hábito" são raras ou inexistentes. O problema não é só de viés, como nos capítulos anteriores:
é de **identificabilidade e precisão** da interação.

**Por que o fatorial balanceado é o melhor possível.** No modelo de médias de célula do $2\times 2$,
a interação é o contraste $\theta = \mu_{11} - \mu_{12} - \mu_{21} + \mu_{22}$, estimado por
$\hat\theta = \bar y_{11} - \bar y_{12} - \bar y_{21} + \bar y_{22}$, com
$$
\text{Var}(\hat\theta) = \sigma^2\left(\frac{1}{n_{11}} + \frac{1}{n_{12}} + \frac{1}{n_{21}} + \frac{1}{n_{22}}\right).
$$
Com o total $N = \sum n_{ij}$ fixo, a desigualdade entre as médias aritmética e harmônica dá
$\sum_{ij} 1/n_{ij} \ge 16/N$, com igualdade se e somente se $n_{ij} = N/4$ para todo $ij$. O
fatorial balanceado **minimiza** a variância da interação entre todas as alocações com o mesmo
número de corridas; qualquer concentração de corridas numa diagonal a aumenta, e uma célula vazia
($n_{ij}=0$) torna $\theta$ **não estimável**: nenhuma combinação linear das observações tem
esperança $\theta$ (Seção \@ref(estimabilidade) do Capítulo 2).

```{=html}
<div class="caixa-aplicacao">
<strong>Aplicação — Processo químico: temperatura × catalisador em 24 corridas</strong><br>
<strong>Planejado:</strong> um fatorial 2×2 com 6 corridas em cada combinação.
<strong>Não controlado:</strong> 24 registros do histórico do processo, em que os operadores
seguiram o hábito com probabilidade p (a fração de corridas "na diagonal": temperatura alta com
catalisador novo ou baixa com antigo). Com p = 50% não há hábito nenhum; com p = 95%, quase toda
corrida segue o hábito. Para cada p, sorteamos 5.000 históricos e registramos (i) se alguma
combinação ficou sem corrida e (ii) quanto a variância da interação aumentou em relação ao fatorial.
</div>
```


``` r
celulas_cap5()       # um histórico típico com p = 85%, ao lado do fatorial planejado
```

```
## # A tibble: 4 × 4
##   Temperatura Catalisador `Planejado (fatorial)` `Registros de processo`
##   <chr>       <chr>                        <dbl>                   <int>
## 1 Baixa       Antigo                           6                       9
## 2 Baixa       Novo                             6                       0
## 3 Alta        Antigo                           6                       2
## 4 Alta        Novo                             6                      13
```


``` r
cnc5 <- cnc_cap5()
cnc5
```

```
## # A tibble: 6 × 4
##   p_diag prop_vazia razao_mediana razao_q90
##    <dbl>      <dbl>         <dbl>     <dbl>
## 1   0.5      0.003           1.12      1.40
## 2   0.6      0.0082          1.15      1.5 
## 3   0.7      0.0424          1.35      2.19
## 4   0.8      0.154           1.8       2.54
## 5   0.9      0.501           2.54      3.28
## 6   0.95     0.794           3.27      3.29
```

<div class="figure" style="text-align: center">
<img src="05-fatoriais_files/figure-html/cnc-cap5-graf-1.png" alt="Históricos de processo com 24 corridas, em função da fração p de corridas que seguem o hábito dos operadores. Esquerda: fração dos históricos em que alguma combinação temperatura × catalisador não tem nenhuma corrida, e a interação não pode ser estimada. Direita: entre os históricos em que ela pode, a variância mediana da interação dividida pela do fatorial planejado (linha tracejada azul = 1). Com p = 90%, metade dos históricos não estima a interação, e a outra metade a estima com 2,5 vezes a variância." width="80%" />
<p class="caption">(\#fig:cnc-cap5-graf)Históricos de processo com 24 corridas, em função da fração p de corridas que seguem o hábito dos operadores. Esquerda: fração dos históricos em que alguma combinação temperatura × catalisador não tem nenhuma corrida, e a interação não pode ser estimada. Direita: entre os históricos em que ela pode, a variância mediana da interação dividida pela do fatorial planejado (linha tracejada azul = 1). Com p = 90%, metade dos históricos não estima a interação, e a outra metade a estima com 2,5 vezes a variância.</p>
</div>

O histórico típico mostrado acima tem uma combinação **sem nenhuma corrida**: ninguém nunca rodou
temperatura baixa com o catalisador novo. Esse banco de dados não diz nada sobre a interação, por
mais corridas que acumule do mesmo jeito; e, como a Seção \@ref(tipos-sq) mostrou, mesmo quando
todas as células têm alguma corrida, o desbalanceamento faz as somas de quadrados de tipo I, II e
III discordarem, porque as colunas de $A$, $B$ e $AB$ deixam de ser ortogonais. Planejar o fatorial
resolve as duas coisas de uma vez. E o sorteio da **ordem** das 24 corridas, que todo fatorial
deve ter, protege contra o que o balanceamento não protege: uma deriva do equipamento ao longo do
dia, que nos registros históricos andaria junto com o hábito dos operadores de cada turno.

```{=html}
<div class="caixa-discussao">
<strong>Para discutir — controlado × não controlado</strong>
<ol>
<li>Com N = 24 corridas, uma célula com só 3 corridas e as outras três com 7 cada, calcule a variância relativa da interação em relação ao fatorial balanceado. Que lição
isso dá para quem "completa" um histórico com poucas corridas novas?</li>
<li>Os operadores usam temperatura alta com o catalisador novo porque acreditam que a combinação
funciona melhor. Por que essa crença, mesmo que correta, impede os dados históricos de confirmá-la?</li>
</ol>
</div>
```

### Outros exemplos de fatores que andam juntos {#cnc-cap5-exemplos}

#### O exemplo químico sem controle

Imagine que, em vez do $2^3$ planejado, tivéssemos o histórico da planta, em que **todo mundo que sobe a temperatura também troca para o catalisador B** (é o "procedimento da casa"):

- só existiriam as células $(160, A)$ e $(180, B)$;
- a diferença observada seria 81,5 − 57,0 = 24,5, atribuída à "temperatura";
- mas ela é $T + K + TK$ juntos: com o catalisador A, a temperatura ganha só 13,0.

Nenhuma análise do histórico separa as três parcelas: as colunas de $T$, $K$ e $TK$ são **a mesma coluna** nesses dados (confundimento completo). O fatorial controla isso **por construção** — e o sorteio da ordem das corridas protege contra o que muda com o tempo (desgaste do reator, lote de reagente).

#### OFAT também é "não controlado" — de outro jeito

O OFAT é um experimento, com sorteio possível dentro de cada etapa. Mas ele **não controla o cruzamento**:

| | Cruzamento dos fatores | Interação estimável? | Leitura causal |
|:--|:-:|:-:|:-:|
| Fatorial completo sorteado | todos os níveis × todos | sim | sim |
| OFAT | só ao longo de eixos | **não** | efeitos condicionais a um nível "padrão" |
| Registros de processo | o que o hábito produziu | só se nenhuma célula ficar vazia (e mal) | não (fatores andam juntos e com confundidores) |

O efeito de $T$ que o OFAT estima é o efeito **condicional** ao nível de referência de $K$ — correto como causal, mas **para aquele $K$**. Na simulação da Seção \@ref(ofat-simulacao), era isso que o fazia parar na crista errada. Fatorial = o único dos três que produz efeitos médios **e** a heterogeneidade deles.

## O fatorial no R {#fatorial-no-r}

#### Construindo X manualmente e conferindo a ortogonalidade


``` r
X1 <- model.matrix(~ riego, data = pep12)[, 2]
X2 <- model.matrix(~ silicio, data = pep12)[, 2]
X12 <- X1 * X2   # coluna de interação, construída à mão

c(cor_A_B  = cor(X1, X2),
  cor_A_AB = cor(X1, X12))
```

```
##   cor_A_B  cor_A_AB 
## 0.0000000 0.3779645
```

Com a **casela de referência** (padrão do R, colunas 0/1), as colunas de efeito principal e de interação **não** são ortogonais (`cor_A_AB` ≠ 0) mesmo num desenho balanceado. Com `contr.sum`, ficam:


``` r
Xs <- model.matrix(~ riego * silicio, pep12, contrasts.arg = list(riego = "contr.sum", silicio = "contr.sum"))
round(crossprod(Xs)[c("riego1", "silicio1"), c("riego1:silicio1", "riego1:silicio2")], 10)
```

```
##          riego1:silicio1 riego1:silicio2
## riego1                 0               0
## silicio1               0               0
```

#### Teste F de modelos encaixados via `anova()`


``` r
mod_reduzido <- aov(altura ~ riego + silicio, data = pep12)
mod_completo <- aov(altura ~ riego * silicio, data = pep12)
anova(mod_reduzido, mod_completo)
```

```
## Analysis of Variance Table
## 
## Model 1: altura ~ riego + silicio
## Model 2: altura ~ riego * silicio
##   Res.Df     RSS Df Sum of Sq      F  Pr(>F)  
## 1     19 1.17702                              
## 2     16 0.78873  3   0.38828 2.6255 0.08605 .
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

O `F` e o `Pr(>F)` da segunda linha são idênticos aos da linha `riego:silicio` da ANOVA padrão —
confirma que o teste de interação **é** exatamente o teste de modelos encaixados da seção do modelo
particionado.

#### Médias, efeitos simples e fatias com `emmeans`


``` r
library(emmeans)
fit <- aov(altura ~ bloque + riego * silicio, data = pep12)

emmeans(fit, ~ silicio)                         # médias marginais (peso igual p/ cada lâmina)
pairs(emmeans(fit, ~ silicio))                  # Tukey entre doses
contrast(emmeans(fit, ~ silicio), "poly")       # tendências linear/quadrática/cúbica
emmeans(fit, ~ riego | silicio) |> pairs()      # efeitos simples: irrigação em cada dose
joint_tests(fit, by = "silicio")                # F por fatia
emmip(fit, riego ~ silicio, CIs = TRUE)         # gráfico de perfil com IC, pronto
```

- `~ A | B` fatia por $B$; `pairs()` compara dentro de cada fatia.
- `emmeans` usa o $QM_E$ e os gl do modelo ajustado — inclusive com bloco.
- Em desenho desbalanceado, as médias de `emmeans` são médias **de células** (peso igual), não médias brutas: são as que correspondem ao efeito principal do Tipo III.

#### Efeitos de um $2^k$ e gráficos 3D


``` r
# efeitos a partir da tabela de sinais (fatores em -1/+1)
X <- model.matrix(~ T * C * K, data = quimico)[, -1]
efeitos <- 2 * colMeans(X * quimico$y)         # = 2 * coef(lm(y ~ T * C * K))[-1]
ep <- sqrt(4 * S2 / nrow(quimico))             # EP comum a todos os efeitos

# gráficos 3D (Livro/planos3d_helpers.R)
source("planos3d_helpers.R")
cubo_fatorial(quimico, fatores = c("T", "C", "K"), resposta = "y",
              nomes = c("Temperatura", "Concentração", "Catalisador"), letras = c("t", "c", "k"))
b <- coef(lm(y ~ T * K, data = quimico))
superficie3d(function(a, k) b[1] + b["T"] * a + b["K"] * k + b["T:K"] * a * k, faixa = c(-1, 1))
```

`cubo_fatorial()` aceita fatores numéricos (−1/+1) ou de dois níveis; `superficie3d()` recebe qualquer função $f(x_1, x_2)$ — aqui o plano torcido do modelo com interação.

#### Tipos de SQ e diagnóstico


``` r
library(car)
# desbalanceado: contrastes soma-zero ANTES do ajuste (exigência do Tipo III)
fit <- lm(tempo ~ layout * desconto, data = dados_ab12,
          contrasts = list(layout = "contr.sum", desconto = "contr.sum"))
anova(fit)                 # Tipo I (depende da ordem!)
Anova(fit, type = 2)       # Tipo II
Anova(fit, type = 3)       # Tipo III

# diagnóstico
plot(fit, which = 1:2)                               # resíduo x ajustado, QQ
shapiro.test(residuals(fit))
leveneTest(tempo ~ layout * desconto, data = dados_ab12, center = mean)  # r pequeno: use a média
```

Com poucas réplicas por célula, os testes formais de pressupostos têm pouco poder: o gráfico vem primeiro, o teste confirma.

## Resumo do capítulo

- Cruzar fatores em um arranjo fatorial detecta **interação** — algo que nenhuma sequência de
  experimentos de um único fator (OFAT) consegue capturar — sem custo adicional de unidades
  experimentais.
- O modelo A×B decompõe a resposta em efeito principal de $A$, efeito principal de $B$ e
  interação $A{\times}B$; a tabela de ANOVA testa as três hipóteses com o mesmo $QM_E$.
- Com três fatores, surgem interações duplas e uma interação **tripla**, que mede se a interação
  entre dois fatores muda com o nível do terceiro.
- Um fatorial em **blocos completos** soma um termo aditivo de bloco ao modelo — útil quando os
  blocos capturam heterogeneidade real; caso contrário, apenas consome graus de liberdade.
- **Controlado × não controlado:** o fatorial controla o cruzamento dos fatores, e
  $\sum_{ij}1/n_{ij}\ge 16/N$ mostra que o balanceamento minimiza a variância da interação. Nos
  registros de processo, os fatores andam juntos, células ficam vazias e a interação deixa de ser
  estimável.

O Capítulo 6 aprofunda o caso especial (e extremamente comum na prática) em que todos os fatores
têm exatamente dois níveis — os fatoriais $2^k$ — e as técnicas específicas para analisá-los sem
repetição, confundi-los em blocos e fracioná-los [@finney1945fractional] quando o número de
fatores é grande demais para rodar o fatorial completo.

