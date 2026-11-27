# Delineamentos com fontes de bloqueio {#blocos}



O princípio do **controle local** foi apresentado na Seção \@ref(tres-aspectos): quando se sabe
de antemão que as unidades experimentais não são homogêneas, agrupá-las em blocos internamente
homogêneos e aleatorizar os tratamentos *dentro* de cada bloco retira uma fonte conhecida de
variação do erro experimental antes mesmo da análise. Este capítulo formaliza essa ideia. Partimos
do caso de **uma única fonte de bloqueio** (o delineamento em blocos completos aleatorizados,
DBCA), tratamos do que fazer quando falta uma observação e de como quantificar o ganho obtido com
a blocagem. Em seguida apresentamos uma alternativa não paramétrica (teste de Friedman) e uma
extensão para quando os blocos são pequenos demais para conter todos os tratamentos (blocos
incompletos balanceados). Terminamos com **duas fontes de bloqueio cruzadas** (quadrado latino) e
**três** (quadrado greco-latino).


```{=html}
<div class="caixa-aviso">
<strong>O que este capítulo controla, e o que não controla</strong><br>
Este capítulo acrescenta ao sorteio uma segunda forma de controle, o <strong>controle local</strong>:
agrupar unidades parecidas segundo uma fonte de variação conhecida (área, sujeito, máquina, linha e
coluna do campo) e equilibrar os tratamentos dentro de cada grupo. O bloco controla o que é
conhecido e registrado; o sorteio dentro do bloco controla todo o resto. Um estudo observacional
pode imitar a primeira forma de controle, ajustando pelo bloco depois da coleta, mas nunca a
segunda. Também não se controlam as interações entre tratamento e bloco, que o modelo supõe
nulas e o teste de Tukey ajuda a verificar.
</div>
```

## O delineamento em blocos completos aleatorizados (DBCA) {#dbca}

### Motivação: o que dá errado sem controle local — fatores confundidos

Antes de descrever o DBCA formalmente, vale entender **o que exatamente ele evita**. Dois fatores
$A$ e $B$ são ditos **completamente confundidos** quando, no delineamento usado, seus efeitos são
matematicamente indistinguíveis — toda vez que $A$ está em um certo nível, $B$ também está, sem
exceção, de modo que nenhuma comparação isola um do outro.

```{=html}
<div class="caixa-aplicacao">
<strong>Aplicação — Ciência de dados: um programa de incentivo mal desenhado</strong><br>
Uma prefeitura lança um programa de incentivo ao comércio local e, por conveniência logística,
implementa-o apenas em bairros de renda alta, usando bairros de renda baixa como "controle" (sem
o programa). Depois de um trimestre, compara o faturamento médio do comércio nos bairros com
programa contra os sem programa.
</div>
```


``` r
set.seed(777)
dados_confundido <- tibble(
  bairro    = c("Boa Viagem", "Casa Forte", "Graças", "Ibura", "Coelhos", "Brasília Teimosa"),
  renda     = factor(rep(c("Alta", "Baixa"), each = 3), levels = c("Alta", "Baixa")),
  programa  = factor(rep(c("Incentivo", "Controle"), each = 3), levels = c("Incentivo", "Controle")),
  # bairros de renda alta já faturam mais, com ou sem programa
  faturamento = c(rnorm(3, 520, 40), rnorm(3, 210, 25))
)
dados_confundido
```

```
## # A tibble: 6 × 4
##   bairro           renda programa  faturamento
##   <chr>            <fct> <fct>           <dbl>
## 1 Boa Viagem       Alta  Incentivo        540.
## 2 Casa Forte       Alta  Incentivo        504.
## 3 Graças           Alta  Incentivo        540.
## 4 Ibura            Baixa Controle         200.
## 5 Coelhos          Baixa Controle         251.
## 6 Brasília Teimosa Baixa Controle         226.
```


``` r
ggplot(dados_confundido, aes(x = programa, y = faturamento, fill = renda)) +
  geom_boxplot(alpha = 0.6, width = 0.5) +
  geom_jitter(width = 0.08, size = 2.6) +
  scale_fill_manual(values = c("#2a78d6", "#eb6834"), name = "Renda do bairro") +
  labs(x = NULL, y = "Faturamento médio (R$ mil)",
       title = "Efeito aparente do programa — ou efeito de renda?") +
  theme_minimal(base_size = 12)
```

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/confundido-plot-1.png" alt="Faturamento médio do comércio nos seis bairros do exemplo, por grupo (programa de incentivo ou controle) e colorido pela renda do bairro. Todos os bairros com o programa são de renda alta e todos os de controle são de renda baixa: programa e renda estão completamente confundidos, e a diferença entre as caixas não pode ser atribuída a nenhum dos dois." width="75%" />
<p class="caption">(\#fig:confundido-plot)Faturamento médio do comércio nos seis bairros do exemplo, por grupo (programa de incentivo ou controle) e colorido pela renda do bairro. Todos os bairros com o programa são de renda alta e todos os de controle são de renda baixa: programa e renda estão completamente confundidos, e a diferença entre as caixas não pode ser atribuída a nenhum dos dois.</p>
</div>

O grupo "Incentivo" fatura visivelmente mais — mas **não há como saber se isso é efeito do
programa, da renda pré-existente do bairro, ou de ambos**, porque `renda` e `programa` variam em
perfeita sincronia nesse delineamento: todo bairro de renda alta recebeu o programa, e nenhum de
renda baixa recebeu. Ajustar `lm(faturamento ~ renda + programa)` sequer é possível de forma
identificável aqui (as duas colunas de $X$ seriam idênticas a menos de uma constante) — o R
reportaria um coeficiente `NA` para uma delas. Isso não é uma falha de estimação, é uma falha de
**delineamento**: nenhuma quantidade de dados adicionais no mesmo esquema resolveria o problema.

O DBCA é, em certo sentido, o oposto desse erro. Ele **não** trava um tratamento a um nível fixo de
uma variável de ruído (o que criaria confusão); ao contrário, ele **agrupa** unidades por essa
variável de ruído em blocos e depois **sorteia** os tratamentos dentro de cada bloco, de modo que
todo tratamento seja observado em todo nível da variável de ruído. Um bairro poderia, por exemplo,
funcionar como bloco geográfico legítimo — desde que a alocação do tratamento dentro dele seja
aleatória, não determinada pela própria característica do bloco. O mapa abaixo, com os bairros do
Recife (RPA — Região Político-Administrativa) coloridos por sua área de planejamento, ilustra a
escala em que uma blocagem geográfica desse tipo é definida: cada RPA agruparia unidades vizinhas,
presumivelmente mais parecidas entre si, dentro das quais os tratamentos seriam então sorteados.


``` r
recife <- st_read("../Aulas2026/assets/Bairros_Recife/bairros-polygon.shp", quiet = TRUE)

ggplot(recife) +
  geom_sf(aes(fill = factor(rpa)), color = "white", linewidth = 0.15) +
  scale_fill_brewer(palette = "Set2", name = "RPA\n(bloco geográfico)") +
  labs(title = "Bairros do Recife agrupados por Região Político-Administrativa",
       subtitle = "Cada RPA poderia servir de bloco geográfico em um DBCA") +
  theme_minimal(base_size = 11) +
  theme(axis.text = element_blank(), panel.grid = element_blank())
```

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/confundido-mapa-1.png" alt="Bairros do Recife coloridos pela Região Político-Administrativa (RPA) a que pertencem. Cada RPA reúne bairros vizinhos e poderia servir de bloco geográfico, dentro do qual os tratamentos seriam sorteados." width="75%" />
<p class="caption">(\#fig:confundido-mapa)Bairros do Recife coloridos pela Região Político-Administrativa (RPA) a que pertencem. Cada RPA reúne bairros vizinhos e poderia servir de bloco geográfico, dentro do qual os tratamentos seriam sorteados.</p>
</div>

Com 94 bairros distribuídos em seis RPAs, um pesquisador que quisesse comparar, por
exemplo, três estratégias de precificação no comércio local poderia blocar por RPA (controlando
diferenças regionais de renda e densidade comercial) e, **dentro de cada RPA**, sortear os bairros
participantes entre as três estratégias — o mesmo princípio do exemplo agrícola que segue, só que
com blocos definidos por geografia urbana em vez de área de viveiro.

### Um campo com gradiente: o que o bloco faz {#dbca-campo}

Antes do modelo, vale ver o problema que o DBCA resolve num caso em que a fonte de heterogeneidade
é visível. A sequência abaixo usa um campo simulado com um gradiente de fertilidade conhecido e
compara, no mesmo material, o sorteio completo do delineamento completamente aleatorizado (DCA,
Capítulo 3) com o sorteio restrito a faixas do campo.

#### Um campo que não é uniforme

Queremos comparar 4 adubos (A, B, C, D) em 24 parcelas. O campo tem um **gradiente de fertilidade**:
mais umidade e matéria orgânica à direita (perto de um córrego, digamos). Ninguém controla o gradiente, mas **todos sabem que ele existe**.

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-campo-grade-1.png" alt="Campo simulado de 12 colunas por 2 linhas de parcelas, colorido pela fertilidade natural de cada posição: um gradiente linear que cresce da esquerda para a direita e que ninguém controla." width="75%" />
<p class="caption">(\#fig:c4-campo-grade)Campo simulado de 12 colunas por 2 linhas de parcelas, colorido pela fertilidade natural de cada posição: um gradiente linear que cresce da esquerda para a direita e que ninguém controla.</p>
</div>

A resposta de uma parcela = efeito do adubo **+ fertilidade natural da posição** + ruído. Se um adubo
cair, por azar, nas parcelas da direita, levará o crédito do córrego.

#### Sorteio completo (DCA) nesse campo

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-campo-dca-1.png" alt="Um sorteio completo (DCA) dos quatro adubos A, B, C e D nas 24 parcelas do campo com gradiente. Os rótulos ficam espalhados sem relação com as faixas, e cada adubo recebe, por acaso, uma fertilidade média diferente." width="75%" />
<p class="caption">(\#fig:c4-campo-dca)Um sorteio completo (DCA) dos quatro adubos A, B, C e D nas 24 parcelas do campo com gradiente. Os rótulos ficam espalhados sem relação com as faixas, e cada adubo recebe, por acaso, uma fertilidade média diferente.</p>
</div>

Fertilidade natural média das parcelas que cada adubo recebeu neste sorteio:
A = 19,3; B = 24,0; C = 27,7; D = 21,0.

O adubo C começou com 8,3 unidades
de fertilidade de vantagem sobre o A **antes de qualquer efeito de adubo**.
O sorteio não é viesado (na média de todos os sorteios a vantagem é zero), mas **neste** sorteio ela
existe e entra inteira no erro e na diferença observada.

#### A solução: blocos perpendiculares ao gradiente

Cortamos o campo em **6 faixas verticais** de 2 colunas (4 parcelas): dentro de cada faixa a
fertilidade quase não varia. Em cada faixa, **sorteamos** A, B, C e D — um de cada.

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-campo-dbca-1.png" alt="O mesmo campo dividido em 6 blocos de 2 colunas (linhas verticais pretas), perpendiculares ao gradiente, com um sorteio independente dos quatro adubos dentro de cada bloco. Cada adubo aparece uma vez em cada faixa de fertilidade." width="75%" />
<p class="caption">(\#fig:c4-campo-dbca)O mesmo campo dividido em 6 blocos de 2 colunas (linhas verticais pretas), perpendiculares ao gradiente, com um sorteio independente dos quatro adubos dentro de cada bloco. Cada adubo aparece uma vez em cada faixa de fertilidade.</p>
</div>

Fertilidade média por adubo agora: A = 22,7; B = 22,3; C = 23,7; D = 23,3 —
a diferença máxima caiu de 8,3 para 1,3.
Cada adubo foi testado **uma vez em cada nível de fertilidade**.

#### Não foi sorte: 5 000 sorteios de cada tipo

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-campo-sorteios-1.png" alt="Distribuição, em 5 000 sorteios de cada tipo, da maior diferença de fertilidade natural média entre os quatro adubos. No sorteio completo (DCA) a diferença costuma ser grande; no sorteio dentro dos blocos (DBCA) ela fica limitada à variação de fertilidade dentro de uma faixa." width="75%" />
<p class="caption">(\#fig:c4-campo-sorteios)Distribuição, em 5 000 sorteios de cada tipo, da maior diferença de fertilidade natural média entre os quatro adubos. No sorteio completo (DCA) a diferença costuma ser grande; no sorteio dentro dos blocos (DBCA) ela fica limitada à variação de fertilidade dentro de uma faixa.</p>
</div>

No DCA, a maior diferença de fertilidade entre adubos tem mediana 5,7 e passa
de 5 unidades em 60% dos sorteios. No DBCA, ela nunca passa de
2,0: só sobra a diferença **dentro** da faixa (uma coluna = 2 unidades).

#### Por que funciona: o bloco se cancela na comparação

Modelo de trabalho: $y_{ij} = \mu + \tau_i + \beta_j + \varepsilon_{ij}$, com o adubo $i$ aparecendo **uma vez** em cada bloco $j=1,\dots,b$.

A média do adubo $i$ é

$$\bar y_{i\cdot} = \mu + \tau_i + \frac{1}{b}\sum_{j=1}^b \beta_j + \bar\varepsilon_{i\cdot}$$

O termo $\frac1b\sum_j\beta_j$ é **o mesmo para todos os adubos** (todos passaram por todos os blocos). Na diferença ele desaparece:

$$\bar y_{i\cdot}-\bar y_{i'\cdot} = (\tau_i-\tau_{i'}) + (\bar\varepsilon_{i\cdot}-\bar\varepsilon_{i'\cdot}), \qquad \mathrm{Var}(\bar y_{i\cdot}-\bar y_{i'\cdot}) = \frac{2\sigma^2}{b}$$

No DCA, cada adubo carrega a média da fertilidade **das suas** parcelas sorteadas, que difere de adubo para adubo; essa diferença não some — vira variância extra. O bloco a remove **por construção**, não por estimação.

### Definição e sorteio {#dbca-definicao}

#### Do controle local ao DBCA

No Capítulo 1 (Seção \@ref(tres-aspectos)) vimos o princípio do **controle local**: agrupar unidades heterogêneas em blocos
homogêneos e sortear tratamentos *dentro* de cada bloco.

Condições para um DBCA com $N = tb$ unidades experimentais (UEs):

1. É possível formar $b$ **blocos** de $t$ UEs cada, **homogêneas dentro** do bloco e **heterogêneas entre** blocos (a heterogeneidade vem de um fator de ruído conhecido).
2. Em cada bloco, os $t$ tratamentos são sorteados entre as $t$ UEs — **um sorteio independente por bloco**.
3. Cada tratamento aparece **exatamente uma vez** por bloco (bloco **completo**).

O modelo resultante, que vamos **deduzir** a seguir:

$$Y_{ij} = \mu + \tau_i + \beta_j + \varepsilon_{ij}, \qquad i=1,\dots,t;\ j=1,\dots,b$$

$\varepsilon_{ij}\sim N(0,\sigma^2)$ independentes. **Sem** interação tratamento × bloco: o
efeito de um tratamento é o mesmo (a menos de erro) em todo bloco.

#### Como se sorteia um DBCA

No DCA (Capítulo 3), um único sorteio distribuía os tratamentos entre **todas** as UEs. No DBCA
há **um sorteio por bloco**: dentro de cada bloco, os $t$ tratamentos são distribuídos ao acaso
entre as $t$ UEs daquele bloco.


``` r
set.seed(9)
plano_dbca <- map_dfr(1:3, function(j)
  tibble(bloco = j, parcela = 1:4, tratamento = sample(c("A", "B", "C", "D"))))
plano_dbca %>% pivot_wider(names_from = parcela, values_from = tratamento, names_prefix = "parcela ")
```

```
## # A tibble: 3 × 5
##   bloco `parcela 1` `parcela 2` `parcela 3` `parcela 4`
##   <int> <chr>       <chr>       <chr>       <chr>      
## 1     1 C           A           B           D          
## 2     2 D           C           A           B          
## 3     3 D           C           B           A
```

Todo tratamento aparece **exatamente uma vez** em cada bloco (bloco completo). O que muda de bloco
para bloco é só a posição. Equivale a rodar $b$ DCAs **sem repetição**, um dentro de cada bloco.

<div class="figure" style="text-align: center">
<img src="../Aulas2026/assets/images/sit4.png" alt="Situação Experimental 4: a mesma lógica de unidade experimental (UE) e unidade amostral da Seção 3.5, agora cruzada com blocos. Dentro de cada Bloco, os três tratamentos são sorteados independentemente entre as UEs daquele bloco; cada UE contém, por sua vez, duas unidades amostrais (vasos) medidas individualmente." width="55%" />
<p class="caption">(\#fig:fig-ue-uo-blocos)Situação Experimental 4: a mesma lógica de unidade experimental (UE) e unidade amostral da Seção 3.5, agora cruzada com blocos. Dentro de cada Bloco, os três tratamentos são sorteados independentemente entre as UEs daquele bloco; cada UE contém, por sua vez, duas unidades amostrais (vasos) medidas individualmente.</p>
</div>

O diagrama retoma as Situações Experimentais 1 e 2 da Seção \@ref(dca-submuestreo), acrescentando
agora a estrutura de blocagem: cada retângulo maior ("Bloco 1", "Bloco 2") é um bloco completo, e o
sorteio dos três tratamentos ocorre **dentro** de cada bloco, de forma independente — Bloco 1
sorteia a ordem Trat. 3, Trat. 1, Trat. 2, enquanto Bloco 2 sorteia Trat. 1, Trat. 3, Trat. 2, uma
permutação diferente, exatamente como a Seção \@ref(dbca) descreve a aleatorização restrita: cada
UE dentro de um bloco tem a mesma chance de receber cada tratamento, mas o sorteio não se estende
entre blocos. Note também que cada UE aqui contém duas unidades amostrais (dois vasos), o que
significa que este desenho combina blocagem **e** subamostragem simultaneamente — um lembrete de que
as duas ideias (Seção \@ref(dca-submuestreo) e esta seção) não são mutuamente exclusivas: é
perfeitamente possível ter um DBCA com subamostragem dentro de cada UE, embora o modelo $Y_{ij} = \mu
+ \tau_i + \beta_j + \varepsilon_{ij}$ apresentado acima descreva o caso mais simples, sem
subamostragem (uma única observação por combinação tratamento-bloco).

### Da população conceitual ao modelo: o sorteio cria o erro {#dbca-populacao}

#### Blocagem é aleatorização restrita

Vale a pena revisitar a blocagem sob a ótica causal potencial-outcomes de Neyman e Rubin
[@neyman1923application; @rubin1974estimating; @imbensrubin2015], já que ela explica *por que* o
DBCA continua produzindo um estimador não viesado do efeito do tratamento, e não apenas *como*
calculá-lo. Para cada unidade $u$ e tratamento $i$, existe um resultado potencial $Y_u(i)$ — a
resposta que $u$ *teria* sob o tratamento $i$, quer esse tratamento tenha sido de fato aplicado a
$u$ ou não. O efeito causal médio do tratamento $i$ contra o tratamento $i'$ é
$\mathbb E[Y_u(i)-Y_u(i')]$, tomado sobre a população de unidades.

Em um delineamento completamente aleatorizado (DCA, sem blocos), o sorteio é *completo*: cada unidade tem a mesma probabilidade de receber
cada tratamento, e essa aleatorização garante $\mathbb E[Y_u(i)\mid \text{recebeu }i] =
\mathbb E[Y_u(i)]$ — o grupo que de fato recebeu $i$ é, em expectativa, uma amostra representativa
de como *toda* a população responderia a $i$. No DBCA, o sorteio é **restrito** (ou
*estratificado*): dentro de cada bloco $j$, sorteiam-se os $t$ tratamentos entre as unidades
daquele bloco. Isso ainda é aleatorização — cada unidade dentro do bloco tem a mesma chance de
receber cada tratamento —, só que aplicada separadamente em cada estrato. A analogia com
amostragem estratificada é direta: assim como estimar uma média populacional estratificando por
uma variável correlacionada com a resposta produz um estimador **igualmente não viesado**, mas com
**variância menor** que a amostragem aleatória simples, blocar por uma variável correlacionada com
a resposta produz um estimador do efeito de tratamento igualmente não viesado, mas com erro-padrão
menor — precisamente o ganho que a eficiência relativa, adiante, quantifica. A condição para que a
blocagem *não piore nada* é fraca (basta que o sorteio dentro de cada bloco seja de fato aleatório);
a condição para que ela *ajude* é que os blocos correlacionem com a resposta — se não
correlacionarem, o único custo é gastar $b-1$ graus de liberdade do erro à toa, como veremos no
exemplo do viveiro de pepineiros.

Modelo causal de Neyman-Rubin (Neyman, 1923; Rubin, 1974; Imbens & Rubin, 2015):
$Y_u(i)$ = resultado potencial da unidade $u$ sob tratamento $i$.

- **DCA:** sorteio *completo* entre todas as unidades: $\frac{(tb)!}{(b!)^t}$ alocações possíveis.
- **DBCA:** sorteio *restrito* — dentro de cada bloco, separadamente (aleatorização estratificada): $(t!)^b$ alocações.


``` r
c(DCA = factorial(24) / factorial(6)^4, DBCA = factorial(4)^6)  # t = 4, b = 6 (o campo acima)
```

```
##          DCA         DBCA 
## 2.308743e+12 1.911030e+08
```

O DBCA **proíbe** os sorteios desequilibrados (como o adubo que caiu todo na direita do campo) e mantém só os balanceados por bloco. Ambos são não viesados para o efeito causal médio $\frac1N\sum_u[Y_u(i)-Y_u(i')]$: em cada bloco, a comparação é um DCA sem repetição, não viesado para o efeito **daquele** bloco; como os blocos têm o mesmo tamanho, a média simples dos efeitos por bloco é o efeito da população. A diferença é **variância**: estratificar por uma variável correlacionada com a resposta reduz o erro-padrão, como em amostragem estratificada.

#### A população conceitual de respostas de um DBCA

<div class="figure" style="text-align: center">
<img src="../Aulas2026/assets/images/quadro5Blocos.png" alt="População conceitual de respostas de um DBCA: para cada bloco i e cada unidade experimental j dentro dele, a resposta potencial Y_ijk sob cada tratamento k, com as médias marginais por unidade, por bloco e por tratamento." width="50%" />
<p class="caption">(\#fig:c4-fig-quadro-blocos-09)População conceitual de respostas de um DBCA: para cada bloco i e cada unidade experimental j dentro dele, a resposta potencial Y_ijk sob cada tratamento k, com as médias marginais por unidade, por bloco e por tratamento.</p>
</div>

$Y_{ijk}$ = resultado **potencial** do tratamento $k$ na $j$-ésima UE do bloco $i$ ($i=1,\dots,b$; $j,k=1,\dots,t$).
Antes do sorteio, cada UE tem $t$ respostas potenciais, uma por tratamento: a população conceitual
tem $b\cdot t\cdot t$ valores. O sorteio revela **um** por UE.

#### A estrutura da população conceitual (Hasse)

<div class="figure" style="text-align: center">
<img src="figuras/hasse/c4-09-populacao.svg" alt="Diagrama de Hasse da população conceitual de um DBCA com b = 3 blocos e t = 4 tratamentos (48 respostas potenciais). A unidade experimental está aninhada no bloco; o tratamento é cruzado com bloco e com unidade. Em destaque, o termo Bloco × Tratamento, que a suposição de aditividade anula." width="80%" />
<p class="caption">(\#fig:c4-hasse-populacao-09)Diagrama de Hasse da população conceitual de um DBCA com b = 3 blocos e t = 4 tratamentos (48 respostas potenciais). A unidade experimental está aninhada no bloco; o tratamento é cruzado com bloco e com unidade. Em destaque, o termo Bloco × Tratamento, que a suposição de aditividade anula.</p>
</div>

UE está **aninhada** no bloco (a UE 2 do bloco 1 não tem nada a ver com a UE 2 do bloco 2); tratamento é **cruzado** com bloco e com UE. Gl calculado das classes: $\text{gl}(v)=\text{classes}(v)-\sum_{u\prec v}\text{gl}(u)$ — UE(Bloco): $12-1-2=9=b(t-1)$; Bloco × Tratamento: $12-1-2-3=6$; ε: $48-21=27=b(t-1)^2$. Em dourado, o termo que a aditividade vai anular.

#### Identidade algébrica termo a termo

Cada nó do diagrama vira um termo da decomposição de $Y_{ijk}$ (um ponto no índice = média sobre ele):

$$\begin{aligned} Y_{ijk} = {} & \bar Y_{\cdot\cdot\cdot} + (\bar Y_{i\cdot\cdot}-\bar Y_{\cdot\cdot\cdot}) + (\bar Y_{\cdot\cdot k}-\bar Y_{\cdot\cdot\cdot}) \\ & + (\bar Y_{i\cdot k}-\bar Y_{i\cdot\cdot}-\bar Y_{\cdot\cdot k}+\bar Y_{\cdot\cdot\cdot}) + (\bar Y_{ij\cdot}-\bar Y_{i\cdot\cdot}) \\ & + (Y_{ijk}-\bar Y_{i\cdot k}-\bar Y_{ij\cdot}+\bar Y_{i\cdot\cdot}) \end{aligned}$$

É uma **identidade**: soma e subtrai os mesmos termos, vale sempre, não supõe nada. Elevando ao quadrado e somando sobre a população, os termos são ortogonais e a variação total se reparte em seis pedaços, um por nó do diagrama.

#### Lendo cada termo da identidade

| Termo | Nó do diagrama | Significado |
|:--|:--|:--|
| $\bar Y_{\cdot\cdot\cdot}$ | Média | nível geral |
| $\bar Y_{i\cdot\cdot}-\bar Y_{\cdot\cdot\cdot}$ | Bloco | quanto o bloco $i$ está acima da média |
| $\bar Y_{\cdot\cdot k}-\bar Y_{\cdot\cdot\cdot}$ | Tratamento | efeito médio do tratamento $k$ |
| $\bar Y_{i\cdot k}-\dots$ | Bloco × Tratamento | o tratamento $k$ age **diferente** no bloco $i$ |
| $\bar Y_{ij\cdot}-\bar Y_{i\cdot\cdot}$ | UE(Bloco) | a UE $j$ é melhor/pior que a média do seu bloco |
| $Y_{ijk}-\dots$ | ε | a UE $j$ reage de modo próprio ao tratamento $k$ |

Os dois termos que envolvem **tratamento junto com outra coisa** (Bloco × Tratamento e ε) são os que medem heterogeneidade do efeito. A seguir, pergunta-se o que acontece se eles forem nulos.

#### Aditividade no sentido estrito

A análise padrão do DBCA **supõe** que dois termos são nulos:

- **Bloco × Tratamento** ($\bar Y_{i\cdot k}-\bar Y_{i\cdot\cdot}-\bar Y_{\cdot\cdot k}+\bar Y_{\cdot\cdot\cdot}=0$): a diferença entre dois tratamentos é a mesma em todo bloco. É a suposição forte, e é a que o **teste de não aditividade de Tukey** examina.
- **Termo de ordem 3** ($Y_{ijk}-\bar Y_{i\cdot k}-\bar Y_{ij\cdot}+\bar Y_{i\cdot\cdot}=0$): cada UE responde a todos os tratamentos com o **mesmo deslocamento** em relação ao seu bloco — a UE "boa" é boa sob qualquer tratamento.

Sobra

$$Y_{ijk} = \bar Y_{\cdot\cdot\cdot} + (\bar Y_{i\cdot\cdot}-\bar Y_{\cdot\cdot\cdot}) + (\bar Y_{\cdot\cdot k}-\bar Y_{\cdot\cdot\cdot}) + (\bar Y_{ij\cdot}-\bar Y_{i\cdot\cdot})$$

Em linguagem causal: o efeito da unidade e o efeito do tratamento **somam-se**, sem interagir — o efeito do tratamento $k$ é o mesmo para toda UE (efeito de tratamento constante, a hipótese de aditividade de Neyman/Fisher). É uma suposição sobre **a população**, não sobre a amostra.

#### O modelo deduzido: o sorteio cria o erro

Seja $\delta_{ij}^k = 1$ se o sorteio pôs o tratamento $k$ na UE $j$ do bloco $i$ (e 0 caso contrário). A resposta **observada** é

$$y_{ik} = \sum_{j=1}^t \delta_{ij}^k\, Y_{ijk}$$

Substituindo a identidade sob aditividade e usando $\sum_j\delta^k_{ij}=1$:

$$y_{ik} = \underbrace{\bar Y_{\cdot\cdot\cdot}}_{\mu} + \underbrace{(\bar Y_{i\cdot\cdot}-\bar Y_{\cdot\cdot\cdot})}_{\beta_i} + \underbrace{(\bar Y_{\cdot\cdot k}-\bar Y_{\cdot\cdot\cdot})}_{\tau_k} + \underbrace{\sum_j \delta_{ij}^k(\bar Y_{ij\cdot}-\bar Y_{i\cdot\cdot})}_{\omega_{ik}}$$

- $\mu,\beta_i,\tau_k$ são **constantes** da população; a única coisa aleatória é $\delta$, o sorteio.
- $\omega_{ik}$ é o desvio da UE que **o sorteio** escolheu para o tratamento $k$ no bloco $i$. Como cada UE do bloco tem a mesma chance $1/t$, $\mathbb E(\omega_{ik}) = \frac1t\sum_j(\bar Y_{ij\cdot}-\bar Y_{i\cdot\cdot}) = 0$.
- Sorteios em blocos diferentes são independentes ⇒ $\omega$ de blocos diferentes não se correlacionam. Dentro do bloco, $\mathrm{Cov}(\omega_{ik},\omega_{ik'})=-\sigma^2_\omega/(t-1)$ (as UEs "se esgotam"), o que não afeta as comparações entre tratamentos (Hinkelmann & Kempthorne, 2008).

#### Do erro de aleatorização ao modelo usual

A estrutura de covariância de $\omega$ satisfaz a condição de Zyskind: o estimador de mínimos quadrados (MQ) **coincide** com o melhor estimador linear não viesado (BLUE, *best linear unbiased estimator*) para contrastes de tratamento. Acrescentando erro de medida, chega-se ao modelo de trabalho

$$y_{ij} = \mu + \tau_i + \beta_j + \varepsilon_{ij}, \qquad \mathbb E(\varepsilon_{ij})=0,\ \mathrm{Var}(\varepsilon_{ij})=\sigma^2,\ \mathrm{Cov}(\varepsilon_{ij},\varepsilon_{i'j'})=0$$

(de agora em diante, $i$ indexa tratamento e $j$ bloco, como no resto do curso).

| Premissa | De onde vem |
|:--|:--|
| $\mathbb E(\varepsilon)=0$ | **deduzida**: do sorteio dentro do bloco |
| Sem interação tratamento × bloco | **suposta** (aditividade) — testável (Tukey) |
| Variância constante | aproximadamente deduzida do sorteio; conferida nos resíduos |
| Normalidade | **suposta**; o teste $F$ é aproximação da distribuição de aleatorização |

### O modelo em notação matricial: posto, estimadores e ortogonalidade {#dbca-matricial}

#### Notação matricial: $Y = X\beta + \varepsilon$

$$X = \big[\,\mathbf 1_{tb} \mid X_{trat} \mid X_{bloco}\,\big], \qquad X_{trat}=I_t\otimes\mathbf 1_b,\quad X_{bloco}=\mathbf 1_t\otimes I_b$$

(observações ordenadas por tratamento e, dentro dele, por bloco). Sem colunas de produto
tratamento × bloco — é isso, na matriz, que é a suposição de aditividade.


``` r
dados_toy <- expand_grid(tratamento = factor(1:3), bloco = factor(1:2))
model.matrix(~ tratamento + bloco, data = dados_toy)
```

```
##   (Intercept) tratamento2 tratamento3 bloco2
## 1           1           0           0      0
## 2           1           0           0      1
## 3           1           1           0      0
## 4           1           1           0      1
## 5           1           0           1      0
## 6           1           0           1      1
## attr(,"assign")
## [1] 0 1 1 2
## attr(,"contrasts")
## attr(,"contrasts")$tratamento
## [1] "contr.treatment"
## 
## attr(,"contrasts")$bloco
## [1] "contr.treatment"
```

$\hat\beta=(X'X)^{-1}X'Y$, $H=X(X'X)^{-1}X'$: a ANOVA que segue é só uma forma de organizar
$\|Y-\hat Y\|^2$ pelos blocos de colunas de $X$ (Capítulo 2).

#### Posto de $X$ e restrições

Com **todas** as indicadoras, $X$ tem $1+t+b$ colunas, mas as de tratamento somam $\mathbf 1$ e as de bloco também: duas dependências lineares.


``` r
X_cheia <- cbind(1, model.matrix(~ 0 + tratamento, dados_toy),
                    model.matrix(~ 0 + bloco, dados_toy))
c(colunas = ncol(X_cheia), posto = qr(X_cheia)$rank)
```

```
## colunas   posto 
##       6       4
```

$$\text{posto}(X) = 1 + (t-1) + (b-1) = t + b - 1$$

Para ter solução única, impomos duas restrições: $\sum_i\tau_i=0$ e $\sum_j\beta_j=0$ (soma zero, usada na teoria) **ou** $\tau_1=\beta_1=0$ (casela de referência, o padrão do R — `model.matrix` acima simplesmente apaga as colunas `tratamento1` e `bloco1`). As restrições mudam os $\hat\beta$, **não** mudam $\hat Y$, os contrastes $\tau_i-\tau_{i'}$ nem a ANOVA: $\hat Y=HY$ só depende do espaço-coluna de $X$.

#### Estimadores de mínimos quadrados

Sob $\sum_i\tau_i=\sum_j\beta_j=0$, as equações normais $X'X\hat\beta=X'Y$ têm solução fechada:

$$\hat\mu=\bar y_{\cdot\cdot}, \qquad \hat\tau_i=\bar y_{i\cdot}-\bar y_{\cdot\cdot}, \qquad \hat\beta_j=\bar y_{\cdot j}-\bar y_{\cdot\cdot}$$

$$\hat y_{ij}=\bar y_{i\cdot}+\bar y_{\cdot j}-\bar y_{\cdot\cdot}, \qquad e_{ij}=y_{ij}-\bar y_{i\cdot}-\bar y_{\cdot j}+\bar y_{\cdot\cdot}$$

Para um contraste $\sum_i c_i\tau_i$ com $\sum_i c_i=0$:

$$\widehat{\textstyle\sum_i c_i\tau_i}=\sum_i c_i\bar y_{i\cdot}, \qquad \mathrm{Var}\Big(\sum_i c_i\bar y_{i\cdot}\Big)=\frac{\sigma^2}{b}\sum_i c_i^2$$

Mesma fórmula do DCA com $r=b$ repetições — mas com $\sigma^2$ **do DBCA**, que exclui a variação entre blocos. Todo o ganho do delineamento está em $\sigma^2$, não na fórmula.

#### Por que a ordem `tratamento + bloco` não importa

Centrando as colunas, $\tilde X_{trat}=(I_t-\tfrac1tJ_t)\otimes\mathbf 1_b$ e $\tilde X_{bloco}=\mathbf 1_t\otimes(I_b-\tfrac1bJ_b)$. Pelo produto de Kronecker,

$$\tilde X_{trat}'\tilde X_{bloco}=(I_t-\tfrac1tJ_t)\mathbf 1_t\otimes\mathbf 1_b'(I_b-\tfrac1bJ_b)=\mathbf 0\otimes\mathbf 0=\mathbf 0$$

pois $(I-\tfrac1nJ)\mathbf 1=\mathbf 0$. Os espaços de tratamento e de bloco são **ortogonais** (depois de tirar a média).


``` r
Xt <- scale(model.matrix(~ 0 + tratamento, dados_toy), scale = FALSE)
Xb <- scale(model.matrix(~ 0 + bloco, dados_toy), scale = FALSE)
crossprod(Xt, Xb)
```

```
##             bloco1 bloco2
## tratamento1      0      0
## tratamento2      0      0
## tratamento3      0      0
```

Consequência: $SQ_{Trat}$ (soma de quadrados de tratamento) é a mesma ajustada ou não por bloco, e a ANOVA sequencial não depende da ordem. **Isso se perde quando falta uma observação** — veremos no exemplo do dado faltante.

### Partição das somas de quadrados e tabela de ANOVA {#dbca-anova}

#### Da identidade amostral à partição das somas de quadrados

Na **amostra** observada (uma resposta por casela), a identidade fica

$$y_{ij}=\bar y_{\cdot\cdot}+(\bar y_{i\cdot}-\bar y_{\cdot\cdot})+(\bar y_{\cdot j}-\bar y_{\cdot\cdot})+(y_{ij}-\bar y_{i\cdot}-\bar y_{\cdot j}+\bar y_{\cdot\cdot})$$

Passando $\bar y_{\cdot\cdot}$ para a esquerda, elevando ao quadrado e somando em $i,j$, **os produtos cruzados se anulam** (cada termo soma zero nas linhas e/ou colunas — é a ortogonalidade da seção anterior):

$$\underbrace{\sum_{ij}(y_{ij}-\bar y_{\cdot\cdot})^2}_{SQ_{Total}}=\underbrace{b\sum_i(\bar y_{i\cdot}-\bar y_{\cdot\cdot})^2}_{SQ_{Trat}}+\underbrace{t\sum_j(\bar y_{\cdot j}-\bar y_{\cdot\cdot})^2}_{SQ_{Bloco}}+\underbrace{\sum_{ij}(y_{ij}-\bar y_{i\cdot}-\bar y_{\cdot j}+\bar y_{\cdot\cdot})^2}_{SQ_{Erro}}$$

Na forma matricial, com projetores $P_1=\tfrac1NJ$, $P_T$, $P_B$ sobre os espaços de média, tratamento e bloco: $SQ_{Trat}=Y'(P_T-P_1)Y$, $SQ_{Bloco}=Y'(P_B-P_1)Y$, $SQ_{Erro}=Y'(I-H)Y$, e os graus de liberdade (gl) são os postos: $t-1$, $b-1$, $tb-t-b+1=(t-1)(b-1)$.

#### Tabela de ANOVA com esperanças dos quadrados médios

Quadrado médio (QM) = SQ/gl. Com blocos **fixos** e $\sum\tau_i=\sum\beta_j=0$:

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Fonte </th>
   <th style="text-align:center;"> gl </th>
   <th style="text-align:center;"> SQ </th>
   <th style="text-align:center;"> E[QM] </th>
   <th style="text-align:center;"> F </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> Tratamento </td>
   <td style="text-align:center;"> $t-1$ </td>
   <td style="text-align:center;"> $b\sum_i(\bar y_{i\cdot}-\bar y_{\cdot\cdot})^2$ </td>
   <td style="text-align:center;"> $\sigma^2+\frac{b}{t-1}\sum_i\tau_i^2$ </td>
   <td style="text-align:center;"> $QM_{Trat}/QM_{Erro}$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Bloco </td>
   <td style="text-align:center;"> $b-1$ </td>
   <td style="text-align:center;"> $t\sum_j(\bar y_{\cdot j}-\bar y_{\cdot\cdot})^2$ </td>
   <td style="text-align:center;"> $\sigma^2+\frac{t}{b-1}\sum_j\beta_j^2$ </td>
   <td style="text-align:center;"> (não se usa) </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Erro </td>
   <td style="text-align:center;"> $(t-1)(b-1)$ </td>
   <td style="text-align:center;"> $\sum_{ij}e_{ij}^2$ </td>
   <td style="text-align:center;"> $\sigma^2$ </td>
   <td style="text-align:center;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Total </td>
   <td style="text-align:center;"> $tb-1$ </td>
   <td style="text-align:center;"> $\sum_{ij}(y_{ij}-\bar y_{\cdot\cdot})^2$ </td>
   <td style="text-align:center;">  </td>
   <td style="text-align:center;">  </td>
  </tr>
</tbody>
</table>

E[QM] = esperança do quadrado médio. Sob $H_0:\tau_1=\dots=\tau_t=0$, numerador e denominador do $F$ têm a mesma esperança $\sigma^2$; sob $H_1$, o numerador cresce com $b\sum\tau_i^2$ — **mais blocos, mais poder** para o mesmo efeito.

**Cuidado:** o teste $F$ sobre blocos não deve guiar a decisão de removê-los do modelo — os blocos
foram *fixados pelo delineamento*, não sorteados; sua função é reduzir o erro, não ser
"significativo".

#### De onde vem o $\mathbb E[QM_{Trat}]$ (esboço)

Sob o modelo, $\bar y_{i\cdot}-\bar y_{\cdot\cdot}=\tau_i+(\bar\varepsilon_{i\cdot}-\bar\varepsilon_{\cdot\cdot})$ — os $\beta_j$ somem (cada tratamento passa por todos os blocos). Então

$$\mathbb E[SQ_{Trat}]=b\sum_i\tau_i^2+b\,\mathbb E\sum_i(\bar\varepsilon_{i\cdot}-\bar\varepsilon_{\cdot\cdot})^2=b\sum_i\tau_i^2+b\,(t-1)\frac{\sigma^2}{b}$$

usando que $\bar\varepsilon_{i\cdot}$ são $t$ variáveis independentes de variância $\sigma^2/b$, e $\mathbb E\sum_i(Z_i-\bar Z)^2=(t-1)\mathrm{Var}(Z)$. Dividindo por $t-1$:

$$\mathbb E[QM_{Trat}]=\sigma^2+\frac{b}{t-1}\sum_i\tau_i^2$$

O mesmo argumento, trocando os papéis, dá $\mathbb E[QM_{Bloco}]$. Para o erro, $SQ_{Erro}=\varepsilon'(I-H)\varepsilon$ (os efeitos fixos estão no espaço-coluna e somem), logo $\mathbb E[SQ_{Erro}]=\sigma^2\,\mathrm{tr}(I-H)=\sigma^2(t-1)(b-1)$.

#### De onde vem o ganho da blocagem

Analise os **mesmos** dados como DCA (ignorando o bloco) e como DBCA:

$$\underbrace{SQ_{Erro}^{\,DCA}}_{t(b-1)\ \text{gl}} \;=\; \underbrace{SQ_{Bloco}}_{b-1\ \text{gl}} \;+\; \underbrace{SQ_{Erro}^{\,DBCA}}_{(t-1)(b-1)\ \text{gl}}$$

A $SQ_{Trat}$ é a mesma nas duas análises: o bloco **não mexe** na comparação dos tratamentos (todo
tratamento aparece em todo bloco, então a diferença entre blocos se cancela). Ele só tira do erro a
parte da variação que se deve às diferenças entre blocos.

- Se os blocos diferem muito, $SQ_{Bloco}$ é grande, o erro encolhe e o $F$ do tratamento cresce.
- Se os blocos são parecidos, perde-se $b-1$ gl do erro e quase nada de $SQ$: a blocagem custa
  mais do que rende. A eficiência relativa, adiante, faz exatamente essa conta.

#### Por que o teste de blocos não deve orientar decisão

Sob $\sum_i\tau_i=0$, $\sum_j\beta_j=0$:

$$\mathbb E[QM_{Trat}] = \sigma^2 + \frac{b}{t-1}\sum_i \tau_i^2, \qquad \mathbb E[QM_{Bloco}] = \sigma^2 + \frac{t}{b-1}\sum_j \beta_j^2$$

$\mathbb E[QM_{Erro}]=\sigma^2$ em ambos os casos — a matemática do teste $QM_{Bloco}/QM_{Erro}$
é válida **sob o modelo**.

Há dois problemas, e nenhum é de álgebra:

1. **A pergunta.** $H_0:\beta_1=\dots=\beta_b=0$ não interessa: os blocos foram *escolhidos* por já se saber que eram heterogêneos.
2. **A justificativa.** O $F$ do tratamento é justificado pelo **sorteio** (a distribuição de aleatorização aproxima a $F$). Blocos **não** foram sorteados para as UEs; para eles não existe essa justificativa, só o modelo normal suposto. Por isso há autores que dizem que, num DBCA, não há teste $F$ "definido" para blocos.

A pergunta que importa é: **valeu a pena blocar?** Resposta: eficiência relativa.

### Bloco aleatório {#dbca-bloco-aleatorio}

#### E se o bloco for aleatório?

Se os blocos são uma **amostra** de uma população de blocos (pacientes, lotes de matéria-prima, dias), o modelo passa a ser misto: $\beta_j\sim N(0,\sigma^2_\beta)$ independentes de $\varepsilon$.

<div class="figure" style="text-align: center">
<img src="figuras/hasse/c4-09-bloco-aleatorio.svg" alt="Diagrama de Hasse de um DBCA com bloco aleatório (t = 5, b = 3). Os nós e os graus de liberdade são os do bloco fixo; a borda tracejada marca o efeito aleatório, cuja esperança do quadrado médio passa a ser sigma² + t sigma²_beta." width="52%" />
<p class="caption">(\#fig:c4-hasse-aleatorio-09)Diagrama de Hasse de um DBCA com bloco aleatório (t = 5, b = 3). Os nós e os graus de liberdade são os do bloco fixo; a borda tracejada marca o efeito aleatório, cuja esperança do quadrado médio passa a ser sigma² + t sigma²_beta.</p>
</div>

Mesmos nós, mesmos gl (as classes não mudam): muda **o que cada nó representa**. A borda tracejada marca o efeito aleatório: $\mathbb E[QM_{Bloco}]=\sigma^2+t\,\sigma^2_\beta$.

#### Bloco fixo × bloco aleatório: o que muda

| | Bloco fixo | Bloco aleatório |
|:--|:--|:--|
| $\mathbb E[QM_{Bloco}]$ | $\sigma^2+\frac{t}{b-1}\sum_j\beta_j^2$ | $\sigma^2+t\,\sigma^2_\beta$ |
| $F$ do tratamento | $QM_{Trat}/QM_{Erro}$ | **o mesmo** (balanceado) |
| $\mathrm{Var}(\bar y_{i\cdot}-\bar y_{i'\cdot})$ | $2\sigma^2/b$ | **a mesma**: $2\sigma^2/b$ |
| $\mathrm{Var}(\bar y_{i\cdot})$ | $\sigma^2/b$ | $(\sigma^2_\beta+\sigma^2)/b$ |
| Inferência vale para | estes $b$ blocos | a população de blocos |
| Estima-se | $\beta_j$ | $\hat\sigma^2_\beta=(QM_{Bloco}-QM_{Erro})/t$ |

- **Comparações** de tratamento (o objetivo do experimento) não mudam: o bloco se cancela nas diferenças, seja fixo ou aleatório.
- **Médias** de tratamento sim: com bloco aleatório, a incerteza de "quanto o tratamento $i$ produz numa área qualquer" inclui a variação entre áreas.
- Com bloco aleatório, testar $\sigma^2_\beta=0$ volta a fazer sentido como pergunta (há uma população de blocos) — mas continua não sendo motivo para tirar o bloco do modelo. A versão com `lmer()` está na Seção \@ref(dbca-no-r).

### O teste de não aditividade de Tukey {#tukey-nao-aditividade}

#### Não aditividade: dá para testar com uma observação por casela?

A interação **completa**, de $(t-1)(b-1)$ gl, realmente não se separa do erro: ocupa o mesmo espaço. Mas daí **não** segue que aditividade seja intestável.

**Teste de Tukey (1949).** Abra mão de estimar $(t-1)(b-1)$ parâmetros e postule a forma **multiplicativa**, com um único parâmetro: $(\tau\beta)_{ij}=\eta\,\tau_i\beta_j$. Sobra **1 gl** — e 1 gl cabe folgado dentro do erro.

$$SQ_N=\frac{\Big[\sum_i\sum_j y_{ij}(\bar y_{i\cdot}-\bar y_{\cdot\cdot})(\bar y_{\cdot j}-\bar y_{\cdot\cdot})\Big]^2}{\sum_i(\bar y_{i\cdot}-\bar y_{\cdot\cdot})^2 \;\sum_j(\bar y_{\cdot j}-\bar y_{\cdot\cdot})^2}, \qquad 1\text{ gl}$$

$$F_0=\frac{SQ_N}{\big(SQ_{Erro}-SQ_N\big)/[(t-1)(b-1)-1]} \;\sim\; F_{1,\,(t-1)(b-1)-1}$$

Em palavras: parte-se o erro em **não aditividade (1 gl)** e **resto**, e pergunta-se se a primeira é grande demais para ser ruído.

#### O teste de Tukey como modelo auxiliar

Por que "multiplicativa"? Se o efeito real é multiplicativo, $y_{ij}\approx\mu(1+\tau_i/\mu)(1+\beta_j/\mu)$, a expansão gera o termo $\tau_i\beta_j/\mu$ — e $\hat y_{ij}^2$ contém justamente $2\hat\tau_i\hat\beta_j$. Daí um algoritmo equivalente, que dispensa a fórmula:

1. Ajuste o modelo aditivo e guarde os ajustados $\hat y_{ij}$.
2. Crie a covariável $q_{ij}=\hat y_{ij}^2$.
3. Ajuste $y_{ij}=\mu+\tau_i+\beta_j+\gamma\,q_{ij}+\varepsilon_{ij}$ (**um** coeficiente a mais).
4. O teste $F$ sequencial de $\gamma$ (1 e $(t-1)(b-1)-1$ gl) **é** o teste de Tukey; sua SQ é $SQ_N$.

O passo 3 é só regressão parcial (Frisch-Waugh-Lovell): o que conta de $q$ é o resíduo dele depois de tirar tratamento e bloco — a parte "curva" de $\hat y^2$ que efeitos aditivos não explicam.

**Ressalva:** o teste só tem poder contra a forma multiplicativa. Uma interação "em xadrez" (bloco 1 favorece A, bloco 2 favorece B) passa despercebida. Por outro lado, quando $\eta\neq0$, a transformação $y^p$ com $p\approx1-\hat\eta\,\bar y_{\cdot\cdot}$ costuma restaurar a aditividade (Snedecor & Cochran, 1989) — diagnóstico **construtivo**.

### Dados faltantes: a fórmula de Yates {#dbca-faltante}

#### Dados faltantes: fórmula de Yates

Uma observação perdida na célula (tratamento $i^*$, bloco $j^*$) quebra o balanceamento: o bloco deixa de se cancelar e a ortogonalidade some. A solução clássica (Yates, 1933) é **estimar** o valor que falta:

$$\hat y_{i^*j^*} = \frac{t\,T'_{i^*} + b\,B'_{j^*} - G'}{(t-1)(b-1)}$$

$T'$, $B'$, $G'$: totais de tratamento, bloco e geral, **excluindo** a observação perdida.

Duas ressalvas ao prosseguir com a ANOVA usual:

1. Reduza $gl_{Erro}$ (e $gl_{Total}$) em 1: a observação estimada não é informação nova.
2. $SQ_{Trat}$ fica viesada para cima; correção:

$$SQ_{Trat}^{ajustada} = SQ_{Trat}^{\text{ingênua}} - \frac{\left[B'_{j^*}-(t-1)\hat y_{i^*j^*}\right]^2}{t(t-1)}$$

#### De onde vem a fórmula de Yates

**Ideia:** escolha para a célula vazia o valor $x$ que **minimiza** $SQ_{Erro}$ — o valor que o modelo aditivo ajustaria ali, de modo que seu resíduo seja zero e ele não contribua para o erro.

Com $x$ no lugar da observação, $T_{i^*}=T'+x$, $B_{j^*}=B'+x$, $G=G'+x$ e

$$SQ_{Erro}(x)=\sum y^2-\frac1b\sum_i T_i^2-\frac1t\sum_j B_j^2+\frac{G^2}{tb}$$

Derivando e igualando a zero:

$$2x-\frac2b(T'+x)-\frac2t(B'+x)+\frac{2(G'+x)}{tb}=0 \;\Longrightarrow\; x\Big(1-\frac1b-\frac1t+\frac1{tb}\Big)=\frac{T'}b+\frac{B'}t-\frac{G'}{tb}$$

Multiplicando por $tb$: $x\,(t-1)(b-1)=t\,T'+b\,B'-G'$. $\blacksquare$

Como $x$ tem resíduo zero, $SQ_{Erro}$ com $x$ é **exatamente** a $SQ_{Erro}$ do ajuste por MQ sem a observação — por isso só o gl precisa de correção. Já $SQ_{Trat}$, calculada como se o dado fosse real, ignora que os blocos deixaram de ser ortogonais: daí o viés.

### Eficiência relativa do DBCA frente ao DCA {#dbca-eficiencia}

Valeu a pena blocar? Que $\sigma^2$ teria tido um DCA com o **mesmo material**? Estimativa (Cochran & Cox, 1957; Montgomery, 2017):

$$\hat\sigma^2_{DCA}=\frac{(b-1)\,QM_{Bloco}+b(t-1)\,QM_{Erro}}{tb-1}$$

(a variação entre blocos volta para o erro; os $t-1$ gl de tratamento entram com $QM_{Erro}$, como num ensaio de uniformidade).

A eficiência relativa (ER), com correção pelos gl de cada estimativa do erro ($f_1=(t-1)(b-1)$ no DBCA, $f_2=t(b-1)$ no DCA):

$$ER(DBCA,DCA)=\frac{(f_1+1)(f_2+3)}{(f_1+3)(f_2+1)}\cdot\frac{\hat\sigma^2_{DCA}}{QM_{Erro}}$$

- $ER>1$: o DBCA foi mais eficiente; um DCA precisaria de $r=b\cdot ER$ repetições por tratamento para a mesma precisão.
- O fator de gl (Fisher) é $<1$: penaliza o DBCA pelos $b-1$ gl que ele gasta com blocos. **ER só é grande quando os blocos capturam heterogeneidade real.** Regra de bolso comum: blocar "compensou" quando $ER\gtrsim1{,}25$.

### Exemplo completo: irrigação, silício e altura de pepineiros {#dbca-pepino}

```{=html}
<div class="caixa-aplicacao">
<strong>Aplicação — Agricultura: irrigação, silício e altura de pepineiros</strong><br>
Um experimento de horticultura investiga o efeito conjunto de dois <strong>níveis de
irrigação</strong> (0,5 e 1,0, uma fração da lâmina de referência) e <strong>quatro doses de
silício</strong> (0, 500, 1000 e 1500 ml) sobre a altura de plantas de pepino. As oito
combinações de irrigação e silício foram aplicadas em <strong>três blocos</strong> (áreas
contíguas do viveiro, cada uma com sua própria heterogeneidade de solo e insolação), com uma
planta de cada combinação por bloco.
</div>
```

**Pergunta:** oito combinações de irrigação (0,5 / 1,0) e dose de silício (0/500/1000/1500 ml)
diferem quanto à altura de plantas de pepino?

- **Bloco** = área do viveiro (3 blocos, cada um com sua heterogeneidade de solo/insolação).
- **Tratamento** = cada uma das 8 combinações irrigação × silício (simplificação de um fator
  só; no Capítulo 5 decompomos esse efeito em irrigação, silício e interação).

24 unidades experimentais no total: $t=8$, $b=3$.

**Pergunta causal:** para uma planta deste viveiro, quanto a altura mudaria se trocássemos a combinação irrigação/silício que ela recebeu por outra? O sorteio dentro de cada área é o que permite ler as diferenças de médias como efeitos causais.

#### Quem decidiu o tratamento de cada parcela?

Os blocos (áreas do campo) foram definidos **antes**, pela heterogeneidade conhecida do terreno, e em cada bloco os tratamentos foram **sorteados** entre as parcelas.

- O bloco controla a diferença **entre áreas**; o sorteio controla a diferença entre parcelas **dentro** de cada área (sombra, drenagem, um formigueiro).

**A versão não controlada:** registros de uma fazenda em que o técnico aplicou o silício onde achou melhor. Mesmo sabendo em que área estava cada planta, ajustar por área não removeria a escolha do técnico **dentro** da área.

#### A estrutura dos dados


``` r
pepino <- read_csv("data/pepino.csv", show_col_types = FALSE) %>%
  mutate(
    silicio    = factor(silicio, levels = c("0 ml", "500 ml", "1000 ml", "1500 ml")),
    tratamento = factor(paste0("I", riego, "/Si", parse_number(as.character(silicio))),
                        levels = paste0("I", rep(c(0.5, 1), each = 4), "/Si",
                                        rep(c(0, 500, 1000, 1500), 2))),
    bloco      = factor(bloque)
  )
glimpse(pepino)
```

```
## Rows: 24
## Columns: 6
## $ riego      <dbl> 0.5, 0.5, 0.5, 0.5, 1.0, 1.0, 1.0, 1.0, 0.5, 0.5, 0.5, 0.5,…
## $ silicio    <fct> 0 ml, 500 ml, 1000 ml, 1500 ml, 0 ml, 500 ml, 1000 ml, 1500…
## $ bloque     <dbl> 1, 1, 1, 1, 1, 1, 1, 1, 2, 2, 2, 2, 2, 2, 2, 2, 3, 3, 3, 3,…
## $ altura     <dbl> 4.26, 4.91, 4.35, 4.44, 4.72, 5.22, 4.62, 5.25, 4.07, 5.21,…
## $ tratamento <fct> I0.5/Si0, I0.5/Si500, I0.5/Si1000, I0.5/Si1500, I1/Si0, I1/…
## $ bloco      <fct> 1, 1, 1, 1, 1, 1, 1, 1, 2, 2, 2, 2, 2, 2, 2, 2, 3, 3, 3, 3,…
```

`I0.5/Si500` = irrigação 0,5 com 500 ml de silício. `bloco` não é uma variável de interesse científico — só identifica a área do viveiro. Não faz
sentido perguntar "o bloco 2 é significativo?"; ele só existe para ser neutralizado.

#### Os dados no formato do experimento: tratamento × bloco

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Tratamento </th>
   <th style="text-align:right;"> Bloco 1 </th>
   <th style="text-align:right;"> Bloco 2 </th>
   <th style="text-align:right;"> Bloco 3 </th>
   <th style="text-align:right;"> Média </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> I0.5/Si0 </td>
   <td style="text-align:right;"> 4.26 </td>
   <td style="text-align:right;"> 4.07 </td>
   <td style="text-align:right;"> 4.40 </td>
   <td style="text-align:right;font-weight: bold;"> 4.24 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> I0.5/Si500 </td>
   <td style="text-align:right;"> 4.91 </td>
   <td style="text-align:right;"> 5.21 </td>
   <td style="text-align:right;"> 5.17 </td>
   <td style="text-align:right;font-weight: bold;"> 5.10 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> I0.5/Si1000 </td>
   <td style="text-align:right;"> 4.35 </td>
   <td style="text-align:right;"> 4.95 </td>
   <td style="text-align:right;"> 4.61 </td>
   <td style="text-align:right;font-weight: bold;"> 4.64 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> I0.5/Si1500 </td>
   <td style="text-align:right;"> 4.44 </td>
   <td style="text-align:right;"> 4.55 </td>
   <td style="text-align:right;"> 4.80 </td>
   <td style="text-align:right;font-weight: bold;"> 4.60 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> I1/Si0 </td>
   <td style="text-align:right;"> 4.72 </td>
   <td style="text-align:right;"> 4.55 </td>
   <td style="text-align:right;"> 4.20 </td>
   <td style="text-align:right;font-weight: bold;"> 4.49 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> I1/Si500 </td>
   <td style="text-align:right;"> 5.22 </td>
   <td style="text-align:right;"> 4.69 </td>
   <td style="text-align:right;"> 4.88 </td>
   <td style="text-align:right;font-weight: bold;"> 4.93 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> I1/Si1000 </td>
   <td style="text-align:right;"> 4.62 </td>
   <td style="text-align:right;"> 5.12 </td>
   <td style="text-align:right;"> 4.78 </td>
   <td style="text-align:right;font-weight: bold;"> 4.84 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> I1/Si1500 </td>
   <td style="text-align:right;"> 5.25 </td>
   <td style="text-align:right;"> 5.08 </td>
   <td style="text-align:right;"> 5.11 </td>
   <td style="text-align:right;font-weight: bold;"> 5.15 </td>
  </tr>
  <tr>
   <td style="text-align:left;font-weight: bold;"> Média bloco </td>
   <td style="text-align:right;font-weight: bold;"> 4.72 </td>
   <td style="text-align:right;font-weight: bold;"> 4.78 </td>
   <td style="text-align:right;font-weight: bold;"> 4.74 </td>
   <td style="text-align:right;font-weight: bold;font-weight: bold;"> 4.75 </td>
  </tr>
</tbody>
</table>

Cada célula é **uma** planta. As colunas são áreas reais (não réplicas arbitrárias como no DCA): por isso existe $\beta_j$ e **não** se pode embaralhar valores dentro de uma linha.

As médias de tratamento vão de 4,24 (I0.5/Si0) a 5,15 cm (I1/Si1500); as de bloco, só de 4,72 a 4,78 cm. **Já se vê** que o viveiro era bem mais homogêneo do que se temia.

#### Primeiro olhar: cada planta, colorida pelo bloco

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-pepino-pontos-1.png" alt="Altura de cada uma das 24 plantas de pepino por tratamento (irrigação / dose de silício), colorida pelo bloco; a barra cinza marca a média do tratamento nos três blocos. A variação entre tratamentos é maior que a variação dentro deles, e nenhum bloco fica sistematicamente acima dos demais." width="75%" />
<p class="caption">(\#fig:c4-pepino-pontos)Altura de cada uma das 24 plantas de pepino por tratamento (irrigação / dose de silício), colorida pelo bloco; a barra cinza marca a média do tratamento nos três blocos. A variação entre tratamentos é maior que a variação dentro deles, e nenhum bloco fica sistematicamente acima dos demais.</p>
</div>

As diferenças **entre tratamentos** (as barras) são visivelmente maiores que o espalhamento **dentro** de cada tratamento; e as cores (blocos) não se ordenam de forma sistemática — nenhum bloco fica sempre em cima.

#### Visualizando aditividade: gráfico de perfis

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-plot-dbca-1.png" alt="Gráfico de perfis do DBCA do pepino: altura em cada tratamento, com uma linha por bloco. Sob aditividade as três linhas seriam paralelas, deslocadas pelo efeito de bloco; elas se cruzam em vários tratamentos, e o teste de não aditividade de Tukey decide se isso vai além do ruído." width="75%" />
<p class="caption">(\#fig:c4-plot-dbca)Gráfico de perfis do DBCA do pepino: altura em cada tratamento, com uma linha por bloco. Sob aditividade as três linhas seriam paralelas, deslocadas pelo efeito de bloco; elas se cruzam em vários tratamentos, e o teste de não aditividade de Tukey decide se isso vai além do ruído.</p>
</div>

Sob **aditividade**, as três linhas seriam **paralelas** (deslocadas por $\beta_j$), a menos de ruído. Aqui elas **cruzam-se** em vários pontos. Isso é sinal de não aditividade, ou é ruído? O gráfico levanta a suspeita — mas não responde. O teste de Tukey, adiante, responde.

#### O modelo para estes dados

Escalar: $y_{ij}=\mu+\tau_i+\beta_j+\varepsilon_{ij}$, $i=1,\dots,8$ (tratamentos), $j=1,2,3$ (áreas), $\varepsilon_{ij}\sim N(0,\sigma^2)$ independentes.

Matricial: $Y_{24\times1}=X\beta+\varepsilon$, com

$$X_{24\times 12}=\big[\mathbf 1_{24}\mid X_{trat}\ (24\times8)\mid X_{bloco}\ (24\times3)\big], \qquad \text{posto}(X)=1+7+2=10$$

No R (casela de referência: `I0.5/Si0` e bloco 1 absorvidos pelo intercepto), $X$ tem as 10 colunas linearmente independentes:


``` r
mod_dbca <- lm(altura ~ tratamento + bloco, data = pepino)
X <- model.matrix(mod_dbca)
c(linhas = nrow(X), colunas = ncol(X), posto = qr(X)$rank)
```

```
##  linhas colunas   posto 
##      24      10      10
```

$gl_{Erro}=N-\text{posto}(X)=24-10=14=(t-1)(b-1)$.

#### A matriz de delineamento completa


``` r
Xc <- X; colnames(Xc) <- sub("tratamento", "", colnames(X))   # nomes curtos
Xc[c(1:3, 9:11, 17:19), ]   # 3 plantas de cada bloco (das 24 linhas)
```

```
##    (Intercept) I0.5/Si500 I0.5/Si1000 I0.5/Si1500 I1/Si0 I1/Si500 I1/Si1000 I1/Si1500 bloco2 bloco3
## 1            1          0           0           0      0        0         0         0      0      0
## 2            1          1           0           0      0        0         0         0      0      0
## 3            1          0           1           0      0        0         0         0      0      0
## 9            1          0           0           0      0        0         0         0      1      0
## 10           1          1           0           0      0        0         0         0      1      0
## 11           1          0           1           0      0        0         0         0      1      0
## 17           1          0           0           0      0        0         0         0      0      1
## 18           1          1           0           0      0        0         0         0      0      1
## 19           1          0           1           0      0        0         0         0      0      1
```

Cada linha é uma planta (mostradas 3 de cada bloco). Uma coluna de tratamento vale 1 nas 3 plantas que receberam aquele tratamento (uma por bloco); `bloco2`/`bloco3` valem 1 nas 8 plantas da área. Nenhuma coluna é produto tratamento × bloco: a aditividade **está escrita** na matriz.

#### A ANOVA do DBCA


``` r
anova(mod_dbca)
```

```
## Analysis of Variance Table
## 
## Response: altura
##            Df  Sum Sq  Mean Sq F value   Pr(>F)   
## tratamento  7 2.03592 0.290845  5.2478 0.004143 **
## bloco       2 0.01282 0.006412  0.1157 0.891583   
## Residuals  14 0.77591 0.055422                    
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```



- **Tratamento:** $SQ_{Trat}=2{,}036$ com 7 gl, $QM_{Trat}=0{,}2908$; $F_{7,14}=5{,}25$, bem acima do valor crítico de 5% (2,76), $p=0{,}004$. Evidência forte de que **ao menos uma** combinação muda a altura média.
- **Erro:** $QM_{Erro}=0{,}0554$ estima $\sigma^2$; $\hat\sigma=0{,}235$ cm é o desvio-padrão de uma planta em torno do que o modelo aditivo prevê.
- **Bloco:** $QM_{Bloco}=0{,}0064$ é **menor** que $QM_{Erro}$ ($F=0{,}116$). Como $\mathbb E[QM_{Bloco}]\ge\sigma^2$, isso diz que as áreas eram praticamente iguais. Não tiramos o bloco do modelo por isso (o delineamento manda), mas a ER vai registrar o custo.

#### Lendo a ANOVA pelas E[QM]

Igualando QM observados às suas esperanças (método dos momentos):

- $\hat\sigma^2=QM_{Erro}=0{,}0554$.
- $\frac{b}{t-1}\sum_i\hat\tau_i^2 \approx QM_{Trat}-QM_{Erro}=0{,}2354$, logo $\sum_i\hat\tau_i^2\approx0{,}5493$: em média, cada tratamento se afasta da média geral cerca de $0{,}262$ cm — **1,1 vezes** $\hat\sigma$.
- $QM_{Bloco}-QM_{Erro}=-0{,}0490<0$: a estimativa de momentos de $\sum\beta_j^2$ é negativa, isto é, **nenhum** sinal de diferença entre áreas.

Partição da variação total ($SQ_{Total}=2{,}825$):

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Fonte </th>
   <th style="text-align:right;"> SQ </th>
   <th style="text-align:right;"> % da SQ total </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> Tratamento </td>
   <td style="text-align:right;"> 2.0359 </td>
   <td style="text-align:right;"> 72.1 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Bloco </td>
   <td style="text-align:right;"> 0.0128 </td>
   <td style="text-align:right;"> 0.5 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Erro </td>
   <td style="text-align:right;"> 0.7759 </td>
   <td style="text-align:right;"> 27.5 </td>
  </tr>
</tbody>
</table>

#### O diagrama de Hasse deste DBCA

<div class="figure" style="text-align: center">
<img src="figuras/hasse/c4-dbca.svg" alt="Diagrama de Hasse do DBCA do pepino: t = 8 tratamentos, b = 3 blocos, N = 24 plantas. Tratamento e Bloco estão no mesmo nível (cruzados) e só se reencontram no Erro; com uma planta por casela não há nó de interação, e os graus de liberdade somam 1 + 7 + 2 + 14 = 24." width="60%" />
<p class="caption">(\#fig:c4-hasse-dbca-09)Diagrama de Hasse do DBCA do pepino: t = 8 tratamentos, b = 3 blocos, N = 24 plantas. Tratamento e Bloco estão no mesmo nível (cruzados) e só se reencontram no Erro; com uma planta por casela não há nó de interação, e os graus de liberdade somam 1 + 7 + 2 + 14 = 24.</p>
</div>

Tratamento e Bloco no **mesmo nível** — nenhum refina o outro, a assinatura de fatores **cruzados** — e só se reencontram no Erro. Comparado ao diagrama da população, sumiram UE(Bloco) e Bloco × Tratamento: **depois do sorteio**, com uma planta por casela, a UE e a interação ficam fundidas no Erro. $1+7+2+14=24=N$, e os 14 gl de Erro batem com $24-\text{posto}(X)$.

#### Médias ajustadas por tratamento


``` r
emm <- emmeans(mod_dbca, ~ tratamento)
emm
```

```
##  tratamento  emmean    SE df lower.CL upper.CL
##  I0.5/Si0      4.24 0.136 14     3.95     4.53
##  I0.5/Si500    5.10 0.136 14     4.81     5.39
##  I0.5/Si1000   4.64 0.136 14     4.35     4.93
##  I0.5/Si1500   4.60 0.136 14     4.31     4.89
##  I1/Si0        4.49 0.136 14     4.20     4.78
##  I1/Si500      4.93 0.136 14     4.64     5.22
##  I1/Si1000     4.84 0.136 14     4.55     5.13
##  I1/Si1500     5.15 0.136 14     4.86     5.44
## 
## Results are averaged over the levels of: bloco 
## Confidence level used: 0.95
```

Num DBCA completo, a média ajustada é a própria média aritmética do tratamento (o bloco se cancela). Todos os erros-padrão são iguais a $\sqrt{QM_{Erro}/b}=\sqrt{0{,}0554/3}=0{,}1359$ cm, com 14 gl — o "custo" de estimar a média de um tratamento com 3 plantas.

#### Comparações múltiplas: Tukey HSD (saída completa)

Tukey HSD (*honestly significant difference*, diferença honestamente significativa) controla a FWER (*familywise error rate*, probabilidade de ao menos um falso positivo entre as $\binom82=28$ comparações).


``` r
comp <- pairs(emm, adjust = "tukey")
comp
```

```
##  contrast                      estimate    SE df t.ratio p.value
##  (I0.5/Si0) - (I0.5/Si500)       -0.853 0.192 14  -4.439  0.0097
##  (I0.5/Si0) - (I0.5/Si1000)      -0.393 0.192 14  -2.046  0.4881
##  (I0.5/Si0) - (I0.5/Si1500)      -0.353 0.192 14  -1.838  0.6076
##  (I0.5/Si0) - (I1/Si0)           -0.247 0.192 14  -1.283  0.8908
##  (I0.5/Si0) - (I1/Si500)         -0.687 0.192 14  -3.572  0.0463
##  (I0.5/Si0) - (I1/Si1000)        -0.597 0.192 14  -3.104  0.1042
##  (I0.5/Si0) - (I1/Si1500)        -0.903 0.192 14  -4.700  0.0061
##  (I0.5/Si500) - (I0.5/Si1000)     0.460 0.192 14   2.393  0.3144
##  (I0.5/Si500) - (I0.5/Si1500)     0.500 0.192 14   2.601  0.2329
##  (I0.5/Si500) - (I1/Si0)          0.607 0.192 14   3.156  0.0954
##  (I0.5/Si500) - (I1/Si500)        0.167 0.192 14   0.867  0.9847
##  (I0.5/Si500) - (I1/Si1000)       0.257 0.192 14   1.335  0.8707
##  (I0.5/Si500) - (I1/Si1500)      -0.050 0.192 14  -0.260  1.0000
##  (I0.5/Si1000) - (I0.5/Si1500)    0.040 0.192 14   0.208  1.0000
##  (I0.5/Si1000) - (I1/Si0)         0.147 0.192 14   0.763  0.9926
##  (I0.5/Si1000) - (I1/Si500)      -0.293 0.192 14  -1.526  0.7826
##  (I0.5/Si1000) - (I1/Si1000)     -0.203 0.192 14  -1.058  0.9559
##  (I0.5/Si1000) - (I1/Si1500)     -0.510 0.192 14  -2.653  0.2153
##  (I0.5/Si1500) - (I1/Si0)         0.107 0.192 14   0.555  0.9990
##  (I0.5/Si1500) - (I1/Si500)      -0.333 0.192 14  -1.734  0.6681
##  (I0.5/Si1500) - (I1/Si1000)     -0.243 0.192 14  -1.266  0.8971
##  (I0.5/Si1500) - (I1/Si1500)     -0.550 0.192 14  -2.861  0.1554
##  (I1/Si0) - (I1/Si500)           -0.440 0.192 14  -2.289  0.3619
##  (I1/Si0) - (I1/Si1000)          -0.350 0.192 14  -1.821  0.6178
##  (I1/Si0) - (I1/Si1500)          -0.657 0.192 14  -3.416  0.0609
##  (I1/Si500) - (I1/Si1000)         0.090 0.192 14   0.468  0.9997
##  (I1/Si500) - (I1/Si1500)        -0.217 0.192 14  -1.127  0.9397
##  (I1/Si1000) - (I1/Si1500)       -0.307 0.192 14  -1.595  0.7460
## 
## Results are averaged over the levels of: bloco 
## P value adjustment: tukey method for comparing a family of 8 estimates
```



#### O que o Tukey HSD diz

- O erro-padrão de **toda** diferença é $\sqrt{2\,QM_{Erro}/b}=0{,}1922$ cm (balanceado). A diferença mínima significativa a 5% é $q_{0{,}05;\,8,\,14}\sqrt{QM_{Erro}/b}=4{,}990\times0{,}1359=0{,}678$ cm.
- Das 28 comparações, **3** têm $p<0{,}05$ ajustado. A maior diferença é (I0.5/Si0) - (I1/Si1500): -0,903 cm ($p=0{,}006$).

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Tratamento </th>
   <th style="text-align:right;"> Média </th>
   <th style="text-align:right;"> EP </th>
   <th style="text-align:left;"> Grupo </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> I0.5/Si0 </td>
   <td style="text-align:right;"> 4.243 </td>
   <td style="text-align:right;"> 0.136 </td>
   <td style="text-align:left;"> a </td>
  </tr>
  <tr>
   <td style="text-align:left;"> I0.5/Si500 </td>
   <td style="text-align:right;"> 5.097 </td>
   <td style="text-align:right;"> 0.136 </td>
   <td style="text-align:left;"> b </td>
  </tr>
  <tr>
   <td style="text-align:left;"> I0.5/Si1000 </td>
   <td style="text-align:right;"> 4.637 </td>
   <td style="text-align:right;"> 0.136 </td>
   <td style="text-align:left;"> ab </td>
  </tr>
  <tr>
   <td style="text-align:left;"> I0.5/Si1500 </td>
   <td style="text-align:right;"> 4.597 </td>
   <td style="text-align:right;"> 0.136 </td>
   <td style="text-align:left;"> ab </td>
  </tr>
  <tr>
   <td style="text-align:left;"> I1/Si0 </td>
   <td style="text-align:right;"> 4.490 </td>
   <td style="text-align:right;"> 0.136 </td>
   <td style="text-align:left;"> ab </td>
  </tr>
  <tr>
   <td style="text-align:left;"> I1/Si500 </td>
   <td style="text-align:right;"> 4.930 </td>
   <td style="text-align:right;"> 0.136 </td>
   <td style="text-align:left;"> b </td>
  </tr>
  <tr>
   <td style="text-align:left;"> I1/Si1000 </td>
   <td style="text-align:right;"> 4.840 </td>
   <td style="text-align:right;"> 0.136 </td>
   <td style="text-align:left;"> ab </td>
  </tr>
  <tr>
   <td style="text-align:left;"> I1/Si1500 </td>
   <td style="text-align:right;"> 5.147 </td>
   <td style="text-align:right;"> 0.136 </td>
   <td style="text-align:left;"> b </td>
  </tr>
</tbody>
</table>

Tratamentos que **compartilham letra** não diferem a 5% (ajustado). EP = erro-padrão.

#### As médias com intervalos simultâneos

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-pepino-emm-plot-1.png" alt="Médias ajustadas de altura dos oito tratamentos do pepino com intervalos de confiança de 95% ajustados por Tukey; as letras indicam os grupos do teste de Tukey HSD (tratamentos com letra em comum não diferem a 5%)." width="75%" />
<p class="caption">(\#fig:c4-pepino-emm-plot)Médias ajustadas de altura dos oito tratamentos do pepino com intervalos de confiança de 95% ajustados por Tukey; as letras indicam os grupos do teste de Tukey HSD (tratamentos com letra em comum não diferem a 5%).</p>
</div>

Os intervalos de confiança (IC) aqui são de **médias**; para decidir se dois tratamentos diferem, use a tabela de pares (o IC da diferença é mais estreito que a sobreposição visual sugere). Lembre: 3 plantas por tratamento — mesmo com $F$ forte, poucas diferenças **par a par** sobrevivem ao ajuste de 28 comparações. O Capítulo 5 recupera poder decompondo o efeito em irrigação, silício e interação.

#### Diagnóstico: resíduos em quatro gráficos

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-pepino-diag-1.png" alt="Diagnóstico dos resíduos padronizados do DBCA do pepino: (a) resíduo contra valor ajustado, (b) gráfico quantil-quantil normal, (c) resíduos por bloco e (d) resíduos por tratamento, com cores indicando o bloco." width="75%" />
<p class="caption">(\#fig:c4-pepino-diag)Diagnóstico dos resíduos padronizados do DBCA do pepino: (a) resíduo contra valor ajustado, (b) gráfico quantil-quantil normal, (c) resíduos por bloco e (d) resíduos por tratamento, com cores indicando o bloco.</p>
</div>

Cores = blocos (azul 1, laranja 2, verde 3).

#### Lendo o diagnóstico


``` r
shapiro.test(residuals(mod_dbca))
```

```
## 
## 	Shapiro-Wilk normality test
## 
## data:  residuals(mod_dbca)
## W = 0.95895, p-value = 0.4177
```

``` r
leveneTest(altura ~ tratamento, data = pepino)
```

```
## Levene's Test for Homogeneity of Variance (center = median)
##       Df F value Pr(>F)
## group  7  0.3331 0.9272
##       16
```

- **(a)** Sem funil nem curva: variância aproximadamente constante ao longo dos ajustados. **(b)** Pontos próximos da reta; Shapiro-Wilk $p=0{,}418$. **(c)** Espalhamento parecido nos três blocos. **(d)** Nenhum tratamento com resíduos muito mais dispersos; Levene $p=0{,}927$.
- **Limites honestos:** com 24 resíduos e 3 por tratamento, esses testes têm pouco poder; e os resíduos de um DBCA **não** são independentes (somam zero em cada linha e coluna, $\mathrm{Var}(e)=\sigma^2(I-H)$). Por isso o gráfico pesa mais que o $p$. Nada aqui contraria o modelo.

#### Teste de não aditividade de Tukey nos dados do pepino


``` r
mu_g <- mean(pepino$altura)
ef_t <- tapply(pepino$altura, pepino$tratamento, mean) - mu_g
ef_b <- tapply(pepino$altura, pepino$bloco,      mean) - mu_g

num  <- sum(pepino$altura * ef_t[as.character(pepino$tratamento)] *
                            ef_b[as.character(pepino$bloco)])
SQ_N <- num^2 / (sum(ef_t^2) * sum(ef_b^2))
F_0  <- SQ_N / ((SQE - SQ_N) / (gl_e - 1))
c(SQ_N = SQ_N, F = F_0, p = pf(F_0, 1, gl_e - 1, lower.tail = FALSE))
```

```
##        SQ_N           F           p 
## 0.001820434 0.030572294 0.863891823
```

$SQ_N=0{,}00182$ de uma $SQ_{Erro}$ de 0,7759 (só 0,23%): $F_{1,13}=0{,}031$, $p=0{,}864$. **Nenhuma evidência de não aditividade** multiplicativa. O cruzamento das linhas era ruído — coerente com o bloco explicar pouquíssima variação neste experimento.

**O gráfico levantou a suspeita; o teste a descartou.** É essa a divisão de trabalho, e é por isso que o diagnóstico visual nunca dispensa o formal.

#### O mesmo teste pelo modelo auxiliar


``` r
pepino$q <- fitted(mod_dbca)^2                         # passo 2: ajustados ao quadrado
mod_aux  <- lm(altura ~ tratamento + bloco + q, data = pepino)   # passo 3
anova(mod_aux)                                         # passo 4: linha "q"
```

```
## Analysis of Variance Table
## 
## Response: altura
##            Df  Sum Sq  Mean Sq F value  Pr(>F)   
## tratamento  7 2.03592 0.290845  4.8844 0.00679 **
## bloco       2 0.01282 0.006412  0.1077 0.89870   
## q           1 0.00182 0.001820  0.0306 0.86389   
## Residuals  13 0.77409 0.059545                   
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

A linha `q` reproduz $SQ_N=0{,}00182$ e $F=0{,}031$ com 1 e 13 gl: o resto do erro perdeu exatamente 1 gl. Dois caminhos, o mesmo número — a fórmula é o modelo auxiliar escrito à mão.

#### Eficiência relativa: blocar valeu a pena aqui?


``` r
b <- nlevels(pepino$bloco); n_t <- nlevels(pepino$tratamento)
s2_dca <- ((b - 1) * QMB + b * (n_t - 1) * QME) / (n_t * b - 1)   # sigma^2 que um DCA teria
f1 <- (n_t - 1) * (b - 1); f2 <- n_t * (b - 1)                    # gl do erro: DBCA e DCA
fator_gl <- (f1 + 1) * (f2 + 3) / ((f1 + 3) * (f2 + 1))
ER <- fator_gl * s2_dca / QME
c(s2_DCA = s2_dca, razao = s2_dca / QME, fator_gl = fator_gl, ER = ER)
```

```
##     s2_DCA      razao   fator_gl         ER 
## 0.05116033 0.92310462 0.98615917 0.91032808
```

$\hat\sigma^2_{DCA}=0{,}0512$ é **menor** que $QM_{Erro}=0{,}0554$ (razão 0,923), e o fator de gl (0,986) ainda penaliza o DBCA: $ER=0{,}910<1$. Um DCA com 2,73 plantas por tratamento teria dado a mesma precisão que o DBCA com 3. **Neste viveiro, blocar custou 9% de eficiência**: as áreas não diferiam e os 2 gl gastos com blocos não compraram nada.

Isso **não** quer dizer que blocar foi errado: a decisão é tomada **antes** dos dados, com o que se sabe do terreno. O seguro não pagou porque não houve sinistro.

#### Uma armadilha: comparar $QM_{Erro}$ diretamente

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-dbca-re-plot-1.png" alt="Quadrado médio do erro do DBCA do pepino e o dos mesmos dados reanalisados como DCA (soma de quadrados de bloco devolvida ao erro). O valor do DCA é menor aqui porque os blocos absorveram pouca variação; a comparação direta engana, e a eficiência relativa corrige pelos graus de liberdade." width="75%" />
<p class="caption">(\#fig:c4-dbca-re-plot)Quadrado médio do erro do DBCA do pepino e o dos mesmos dados reanalisados como DCA (soma de quadrados de bloco devolvida ao erro). O valor do DCA é menor aqui porque os blocos absorveram pouca variação; a comparação direta engana, e a eficiência relativa corrige pelos graus de liberdade.</p>
</div>

Reanalisando os **mesmos** dados como DCA, $QM_{Erro}=(SQ_{Erro}+SQ_{Bloco})/16=0{,}0493$, menor que o do DBCA ($0{,}0554$). Mas isso **não** prova que o DCA seria melhor em geral: o número muda de sorteio para sorteio, e quando os blocos diferem ele explode. E o DCA tem 16 gl contra 14 — o que, por si só, já dá estimativas mais estáveis. Comparar $QM_{Erro}$ cru engana; a $ER$ põe as duas coisas na mesma balança.

#### Dado faltante: perdemos uma planta


``` r
alvo <- which(pepino$riego == 1 & pepino$silicio == "1000 ml" & pepino$bloque == 2)
valor_real <- pepino$altura[alvo]
pepino_miss <- pepino
pepino_miss$altura[alvo] <- NA

Tlinha <- sum(pepino_miss$altura[pepino_miss$tratamento == pepino$tratamento[alvo]], na.rm = TRUE)
Blinha <- sum(pepino_miss$altura[pepino_miss$bloco == pepino$bloco[alvo]], na.rm = TRUE)
Glinha <- sum(pepino_miss$altura, na.rm = TRUE)
y_hat <- (n_t * Tlinha + b * Blinha - Glinha) / ((n_t - 1) * (b - 1))
c(T = Tlinha, B = Blinha, G = Glinha, valor_real = valor_real, estimado = y_hat)
```

```
##          T          B          G valor_real   estimado 
##   9.400000  33.100000 108.820000   5.120000   4.691429
```

Com $t=8$ e $b=3$: $\hat y=\dfrac{8\times9{,}40+3\times33{,}10-108{,}82}{7\times2}=4{,}691$ cm. O valor real era $5{,}12$: erro de $-0{,}43$ cm, cerca de 1,8 $\hat\sigma$. A fórmula não "adivinha" a planta: dá o que o modelo aditivo prevê para aquela casela, a partir das outras 23.

#### Dado faltante: a ANOVA com o valor estimado


``` r
pepino_fill <- pepino_miss; pepino_fill$altura[alvo] <- y_hat
tab_fill <- anova(lm(altura ~ tratamento + bloco, data = pepino_fill))
tab_fill
```

```
## Analysis of Variance Table
## 
## Response: altura
##            Df  Sum Sq  Mean Sq F value   Pr(>F)   
## tratamento  7 2.01020 0.287172  6.0117 0.002213 **
## bloco       2 0.00242 0.001208  0.0253 0.975065   
## Residuals  14 0.66877 0.047769                    
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```



O R não sabe que um valor foi inventado: mostra 14 gl de erro. As correções à mão:

- $gl_{Erro}=14-1=13$ e $QM_{Erro}=0{,}6688/13=0{,}0514$.
- Viés de $SQ_{Trat}$: $\dfrac{[33{,}10-7\times4{,}691]^2}{8\times7}=0{,}00121$, logo $SQ_{Trat}^{ajustada}=2{,}0102-0{,}00121=2{,}0090$.
- $F=\dfrac{2{,}0090/7}{0{,}0514}=5{,}58$ com (7, 13) gl, $p=0{,}004$.

#### Dado faltante: o jeito moderno dá o mesmo

Sem inventar nada: ajuste por MQ aos 23 dados, com o bloco **antes** do tratamento (a $SQ_{Trat}$ sequencial fica ajustada por bloco).


``` r
anova(lm(altura ~ bloco + tratamento, data = pepino_miss))
```

```
## Analysis of Variance Table
## 
## Response: altura
##            Df  Sum Sq  Mean Sq F value   Pr(>F)   
## bloco       2 0.00210 0.001050  0.0204 0.979826   
## tratamento  7 2.00900 0.286999  5.5789 0.003856 **
## Residuals  13 0.66877 0.051443                    
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```



$SQ_{Trat}$ ajustada $=2{,}0090$ e $SQ_{Erro}=0{,}6688$ com 13 gl: **idênticos** às correções de Yates. A fórmula de 1933 era o jeito de fazer, à mão, o ajuste por MQ de um delineamento desbalanceado. Hoje basta `lm()` — com a ordem certa (troque para `tratamento + bloco` e a $SQ_{Trat}$ volta a ser a "ingênua": a ortogonalidade se perdeu com a planta). `emmeans()` sobre esse modelo dá as médias ajustadas corretas, com erro-padrão maior para `I1/Si1000`.

### Segundo exemplo: potássio e resistência da fibra de algodão {#dbca-algodao}

Experimento clássico, reproduzido em John & Quenouille (1977): **5 doses de potássio** (K₂O: 36, 54, 72, 108 e 144 libras por acre) aplicadas a algodão em **3 blocos**; resposta = índice de Pressley de resistência da fibra.


``` r
k2o <- tibble(
  resistencia = c(7.62, 8.14, 7.76, 7.17, 7.46,  8.00, 8.15, 7.73, 7.57, 7.68,
                  7.93, 7.87, 7.74, 7.80, 7.21),
  bloco = factor(rep(1:3, each = 5)),
  dose  = factor(rep(c(36, 54, 72, 108, 144), times = 3))
)
```

#### Algodão: os dados no formato tratamento × bloco

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> K₂O (lb/acre) </th>
   <th style="text-align:right;"> Bloco 1 </th>
   <th style="text-align:right;"> Bloco 2 </th>
   <th style="text-align:right;"> Bloco 3 </th>
   <th style="text-align:right;"> Média </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> 36 </td>
   <td style="text-align:right;"> 7.62 </td>
   <td style="text-align:right;"> 8.00 </td>
   <td style="text-align:right;"> 7.93 </td>
   <td style="text-align:right;"> 7.850 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> 54 </td>
   <td style="text-align:right;"> 8.14 </td>
   <td style="text-align:right;"> 8.15 </td>
   <td style="text-align:right;"> 7.87 </td>
   <td style="text-align:right;"> 8.053 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> 72 </td>
   <td style="text-align:right;"> 7.76 </td>
   <td style="text-align:right;"> 7.73 </td>
   <td style="text-align:right;"> 7.74 </td>
   <td style="text-align:right;"> 7.743 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> 108 </td>
   <td style="text-align:right;"> 7.17 </td>
   <td style="text-align:right;"> 7.57 </td>
   <td style="text-align:right;"> 7.80 </td>
   <td style="text-align:right;"> 7.513 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> 144 </td>
   <td style="text-align:right;"> 7.46 </td>
   <td style="text-align:right;"> 7.68 </td>
   <td style="text-align:right;"> 7.21 </td>
   <td style="text-align:right;"> 7.450 </td>
  </tr>
</tbody>
</table>

**Pergunta causal:** aumentar a dose de potássio muda a resistência da fibra? Aqui $t=5$, $b=3$, $N=15$, $gl_{Erro}=8$.

#### Algodão: perfis por bloco e tendência com a dose

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-k2o-plot-1.png" alt="Resistência da fibra de algodão (índice de Pressley) por dose de potássio (K₂O), com uma linha colorida por bloco e a linha preta das médias por dose. A resistência média cai a partir de 54 libras por acre, e as linhas de bloco se cruzam sem um padrão sistemático." width="75%" />
<p class="caption">(\#fig:c4-k2o-plot)Resistência da fibra de algodão (índice de Pressley) por dose de potássio (K₂O), com uma linha colorida por bloco e a linha preta das médias por dose. A resistência média cai a partir de 54 libras por acre, e as linhas de bloco se cruzam sem um padrão sistemático.</p>
</div>

A média (preta) **cai** com a dose a partir de 54 lb/acre. As linhas de bloco se cruzam bastante — em particular, o bloco 3 desce menos que os outros nas doses altas. A dose é quantitativa: os contrastes polinomiais do Capítulo 3 (Seção \@ref(polinomios-ortogonais)) permitiriam testar a tendência linear diretamente; aqui seguimos com o $F$ global.

#### Algodão: ANOVA


``` r
mod_k <- lm(resistencia ~ dose + bloco, data = k2o)
tab_k <- anova(mod_k); tab_k
```

```
## Analysis of Variance Table
## 
## Response: resistencia
##           Df  Sum Sq  Mean Sq F value  Pr(>F)  
## dose       4 0.73244 0.183110  4.1916 0.04037 *
## bloco      2 0.09712 0.048560  1.1116 0.37499  
## Residuals  8 0.34948 0.043685                  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```



- Dose: $F_{4,8}=4{,}19$, $p=0{,}040$ — evidência (moderada, com só 8 gl de erro) de que a dose muda a resistência.
- $\hat\sigma=\sqrt{0{,}04369}=0{,}209$ unidades de Pressley.
- Bloco: $QM_{Bloco}=0{,}0486$, pouco acima de $QM_{Erro}$ (razão 1,11): blocos quase iguais. A ER vai confirmar.

#### Algodão: teste de Tukey passo a passo (1–3)

**Passo 1.** Ajustar o modelo aditivo (feito: `mod_k`) e guardar resíduos $r$ e ajustados $p$.

**Passo 2.** Elevar os ajustados ao quadrado: $p_2=p^2$.

**Passo 3.** Ajustar o **mesmo** modelo aditivo a $p_2$ e guardar os resíduos $r_2$ — a "curvatura" de $p^2$ que efeitos aditivos não explicam.


``` r
r  <- residuals(mod_k)
p2 <- fitted(mod_k)^2
r2 <- residuals(lm(p2 ~ dose + bloco, data = k2o))
k2o %>% mutate(ajustado = fitted(mod_k), r = r, r2 = r2) %>%
  mutate(across(where(is.double), ~ round(.x, 4))) %>% head(6)   # primeiras 6 linhas
```

```
## # A tibble: 6 × 6
##   resistencia bloco dose  ajustado      r      r2
##         <dbl> <fct> <fct>    <dbl>  <dbl>   <dbl>
## 1        7.62 1     36        7.76 -0.138 -0.0236
## 2        8.14 1     54        7.96  0.179 -0.061 
## 3        7.76 1     72        7.65  0.109 -0.0039
## 4        7.17 1     108       7.42 -0.251  0.0384
## 5        7.46 1     144       7.36  0.102  0.05  
## 6        8    2     36        7.95  0.046  0.0266
```

#### Algodão: teste de Tukey (passo 4) e a tabela final

**Passo 4.** Regressão de $r$ em $r_2$ sem intercepto: $r=\gamma\,r_2+e$. A SQ da regressão é $SQ_N$.


``` r
fit_g <- lm(r ~ 0 + r2)
SQ_N_k <- sum(fitted(fit_g)^2)
F_N_k  <- SQ_N_k / ((SQE_k - SQ_N_k) / (8 - 1))      # denominador: resto do erro, 7 gl
c(SQ_N = SQ_N_k, F = F_N_k, p = pf(F_N_k, 1, 7, lower.tail = FALSE))
```

```
##      SQ_N         F         p 
## 0.0141902 0.2962553 0.6031373
```

**Cuidado:** `anova(fit_g)` usaria $14$ gl no denominador (ele não sabe que $r$ já gastou 6 gl em dose e bloco). O denominador correto é $(SQ_{Erro}-SQ_N)/7$.

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Fonte </th>
   <th style="text-align:right;"> gl </th>
   <th style="text-align:right;"> SQ </th>
   <th style="text-align:right;"> QM </th>
   <th style="text-align:right;"> F </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> Dose </td>
   <td style="text-align:right;"> 4 </td>
   <td style="text-align:right;"> 0.73244 </td>
   <td style="text-align:right;"> 0.18311 </td>
   <td style="text-align:right;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Bloco </td>
   <td style="text-align:right;"> 2 </td>
   <td style="text-align:right;"> 0.09712 </td>
   <td style="text-align:right;"> 0.04856 </td>
   <td style="text-align:right;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Erro </td>
   <td style="text-align:right;"> 8 </td>
   <td style="text-align:right;"> 0.34948 </td>
   <td style="text-align:right;"> 0.04369 </td>
   <td style="text-align:right;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;font-style: italic;"> Não aditividade </td>
   <td style="text-align:right;font-style: italic;"> 1 </td>
   <td style="text-align:right;font-style: italic;"> 0.01419 </td>
   <td style="text-align:right;font-style: italic;"> 0.01419 </td>
   <td style="text-align:right;font-style: italic;"> 0.296 </td>
  </tr>
  <tr>
   <td style="text-align:left;font-style: italic;"> Resto </td>
   <td style="text-align:right;font-style: italic;"> 7 </td>
   <td style="text-align:right;font-style: italic;"> 0.33529 </td>
   <td style="text-align:right;font-style: italic;"> 0.04790 </td>
   <td style="text-align:right;font-style: italic;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Total </td>
   <td style="text-align:right;"> 14 </td>
   <td style="text-align:right;"> 1.17904 </td>
   <td style="text-align:right;"> NA </td>
   <td style="text-align:right;"> NA </td>
  </tr>
</tbody>
</table>

#### Algodão: o mesmo com `agricolae::nonadditivity()`


``` r
na_k <- with(k2o, agricolae::nonadditivity(resistencia, bloco, dose,
                                           df = 8, MSerror = QME_k))
```

```
## 
## Tukey's test of nonadditivity
## resistencia 
## 
## P : -0.01640661
## Q : 0.01896922 
## 
## Analysis of Variance Table
## 
## Response: residual
##               Df  Sum Sq  Mean Sq F value Pr(>F)
## Nonadditivity  1 0.01419 0.014190  0.2963 0.6031
## Residuals      7 0.33529 0.047899
```

O pacote reproduz $SQ_N=0{,}01419$, $F_{1,7}=0{,}296$, $p=0{,}603$. **Não há evidência de interação multiplicativa:** os cruzamentos do gráfico de perfis são compatíveis com ruído, e a ANOVA aditiva é adequada. (`P` na saída é a estimativa de $\hat\eta$; ela é quase zero.)

Note que, com só 7 gl de resto, o teste tem pouco poder: "não rejeitar" aqui é ausência de evidência, não prova de aditividade.

#### Algodão: eficiência relativa


``` r
b_k <- 3; t_k <- 5
s2_dca_k <- ((b_k - 1) * QMB_k + b_k * (t_k - 1) * QME_k) / (t_k * b_k - 1)
f1_k <- (t_k - 1) * (b_k - 1); f2_k <- t_k * (b_k - 1)
ER_k <- (f1_k + 1) * (f2_k + 3) / ((f1_k + 3) * (f2_k + 1)) * s2_dca_k / QME_k
c(razao_sem_correcao = s2_dca_k / QME_k, ER = ER_k)
```

```
## razao_sem_correcao                 ER 
##          1.0159421          0.9823572
```

Sem a correção de gl, $\hat\sigma^2_{DCA}/QM_{Erro}=1{,}016$: um ganho de 1,6% — que é o que se costuma reportar. Com a correção pelos gl (8 no DBCA contra 10 num DCA), $ER=0{,}982$: **o ganho some**. Um DCA com 2,95 repetições teria feito o mesmo. Nos dois exemplos, os blocos não capturaram heterogeneidade suficiente para pagar os gl que custaram. Quando é que pagam? A simulação da Seção \@ref(dbca-simulacao) responde.

### Quanto o bloco rende: simulação, teste de aleatorização e não aditividade {#dbca-simulacao}

Os dois exemplos terminaram com eficiência relativa abaixo de 1: os blocos não pagaram os graus de
liberdade que custaram. Isso não diz quando o bloco vale a pena. A simulação a seguir responde,
variando a força do gradiente e mantendo todo o resto fixo; depois, o teste de aleatorização mostra
de onde vem a validade do teste $F$, e um exemplo multiplicativo mostra o teste de Tukey detectando
uma não aditividade real.

#### Quanto o bloco rende? DCA × DBCA na mesma simulação

O campo do início, agora em faixa: 24 parcelas em fila, gradiente linear de fertilidade de amplitude $A$ (em unidades de $\sigma$; $A=0$ = campo uniforme). 4 tratamentos com efeitos $(-0{,}9;\,0;\,0;\,0{,}9)\sigma$, 6 blocos de 4 parcelas vizinhas. Para cada $A$, 4 000 experimentos de cada tipo:

- **DCA:** sorteio completo, análise `y ~ tratamento`.
- **DBCA:** sorteio dentro do bloco, análise `y ~ tratamento + bloco`.

Mesmo campo, mesmos efeitos, mesmos ruídos. Só muda o delineamento.



#### O $QM_{Erro}$ do DCA explode; o do DBCA quase não se mexe

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-sim-qme-plot-1.png" alt="Distribuição do quadrado médio do erro em 4 000 experimentos simulados de cada tipo, para quatro amplitudes A do gradiente de fertilidade (escala logarítmica; tracejado = variância verdadeira 1). O QM do erro do DCA cresce com o gradiente; o do DBCA quase não se altera." width="75%" />
<p class="caption">(\#fig:c4-sim-qme-plot)Distribuição do quadrado médio do erro em 4 000 experimentos simulados de cada tipo, para quatro amplitudes A do gradiente de fertilidade (escala logarítmica; tracejado = variância verdadeira 1). O QM do erro do DCA cresce com o gradiente; o do DBCA quase não se altera.</p>
</div>

Com $A=8$, o $QM_{Erro}$ médio do DCA é 7,03 (o gradiente inteiro foi para o erro); o do DBCA é 1,20 — sobra só o gradiente **dentro** de cada faixa de 4 parcelas.

#### E o poder do teste $F$ acompanha

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-sim-poder-plot-1.png" alt="Poder do teste F de tratamentos a 5% em função da amplitude do gradiente, para o DCA e para o DBCA, na mesma simulação. Com campo uniforme o DCA tem leve vantagem (mais graus de liberdade de erro); com gradiente, só o DBCA mantém o poder." width="75%" />
<p class="caption">(\#fig:c4-sim-poder-plot)Poder do teste F de tratamentos a 5% em função da amplitude do gradiente, para o DCA e para o DBCA, na mesma simulação. Com campo uniforme o DCA tem leve vantagem (mais graus de liberdade de erro); com gradiente, só o DBCA mantém o poder.</p>
</div>

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:right;"> Amplitude </th>
   <th style="text-align:right;"> QME DCA </th>
   <th style="text-align:right;"> QME DBCA </th>
   <th style="text-align:right;"> Poder DCA </th>
   <th style="text-align:right;"> Poder DBCA </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:right;"> 0 </td>
   <td style="text-align:right;"> 0.995 </td>
   <td style="text-align:right;"> 0.993 </td>
   <td style="text-align:right;"> 0.656 </td>
   <td style="text-align:right;"> 0.629 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 2 </td>
   <td style="text-align:right;"> 1.382 </td>
   <td style="text-align:right;"> 1.006 </td>
   <td style="text-align:right;"> 0.500 </td>
   <td style="text-align:right;"> 0.625 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 4 </td>
   <td style="text-align:right;"> 2.519 </td>
   <td style="text-align:right;"> 1.055 </td>
   <td style="text-align:right;"> 0.287 </td>
   <td style="text-align:right;"> 0.590 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 8 </td>
   <td style="text-align:right;"> 7.029 </td>
   <td style="text-align:right;"> 1.201 </td>
   <td style="text-align:right;"> 0.118 </td>
   <td style="text-align:right;"> 0.539 </td>
  </tr>
</tbody>
</table>

#### O que a simulação ensina

- **Campo uniforme ($A=0$):** os dois $QM_{Erro}$ estimam $\sigma^2=1$ (0,995 e 0,993), mas o DCA tem 20 gl de erro contra 15: poder 66% contra 63%. É o pequeno **custo** do bloco inútil — exatamente o que vimos no pepino e no algodão ($ER<1$).
- **Gradiente moderado ($A=4$):** poder 29% (DCA) contra 59% (DBCA).
- **Gradiente forte ($A=8$):** o DCA praticamente não detecta o efeito (12%), o DBCA ainda detecta em 54%.

**Assimetria da decisão:** blocar à toa custa pouco; não blocar quando havia gradiente custa muito. Por isso se bloca **na dúvida**, usando o que se sabe do material — e por isso o $p$ do bloco depois do experimento não é argumento para desfazer a decisão. Note também que nenhum dos dois é viesado: o DCA perde **precisão**, não validade.

#### Teste de aleatorização: o sorteio como distribuição de referência

Sob $H_0$ **forte** de Fisher (nenhuma planta reage a nenhum tratamento), as alturas estão fixas e só o rótulo muda. Refazendo o **mesmo tipo de sorteio** do experimento — permutar rótulos **dentro de cada bloco** — obtém-se a distribuição exata de $F$ sob $H_0$.

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-pepino-permutacao-1.png" alt="Distribuição de aleatorização do F de tratamentos do pepino: 5 000 reatribuições dos rótulos dentro de cada bloco (histograma), a densidade F com 7 e 14 graus de liberdade (curva laranja) e o F observado (linha tracejada)." width="75%" />
<p class="caption">(\#fig:c4-pepino-permutacao)Distribuição de aleatorização do F de tratamentos do pepino: 5 000 reatribuições dos rótulos dentro de cada bloco (histograma), a densidade F com 7 e 14 graus de liberdade (curva laranja) e o F observado (linha tracejada).</p>
</div>

$p$ de aleatorização $=0{,}0064$ contra $p=0{,}004$ da tabela $F$: a curva $F$ é uma boa aproximação da distribuição que **o próprio sorteio** gera. A inferência causal vem do sorteio; a normalidade só fornece um atalho.

#### Quando a aditividade falha: efeito multiplicativo



Simulação: 5 tratamentos, 6 blocos, efeitos que **multiplicam** a resposta (y = rendimento; o tratamento aumenta a resposta numa **porcentagem** fixa do que o bloco já produz).

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-multiplicativo-plot-1.png" alt="Dados simulados com efeitos multiplicativos (5 tratamentos, 6 blocos): na escala original os perfis dos blocos se abrem em leque (não aditividade); na escala logarítmica ficam paralelos, e o modelo aditivo volta a valer." width="75%" />
<p class="caption">(\#fig:c4-multiplicativo-plot)Dados simulados com efeitos multiplicativos (5 tratamentos, 6 blocos): na escala original os perfis dos blocos se abrem em leque (não aditividade); na escala logarítmica ficam paralelos, e o modelo aditivo volta a valer.</p>
</div>

- Escala original: Tukey $F=85{,}7$, $p=< 0{,}001$ — não aditividade detectada; potência sugerida $p\approx1-\hat\eta\bar y=-0{,}15$, perto de **0 (logaritmo)**.
- Após o log: $F=0{,}038$, $p=0{,}847$. A transformação **restaurou** a aditividade, e a ANOVA do DBCA volta a valer na escala log (efeitos lidos como razões).

### O DBCA no R: funções e roteiro {#dbca-no-r}

#### Do desenho ao código


``` r
# tratamento e bloco precisam ser fatores explícitos antes do lm()/aov()
pepino$tratamento <- factor(pepino$tratamento)
pepino$bloco      <- factor(pepino$bloque)

# a ordem tratamento + bloco (e não bloco + tratamento) não muda os testes-F
# de um DBCA balanceado, porque as somas de quadrados são ortogonais aqui
mod_a <- lm(altura ~ tratamento + bloco, data = pepino)
mod_b <- lm(altura ~ bloco + tratamento, data = pepino)
all.equal(anova(mod_a)["tratamento", "F value"], anova(mod_b)["tratamento", "F value"])
```

```
## [1] TRUE
```

Com **desbalanceamento** (dado faltante), use `bloco + tratamento` (SQ sequencial ajustada) ou `car::Anova(mod, type = 2)`.

#### Sorteando o plano com `agricolae::design.rcbd()`


``` r
plano <- agricolae::design.rcbd(trt = levels(pepino$tratamento), r = 3, seed = 2026, serie = 1)
livro <- plano$book; names(livro)[3] <- "trat"
livro %>% mutate(posicao = paste0("pos", plots %% 10)) %>%
  pivot_wider(id_cols = block, names_from = posicao, values_from = trat)
```

```
## # A tibble: 3 × 9
##   block pos1       pos2       pos3        pos4      pos5       pos6  pos7  pos8 
##   <fct> <fct>      <fct>      <fct>       <fct>     <fct>      <fct> <fct> <fct>
## 1 1     I0.5/Si0   I0.5/Si500 I0.5/Si1500 I1/Si0    I0.5/Si10… I1/S… I1/S… I1/S…
## 2 2     I1/Si0     I0.5/Si0   I0.5/Si1000 I1/Si1000 I0.5/Si15… I0.5… I1/S… I1/S…
## 3 3     I0.5/Si500 I1/Si0     I1/Si1000   I0.5/Si0  I0.5/Si15… I1/S… I1/S… I0.5…
```

Cada linha é um bloco (área), cada coluna uma posição dentro dela. Guarde a **semente** e o plano: ele é parte do protocolo, e é o que permite refazer o teste de aleatorização depois.

#### Uma função para o teste de não aditividade de Tukey


``` r
tukey_nao_aditividade <- function(y, trat, bloco) {
  trat <- factor(trat); bloco <- factor(bloco)
  mod  <- lm(y ~ trat + bloco)
  q    <- fitted(mod)^2                       # covariável de 1 gl
  aux  <- anova(lm(y ~ trat + bloco + q))     # SQ sequencial de q = SQ_N
  c(SQ_N = aux["q", "Sum Sq"], F = aux["q", "F value"],
    gl_resto = aux["Residuals", "Df"], p = aux["q", "Pr(>F)"])
}
rbind(pepino  = tukey_nao_aditividade(pepino$altura, pepino$tratamento, pepino$bloco),
      algodao = tukey_nao_aditividade(k2o$resistencia, k2o$dose, k2o$bloco))
```

```
##                SQ_N          F gl_resto         p
## pepino  0.001820434 0.03057229       13 0.8638918
## algodao 0.014190197 0.29625529        7 0.6031373
```

Sem pacote extra: dois `lm()` e a ANOVA sequencial. Confere com a fórmula e com o `agricolae`.

#### Uma função para a eficiência relativa


``` r
eficiencia_relativa <- function(mod, bloco = "bloco") {
  a <- anova(mod)
  b <- a[bloco, "Df"] + 1
  t <- (a["Residuals", "Df"] / (b - 1)) + 1           # (t-1)(b-1) = gl_erro
  QMB <- a[bloco, "Mean Sq"]; QME <- a["Residuals", "Mean Sq"]
  s2_dca <- ((b - 1) * QMB + b * (t - 1) * QME) / (t * b - 1)
  f1 <- (t - 1) * (b - 1); f2 <- t * (b - 1)
  c(razao = s2_dca / QME, ER = (f1 + 1) * (f2 + 3) / ((f1 + 3) * (f2 + 1)) * s2_dca / QME)
}
rbind(pepino = eficiencia_relativa(mod_dbca), algodao = eficiencia_relativa(mod_k))
```

```
##             razao        ER
## pepino  0.9231046 0.9103281
## algodao 1.0159421 0.9823572
```

Vale só para DBCA **balanceado** com um termo de bloco (o $t$ é recuperado dos gl).

#### Bloco aleatório com `lmer()` (algodão)


``` r
mod_misto <- lmerTest::lmer(resistencia ~ dose + (1 | bloco), data = k2o)
lme4::VarCorr(mod_misto)
```

```
##  Groups   Name        Std.Dev.
##  bloco    (Intercept) 0.031225
##  Residual             0.209010
```

``` r
anova(mod_misto)
```

```
## Type III Analysis of Variance Table with Satterthwaite's method
##       Sum Sq Mean Sq NumDF DenDF F value  Pr(>F)  
## dose 0.73244 0.18311     4     8  4.1916 0.04037 *
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```



$F$ da dose: 4,192 com (4, 8) gl — **idêntico** ao do modelo com bloco fixo. $\hat\sigma^2_\beta=0{,}00097$ $=(QM_{Bloco}-QM_{Erro})/t=(0{,}04856-0{,}04369)/5$: as áreas quase não variam. Com $QM_{Bloco}<QM_{Erro}$ (pepino), a estimativa REML (máxima verossimilhança restrita) seria 0 e o `lmer()` avisaria de ajuste singular.

```{=html}
<div class="caixa-discussao">
<strong>Para discutir</strong>
<ol>
<li>Se, neste experimento, o quadrado médio de blocos tivesse sido bem maior que o quadrado médio
do erro, o que isso indicaria sobre a decisão original de blocar por área do viveiro?</li>
<li>O modelo do DBCA não inclui interação tratamento$\times$bloco. O que essa suposição de
aditividade significa em termos práticos — por exemplo, é razoável supor que a diferença entre
duas doses de silício seja a mesma nos três blocos deste experimento?</li>
<li>Por que não se deve decidir remover o termo de bloco do modelo com base no teste $F$ de
blocos não ser significativo?</li>
</ol>
</div>
```

## Teste de Friedman {#friedman}

Quando a suposição de normalidade dos erros é implausível — respostas em escala ordinal, poucos
blocos, distribuições muito assimétricas — o **teste de Friedman** [@friedman1937] oferece uma
alternativa não paramétrica ao DBCA. É particularmente natural quando **o bloco é o próprio
sujeito** em um desenho de medidas repetidas: cada indivíduo é observado sob todos os tratamentos,
e a comparação entre tratamentos é feita *dentro* de cada indivíduo, exatamente como no DBCA.

### Postos dentro do bloco e a hipótese nula {#friedman-postos}

#### Quando o DBCA (blocos completos aleatorizados) não serve

O DBCA assume $\varepsilon_{ij}\sim N(0,\sigma^2)$. Isso fica implausível quando:

- a resposta é **ordinal** (ranking, escala Likert): "4" não está a uma distância bem definida de "3";
- há **poucos blocos** e distribuição muito **assimétrica**: o teorema central do limite ainda não ajudou;
- há **valores extremos** (um erro de digitação, um paciente atípico) que dominam a soma de quadrados.

O **teste de Friedman** (Friedman, 1937) troca a suposição de normalidade por uma suposição bem
mais fraca: sob $H_0$, qualquer ordenação dos $t$ tratamentos dentro de um bloco é igualmente
provável.

Especialmente natural quando **bloco = sujeito** em medidas repetidas: cada pessoa é comparada
**consigo mesma**, e só a ordem das suas respostas importa.

#### Intuição: um único valor errado derruba a ANOVA



<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-outlier-fig-1.png" alt="Três tratamentos em blocos, com os dados originais e com um único valor digitado errado (+25) no tratamento A do bloco 3. Um só valor extremo desloca a média de A e infla a variância do erro da ANOVA." width="75%" />
<p class="caption">(\#fig:c4-outlier-fig)Três tratamentos em blocos, com os dados originais e com um único valor digitado errado (+25) no tratamento A do bloco 3. Um só valor extremo desloca a média de A e infla a variância do erro da ANOVA.</p>
</div>

8 blocos, 3 tratamentos; em **todos** os blocos a ordem é A < B < C.

| | ANOVA do DBCA | Friedman |
|---|---|---|
| correto | $p$ = < 0,001 | $p$ = < 0,001 |
| com erro | $p$ = 0,711 | $p$ = 0,005 |

Um único valor errado (linha vermelha) infla a SQ (soma de quadrados) do erro e a ANOVA perde
o efeito ($F$ cai de 93,5 para 0,35). No Friedman, o valor errado
só troca a ordem **dentro do bloco 3**: ele conta como "A é o maior", não como "A é 25 unidades
maior".

#### A ideia: substituir valores por postos **dentro** de cada bloco

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Bloco </th>
   <th style="text-align:center;"> A </th>
   <th style="text-align:center;"> B </th>
   <th style="text-align:center;"> C </th>
   <th style="text-align:center;"> posto A </th>
   <th style="text-align:center;"> posto B </th>
   <th style="text-align:center;"> posto C </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 20.4 </td>
   <td style="text-align:center;"> 22.1 </td>
   <td style="text-align:center;"> 22.8 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 3 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 15.6 </td>
   <td style="text-align:center;"> 16.4 </td>
   <td style="text-align:center;"> 18.2 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 3 </td>
  </tr>
  <tr>
   <td style="text-align:center;background-color: rgba(253, 226, 226, 1) !important;"> 3 </td>
   <td style="text-align:center;background-color: rgba(253, 226, 226, 1) !important;"> 41.8 </td>
   <td style="text-align:center;background-color: rgba(253, 226, 226, 1) !important;"> 18.4 </td>
   <td style="text-align:center;background-color: rgba(253, 226, 226, 1) !important;"> 19.3 </td>
   <td style="text-align:center;background-color: rgba(253, 226, 226, 1) !important;"> 3 </td>
   <td style="text-align:center;background-color: rgba(253, 226, 226, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(253, 226, 226, 1) !important;"> 2 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 23.8 </td>
   <td style="text-align:center;"> 25.0 </td>
   <td style="text-align:center;"> 26.0 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 3 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 22.4 </td>
   <td style="text-align:center;"> 22.5 </td>
   <td style="text-align:center;"> 24.3 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 3 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> 17.1 </td>
   <td style="text-align:center;"> 17.3 </td>
   <td style="text-align:center;"> 19.0 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 3 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 7 </td>
   <td style="text-align:center;"> 19.9 </td>
   <td style="text-align:center;"> 21.4 </td>
   <td style="text-align:center;"> 22.5 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 3 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 8 </td>
   <td style="text-align:center;"> 16.8 </td>
   <td style="text-align:center;"> 18.1 </td>
   <td style="text-align:center;"> 19.8 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 3 </td>
  </tr>
</tbody>
</table>

- Cada linha vira uma **permutação** de $1, 2, 3$: o nível do bloco (blocos 2 e 5 respondem ~26, os outros ~17–20) desaparece **por construção** — a soma dos postos de toda linha é $t(t+1)/2 = 6$.
- O valor extremo do bloco 3 vira apenas um "3" no lugar de um "1".

#### A hipótese nula em resultados potenciais

Para o bloco $j$ (um paciente), sejam $Y_j(1), \dots, Y_j(t)$ as respostas **potenciais** sob cada um dos $t$ tratamentos. O sorteio decide qual tratamento ocupa cada posição (sessão) do bloco.

**$H_0$ "afiada" de Fisher:** $Y_j(1) = Y_j(2) = \cdots = Y_j(t)$ para **todo** bloco $j$ — o tratamento não muda nada em ninguém.

Sob ela, o vetor de respostas do bloco é fixo; o sorteio só troca os **rótulos**. Então a atribuição dos postos $1,\dots,t$ aos tratamentos é uma das $t!$ permutações, **todas igualmente prováveis**, e independente entre blocos. A distribuição nula do teste vem do **sorteio**, não de um modelo para os erros.

**$H_0$ distribucional (mais fraca):** dentro de cada bloco, $(Y_{1j},\dots,Y_{tj})$ é **permutável** — as $t$ distribuições $F_{1j}=\cdots=F_{tj}$ coincidem. A alternativa de interesse é de **deslocamento**: algum tratamento tende a produzir respostas maiores que outro.

#### Como os postos se comportam sob $H_0$

Seja $r_{ij}$ o posto do tratamento $i$ no bloco $j$. Sob $H_0$, $r_{ij}$ é uniforme em $\{1,\dots,t\}$:

$$E(r_{ij}) = \frac{t+1}{2}, \qquad \mathrm{Var}(r_{ij}) = \frac{t^2-1}{12}, \qquad \mathrm{Cov}(r_{ij}, r_{i'j}) = -\frac{t+1}{12}\ (i\neq i').$$

A covariância sai de $\mathrm{Var}\big(\sum_i r_{ij}\big) = 0$ (a soma da linha é fixa): $t\,\mathrm{Var} + t(t-1)\,\mathrm{Cov} = 0$.

Somando nos $b$ blocos independentes, para $R_i = \sum_j r_{ij}$:

$$E(R_i) = \frac{b(t+1)}{2}, \qquad \mathrm{Var}(R_i) = \frac{b(t^2-1)}{12}, \qquad \mathrm{Var}(R_i - R_{i'}) = \frac{b\,t(t+1)}{6}.$$

A última é a base do pós-teste de Nemenyi; as duas primeiras, da estatística de Friedman.

### A estatística de Friedman e sua distribuição {#friedman-estatistica}

#### A estatística de Friedman

Dentro de cada bloco $j$, atribua postos $1,\dots,t$ às $t$ respostas. Sejam
$R_i=\sum_j \text{posto}(Y_{ij})$ as somas de posto por tratamento.

$$F_r = \frac{12}{bt(t+1)}\sum_{i=1}^t \Big(R_i - \frac{b(t+1)}{2}\Big)^2 = \frac{12}{bt(t+1)}\sum_{i=1}^t R_i^2 - 3b(t+1)$$

**De onde vem o 12/(bt(t+1)).** Padronizando cada $R_i$ pela sua variância, $\sum_i (R_i - E R_i)^2 / \mathrm{Var}(R_i)$ teria esperança $t$; mas os $R_i$ somam uma constante (perde-se 1 grau de liberdade, gl), e o fator $(t-1)/t$ corrige isso: $\frac{12}{b(t^2-1)}\cdot\frac{t-1}{t} = \frac{12}{bt(t+1)}$.

Sob $H_0$, pelo teorema central do limite aplicado aos $b$ blocos independentes, $F_r \overset{aprox}{\sim} \chi^2_{t-1}$.

Preço da robustez: quando a normalidade **de fato** vale, o teste de Friedman é menos sensível que
a ANOVA do DBCA — ele usa só a ordem das respostas dentro de cada bloco, não seus valores exatos.
A eficiência relativa assintótica é $0{,}955\,t/(t+1)$: cerca de 72% com $t=3$, 76% com $t=4$.

#### Empates: postos médios e a correção $C$

Respostas iguais no mesmo bloco recebem o **posto médio** (dois empatados nos postos 1 e 2 recebem 1,5 cada). Isso **reduz** a variância dos postos, e $F_r$ sem correção fica pequeno demais (conservador).

Se o bloco $j$ tem grupos de empate de tamanhos $\tau_{j1}, \tau_{j2}, \dots$:

$$C = 1 - \frac{\sum_j \sum_g (\tau_{jg}^3 - \tau_{jg})}{b\,t\,(t^2 - 1)}, \qquad F_r^{*} = \frac{F_r}{C}.$$

- Sem empates, $C = 1$.
- Um par empatado num bloco contribui $2^3 - 2 = 6$ ao numerador.
- É exatamente o que `friedman.test()` calcula; em escala Likert, com muitos empates, a correção pode mudar bastante o valor.

#### Qui-quadrado × distribuição exata

Para $b$ pequeno a distribuição de $F_r$ é **discreta** e o qui-quadrado pode errar. Com $t=3$ e $b=4$ há só $6^4 = 1296$ configurações de postos igualmente prováveis: dá para enumerar todas.

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-friedman-exata-1.png" alt="Distribuição exata da estatística de Friedman sob a hipótese nula, obtida enumerando as ordenações dentro dos blocos, comparada com a aproximação qui-quadrado com t - 1 graus de liberdade." width="75%" />
<p class="caption">(\#fig:c4-friedman-exata)Distribuição exata da estatística de Friedman sob a hipótese nula, obtida enumerando as ordenações dentro dos blocos, comparada com a aproximação qui-quadrado com t - 1 graus de liberdade.</p>
</div>

$P(F_r \ge 6{,}5)$: exata = 0,042, qui-quadrado = 0,039. $P(F_r \ge 8)$: exata = 0,005, qui-quadrado = 0,018. Com poucos blocos, prefira a distribuição exata ou a de **permutação** (sorteando de novo a ordem dentro de cada bloco), que é a própria distribuição de aleatorização.

### E se o Friedman rejeitasse $H_0$? O pós-teste de Nemenyi {#nemenyi}

Friedman diz *que* há diferença, não *onde* — o mesmo problema do teste $F$ da ANOVA (Capítulo 3, Seção \@ref(comparacoes-multiplas)). O
pós-teste padrão para postos em blocos é o de **Nemenyi (1963)**: com $\bar R_i$ o posto **médio** do tratamento $i$ nos $b$ blocos, dois tratamentos diferem se

$$|\bar R_i - \bar R_j| > \underbrace{\frac{q_\alpha}{\sqrt2}}_{\text{amplitude studentizada}} \sqrt{\frac{t(t+1)}{6b}} \;=\; \text{DC}\ (\text{diferença crítica}).$$

**De onde vem a DC.** Da seção anterior, $\mathrm{Var}(\bar R_i - \bar R_j) = t(t+1)/(6b)$. Para $b$ moderado, as $t$ médias de postos se comportam como $t$ normais; a maior diferença entre elas, dividida pelo desvio-padrão de **uma** média, segue a amplitude studentizada $q_{\alpha;\,t,\infty}$ (a mesma do Tukey, com gl infinitos porque a variância é conhecida sob $H_0$). O $\sqrt2$ converte o desvio-padrão da diferença no de uma média.

- A DC **não depende dos dados**, só de $t$, $b$ e $\alpha$: dá para calcular antes do experimento.
- Ela cai com $\sqrt b$: dobrar o número de blocos reduz a DC em cerca de 29%.

#### Nemenyi: cuidados

**Cuidado, não é automático**: a distância crítica de Nemenyi vem de uma aproximação diferente da
usada no próprio teste de Friedman — em amostras pequenas, os dois podem **discordar**
(Nemenyi aponta uma diferença de par que o omnibus não confirmou, ou vice-versa). Por isso, na
dúvida, prefira reportar o pós-teste só quando o Friedman global já rejeitou $H_0$, e trate
divergências como sinal de que $b$ é pequeno demais para conclusões firmes por par.

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:c4-nemenyi-dc-tabela)Diferença crítica de Nemenyi (5%) em postos médios</caption>
 <thead>
  <tr>
   <th style="text-align:right;"> t </th>
   <th style="text-align:right;"> b = 6 </th>
   <th style="text-align:right;"> b = 10 </th>
   <th style="text-align:right;"> b = 20 </th>
   <th style="text-align:right;"> b = 40 </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:right;"> 3 </td>
   <td style="text-align:right;"> 1.35 </td>
   <td style="text-align:right;"> 1.05 </td>
   <td style="text-align:right;"> 0.74 </td>
   <td style="text-align:right;"> 0.52 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 4 </td>
   <td style="text-align:right;"> 1.91 </td>
   <td style="text-align:right;"> 1.48 </td>
   <td style="text-align:right;"> 1.05 </td>
   <td style="text-align:right;"> 0.74 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 5 </td>
   <td style="text-align:right;"> 2.49 </td>
   <td style="text-align:right;"> 1.93 </td>
   <td style="text-align:right;"> 1.36 </td>
   <td style="text-align:right;"> 0.96 </td>
  </tr>
</tbody>
</table>

Os postos médios variam de 1 a $t$; com $t=4$ e $b=6$ a DC passa de 1,9 — quase metade da escala inteira.

### Estrutura do DBCA de medidas repetidas {#friedman-hasse}

<div class="figure" style="text-align: center">
<img src="figuras/hasse/c4-10-friedman.svg" alt="Diagrama de Hasse do DBCA de medidas repetidas da terapia: paciente (bloco) e técnica cruzados, convergindo no erro; os graus de liberdade saem da contagem de classes de cada termo." width="100%" />
<p class="caption">(\#fig:c4-hasse-terapia)Diagrama de Hasse do DBCA de medidas repetidas da terapia: paciente (bloco) e técnica cruzados, convergindo no erro; os graus de liberdade saem da contagem de classes de cada termo.</p>
</div>

**Classes → gl.** O gl de cada nó é o número de classes menos o gl de tudo que está acima:

- Técnica: $3 - 1 = 2$; Paciente: $12 - 1 = 11$;
- Erro: $36 - 1 - 2 - 11 = 22$.

Técnica e Paciente estão no **mesmo nível** (cruzados) e **todo** paciente recebe **toda** técnica uma vez: a estrutura é **ortogonal**, e as SQ se separam sem depender da ordem.

O teste de Friedman usa a mesma estrutura: os postos dentro de linha zeram a SQ de Paciente por construção e comparam Técnica contra o que sobra.

### Exemplo: técnicas terapêuticas, bloco = paciente {#friedman-terapia}

```{=html}
<div class="caixa-aplicacao">
<strong>Aplicação — Psicologia: bloco = paciente em um desenho terapêutico</strong><br>
Uma clínica compara três técnicas terapêuticas breves — <strong>TCC</strong> (terapia
cognitivo-comportamental), <strong>terapia interpessoal</strong> e <strong>ativação
comportamental</strong> — quanto à redução percentual de sintomas depressivos autorreportados.
Doze pacientes (o <strong>bloco</strong>) recebem, cada um, as três técnicas em sessões
diferentes, em ordem aleatorizada, com período de washout entre elas. A resposta é assimétrica à
direita (a maioria melhora pouco, alguns melhoram muito), o que torna a suposição de normalidade
do DBCA questionável com apenas 12 blocos.
</div>
```

Três técnicas terapêuticas breves — **TCC** (terapia cognitivo-comportamental), **terapia interpessoal**, **ativação
comportamental** — comparadas quanto à redução percentual de sintomas depressivos.

- 12 pacientes (**bloco**), cada um recebe as 3 técnicas em ordem aleatorizada, com *washout*.
- Resposta assimétrica à direita: normalidade questionável com só 12 blocos → Friedman.

**Pergunta causal:** para um mesmo paciente, alguma técnica tende a produzir redução maior que outra? Em resultados potenciais, comparamos $Y_j(\text{TCC})$, $Y_j(\text{TI})$ e $Y_j(\text{AC})$ do **mesmo** paciente $j$ — possível aqui porque cada paciente passa por todas.

#### Quem decidiu a ordem das técnicas?

**O sorteio:** cada paciente recebe as três técnicas numa ordem sorteada, com *washout* entre elas.

**A versão não controlada:** prontuários em que cada paciente passou pelas técnicas na ordem que o terapeuta achou adequada (começando pela mais leve, por exemplo).

- A técnica aplicada por último coincidiria com o paciente que já está melhorando, ou mais cansado do tratamento.
- O bloco "paciente" continuaria removendo as diferenças entre pacientes, mas não a confusão entre **técnica** e **posição na sequência**.

#### Simulando os dados


``` r
set.seed(2026)
n_pac <- 12
tecnicas <- c("TCC", "Terapia_Interpessoal", "Ativacao_Comportamental")
efeito_pac <- rexp(n_pac, rate = 1 / 8)            # heterogeneidade entre pacientes, assimétrica
efeito_tec <- c(TCC = 2, Terapia_Interpessoal = 0, Ativacao_Comportamental = 4)

dados_terapia <- expand_grid(paciente = 1:n_pac, tecnica = tecnicas) %>%
  mutate(
    tecnica = factor(tecnica, levels = tecnicas),
    reducao = round(5 + efeito_pac[paciente] + efeito_tec[as.character(tecnica)] +
                     rexp(n(), rate = 1 / 2), 1)
  )

mat <- dados_terapia %>%
  pivot_wider(names_from = tecnica, values_from = reducao) %>%
  dplyr::select(-paciente) %>% as.matrix()
```

Na simulação **há** efeito: a ativação comportamental soma 4 pontos e a TCC 2, frente à terapia interpessoal. O erro é exponencial (assimétrico), e o efeito do paciente também.

#### Como são os dados: uma linha por paciente (bloco), com os postos

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Paciente </th>
   <th style="text-align:center;"> TCC </th>
   <th style="text-align:center;"> Interpessoal </th>
   <th style="text-align:center;"> Ativação </th>
   <th style="text-align:center;"> posto TCC </th>
   <th style="text-align:center;"> posto TI </th>
   <th style="text-align:center;"> posto AC </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 33.7 </td>
   <td style="text-align:center;"> 36.1 </td>
   <td style="text-align:center;"> 34.5 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 15.2 </td>
   <td style="text-align:center;"> 12.8 </td>
   <td style="text-align:center;"> 14.5 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 10.3 </td>
   <td style="text-align:center;"> 7.8 </td>
   <td style="text-align:center;"> 12.4 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 7.6 </td>
   <td style="text-align:center;"> 9.0 </td>
   <td style="text-align:center;"> 11.5 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 12.4 </td>
   <td style="text-align:center;"> 11.6 </td>
   <td style="text-align:center;"> 14.6 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> 51.5 </td>
   <td style="text-align:center;"> 45.7 </td>
   <td style="text-align:center;"> 49.7 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 7 </td>
   <td style="text-align:center;"> 16.1 </td>
   <td style="text-align:center;"> 20.3 </td>
   <td style="text-align:center;"> 18.3 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 8 </td>
   <td style="text-align:center;"> 9.2 </td>
   <td style="text-align:center;"> 8.4 </td>
   <td style="text-align:center;"> 10.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 9 </td>
   <td style="text-align:center;"> 19.2 </td>
   <td style="text-align:center;"> 15.0 </td>
   <td style="text-align:center;"> 24.9 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 10 </td>
   <td style="text-align:center;"> 9.7 </td>
   <td style="text-align:center;"> 7.8 </td>
   <td style="text-align:center;"> 12.6 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 11 </td>
   <td style="text-align:center;"> 11.5 </td>
   <td style="text-align:center;"> 7.4 </td>
   <td style="text-align:center;"> 10.7 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 12 </td>
   <td style="text-align:center;"> 17.5 </td>
   <td style="text-align:center;"> 15.7 </td>
   <td style="text-align:center;"> 17.3 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2 </td>
  </tr>
</tbody>
</table>

<br>
Redução de sintomas (%) e **postos dentro da linha** (1 = menor redução daquele paciente). Friedman só usa os postos: o paciente 6, que melhora muito com tudo, pesa o mesmo que um que melhora pouco. O paciente  (amarelo) tem **empate**: TCC e terapia interpessoal valem , e cada uma recebe o posto médio 1,5.

#### Uma linha por paciente

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-friedman-perfis-1.png" alt="Redução de sintomas (%) dos 12 pacientes sob as três técnicas terapêuticas, com uma linha por paciente (bloco): as diferenças entre pacientes são grandes, e a comparação de interesse é dentro de cada linha." width="75%" />
<p class="caption">(\#fig:c4-friedman-perfis)Redução de sintomas (%) dos 12 pacientes sob as três técnicas terapêuticas, com uma linha por paciente (bloco): as diferenças entre pacientes são grandes, e a comparação de interesse é dentro de cada linha.</p>
</div>

Assimetria à direita (poucos melhoram muito) e linhas que se cruzam bastante — poucos pacientes
mantêm a mesma ordenação relativa entre técnicas. A diferença **entre pacientes** (altura das linhas) é muito maior que a diferença **entre técnicas** (inclinação): é por isso que o bloco é indispensável.

#### O mesmo gráfico, em postos

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-friedman-postos-fig-1.png" alt="Os mesmos dados da terapia convertidos em postos dentro de cada paciente: a escala de cada paciente desaparece e resta só a ordenação das três técnicas." width="75%" />
<p class="caption">(\#fig:c4-friedman-postos-fig)Os mesmos dados da terapia convertidos em postos dentro de cada paciente: a escala de cada paciente desaparece e resta só a ordenação das três técnicas.</p>
</div>

A coluna da ativação comportamental tem mais "3" (azul) que as outras: em 6 dos 12 pacientes ela foi a melhor. Mas TCC e terapia interpessoal estão misturadas. Os postos tiram a altura das linhas e deixam só a ordem.

#### A estatística, passo a passo à mão

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Técnica </th>
   <th style="text-align:center;"> R_i </th>
   <th style="text-align:center;"> E(R_i) = b(t+1)/2 </th>
   <th style="text-align:center;"> R_i − E(R_i) </th>
   <th style="text-align:center;"> (R_i − E(R_i))² </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> TCC </td>
   <td style="text-align:center;"> 25 </td>
   <td style="text-align:center;"> 24 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 1 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> Interpessoal </td>
   <td style="text-align:center;"> 17 </td>
   <td style="text-align:center;"> 24 </td>
   <td style="text-align:center;"> -7 </td>
   <td style="text-align:center;"> 49 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> Ativação </td>
   <td style="text-align:center;"> 30 </td>
   <td style="text-align:center;"> 24 </td>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> 36 </td>
  </tr>
  <tr>
   <td style="text-align:center;font-weight: bold;"> Soma </td>
   <td style="text-align:center;font-weight: bold;"> 72 </td>
   <td style="text-align:center;font-weight: bold;"> 72 </td>
   <td style="text-align:center;font-weight: bold;"> 0 </td>
   <td style="text-align:center;font-weight: bold;"> 86 </td>
  </tr>
</tbody>
</table>

Com $b = 12$ e $t = 3$:

$$F_r = \frac{12}{12 \cdot 3 \cdot 4}\times 86{,}00 = 7{,}1667.$$

A soma dos $R_i$ é sempre $bt(t+1)/2 = 72$, por isso os desvios somam zero e só $t - 1 = 2$ deles são livres.

#### Correção de empates e conferência com `friedman.test()`


``` r
tam_emp <- unlist(apply(mat, 1, function(x) table(x)))   # tamanhos dos grupos de valores
C <- 1 - sum(tam_emp^3 - tam_emp) / (b_ * t_ * (t_^2 - 1))
c(Fr_sem_correcao = Fr_sem, C = C, Fr_corrigido = Fr_sem / C)
```

```
## Fr_sem_correcao               C    Fr_corrigido 
##        7.166667        1.000000        7.166667
```

``` r
friedman.test(mat)
```

```
## 
## 	Friedman rank sum test
## 
## data:  mat
## Friedman chi-squared = 7.1667, df = 2, p-value = 0.02778
```



Um único par empatado (paciente ) dá $C = 1 - 6/288 = 1{,}0000$, e $F_r^* = 7{,}1667$, exatamente o `Friedman chi-squared` do R.

#### Interpretando

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Técnica </th>
   <th style="text-align:right;"> Soma de postos </th>
   <th style="text-align:right;"> Posto médio </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> TCC </td>
   <td style="text-align:right;"> 25 </td>
   <td style="text-align:right;"> 2.08 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Interpessoal </td>
   <td style="text-align:right;"> 17 </td>
   <td style="text-align:right;"> 1.42 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Ativação </td>
   <td style="text-align:right;"> 30 </td>
   <td style="text-align:right;"> 2.50 </td>
  </tr>
</tbody>
</table>

$\chi^2_2=$ 7,17, $p=$ 0,03: sem evidência de diferença sistemática, apesar de a ativação
comportamental ter a maior soma de postos (mais frequentemente "melhor" por paciente) — a
diferença não supera a variabilidade entre pacientes com apenas 12 blocos.

**Não rejeitar não é provar igualdade**: a simulação **tem** efeito (4 pontos para a ativação). O teste não teve sensibilidade para detectá-lo com 12 pacientes e erro assimétrico — um problema de poder, não uma prova de que as técnicas são equivalentes.

#### Distribuição exata por permutação


``` r
set.seed(1)
fr_stat <- function(m) unname(friedman.test(m)$statistic)
perm <- replicate(5000, fr_stat(t(apply(mat, 1, sample))))   # re-sorteia a ordem em cada paciente
p_perm <- mean(perm >= fr_stat(mat))
```

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-friedman-perm-fig-1.png" alt="Distribuição por permutação da estatística de Friedman (5 000 reatribuições da ordem dentro de cada paciente, histograma), a densidade qui-quadrado com 2 graus de liberdade (curva) e o valor observado (tracejado)." width="75%" />
<p class="caption">(\#fig:c4-friedman-perm-fig)Distribuição por permutação da estatística de Friedman (5 000 reatribuições da ordem dentro de cada paciente, histograma), a densidade qui-quadrado com 2 graus de liberdade (curva) e o valor observado (tracejado).</p>
</div>

$p$ por permutação = 0,027; $p$ pelo qui-quadrado = 0,028. Com 12 blocos as duas distribuições quase coincidem (histograma × curva vermelha): a aproximação é boa aqui. A permutação reproduz o **próprio sorteio** do experimento — é a $H_0$ de Fisher da Seção \@ref(friedman-postos) posta em prática.

#### Os mesmos dados na ANOVA do DBCA


``` r
fit_ter <- lm(reducao ~ factor(paciente) + tecnica, data = dados_terapia)
anova(fit_ter)
```

```
## Analysis of Variance Table
## 
## Response: reducao
##                  Df Sum Sq Mean Sq  F value    Pr(>F)    
## factor(paciente) 11 4884.2  444.02 117.7265 < 2.2e-16 ***
## tecnica           2   46.5   23.25   6.1632  0.007495 ** 
## Residuals        22   83.0    3.77                       
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```



- Técnica: $F$ = 6,16, $p$ = 0,01. Friedman deu $p$ = 0,03: as duas análises **concordam** — nenhuma detecta o efeito.
- Paciente: $F$ = 117,7. A SQ de pacientes (4884) é 59 vezes a SQ residual: sem bloco, esse volume iria para o erro.

#### Diagnóstico do DBCA nos dados de terapia

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-terapia-diag-1.png" alt="Diagnóstico dos resíduos da ANOVA do DBCA ajustada aos dados da terapia: resíduo contra ajustado e gráfico quantil-quantil normal." width="75%" />
<p class="caption">(\#fig:c4-terapia-diag)Diagnóstico dos resíduos da ANOVA do DBCA ajustada aos dados da terapia: resíduo contra ajustado e gráfico quantil-quantil normal.</p>
</div>

Shapiro-Wilk: $W$ = 0,965, $p$ = 0,30. Os resíduos **não** parecem tão anormais: o efeito do paciente (a parte mais assimétrica) foi absorvido pelo bloco, e o erro exponencial com 22 gl não chega a destoar do Q-Q. Lição: a "falta de normalidade" que motiva o Friedman é a **do erro**, e é aqui que se olha — não no histograma bruto da resposta.

### Exemplo: usabilidade de interfaces em escala Likert {#friedman-likert}

Uma equipe de produto compara **4 protótipos de interface** (A, B, C, D) de um aplicativo. Cada um de **10 usuários** (o bloco) usa os quatro, em **ordem sorteada**, e dá uma nota de facilidade de uso em escala **Likert de 1 a 7**.

- A resposta é **ordinal**: a distância entre "6" e "7" não precisa ser a mesma que entre "3" e "4".
- Usuários têm "régua" própria (uns dão notas altas a tudo): o usuário é o bloco natural.
- Com 7 categorias e 4 protótipos, **empates** dentro do usuário serão frequentes.

**Pergunta causal:** para um mesmo usuário, algum protótipo é percebido como mais fácil que outro?



#### Os dados: notas e postos por usuário

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Usuário </th>
   <th style="text-align:center;"> A </th>
   <th style="text-align:center;"> B </th>
   <th style="text-align:center;"> C </th>
   <th style="text-align:center;"> D </th>
   <th style="text-align:center;"> posto A </th>
   <th style="text-align:center;"> posto B </th>
   <th style="text-align:center;"> posto C </th>
   <th style="text-align:center;"> posto D </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 7 </td>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 4.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2.0 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2.5 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 4.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2.5 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> 7 </td>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 4.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2.0 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2.5 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2.5 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 4.0 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 4.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2.0 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2.5 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2.5 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2.5 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2.5 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 7 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 2.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3.5 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3.5 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 8 </td>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1.0 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 9 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3.0 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 10 </td>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1.5 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 3.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 4.0 </td>
   <td style="text-align:center;background-color: rgba(238, 244, 251, 1) !important;"> 1.5 </td>
  </tr>
</tbody>
</table>

Todos os 10 usuários têm ao menos um empate (veja os postos x,5). O protótipo C tem posto médio 3,30, o A 1,75.

#### Gráfico exploratório: a distribuição das notas

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-likert-fig-1.png" alt="Distribuição das notas de facilidade de uso (escala Likert de 1 a 7) dadas pelos usuários a cada um dos quatro protótipos de interface." width="75%" />
<p class="caption">(\#fig:c4-likert-fig)Distribuição das notas de facilidade de uso (escala Likert de 1 a 7) dadas pelos usuários a cada um dos quatro protótipos de interface.</p>
</div>

À esquerda, a composição das notas: C concentra 5–7, A concentra 2–4. À direita, um usuário por linha: os níveis variam muito entre usuários, mas a subida de A para C se repete na maioria deles.

#### Friedman com muitos empates


``` r
b_l <- nrow(lik); t_l <- ncol(lik)
R_l  <- colSums(pos_l)
Fr_l <- 12 / (b_l * t_l * (t_l + 1)) * sum((R_l - b_l * (t_l + 1) / 2)^2)
emp  <- unlist(apply(lik, 1, table))
C_l  <- 1 - sum(emp^3 - emp) / (b_l * t_l * (t_l^2 - 1))
c(R_l, Fr_sem = Fr_l, C = C_l, Fr_corrigido = Fr_l / C_l)
```

```
##            A            B            C            D       Fr_sem            C 
##     17.50000     25.50000     33.00000     24.00000      7.29000      0.70000 
## Fr_corrigido 
##     10.41429
```

``` r
(ft_l <- friedman.test(lik))
```

```
## 
## 	Friedman rank sum test
## 
## data:  lik
## Friedman chi-squared = 10.414, df = 3, p-value = 0.01535
```

A correção pesa: $C$ = 0,700, e $F_r$ sobe de 7,29 para 10,41. Com $p$ = 0,015, **rejeitamos** $H_0$: a ordem das notas dentro de cada usuário não é a de um sorteio de rótulos.

#### Onde está a diferença? Nemenyi


``` r
Rbar <- R_l / b_l
DC <- qtukey(0.95, nmeans = t_l, df = Inf) / sqrt(2) * sqrt(t_l * (t_l + 1) / (6 * b_l))
pares <- combn(colnames(lik), 2)
nem <- tibble(par = paste(pares[1, ], "×", pares[2, ]),
              dif = abs(Rbar[pares[1, ]] - Rbar[pares[2, ]]),
              difere = ifelse(dif > DC, "sim", "não"))
DC
```

```
## [1] 1.483231
```

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Par </th>
   <th style="text-align:right;"> |R̄i − R̄j| </th>
   <th style="text-align:left;"> Difere? </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> A × B </td>
   <td style="text-align:right;"> 0.80 </td>
   <td style="text-align:left;"> não </td>
  </tr>
  <tr>
   <td style="text-align:left;font-weight: bold;background-color: rgba(207, 227, 247, 1) !important;"> A × C </td>
   <td style="text-align:right;font-weight: bold;background-color: rgba(207, 227, 247, 1) !important;"> 1.55 </td>
   <td style="text-align:left;font-weight: bold;background-color: rgba(207, 227, 247, 1) !important;"> sim </td>
  </tr>
  <tr>
   <td style="text-align:left;"> A × D </td>
   <td style="text-align:right;"> 0.65 </td>
   <td style="text-align:left;"> não </td>
  </tr>
  <tr>
   <td style="text-align:left;"> B × C </td>
   <td style="text-align:right;"> 0.75 </td>
   <td style="text-align:left;"> não </td>
  </tr>
  <tr>
   <td style="text-align:left;"> B × D </td>
   <td style="text-align:right;"> 0.15 </td>
   <td style="text-align:left;"> não </td>
  </tr>
  <tr>
   <td style="text-align:left;"> C × D </td>
   <td style="text-align:right;"> 0.90 </td>
   <td style="text-align:left;"> não </td>
  </tr>
</tbody>
</table>

$q_{0,05;\,4,\infty}$ = 3,633, então $\text{DC} = \frac{3{,}633}{\sqrt2}\sqrt{\frac{4\cdot5}{6\cdot10}}$ = 1,48.

Só **A × C** supera a DC. O omnibus rejeitou, mas o Nemenyi só "localiza" um par: com 10 usuários, a DC é 1,48 numa escala de postos que vai de 1 a 4.

#### O diagrama de diferença crítica

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-likert-cd-1.png" alt="Diagrama de diferença crítica de Nemenyi para os quatro protótipos: postos médios no eixo, e protótipos ligados pela mesma barra não diferem ao nível de 5%." width="75%" />
<p class="caption">(\#fig:c4-likert-cd)Diagrama de diferença crítica de Nemenyi para os quatro protótipos: postos médios no eixo, e protótipos ligados pela mesma barra não diferem ao nível de 5%.</p>
</div>

Leitura: dois protótipos cujos postos médios estão a menos de uma barra vermelha de distância **não** podem ser separados. A (1,75) e C (3,30) estão a mais de uma DC; B e D ficam no meio, indistinguíveis de ambos. Conclusão prática: C é preferido a A; sobre B e D, os 10 usuários não bastam.

#### A ANOVA do DBCA na escala Likert: concorda?


``` r
d_lik <- tibble(nota = c(lik), prototipo = factor(rep(colnames(lik), each = b_l)),
                usuario = factor(rep(1:b_l, t_l)))
a_lik <- anova(lm(nota ~ usuario + prototipo, data = d_lik)); a_lik
```

```
## Analysis of Variance Table
## 
## Response: nota
##           Df Sum Sq Mean Sq F value    Pr(>F)    
## usuario    9   35.9  3.9889  6.6894 5.404e-05 ***
## prototipo  3    9.9  3.3000  5.5342  0.004289 ** 
## Residuals 27   16.1  0.5963                      
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

ANOVA: $F$ = 5,53, $p$ = 0,004; Friedman: $p$ = 0,015. **Concordam.** Mas a ANOVA trata a nota como intervalar ("7 − 6 = 4 − 3") e responde sobre **médias** de uma escala ordinal; o Friedman responde só sobre a **ordem** dentro do usuário, que é o que a escala realmente mede.

#### Quando concordam e quando não: simulação de poder

Mesmo experimento ($b=12$ blocos, $t=3$, efeitos $0;\ 0{,}5;\ 1$, blocos com desvio-padrão 2), três distribuições do erro com a mesma escala. Proporção de rejeições a 5% em 2000 réplicas:

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-poder-sim-1.png" alt="Poder simulado do teste de Friedman e da ANOVA do DBCA para o mesmo efeito de tratamento, com erros normais e com erros de cauda pesada: a ANOVA ganha com erros normais, o Friedman ganha quando há valores extremos." width="75%" />
<p class="caption">(\#fig:c4-poder-sim)Poder simulado do teste de Friedman e da ANOVA do DBCA para o mesmo efeito de tratamento, com erros normais e com erros de cauda pesada: a ANOVA ganha com erros normais, o Friedman ganha quando há valores extremos.</p>
</div>

Erro normal: a ANOVA vence (0,52 × 0,45), como prevê a eficiência $0{,}955\cdot 3/4 \approx 0{,}72$. Caudas pesadas ou assimetria: o Friedman vence (0,44 × 0,29 e 0,68 × 0,57).

#### Friedman × ANOVA: resumo do que vimos

| Situação | ANOVA do DBCA | Friedman |
|---|---|---|
| erro normal | mais poder | ~72–76% da eficiência |
| erro assimétrico / caudas pesadas | perde poder, $p$ instável | mais poder |
| um valor extremo (erro de digitação) | pode perder todo o efeito | quase imune |
| escala ordinal (Likert) | supõe escala intervalar | usa só a ordem |
| quer estimar **quanto** um é melhor | estima diferença de médias com intervalo | só diz **qual** tende a ser maior |
| interação bloco × tratamento | não testável (1 obs. por célula) | idem |

Na terapia e no Likert as duas **concordaram**; no exemplo com o valor digitado errado, **discordaram** (ANOVA $p$ = 0,711, Friedman $p$ = 0,005). Discordância é sinal para olhar os dados, não para escolher o $p$ mais conveniente.

## Blocos incompletos balanceados {#bib}

Às vezes o bloco não comporta todos os $t$ tratamentos — um degustador só consegue avaliar um
número limitado de amostras antes que o paladar sature; uma parcela experimental só tem espaço
físico para poucas variedades; um paciente só tolera um número limitado de sessões de teste. Um
**delineamento em blocos incompletos** usa blocos de tamanho $k < t$. Se, além disso, o desenho é
construído de modo que **cada par de tratamentos apareça junto no mesmo bloco o mesmo número de
vezes**, o delineamento é dito **balanceado (BIB, de *balanced incomplete block*)** [@yates1936incomplete] — a propriedade que
preserva a comparabilidade entre quaisquer dois tratamentos, análoga ao que a completude dos
blocos garante no DBCA.

### Por que balancear pares: parâmetros e identidades {#bib-parametros}

#### Blocos incompletos: por que existem

Às vezes o bloco **não comporta** todos os $t$ tratamentos:

- **degustação:** um degustador só avalia 3 ou 4 amostras antes de saturar o paladar;
- **pacientes:** um paciente só tolera um número limitado de sessões de teste, ou só tem dois olhos/dois braços;
- **lotes e máquinas:** um lote de matéria-prima rende só $k$ corridas; uma estufa só tem $k$ bancadas; um dia de laboratório só comporta $k$ ensaios.

Um **BIB** (*balanced incomplete block*, bloco incompleto **balanceado**) usa blocos de tamanho $k<t$, construídos para que
**todo par de tratamentos coocorra o mesmo número $\lambda$ de vezes** (Yates, 1936) —
preserva a comparabilidade entre quaisquer dois tratamentos. Tabelas de arranjos BIB conhecidos
para $t$ e $k$ pequenos estão catalogadas desde os primeiros manuais de delineamento
(Cochran & Cox, 1957).

#### Por que balancear **pares**, e não só repetições?

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-coocorrencia-1.png" alt="Coocorrência dos pares de tratamentos em dois planos de blocos incompletos com as mesmas repetições por tratamento: só no plano balanceado cada par divide um bloco o mesmo número de vezes." width="75%" />
<p class="caption">(\#fig:c4-coocorrencia)Coocorrência dos pares de tratamentos em dois planos de blocos incompletos com as mesmas repetições por tratamento: só no plano balanceado cada par divide um bloco o mesmo número de vezes.</p>
</div>

Cada célula conta em quantos blocos os dois tratamentos aparecem **juntos** (diagonal, em cinza: repetições $r$). No arranjo improvisado o par 1–2 divide 4 blocos e o par 3–4 só 2: a comparação 1×2 é feita "dentro do bloco" com o dobro da informação da comparação 3×4. No BIB todo par divide $\lambda = 4$ blocos — todas as comparações têm a **mesma precisão**.

#### Parâmetros de um BIB

| Símbolo | Significado | Café (exemplo deste capítulo) |
|---|---|---|
| $t$ | número de tratamentos | 4 cafés |
| $b$ | número de blocos | 8 degustadores |
| $k$ | tamanho de cada bloco ($k<t$) | 3 xícaras |
| $r$ | repetições de cada tratamento | 6 |
| $\lambda$ | blocos em que cada **par** aparece junto | 4 |
| $N = bk = tr$ | total de observações | 24 |

Dois requisitos definem o BIB: (i) cada tratamento aparece **no máximo uma vez** por bloco (o desenho é *binário*); (ii) **todo** par de tratamentos coocorre exatamente $\lambda$ vezes.

#### As duas identidades, por dupla contagem

**(1) $bk = tr$.** Conte as **parcelas** (pares tratamento–bloco ocupados) de dois jeitos: por bloco, $b$ blocos com $k$ parcelas cada; por tratamento, $t$ tratamentos com $r$ parcelas cada.

**(2) $\lambda(t-1) = r(k-1)$.** Fixe um tratamento, digamos o 1, e conte os pares $(\text{outro tratamento}, \text{bloco})$ em que o outro tratamento divide o bloco com o 1:

- pelos **blocos**: o 1 está em $r$ blocos, e em cada um há $k-1$ outros tratamentos → $r(k-1)$;
- pelos **outros tratamentos**: há $t-1$ deles, e cada um divide $\lambda$ blocos com o 1 → $\lambda(t-1)$.

Consequências imediatas: $r = \lambda(t-1)/(k-1)$ e $b = tr/k$ precisam ser **inteiros** — nem todo $(t, k)$ admite um BIB pequeno. E como $k<t$, $r>\lambda$.

Essas identidades servem como **checagem de consistência** de qualquer arranjo proposto — se elas
falham, o arranjo não é um BIB válido.

#### A matriz de incidência e $\mathbf N \mathbf N^\top$

A **matriz de incidência** $\mathbf N$ ($t \times b$) tem $n_{ij} = 1$ se o tratamento $i$ está no bloco $j$ e $0$ caso contrário. Num BIB:

$$\mathbf N \mathbf 1_b = r\,\mathbf 1_t, \qquad \mathbf 1_t^\top \mathbf N = k\,\mathbf 1_b^\top, \qquad \mathbf N \mathbf N^\top = (r-\lambda)\,\mathbf I_t + \lambda\,\mathbf J_t,$$

em que $\mathbf J_t$ é a matriz $t\times t$ só de uns: na diagonal de $\mathbf N\mathbf N^\top$ conta-se quantos blocos têm o tratamento $i$ ($r$), fora dela quantos têm $i$ **e** $i'$ ($\lambda$).

**Desigualdade de Fisher: $b \ge t$** (Fisher, 1940). Os autovalores de $(r-\lambda)\mathbf I + \lambda \mathbf J$ são $r - \lambda + \lambda t = rk$ (autovetor $\mathbf 1$; use a identidade (2)) e $r-\lambda$ (com multiplicidade $t-1$). Como $r>\lambda$, todos são positivos: $\mathbf N\mathbf N^\top$ tem posto $t$. Mas $\text{posto}(\mathbf N\mathbf N^\top) \le \text{posto}(\mathbf N) \le b$. Logo $t \le b$: **um BIB nunca tem menos blocos que tratamentos.**

#### Quais $(t, k)$ admitem BIB? As condições necessárias

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:right;"> t </th>
   <th style="text-align:right;"> k </th>
   <th style="text-align:right;"> λ </th>
   <th style="text-align:right;"> r </th>
   <th style="text-align:right;"> b </th>
   <th style="text-align:left;"> b ≥ t? </th>
   <th style="text-align:right;"> E </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:right;"> 4 </td>
   <td style="text-align:right;"> 2 </td>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:right;"> 3 </td>
   <td style="text-align:right;"> 6 </td>
   <td style="text-align:left;"> ok </td>
   <td style="text-align:right;"> 0.667 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 4 </td>
   <td style="text-align:right;"> 3 </td>
   <td style="text-align:right;"> 2 </td>
   <td style="text-align:right;"> 3 </td>
   <td style="text-align:right;"> 4 </td>
   <td style="text-align:left;"> ok </td>
   <td style="text-align:right;"> 0.889 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 5 </td>
   <td style="text-align:right;"> 2 </td>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:right;"> 4 </td>
   <td style="text-align:right;"> 10 </td>
   <td style="text-align:left;"> ok </td>
   <td style="text-align:right;"> 0.625 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 5 </td>
   <td style="text-align:right;"> 3 </td>
   <td style="text-align:right;"> 3 </td>
   <td style="text-align:right;"> 6 </td>
   <td style="text-align:right;"> 10 </td>
   <td style="text-align:left;"> ok </td>
   <td style="text-align:right;"> 0.833 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 6 </td>
   <td style="text-align:right;"> 3 </td>
   <td style="text-align:right;"> 2 </td>
   <td style="text-align:right;"> 5 </td>
   <td style="text-align:right;"> 10 </td>
   <td style="text-align:left;"> ok </td>
   <td style="text-align:right;"> 0.800 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 7 </td>
   <td style="text-align:right;"> 3 </td>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:right;"> 3 </td>
   <td style="text-align:right;"> 7 </td>
   <td style="text-align:left;"> ok </td>
   <td style="text-align:right;"> 0.778 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 8 </td>
   <td style="text-align:right;"> 4 </td>
   <td style="text-align:right;"> 3 </td>
   <td style="text-align:right;"> 7 </td>
   <td style="text-align:right;"> 14 </td>
   <td style="text-align:left;"> ok </td>
   <td style="text-align:right;"> 0.857 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 9 </td>
   <td style="text-align:right;"> 3 </td>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:right;"> 4 </td>
   <td style="text-align:right;"> 12 </td>
   <td style="text-align:left;"> ok </td>
   <td style="text-align:right;"> 0.750 </td>
  </tr>
  <tr>
   <td style="text-align:right;background-color: rgba(253, 226, 226, 1) !important;"> 16 </td>
   <td style="text-align:right;background-color: rgba(253, 226, 226, 1) !important;"> 6 </td>
   <td style="text-align:right;background-color: rgba(253, 226, 226, 1) !important;"> 1 </td>
   <td style="text-align:right;background-color: rgba(253, 226, 226, 1) !important;"> 3 </td>
   <td style="text-align:right;background-color: rgba(253, 226, 226, 1) !important;"> 8 </td>
   <td style="text-align:left;background-color: rgba(253, 226, 226, 1) !important;"> viola b ≥ t </td>
   <td style="text-align:right;background-color: rgba(253, 226, 226, 1) !important;"> 0.889 </td>
  </tr>
</tbody>
</table>

Para cada $(t,k)$, o menor $\lambda$ que torna $r$ e $b$ inteiros. A última linha satisfaz as identidades mas **viola** Fisher ($b = 8 < 16$): não existe; o próximo candidato é $\lambda = 2$, $b = 16$. E as condições não bastam: $t = 43$, $k = 7$, $\lambda = 1$ ($r = 7$, $b = 43$) passa em todas, mas seria um plano projetivo de ordem 6, que **não existe**. A coluna $E$ é a eficiência, discutida adiante.

### Construção e aleatorização de um BIB {#bib-construcao}

#### Construção 1: todas as combinações (BIB "não reduzido")

O jeito mais simples: tomar **todos** os $\binom{t}{k}$ subconjuntos de tamanho $k$. Cada par aparece em $\binom{t-2}{k-2}$ deles.


``` r
blocos_43 <- combn(4, 3, simplify = FALSE)   # t = 4, k = 3
sapply(blocos_43, paste, collapse = ", ")
```

```
## [1] "1, 2, 3" "1, 2, 4" "1, 3, 4" "2, 3, 4"
```

``` r
c(b = choose(4, 3), r = choose(3, 2), lambda = choose(2, 1))
```

```
##      b      r lambda 
##      4      3      2
```

Funciona sempre, mas $b$ explode: com $t = 7$ e $k = 3$ seriam $\binom 73 = 35$ blocos ($\lambda = 5$). A seguir, um BIB com os mesmos $t$ e $k$ usando **7** blocos.

#### Construção 2: desenvolvimento cíclico e o plano de Fano

Tome o **bloco inicial** $\{0, 1, 3\}$ em $\mathbb Z_7$ e some $0, 1, \dots, 6$ (mod 7). As diferenças entre seus elementos, $\pm 1, \pm 2, \pm 3$, cobrem cada resto não nulo **exatamente uma vez** (é um *conjunto de diferenças*), por isso cada par coocorre uma vez só: $\lambda = 1$ (Bose, 1939).


``` r
fano <- lapply(0:6, function(i) sort((c(0, 1, 3) + i) %% 7) + 1)   # rótulos 1..7
N7 <- sapply(fano, function(bl) as.integer(1:7 %in% bl))
sapply(fano, paste, collapse = "-")
```

```
## [1] "1-2-4" "2-3-5" "3-4-6" "4-5-7" "1-5-6" "2-6-7" "1-3-7"
```

``` r
unique(c(N7 %*% t(N7)))           # diagonal r = 3, fora dela lambda = 1
```

```
## [1] 3 1
```

$t = b = 7$, $k = r = 3$, $\lambda = 1$: $bk = 21 = tr$ e $\lambda(t-1) = 6 = r(k-1)$. Atinge a igualdade em Fisher ($b = t$): é um BIB **simétrico**.

#### O plano de Fano: 7 pontos, 7 "retas"

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-fano-fig-1.png" alt="O plano de Fano como BIB com t = 7, b = 7, k = 3 e lambda = 1: cada uma das 7 retas (os 3 lados, as 3 medianas e o círculo) é um bloco de 3 pontos, e cada par de pontos está em exatamente uma reta." width="75%" />
<p class="caption">(\#fig:c4-fano-fig)O plano de Fano como BIB com t = 7, b = 7, k = 3 e lambda = 1: cada uma das 7 retas (os 3 lados, as 3 medianas e o círculo) é um bloco de 3 pontos, e cada par de pontos está em exatamente uma reta.</p>
</div>

Os mesmos 7 blocos de dois jeitos: na geometria, "dois pontos determinam uma reta" **é** a propriedade $\lambda = 1$. Uso típico: 7 formulações de um produto, 7 provadores, cada provador avalia só 3.

#### Aleatorização de um BIB

O arranjo combinatório é só o **esqueleto**. Para que a análise tenha base no sorteio:

1. **Sortear os rótulos**: qual tratamento real é o "1", o "2", …
2. **Sortear os blocos**: qual bloco do esqueleto vai para qual degustador (ou paciente, lote).
3. **Sortear a ordem dentro do bloco**: em que ordem o degustador prova as $k$ amostras.


``` r
set.seed(10)
cafes <- c("Arábica", "Robusta", "Blend", "Descafeinado")
esqueleto <- rep(combn(4, 3, simplify = FALSE), 2)          # 8 blocos
rotulos <- sample(cafes)                                      # passo 1
sorteio_blocos <- sample(length(esqueleto))                   # passo 2
plano <- map_chr(sorteio_blocos, ~ paste(sample(rotulos[esqueleto[[.x]]]), collapse = " → "))  # passo 3
head(tibble(degustador = 1:8, ordem_de_prova = plano), 4)
```

```
## # A tibble: 4 × 2
##   degustador ordem_de_prova                  
##        <int> <chr>                           
## 1          1 Descafeinado → Blend → Robusta  
## 2          2 Robusta → Descafeinado → Arábica
## 3          3 Arábica → Descafeinado → Blend  
## 4          4 Arábica → Blend → Descafeinado
```

### Modelo, equações normais reduzidas e ANOVA {#bib-modelo}

#### Modelo do BIB: notação escalar e matricial

Para cada par $(i, j)$ **observado** ($n_{ij} = 1$):

$$y_{ij} = \mu + \tau_i + \beta_j + \varepsilon_{ij}, \qquad \varepsilon_{ij} \overset{iid}{\sim} N(0, \sigma^2), \qquad \textstyle\sum_i \tau_i = 0.$$

Em forma matricial, com $N = bk$ observações:

$$\mathbf y = \mathbf 1_N \mu + \mathbf X_\tau \boldsymbol\tau + \mathbf X_\beta \boldsymbol\beta + \boldsymbol\varepsilon, \qquad \mathbf X_\tau^\top \mathbf X_\tau = r\,\mathbf I_t, \quad \mathbf X_\beta^\top \mathbf X_\beta = k\,\mathbf I_b, \quad \mathbf X_\tau^\top \mathbf X_\beta = \mathbf N.$$

No DBCA, $\mathbf N = \mathbf J$ (todo tratamento em todo bloco), e as colunas de tratamento e de bloco, centradas, são **ortogonais**. No BIB, $\mathbf N$ tem zeros: as colunas **não** são ortogonais, e o efeito de tratamento só pode ser estimado **depois** de tirar o de bloco.

#### Equações normais reduzidas: de onde vem $\hat\tau = kQ/(\lambda t)$

Eliminando $\mu$ e $\boldsymbol\beta$ das equações normais (projetando fora do espaço de blocos), sobra o **sistema reduzido** para $\boldsymbol\tau$:

$$\mathbf C\,\hat{\boldsymbol\tau} = \mathbf Q, \qquad \mathbf C = r\,\mathbf I_t - \tfrac1k \mathbf N \mathbf N^\top, \qquad \mathbf Q = \mathbf T - \tfrac1k \mathbf N \mathbf B,$$

com $\mathbf T$ os totais de tratamento e $\mathbf B$ os totais de bloco.

No BIB, usando $\mathbf N\mathbf N^\top = (r-\lambda)\mathbf I + \lambda \mathbf J$ e $r(k-1) = \lambda(t-1)$:

$$\mathbf C = \frac{r(k-1) + \lambda}{k}\,\mathbf I - \frac{\lambda}{k}\mathbf J = \frac{\lambda t}{k}\Big(\mathbf I - \tfrac1t \mathbf J\Big).$$

Com $\sum_i \hat\tau_i = 0$, $\mathbf J\hat{\boldsymbol\tau} = \mathbf 0$ e o sistema vira **diagonal**:

$$\hat\tau_i = \frac{k\,Q_i}{\lambda t}.$$

É o mesmo papel que $\mathbf X^\top \mathbf X$ diagonal tinha no DCA: o **balanceamento de pares** torna $\mathbf C$ proporcional a uma projeção, e a solução sai sem inverter matriz nenhuma.

#### Analisando um BIB: totais **ajustados**

Num BIB cada tratamento aparece em blocos **diferentes**, então o total bruto $T_i$ carrega o efeito dos blocos em que ele calhou de estar. A correção é o **total ajustado**:

$$Q_i = T_{i\cdot} - \frac{1}{k}\sum_{j:\,i\,\in\,\text{bloco}\,j} B_{\cdot j}, \qquad \sum_i Q_i = 0$$

isto é, de $T_i$ subtrai-se a **soma** dos totais dos blocos em que $i$ apareceu, dividida pelo tamanho do bloco $k$. Cada $B_{\cdot j}/k$ é a média do bloco: $Q_i$ é a soma, sobre os blocos de $i$, de "nota de $i$ menos a média do bloco" — uma comparação **dentro** do bloco.

Soma de quadrados (SQ) de tratamentos ajustada, com seus graus de liberdade (gl):

$$SQ_{\text{Trat(aj)}}=\sum_i \hat\tau_i Q_i = \frac{k\sum_i Q_i^2}{\lambda t}, \quad t-1 \text{ gl}; \qquad gl_{\text{Erro}}=N-t-b+1$$

#### A tabela de ANOVA do BIB

| Fonte | gl | SQ | QM |
|---|---|---|---|
| Blocos (não ajustados) | $b-1$ | $\sum_j B_{\cdot j}^2/k - G^2/N$ | — |
| Tratamentos (ajustados por blocos) | $t-1$ | $k\sum_i Q_i^2/(\lambda t)$ | $SQ_{Trat(aj)}/(t-1)$ |
| Erro | $N - t - b + 1$ | por diferença | $QM_{Res}$ |
| Total | $N-1$ | $\sum y^2 - G^2/N$ | |

$G$ é o total geral. O teste é $F = QM_{Trat(aj)}/QM_{Res}$ com $(t-1, N-t-b+1)$ gl.

- É a ANOVA **sequencial** (tipo I) com **bloco primeiro**: bloco entra "cru", tratamento entra depois de descontar bloco.
- O $F$ para **bloco** nessa tabela não testa nada útil (bloco não está ajustado por tratamento, e não foi sorteado); se quiser, troque a ordem.
- A análise de variância de um BIB, com a soma de quadrados de tratamento ajustada, segue o tratamento padrão de (Montgomery, 2017).

#### O preço do bloco incompleto: variância e eficiência

**Variância de um contraste**

$$\mathrm{Var}(\hat\tau_i-\hat\tau_j)=\frac{2k\,\sigma^2}{\lambda t}$$

Quem entra é $\lambda$, não $r$: o que dá precisão à comparação é **quantas vezes os dois tratamentos apareceram juntos**.

No DBCA com as mesmas $r$ repetições: $2\sigma^2/r$.
**Fator de eficiência**

$$E=\frac{2\sigma^2/r}{2k\sigma^2/(\lambda t)}=\frac{\lambda t}{r k} = \frac{t(k-1)}{k(t-1)} < 1$$

(a segunda forma usa a identidade (2)). Para $t=4, k=3$: $E = 8/9 \approx 0{,}889$; para Fano: $E = 7/9 \approx 0{,}778$.

**Mas atenção:** $E$ compara com o **mesmo** $\sigma^2$. Se blocos menores são mais homogêneos ($\sigma^2_k < \sigma^2_t$), o BIB **ganha** sempre que $\sigma^2_k/\sigma^2_t < E$. Para o café: se a variância de um degustador provando 3 xícaras for menos de 89% da variância provando 4 (paladar menos saturado), o BIB é **mais** preciso que o bloco completo.

#### O diagrama de Hasse "cruzado" **não vale** para o BIB

<div class="figure" style="text-align: center">
<img src="figuras/hasse/c4-10-bib.svg" alt="Por que o diagrama de Hasse cruzado do DBCA não vale para o BIB: com blocos incompletos, tratamento e bloco não são ortogonais, e os graus de liberdade de tratamento só são obtidos depois de ajustar pelo bloco." width="100%" />
<p class="caption">(\#fig:c4-hasse-bib)Por que o diagrama de Hasse cruzado do DBCA não vale para o BIB: com blocos incompletos, tratamento e bloco não são ortogonais, e os graus de liberdade de tratamento só são obtidos depois de ajustar pelo bloco.</p>
</div>

A contagem de gl até "fecha": $1 + 3 + 7 + 13 = 24$.

**Mas o diagrama promete mais do que isso:** que cada termo corresponde a um subespaço **ortogonal** aos outros, e que a SQ total se reparte em SQ de Café + SQ de Degustador + SQ de Erro, **em qualquer ordem**.

Isso exige **frequências proporcionais**: $n_{ij} = n_{i\cdot}\,n_{\cdot j}/N$. No BIB, $n_{i\cdot}n_{\cdot j}/N = 6\cdot 3/24 = 0{,}75$, mas $n_{ij} \in \{0, 1\}$. Os nós destacados **não** são ortogonais — na Seção \@ref(bib-cafe) vemos a SQ de Café mudar conforme a ordem.

### Exemplo: painel sensorial de cafés {#bib-cafe}

```{=html}
<div class="caixa-aplicacao">
<strong>Aplicação — Agricultura: painel sensorial com degustadores</strong><br>
Um painel sensorial compara <strong>quatro</strong> variedades de café ($t=4$), mas cada
degustador (o bloco) consegue avaliar de forma confiável apenas <strong>três</strong> xícaras por
sessão ($k=3$) antes de o paladar saturar.
</div>
```

Quatro variedades de café ($t=4$), mas cada degustador avalia só 3 xícaras por sessão ($k=3$): na quarta, o paladar já saturou.

- **8 degustadores** (bloco): o arranjo $\binom43$ repetido duas vezes, sorteado entre os degustadores.
- Resposta: nota sensorial de 0 a 10. Degustadores têm "réguas" muito diferentes (uns generosos, outros severos).

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Degustador </th>
   <th style="text-align:center;"> Cafés provados </th>
   <th style="text-align:center;"> Café ausente </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 1, 2, 3 </td>
   <td style="text-align:center;"> 4 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 1, 2, 4 </td>
   <td style="text-align:center;"> 3 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 1, 3, 4 </td>
   <td style="text-align:center;"> 2 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 2, 3, 4 </td>
   <td style="text-align:center;"> 1 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 1, 2, 3 </td>
   <td style="text-align:center;"> 4 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> 1, 2, 4 </td>
   <td style="text-align:center;"> 3 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 7 </td>
   <td style="text-align:center;"> 1, 3, 4 </td>
   <td style="text-align:center;"> 2 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 8 </td>
   <td style="text-align:center;"> 2, 3, 4 </td>
   <td style="text-align:center;"> 1 </td>
  </tr>
</tbody>
</table>

<br>
$t=4,\ b=8,\ k=3,\ r=6,\ \lambda=4$:

- $bk=24=tr$;
- $\lambda(t-1)=12=r(k-1)$.

Válido. Cada café fica de fora de exatamente 2 degustadores.

#### A matriz de incidência

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-bibd-incidencia-1.png" alt="Matriz de incidência do BIB do painel de cafés (t = 4 variedades, b = 4 degustadores, k = 3 xícaras por degustador): célula preenchida = variedade avaliada pelo degustador." width="75%" />
<p class="caption">(\#fig:c4-bibd-incidencia)Matriz de incidência do BIB do painel de cafés (t = 4 variedades, b = 4 degustadores, k = 3 xícaras por degustador): célula preenchida = variedade avaliada pelo degustador.</p>
</div>


``` r
N_inc        # t x b
```

```
##     Degustador
## Café 1 2 3 4 5 6 7 8
##    1 1 1 1 0 1 1 1 0
##    2 1 1 0 1 1 1 0 1
##    3 1 0 1 1 1 0 1 1
##    4 0 1 1 1 0 1 1 1
```

``` r
N_inc %*% t(N_inc)   # (r - λ) I + λ J
```

```
##     Café
## Café 1 2 3 4
##    1 6 4 4 4
##    2 4 6 4 4
##    3 4 4 6 4
##    4 4 4 4 6
```

Cada linha do mapa tem $k=3$ células azuis, cada coluna $r=6$, e todo par de colunas compartilha azul em $\lambda=4$ linhas — exatamente $\mathbf N\mathbf N^\top = 2\mathbf I + 4\mathbf J$.

#### Simulando as notas


``` r
set.seed(10)
ef_cafe <- c(0, 0.4, 0.9, 1.3)                             # tau verdadeiro (café 4 é o melhor)
ef_deg  <- c(-0.3, 0.2, 0.4, 1.4, -0.6, 0.1, -0.2, 1.1)    # "régua" de cada degustador
cafe <- map_dfr(seq_along(blocos), ~ tibble(degustador = factor(.x),
                                            trat = factor(blocos[[.x]], levels = 1:4))) %>%
  mutate(nota = round(6 + ef_cafe[as.integer(trat)] + ef_deg[as.integer(degustador)] +
                        rnorm(n(), 0, 0.5), 1))
t_ <- 4; b_ <- 8; k <- 3; r <- 6; lambda <- 4; N_obs <- nrow(cafe)
```

Os degustadores **4 e 8** são os mais generosos (+1,4 e +1,1) e, pelo sorteio, foram justamente os que **não** provaram o café 1. Não há nada de errado com isso — o sorteio pode cair assim —, mas é o caso que mostra por que a média bruta engana.

#### Como são os dados do painel

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Degustador (bloco) </th>
   <th style="text-align:center;"> Café 1 </th>
   <th style="text-align:center;"> Café 2 </th>
   <th style="text-align:center;"> Café 3 </th>
   <th style="text-align:center;"> Café 4 </th>
   <th style="text-align:center;"> Total B_j </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 5.3 </td>
   <td style="text-align:center;"> 5.4 </td>
   <td style="text-align:center;"> 7.1 </td>
   <td style="text-align:center;"> — </td>
   <td style="text-align:center;"> 17.8 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 5.3 </td>
   <td style="text-align:center;"> 6.6 </td>
   <td style="text-align:center;"> — </td>
   <td style="text-align:center;"> 8 </td>
   <td style="text-align:center;"> 19.9 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 6.2 </td>
   <td style="text-align:center;"> — </td>
   <td style="text-align:center;"> 7.7 </td>
   <td style="text-align:center;"> 7.6 </td>
   <td style="text-align:center;"> 21.5 </td>
  </tr>
  <tr>
   <td style="text-align:center;background-color: rgba(255, 243, 205, 1) !important;"> 4 </td>
   <td style="text-align:center;background-color: rgba(255, 243, 205, 1) !important;"> — </td>
   <td style="text-align:center;background-color: rgba(255, 243, 205, 1) !important;"> 8.7 </td>
   <td style="text-align:center;background-color: rgba(255, 243, 205, 1) !important;"> 8.2 </td>
   <td style="text-align:center;background-color: rgba(255, 243, 205, 1) !important;"> 8.6 </td>
   <td style="text-align:center;background-color: rgba(255, 243, 205, 1) !important;"> 25.5 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 5.5 </td>
   <td style="text-align:center;"> 6.8 </td>
   <td style="text-align:center;"> — </td>
   <td style="text-align:center;"> 17.3 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> 7.4 </td>
   <td style="text-align:center;"> 5.7 </td>
   <td style="text-align:center;"> — </td>
   <td style="text-align:center;"> 7.8 </td>
   <td style="text-align:center;"> 20.9 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 7 </td>
   <td style="text-align:center;"> 6.1 </td>
   <td style="text-align:center;"> — </td>
   <td style="text-align:center;"> 7.1 </td>
   <td style="text-align:center;"> 7.2 </td>
   <td style="text-align:center;"> 20.4 </td>
  </tr>
  <tr>
   <td style="text-align:center;background-color: rgba(255, 243, 205, 1) !important;"> 8 </td>
   <td style="text-align:center;background-color: rgba(255, 243, 205, 1) !important;"> — </td>
   <td style="text-align:center;background-color: rgba(255, 243, 205, 1) !important;"> 8.3 </td>
   <td style="text-align:center;background-color: rgba(255, 243, 205, 1) !important;"> 8.6 </td>
   <td style="text-align:center;background-color: rgba(255, 243, 205, 1) !important;"> 8.5 </td>
   <td style="text-align:center;background-color: rgba(255, 243, 205, 1) !important;"> 25.4 </td>
  </tr>
</tbody>
</table>

Notas sensoriais simuladas (0 a 10). O "—" é a xícara que o degustador não provou. Os totais dos degustadores 4 e 8 (amarelo) são os maiores: eles dão notas altas a **tudo**. A média simples da coluna "Café 1" não inclui nenhum deles.

#### Gráfico exploratório: cada linha é um degustador

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-bib-explor-1.png" alt="Notas dadas por cada degustador às três variedades de café que avaliou, com uma linha por degustador: degustadores mais generosos ou mais severos deslocam a linha inteira." width="75%" />
<p class="caption">(\#fig:c4-bib-explor)Notas dadas por cada degustador às três variedades de café que avaliou, com uma linha por degustador: degustadores mais generosos ou mais severos deslocam a linha inteira.</p>
</div>

As linhas laranja (generosos) estão bem acima e **não passam pelo café 1**. A média bruta do café 1 (5,88) é feita só com degustadores comuns ou severos; a do café 4 (7,95) inclui os dois generosos. A diferença bruta 4 − 1 mistura café com degustador.

#### A matriz do modelo


``` r
X <- model.matrix(~ degustador + trat, data = cafe)
dim(X)                    # N = 24 linhas; 1 + 7 + 3 = 11 colunas
```

```
## [1] 24 11
```

``` r
X[1:6, ]                  # primeiras linhas: degustadores 1 e 2
```

```
##   (Intercept) degustador2 degustador3 degustador4 degustador5 degustador6
## 1           1           0           0           0           0           0
## 2           1           0           0           0           0           0
## 3           1           0           0           0           0           0
## 4           1           1           0           0           0           0
## 5           1           1           0           0           0           0
## 6           1           1           0           0           0           0
##   degustador7 degustador8 trat2 trat3 trat4
## 1           0           0     0     0     0
## 2           0           0     1     0     0
## 3           0           0     0     1     0
## 4           0           0     0     0     0
## 5           0           0     1     0     0
## 6           0           0     0     0     1
```

``` r
Xt <- model.matrix(~ trat - 1, cafe); Xb <- model.matrix(~ degustador - 1, cafe)
t(Xt) %*% Xb              # = N: a matriz de incidência reaparece
```

```
##       degustador1 degustador2 degustador3 degustador4 degustador5 degustador6
## trat1           1           1           1           0           1           1
## trat2           1           1           0           1           1           1
## trat3           1           0           1           1           1           0
## trat4           0           1           1           1           0           1
##       degustador7 degustador8
## trat1           1           0
## trat2           0           1
## trat3           1           1
## trat4           1           1
```

$\mathbf X_\tau^\top\mathbf X_\beta = \mathbf N$: é por essa matriz, com zeros, que tratamento e bloco deixam de ser ortogonais. Erro: $N - t - b + 1 = 24 - 4 - 8 + 1 = 13$ gl.

#### O total ajustado, calculado passo a passo


``` r
Ti <- tapply(cafe$nota, cafe$trat, sum)          # totais de tratamento
Bj <- tapply(cafe$nota, cafe$degustador, sum)    # totais de bloco
soma_B <- drop(N_inc %*% Bj)                     # soma dos B_j dos blocos de cada café
Q   <- Ti - soma_B / k                           # totais ajustados
tau <- k * Q / (lambda * t_)                     # efeitos estimados
```

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Café </th>
   <th style="text-align:center;"> T_i </th>
   <th style="text-align:center;"> Σ B_j (blocos de i) </th>
   <th style="text-align:center;"> Σ B_j / k </th>
   <th style="text-align:center;"> Q_i </th>
   <th style="text-align:center;"> τ̂_i = kQ_i/(λt) </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 35.3 </td>
   <td style="text-align:center;"> 117.8 </td>
   <td style="text-align:center;"> 39.267 </td>
   <td style="text-align:center;"> -3.966667 </td>
   <td style="text-align:center;"> -0.74375 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 40.2 </td>
   <td style="text-align:center;"> 126.8 </td>
   <td style="text-align:center;"> 42.267 </td>
   <td style="text-align:center;"> -2.066667 </td>
   <td style="text-align:center;"> -0.38750 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 45.5 </td>
   <td style="text-align:center;"> 127.9 </td>
   <td style="text-align:center;"> 42.633 </td>
   <td style="text-align:center;"> 2.866667 </td>
   <td style="text-align:center;"> 0.53750 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 47.7 </td>
   <td style="text-align:center;"> 133.6 </td>
   <td style="text-align:center;"> 44.533 </td>
   <td style="text-align:center;"> 3.166667 </td>
   <td style="text-align:center;"> 0.59375 </td>
  </tr>
</tbody>
</table>

$\sum_i Q_i$ = -0,000000 (zero, como deve). O café 1 tem $Q_1$ = -3,97: somadas nos 6 blocos em que apareceu, suas notas ficaram 3,97 pontos **abaixo** das médias desses blocos.

#### SQ ajustada: fórmula × `aov()`


``` r
SQ_aj <- k * sum(Q^2) / (lambda * t_)
c(soma_Q = sum(Q), SQ_formula = SQ_aj, SQ_tauQ = sum(tau * Q),
  SQ_do_aov = anova(aov(nota ~ degustador + trat, data = cafe))["trat", "Sum Sq"])
```

```
##        soma_Q    SQ_formula       SQ_tauQ     SQ_do_aov 
## -1.421085e-14  7.172083e+00  7.172083e+00  7.172083e+00
```

A fórmula de papel e lápis, a forma $\sum_i \hat\tau_i Q_i$ e a soma de quadrados **sequencial** do `aov()` (bloco primeiro, tratamento depois) dão o mesmo número — não por acaso: é exatamente a mesma projeção.

#### A ANOVA do BIB: bloco primeiro, tratamento ajustado depois


``` r
fit_bib <- lm(nota ~ degustador + trat, data = cafe)
anova(fit_bib)
```

```
## Analysis of Variance Table
## 
## Response: nota
##            Df  Sum Sq Mean Sq F value    Pr(>F)    
## degustador  7 21.7696 3.10994  7.9775 0.0007365 ***
## trat        3  7.1721 2.39069  6.1325 0.0078841 ** 
## Residuals  13  5.0679 0.38984                      
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```



- A linha `trat` é o teste **ajustado por bloco**: $F=$ 6,13, $p$ = 0,008, com $t-1=3$ e $N-t-b+1=$ 13 gl. Há diferença entre cafés depois de descontar os degustadores.
- $QM_{Res}$ = 0,3898: o desvio-padrão residual estimado é 0,62 (o verdadeiro da simulação é 0,5).
- A linha `degustador` mede a variação entre blocos **sem** ajustar por café — serve para ver o tamanho do efeito de bloco, não como teste.

#### A ordem importa: tratamento primeiro


``` r
anova(lm(nota ~ trat + degustador, data = cafe))
```

```
## Analysis of Variance Table
## 
## Response: nota
##            Df  Sum Sq Mean Sq F value    Pr(>F)    
## trat        3 15.4579  5.1526 13.2173 0.0003033 ***
## degustador  7 13.4837  1.9262  4.9411 0.0064721 ** 
## Residuals  13  5.0679  0.3898                      
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```



| | SQ de café | SQ de degustador | SQ residual |
|---|---|---|---|
| bloco primeiro | 7,172 (**ajustada**) | 21,770 (bruta) | 5,068 |
| café primeiro | 15,458 (bruta) | 13,484 (ajustada) | 5,068 |

A SQ **bruta** de café mede diferenças entre médias brutas — que, aqui, incluem o efeito dos degustadores generosos. A pergunta certa é "há diferença entre cafés **depois** de descontar os degustadores?", e é por isso que o bloco entra primeiro. O resíduo é o mesmo nas duas ordens.

#### A falta de ortogonalidade, em números

Se tratamento e bloco fossem ortogonais (como no DBCA), as SQ **brutas** somariam o total:


``` r
c(SQ_cafe_bruta = tab_inv["trat", "Sum Sq"],
  SQ_degust_bruta = tab_bib["degustador", "Sum Sq"],
  SQ_residual = tab_bib["Residuals", "Sum Sq"],
  soma = tab_inv["trat", "Sum Sq"] + tab_bib["degustador", "Sum Sq"] + tab_bib["Residuals", "Sum Sq"],
  SQ_total = SQ_tot)
```

```
##   SQ_cafe_bruta SQ_degust_bruta     SQ_residual            soma        SQ_total 
##       15.457917       21.769583        5.067917       42.295417       34.009583
```

A soma passa do total por 8,286: parte da variação é "contada duas vezes", porque café e degustador **compartilham** informação. É a tradução numérica do diagrama de Hasse da Figura \@ref(fig:c4-hasse-bib): no BIB, os gl fecham ($3 + 7 + 13 = 23$), mas as SQ só fecham numa ordem fixada — e o diagrama não diz qual.

#### Médias brutas × médias ajustadas

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Café </th>
   <th style="text-align:center;"> Média bruta </th>
   <th style="text-align:center;"> μ̂ + τ̂_i (à mão) </th>
   <th style="text-align:center;"> emmeans </th>
   <th style="text-align:center;"> Diferença (aj − bruta) </th>
   <th style="text-align:center;"> Verdade (6 + τ_i + média dos β) </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;font-weight: bold;"> 1 </td>
   <td style="text-align:center;font-weight: bold;"> 5.883 </td>
   <td style="text-align:center;font-weight: bold;"> 6.285417 </td>
   <td style="text-align:center;font-weight: bold;"> 6.285 </td>
   <td style="text-align:center;font-weight: bold;"> 0.402 </td>
   <td style="text-align:center;font-weight: bold;"> 6.263 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 6.700 </td>
   <td style="text-align:center;"> 6.641667 </td>
   <td style="text-align:center;"> 6.642 </td>
   <td style="text-align:center;"> -0.058 </td>
   <td style="text-align:center;"> 6.663 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 7.583 </td>
   <td style="text-align:center;"> 7.566667 </td>
   <td style="text-align:center;"> 7.567 </td>
   <td style="text-align:center;"> -0.017 </td>
   <td style="text-align:center;"> 7.163 </td>
  </tr>
  <tr>
   <td style="text-align:center;font-weight: bold;"> 4 </td>
   <td style="text-align:center;font-weight: bold;"> 7.950 </td>
   <td style="text-align:center;font-weight: bold;"> 7.622917 </td>
   <td style="text-align:center;font-weight: bold;"> 7.623 </td>
   <td style="text-align:center;font-weight: bold;"> -0.327 </td>
   <td style="text-align:center;font-weight: bold;"> 7.562 </td>
  </tr>
</tbody>
</table>

- A média ajustada de cada café é $\hat\mu + \hat\tau_i$, com $\hat\mu$ a média geral — idêntica à do `emmeans` (coluna a coluna).
- O café 1 **sobe** 0,40 ponto: sua média bruta foi puxada para baixo por não ter sido provado pelos generosos. O café 4 **desce** 0,33, porque contou com os dois.
- A diferença 4 − 1 cai de 2,07 (bruta) para 1,34 (ajustada); a verdadeira é 1,30.

#### Saída completa do `emmeans` e comparações de Tukey


``` r
em_bib
```

```
##  trat emmean    SE df lower.CL upper.CL
##  1      6.29 0.267 13     5.71     6.86
##  2      6.64 0.267 13     6.07     7.22
##  3      7.57 0.267 13     6.99     8.14
##  4      7.62 0.267 13     7.05     8.20
## 
## Results are averaged over the levels of: degustador 
## Confidence level used: 0.95
```

``` r
pares_bib <- pairs(em_bib)          # ajuste de Tukey para 6 comparações
pares_bib
```

```
##  contrast      estimate    SE df t.ratio p.value
##  trat1 - trat2  -0.3563 0.382 13  -0.932  0.7887
##  trat1 - trat3  -1.2812 0.382 13  -3.351  0.0236
##  trat1 - trat4  -1.3375 0.382 13  -3.498  0.0180
##  trat2 - trat3  -0.9250 0.382 13  -2.419  0.1221
##  trat2 - trat4  -0.9812 0.382 13  -2.566  0.0953
##  trat3 - trat4  -0.0563 0.382 13  -0.147  0.9988
## 
## Results are averaged over the levels of: degustador 
## P value adjustment: tukey method for comparing a family of 4 estimates
```



Todos os pares têm o **mesmo** erro-padrão, 0,3823: é a promessa do balanceamento ($\lambda$ igual para todo par). Diferem a 5% (Tukey): trat1 - trat3; trat1 - trat4.

#### Conferindo o erro-padrão e a eficiência


``` r
c(var_contraste = 2 * k * QME / (lambda * t_),
  ep_contraste = sqrt(2 * k * QME / (lambda * t_)),
  ep_se_fosse_DBCA = sqrt(2 * QME / r),
  eficiencia = lambda * t_ / (r * k))
```

```
##    var_contraste     ep_contraste ep_se_fosse_DBCA       eficiencia 
##        0.1461899        0.3823479        0.3604810        0.8888889
```

- O erro-padrão à mão, $\sqrt{2k\,QM_{Res}/(\lambda t)}$ = 0,3823, é o do `emmeans`.
- Um DBCA com as mesmas 6 repetições e o mesmo $\sigma^2$ teria erro-padrão 0,3605.
- $E$ = 0,889: o BIB entrega cerca de **89%** da informação que um DBCA completo daria. É o preço explícito de não conseguir pôr os 4 cafés na mesma sessão — e saber o número transforma "não deu para completar o bloco" em decisão de projeto.

#### Diagnóstico dos resíduos do BIB

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-bib-diag-1.png" alt="Diagnóstico dos resíduos do modelo intrabloco do BIB dos cafés: resíduo contra ajustado e gráfico quantil-quantil normal." width="75%" />
<p class="caption">(\#fig:c4-bib-diag)Diagnóstico dos resíduos do modelo intrabloco do BIB dos cafés: resíduo contra ajustado e gráfico quantil-quantil normal.</p>
</div>

Sem funil nem curvatura; Q-Q alinhado (Shapiro-Wilk $p$ = 0,83). Detalhe próprio do BIB: todas as observações têm a **mesma alavancagem**, $h_{ii}$ = 0,4583 $= 11/24$ (posto de $\mathbf X$ sobre $N$) — outra face do balanceamento: nenhuma xícara pesa mais que outra.

#### Recuperando informação entre blocos (degustador aleatório)

A análise intrabloco usa só comparações **dentro** do degustador. Se os degustadores são uma amostra de uma população (efeito aleatório $\beta_j \sim N(0, \sigma^2_\beta)$), os **totais de bloco** também carregam informação sobre os cafés (Yates, 1940).


``` r
fit_mix <- lme4::lmer(nota ~ trat + (1 | degustador), data = cafe)
cbind(intrabloco = coef(fit_bib)[c("trat2", "trat3", "trat4")],
      combinado = lme4::fixef(fit_mix)[c("trat2", "trat3", "trat4")])
```

```
##       intrabloco combinado
## trat2    0.35625 0.4515384
## trat3    1.28125 1.3679150
## trat4    1.33750 1.4884092
```

Aqui os dois quase coincidem: a variância entre degustadores é grande frente ao erro, e o peso da informação interblocos fica pequeno. A recuperação vale mais quando $\sigma^2_\beta$ é pequena — e exige tratar o bloco como aleatório (Seção \@ref(dbca-bloco-aleatorio)).

#### Um teste de postos para o BIB: Durbin

Friedman exige blocos **completos**. Para um BIB, o análogo é o teste de **Durbin (1951)**: postos $1..k$ dentro de cada bloco, $R_i$ = soma dos postos do tratamento $i$ nos seus $r$ blocos, e (sem empates)

$$D = \frac{12(t-1)}{r\,t\,(k-1)(k+1)}\sum_{i=1}^t \Big(R_i - \frac{r(k+1)}{2}\Big)^2 \overset{aprox}{\sim} \chi^2_{t-1}.$$


``` r
cafe_r <- cafe %>% group_by(degustador) %>% mutate(posto = rank(nota)) %>% ungroup()
R_d <- tapply(cafe_r$posto, cafe_r$trat, sum)
A <- sum(cafe_r$posto^2); Cc <- b_ * k * (k + 1)^2 / 4          # versão com empates
D <- (t_ - 1) * sum((R_d - r * (k + 1) / 2)^2) / (A - Cc)
c(R_d, D = D, p = pchisq(D, t_ - 1, lower.tail = FALSE))
```

```
##           1           2           3           4           D           p 
##  7.00000000 11.00000000 15.00000000 15.00000000  8.25000000  0.04111787
```

Com $k = t$ o teste de Durbin é o próprio Friedman. Aqui $D$ = 8,25, $p$ = 0,041: a mesma conclusão da ANOVA intrabloco.

### Quem monta o bloco incompleto: controle e limites das conclusões {#bib-controle}

**Quem monta o bloco incompleto?**

Num BIB (*balanced incomplete block*), **o pesquisador** decide quais tratamentos dividem um bloco (cada par o mesmo número de vezes) e **sorteia** a ordem dentro dele.

Versão não controlada: cada provador escolhe quais amostras prova, ou cada paciente escolhe a ordem das terapias.

- Quem escolhe só as amostras "de que gosta" cria blocos em que o **tratamento depende do provador**: o efeito do provador deixa de ser removível.
- Quem escolhe a ordem das terapias confunde terapia com **ordem** (cansaço, aprendizado).
- Os totais ajustados $Q_i$ do BIB só são justos porque o balanceamento foi **imposto**, não observado.

O teste de Friedman também depende disso: sob $H_0$, toda ordenação dentro do bloco é igualmente provável **porque a atribuição foi sorteada**.

#### Simulação: o BIB sorteado × o degustador que escolhe



<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-cnc-bib-fig-1.png" alt="Estimativas da diferença tau4 - tau1 em painéis simulados sob três regimes: BIB sorteado com ajuste por degustador, degustador que escolhe o que prova com médias brutas e com ajuste por degustador. A linha tracejada é o valor verdadeiro, 1,3." width="75%" />
<p class="caption">(\#fig:c4-cnc-bib-fig)Estimativas da diferença tau4 - tau1 em painéis simulados sob três regimes: BIB sorteado com ajuste por degustador, degustador que escolhe o que prova com médias brutas e com ajuste por degustador. A linha tracejada é o valor verdadeiro, 1,3.</p>
</div>

1.988,667 painéis simulados por regime, mesma verdade ($\tau_4 - \tau_1 = 1{,}3$, linha tracejada). O modelo de seleção está descrito nos comentários do código acima.

#### O que a simulação mostra

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Regime </th>
   <th style="text-align:right;"> Média da estimativa </th>
   <th style="text-align:right;"> Viés </th>
   <th style="text-align:right;"> Desvio-padrão </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> BIB sorteado, ajustado por degustador </td>
   <td style="text-align:right;"> 1.29 </td>
   <td style="text-align:right;"> -0.01 </td>
   <td style="text-align:right;"> 0.44 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Degustador escolhe, médias brutas </td>
   <td style="text-align:right;"> 0.54 </td>
   <td style="text-align:right;"> -0.76 </td>
   <td style="text-align:right;"> 0.55 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Degustador escolhe, ajustado por degustador </td>
   <td style="text-align:right;"> 1.09 </td>
   <td style="text-align:right;"> -0.21 </td>
   <td style="text-align:right;"> 0.52 </td>
  </tr>
</tbody>
</table>

- **BIB sorteado:** viés -0,01 — o sorteio de quais cafés cada degustador prova torna a seleção independente da "régua" e do gosto pessoal.
- **Escolha + média bruta:** viés -0,76. Dois mecanismos: os severos deixam de fora o café 1 (seleção pelo **bloco**) e cada um deixa de fora o café de que gosta menos (seleção pelo **gosto**, $u_{ij}$).
- **Escolha + ajuste por degustador:** o viés cai para -0,21, mas **não some**. O ajuste remove o que é constante no degustador; o gosto específico por cada café ($u_{ij}$) continua confundido com o que foi provado. Só o sorteio controla isso.

#### E na terapia? Ordem, período e *carryover*

No Friedman da terapia, o sorteio da **ordem** protege contra confusão entre técnica e posição. Mas ele **não elimina** efeitos de período, só os espalha no erro:

- se a terceira sessão sempre rende mais (o paciente já melhorou com o tempo), essa variação entra no resíduo e reduz o poder;
- se a técnica A deixa efeito residual sobre B (*carryover*), o *washout* é a única proteção — e o desenho não tem como testá-la.

A saída natural é **bloquear também a posição**: cada técnica aparece uma vez em cada sessão (1ª, 2ª, 3ª) ao longo de grupos de pacientes. Duas fontes de bloqueio cruzadas — paciente e período — são o **quadrado latino** da Seção \@ref(quadrado-latino).

#### O que as conclusões permitem afirmar

**Terapia (Friedman, $p$ = 0,03):**
- permite: "com 12 pacientes, não há evidência de que a ordem das respostas dentro do paciente difira de um sorteio";
- **não** permite: "as técnicas são equivalentes" (falta de poder; a simulação tinha efeito), nem generalizar para pacientes muito diferentes dos 12.

**Interfaces (Friedman + Nemenyi):** permite afirmar causalmente que, para usuários como estes, C é percebido como mais fácil que A — a ordem foi sorteada; **não** permite dizer "quanto" mais fácil na escala.

**Café (BIB):** a diferença ajustada 4 − 1 é um efeito **causal** médio sobre o painel, porque quem prova o quê foi sorteado. A diferença das médias brutas **não** é — nem no próprio BIB, quando o sorteio cai desbalanceado entre degustadores generosos e severos.

#### Quando usar o quê

| Situação | Delineamento / análise |
|---|---|
| todo bloco comporta todos os tratamentos, erro ~ normal | DBCA + ANOVA (Seção \@ref(dbca)) |
| idem, mas resposta ordinal, assimétrica ou com extremos | DBCA + **Friedman** (+ Nemenyi) |
| bloco menor que o número de tratamentos | **BIB** + ANOVA intrabloco (bloco primeiro) |
| BIB com resposta ordinal | BIB + **Durbin** |
| blocos são amostra de uma população e $\sigma^2_\beta$ pequena | BIB + modelo misto (informação interblocos) |
| duas fontes de bloqueio cruzadas (paciente e período) | quadrado latino (Seção \@ref(quadrado-latino)) |
| BIB impossível para o $(t,k)$ desejado | blocos parcialmente balanceados, *alpha designs* (fora do escopo) |

### Friedman e BIB no R {#friedman-bib-no-r}

#### `friedman.test()` passo a passo


``` r
# friedman.test() espera uma matriz: linhas = blocos, colunas = tratamentos
class(mat)
```

```
## [1] "matrix" "array"
```

``` r
dim(mat)  # 12 pacientes x 3 técnicas
```

```
## [1] 12  3
```

``` r
broom::tidy(friedman.test(mat))
```

```
## # A tibble: 1 × 4
##   statistic p.value parameter method                
##       <dbl>   <dbl>     <dbl> <chr>                 
## 1      7.17  0.0278         2 Friedman rank sum test
```


``` r
# checagem manual da estatística, a partir das somas de postos
b <- nrow(mat); tt <- ncol(mat)
R <- colSums(t(apply(mat, 1, rank)))
Fr <- (12 / (b * tt * (tt + 1))) * sum(R^2) - 3 * b * (tt + 1)
emp <- unlist(apply(mat, 1, table))                       # grupos de empate
C <- 1 - sum(emp^3 - emp) / (b * tt * (tt^2 - 1))
round(c(sem_correcao = Fr, corrigido = Fr / C), 4)        # o corrigido bate com friedman.test()
```

```
## sem_correcao    corrigido 
##       7.1667       7.1667
```

#### A interface de fórmula e os dados em formato longo

Com os dados em formato longo (uma linha por observação), a fórmula é `resposta ~ tratamento | bloco`:


``` r
friedman.test(reducao ~ tecnica | paciente, data = dados_terapia)
```

```
## 
## 	Friedman rank sum test
## 
## data:  reducao and tecnica and paciente
## Friedman chi-squared = 7.1667, df = 2, p-value = 0.02778
```

Cuidados práticos:

- Cada bloco precisa ter **exatamente uma** observação por tratamento; com dados faltantes, `friedman.test()` descarta o bloco inteiro (ou dá erro), e o caminho é Durbin ou um modelo.
- Para a ANOVA do DBCA, o mesmo `data`: `lm(reducao ~ factor(paciente) + tecnica)` — `paciente` numérico precisa virar fator.

#### Nemenyi e o teste de permutação, à mão


``` r
nemenyi <- function(m, alfa = 0.05) {
  b <- nrow(m); tt <- ncol(m)
  Rbar <- colMeans(t(apply(m, 1, rank)))
  DC <- qtukey(1 - alfa, tt, Inf) / sqrt(2) * sqrt(tt * (tt + 1) / (6 * b))
  pr <- combn(colnames(m), 2)
  tibble(par = paste(pr[1, ], "-", pr[2, ]), dif = abs(Rbar[pr[1, ]] - Rbar[pr[2, ]]),
         DC = DC, difere = dif > DC)
}
nemenyi(lik)
```

```
## # A tibble: 6 × 4
##   par     dif    DC difere
##   <chr> <dbl> <dbl> <lgl> 
## 1 A - B 0.8    1.48 FALSE 
## 2 A - C 1.55   1.48 TRUE  
## 3 A - D 0.65   1.48 FALSE 
## 4 B - C 0.75   1.48 FALSE 
## 5 B - D 0.150  1.48 FALSE 
## 6 C - D 0.9    1.48 FALSE
```


``` r
# permutação dentro do bloco: re-sorteia a ordem em cada linha
perm <- replicate(5000, friedman.test(t(apply(mat, 1, sample)))$statistic)
mean(perm >= friedman.test(mat)$statistic)
```

#### Verificando as identidades de um BIB


``` r
eh_bib <- function(N) {                       # N: t x b, com 0/1
  r <- unique(rowSums(N)); k <- unique(colSums(N))
  NN <- N %*% t(N); lam <- unique(NN[upper.tri(NN)])
  c(t = nrow(N), b = ncol(N), r = if (length(r) == 1) r else NA,
    k = if (length(k) == 1) k else NA, lambda = if (length(lam) == 1) lam else NA)
}
eh_bib(N_inc)        # café: t = 4, b = 8, r = 6, k = 3, lambda = 4
```

```
##      t      b      r      k lambda 
##      4      8      6      3      4
```

``` r
eh_bib(N7)           # Fano: 7, 7, 3, 3, 1
```

```
##      t      b      r      k lambda 
##      7      7      3      3      1
```

Um `NA` denuncia o problema: $r$ diferente entre tratamentos, $k$ diferente entre blocos, ou pares com coocorrência desigual.

#### Analisando um BIB no R: o roteiro completo


``` r
# 1. dados em formato longo: uma linha por (bloco, tratamento) observado
fit <- lm(nota ~ degustador + trat, data = cafe)   # BLOCO PRIMEIRO
anova(fit)                                         # linha trat = SQ ajustada (tipo I)
drop1(fit, test = "F")                             # cada termo ajustado pelo outro (tipo II)

# 2. médias ajustadas e comparações
library(emmeans)
em <- emmeans(fit, ~ trat)
pairs(em)                                          # Tukey; EP igual para todos os pares
plot(em, comparisons = TRUE)

# 3. diagnóstico
plot(fit, which = 1:2)

# 4. alternativa por postos (Durbin) e modelo misto
agricolae::durbin.test(cafe$degustador, cafe$trat, cafe$nota, console = TRUE)
lme4::lmer(nota ~ trat + (1 | degustador), data = cafe)
```

## Delineamento em quadrado latino {#quadrado-latino}

O DBCA controla **uma** fonte de variação sistemática. Quando há **duas** fontes de bloqueio
cruzadas e conhecidas — por exemplo, uma tendência de fertilidade ao longo das linhas de um
talhão *e*, simultaneamente, ao longo das colunas —, um **quadrado latino** de ordem $n$ permite
controlar as duas simultaneamente usando apenas $n^2$ unidades experimentais para comparar $n$
tratamentos, em vez das $n^3$ que um cruzamento completo de linha $\times$ coluna $\times$
tratamento exigiria. A ideia, que remonta aos ensaios de campo de Fisher em Rothamsted
[@fisher1935design], é arranjar os $n$ tratamentos em uma matriz $n\times n$ de modo que **cada
tratamento apareça exatamente uma vez em cada linha e exatamente uma vez em cada coluna**.



### Motivação: dois gradientes, e por que um bloqueio simples não basta {#ql-motivacao}

#### Motivação: um campo com dois gradientes

Um campo experimental à beira de um rio, numa encosta. A fertilidade cai com a **distância do rio** (umidade) e com a **altura na encosta** (declive), e as duas direções são **perpendiculares**:

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-ql-motivacao-grid-1.png" alt="Fertilidade natural simulada de um campo de 8 × 8 parcelas com dois gradientes: ela cai ao subir o declive (linhas) e ao se afastar do rio (colunas)." width="75%" />
<p class="caption">(\#fig:c4-ql-motivacao-grid)Fertilidade natural simulada de um campo de 8 × 8 parcelas com dois gradientes: ela cai ao subir o declive (linhas) e ao se afastar do rio (colunas).</p>
</div>

O canto superior esquerdo (perto do rio, parte baixa) é o mais fértil; o inferior direito, o mais pobre.

#### Por que blocos simples não resolvem

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-blocos-simples-1.png" alt="Duas tentativas de bloqueio simples no mesmo campo: à esquerda, blocos como faixas de declive; à direita, blocos como faixas de distância do rio. Em cada caso o outro gradiente continua variando dentro de todos os blocos." width="96%" />
<p class="caption">(\#fig:c4-blocos-simples)Duas tentativas de bloqueio simples no mesmo campo: à esquerda, blocos como faixas de declive; à direita, blocos como faixas de distância do rio. Em cada caso o outro gradiente continua variando dentro de todos os blocos.</p>
</div>

- Blocos em **faixas horizontais** (declive): dentro de cada faixa a fertilidade ainda **cai da esquerda para a direita** (rio).
- Blocos em **faixas verticais** (rio): dentro de cada faixa ainda **cai de cima para baixo** (declive).
- Nenhum bloqueio por **um** fator remove o outro gradiente; o que sobra vira erro.

#### Quanto cada estratégia deixa no erro

Medimos a variância da fertilidade que **sobra** depois de descontar cada fonte (mesmo campo $8\times8$):

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-var-residual-1.png" alt="Variância da fertilidade que sobra no erro sob cada estratégia: nenhum bloco, só linhas, só colunas e linha e coluna juntas. Só o bloqueio duplo leva a variância residual para perto da variância do ruído simulado (9)." width="75%" />
<p class="caption">(\#fig:c4-var-residual)Variância da fertilidade que sobra no erro sob cada estratégia: nenhum bloco, só linhas, só colunas e linha e coluna juntas. Só o bloqueio duplo leva a variância residual para perto da variância do ruído simulado (9).</p>
</div>

Sem bloco: 141,9. Bloqueando só linhas: 107,1; só colunas: 59,1. Removendo **as duas**: 7,6, que é praticamente a variância do ruído puro simulado ($3^2=9$). É isso que o quadrado latino compra.

#### Duas fontes de bloqueio cruzadas

O DBCA (delineamento em blocos completos aleatorizados) controla **uma** fonte de variação. Quando há **duas**, cruzadas e conhecidas (linha e coluna de um talhão, por exemplo), um **quadrado latino** de ordem $n$ controla as duas com apenas $n^2$ unidades, comparando $n$ tratamentos — em vez das $n^3$ que um fatorial completo linha × coluna × tratamento exigiria (Fisher, 1935).

Regra de construção: cada tratamento aparece **exatamente uma vez em cada linha** e **exatamente uma vez em cada coluna**.

A alternativa "força bruta" são **blocos cruzados**: cada combinação (linha, coluna) vira um bloco com os $t$ tratamentos.

| $t$ | Blocos cruzados ($t^3$ unidades) | Quadrado latino ($t^2$) | Economia |
|:---:|:---:|:---:|:---:|
| 3 | 27 | 9 | 3 vezes |
| 4 | 64 | 16 | 4 vezes |
| 5 | 125 | 25 | 5 vezes |

A economia é exatamente o fator $t$, e o preço será pago em **aditividade** (adiante).

### Definição e geometria: o quadrado como fração do cubo {#ql-definicao}

#### Definição formal

**Definição.** Um **quadrado latino de ordem** $t$ é um arranjo de $t$ símbolos distintos numa matriz $t\times t$ em que cada símbolo aparece **exatamente uma vez** em cada linha e em cada coluna.

Um **delineamento em quadrado latino** compara $t$ tratamentos usando $t^2$ unidades experimentais, cada uma caracterizada por um nível do fator de ruído "linha" e um nível do fator de ruído "coluna". Com $t=3$, as unidades formam o arranjo

$$\begin{pmatrix} u_{11} & u_{12} & u_{13} \\ u_{21} & u_{22} & u_{23} \\ u_{31} & u_{32} & u_{33} \end{pmatrix}$$

em que $u_{ij}$ é uma unidade física única: a parcela da faixa de declive $i$ e da faixa de distância $j$; ou, numa fábrica de cerâmica, a fornada feita com a matéria-prima do fornecedor $i$ no forno $j$.

#### Superposição: o quadrado decide quem recebe o quê

O delineamento consiste em **superpor** um quadrado latino ao arranjo de unidades. Exemplo da cerâmica: 3 processos de produção (A, B, C), linhas = fornecedor de matéria-prima, colunas = forno.

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;">   </th>
   <th style="text-align:center;"> Forno 1 </th>
   <th style="text-align:center;"> Forno 2 </th>
   <th style="text-align:center;"> Forno 3 </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> Fornecedor 1 </td>
   <td style="text-align:center;"> A </td>
   <td style="text-align:center;"> B </td>
   <td style="text-align:center;"> C </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Fornecedor 2 </td>
   <td style="text-align:center;"> C </td>
   <td style="text-align:center;"> A </td>
   <td style="text-align:center;"> B </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Fornecedor 3 </td>
   <td style="text-align:center;"> B </td>
   <td style="text-align:center;"> C </td>
   <td style="text-align:center;"> A </td>
  </tr>
</tbody>
</table>
- Processo **A** vai para $u_{11}, u_{22}, u_{33}$;
- Processo **B** vai para $u_{12}, u_{23}, u_{31}$;
- Processo **C** vai para $u_{13}, u_{21}, u_{32}$.

Cada processo é testado **uma vez com cada fornecedor e uma vez em cada forno**. A diferença média entre dois processos, portanto, não carrega diferença de fornecedor nem de forno: ambos passaram pelas mesmas condições.

#### O quadrado latino como fração do cubo t × t × t

Pense nos três fatores — **linha**, **coluna**, **tratamento** — como os eixos de um cubo. O fatorial completo usaria as $t^3$ combinações (o cubo inteiro). O quadrado latino escolhe só $t^2$ delas, de um jeito especial:

- fixada a linha e a coluna, há **um** tratamento (é a unidade $u_{ij}$);
- fixada a linha e o tratamento, há **uma** coluna (o tratamento aparece uma vez por linha);
- fixada a coluna e o tratamento, há **uma** linha.

Em linguagem de projeções: **a sombra dos $t^2$ pontos escolhidos em qualquer face do cubo cobre a face inteira, sem repetir nenhuma célula**. É exatamente a definição de quadrado latino, vista em 3D. A figura seguinte mostra o caso $t=4$ (16 de 64 combinações); gire o cubo para olhar cada face de frente.

#### O cubo linha × coluna × tratamento (gire com o mouse na versão HTML)

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-5ffc5fb69e335051b1d2" style="width:75%;height:440px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-5ffc5fb69e335051b1d2">{"x":{"visdat":{"1012c4853a958":["function () ","plotlyVisDat"]},"cur_data":"1012c4853a958","attrs":{"1012c4853a958":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1.5,-0.5,0.5,1.5],"y":[-1.5,1.5,0.5,-0.5],"z":[-1.5,-1.5,-1.5,-1.5],"type":"scatter3d","mode":"markers+text","name":"Tratamento A","text":["A","A","A","A"],"textposition":"top center","textfont":{"size":13},"hovertext":["Linha = -1.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = -1.5<br><b>A<\/b><br>parcela do quadrado","Linha = -0.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = -1.5<br><b>A<\/b><br>parcela do quadrado","Linha = 0.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = -1.5<br><b>A<\/b><br>parcela do quadrado","Linha = 1.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = -1.5<br><b>A<\/b><br>parcela do quadrado"],"hoverinfo":"text","marker":{"size":8,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true},"1012c4853a958.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1.5,-0.5,0.5,1.5],"y":[-0.5,-1.5,1.5,0.5],"z":[-0.5,-0.5,-0.5,-0.5],"type":"scatter3d","mode":"markers+text","name":"Tratamento B","text":["B","B","B","B"],"textposition":"top center","textfont":{"size":13},"hovertext":["Linha = -1.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = -0.5<br><b>B<\/b><br>parcela do quadrado","Linha = -0.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = -0.5<br><b>B<\/b><br>parcela do quadrado","Linha = 0.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = -0.5<br><b>B<\/b><br>parcela do quadrado","Linha = 1.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = -0.5<br><b>B<\/b><br>parcela do quadrado"],"hoverinfo":"text","marker":{"size":8,"color":"#c46a00","line":{"color":"white","width":1}},"inherit":true},"1012c4853a958.2":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1.5,-0.5,0.5,1.5],"y":[0.5,-0.5,-1.5,1.5],"z":[0.5,0.5,0.5,0.5],"type":"scatter3d","mode":"markers+text","name":"Tratamento C","text":["C","C","C","C"],"textposition":"top center","textfont":{"size":13},"hovertext":["Linha = -1.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = 0.5<br><b>C<\/b><br>parcela do quadrado","Linha = -0.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = 0.5<br><b>C<\/b><br>parcela do quadrado","Linha = 0.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = 0.5<br><b>C<\/b><br>parcela do quadrado","Linha = 1.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = 0.5<br><b>C<\/b><br>parcela do quadrado"],"hoverinfo":"text","marker":{"size":8,"color":"#2e8b57","line":{"color":"white","width":1}},"inherit":true},"1012c4853a958.3":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1.5,-0.5,0.5,1.5],"y":[1.5,0.5,-0.5,-1.5],"z":[1.5,1.5,1.5,1.5],"type":"scatter3d","mode":"markers+text","name":"Tratamento D","text":["D","D","D","D"],"textposition":"top center","textfont":{"size":13},"hovertext":["Linha = -1.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = 1.5<br><b>D<\/b><br>parcela do quadrado","Linha = -0.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = 1.5<br><b>D<\/b><br>parcela do quadrado","Linha = 0.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = 1.5<br><b>D<\/b><br>parcela do quadrado","Linha = 1.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = 1.5<br><b>D<\/b><br>parcela do quadrado"],"hoverinfo":"text","marker":{"size":8,"color":"#b03030","line":{"color":"white","width":1}},"inherit":true},"1012c4853a958.4":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1.5,-1.5,-1.5,-1.5,-1.5,-1.5,-1.5,-1.5,-1.5,-1.5,-1.5,-1.5,-0.5,-0.5,-0.5,-0.5,-0.5,-0.5,-0.5,-0.5,-0.5,-0.5,-0.5,-0.5,0.5,0.5,0.5,0.5,0.5,0.5,0.5,0.5,0.5,0.5,0.5,0.5,1.5,1.5,1.5,1.5,1.5,1.5,1.5,1.5,1.5,1.5,1.5,1.5],"y":[-1.5,-1.5,-1.5,-0.5,-0.5,-0.5,0.5,0.5,0.5,1.5,1.5,1.5,-1.5,-1.5,-1.5,-0.5,-0.5,-0.5,0.5,0.5,0.5,1.5,1.5,1.5,-1.5,-1.5,-1.5,-0.5,-0.5,-0.5,0.5,0.5,0.5,1.5,1.5,1.5,-1.5,-1.5,-1.5,-0.5,-0.5,-0.5,0.5,0.5,0.5,1.5,1.5,1.5],"z":[-0.5,0.5,1.5,-1.5,0.5,1.5,-1.5,-0.5,1.5,-1.5,-0.5,0.5,-1.5,0.5,1.5,-1.5,-0.5,1.5,-1.5,-0.5,0.5,-0.5,0.5,1.5,-1.5,-0.5,1.5,-1.5,-0.5,0.5,-0.5,0.5,1.5,-1.5,0.5,1.5,-1.5,-0.5,0.5,-0.5,0.5,1.5,-1.5,0.5,1.5,-1.5,-0.5,1.5],"type":"scatter3d","mode":"markers+text","name":"Combinação não usada","text":["","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","",""],"textposition":"top center","textfont":{"size":13},"hovertext":["Linha = -1.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado"],"hoverinfo":"text","marker":{"size":8,"color":"#6a3fa0","line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":440,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"Linha","range":[-2,2],"zeroline":false,"tickvals":[-1.5,-0.5,0.5,1.5],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea","ticktext":["1","2","3","4"]},"yaxis":{"title":"Coluna","range":[-2,2],"zeroline":false,"tickvals":[-1.5,-0.5,0.5,1.5],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea","ticktext":["1","2","3","4"]},"zaxis":{"title":"Tratamento (1=A … 4=D)","range":[-2,2],"zeroline":false,"tickvals":[-1.5,-0.5,0.5,1.5],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea","ticktext":["1","2","3","4"]},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"legend":{"orientation":"h","y":-0.02},"hovermode":"closest","showlegend":true},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false,"modeBarButtonsToRemove":["toImage"]},"data":[{"x":[-1.5,-0.5,0.5,1.5],"y":[-1.5,1.5,0.5,-0.5],"z":[-1.5,-1.5,-1.5,-1.5],"type":"scatter3d","mode":"markers+text","name":"Tratamento A","text":["A","A","A","A"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["Linha = -1.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = -1.5<br><b>A<\/b><br>parcela do quadrado","Linha = -0.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = -1.5<br><b>A<\/b><br>parcela do quadrado","Linha = 0.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = -1.5<br><b>A<\/b><br>parcela do quadrado","Linha = 1.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = -1.5<br><b>A<\/b><br>parcela do quadrado"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#1f6fb2","size":8,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"line":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[-1.5,-0.5,0.5,1.5],"y":[-0.5,-1.5,1.5,0.5],"z":[-0.5,-0.5,-0.5,-0.5],"type":"scatter3d","mode":"markers+text","name":"Tratamento B","text":["B","B","B","B"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["Linha = -1.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = -0.5<br><b>B<\/b><br>parcela do quadrado","Linha = -0.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = -0.5<br><b>B<\/b><br>parcela do quadrado","Linha = 0.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = -0.5<br><b>B<\/b><br>parcela do quadrado","Linha = 1.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = -0.5<br><b>B<\/b><br>parcela do quadrado"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#c46a00","size":8,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null},{"x":[-1.5,-0.5,0.5,1.5],"y":[0.5,-0.5,-1.5,1.5],"z":[0.5,0.5,0.5,0.5],"type":"scatter3d","mode":"markers+text","name":"Tratamento C","text":["C","C","C","C"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["Linha = -1.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = 0.5<br><b>C<\/b><br>parcela do quadrado","Linha = -0.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = 0.5<br><b>C<\/b><br>parcela do quadrado","Linha = 0.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = 0.5<br><b>C<\/b><br>parcela do quadrado","Linha = 1.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = 0.5<br><b>C<\/b><br>parcela do quadrado"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#2e8b57","size":8,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(44,160,44,1)"},"error_x":{"color":"rgba(44,160,44,1)"},"line":{"color":"rgba(44,160,44,1)"},"frame":null},{"x":[-1.5,-0.5,0.5,1.5],"y":[1.5,0.5,-0.5,-1.5],"z":[1.5,1.5,1.5,1.5],"type":"scatter3d","mode":"markers+text","name":"Tratamento D","text":["D","D","D","D"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["Linha = -1.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = 1.5<br><b>D<\/b><br>parcela do quadrado","Linha = -0.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = 1.5<br><b>D<\/b><br>parcela do quadrado","Linha = 0.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = 1.5<br><b>D<\/b><br>parcela do quadrado","Linha = 1.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = 1.5<br><b>D<\/b><br>parcela do quadrado"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#b03030","size":8,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(214,39,40,1)"},"error_x":{"color":"rgba(214,39,40,1)"},"line":{"color":"rgba(214,39,40,1)"},"frame":null},{"x":[-1.5,-1.5,-1.5,-1.5,-1.5,-1.5,-1.5,-1.5,-1.5,-1.5,-1.5,-1.5,-0.5,-0.5,-0.5,-0.5,-0.5,-0.5,-0.5,-0.5,-0.5,-0.5,-0.5,-0.5,0.5,0.5,0.5,0.5,0.5,0.5,0.5,0.5,0.5,0.5,0.5,0.5,1.5,1.5,1.5,1.5,1.5,1.5,1.5,1.5,1.5,1.5,1.5,1.5],"y":[-1.5,-1.5,-1.5,-0.5,-0.5,-0.5,0.5,0.5,0.5,1.5,1.5,1.5,-1.5,-1.5,-1.5,-0.5,-0.5,-0.5,0.5,0.5,0.5,1.5,1.5,1.5,-1.5,-1.5,-1.5,-0.5,-0.5,-0.5,0.5,0.5,0.5,1.5,1.5,1.5,-1.5,-1.5,-1.5,-0.5,-0.5,-0.5,0.5,0.5,0.5,1.5,1.5,1.5],"z":[-0.5,0.5,1.5,-1.5,0.5,1.5,-1.5,-0.5,1.5,-1.5,-0.5,0.5,-1.5,0.5,1.5,-1.5,-0.5,1.5,-1.5,-0.5,0.5,-0.5,0.5,1.5,-1.5,-0.5,1.5,-1.5,-0.5,0.5,-0.5,0.5,1.5,-1.5,0.5,1.5,-1.5,-0.5,0.5,-0.5,0.5,1.5,-1.5,0.5,1.5,-1.5,-0.5,1.5],"type":"scatter3d","mode":"markers+text","name":"Combinação não usada","text":["","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","","",""],"textposition":["top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["Linha = -1.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = -1.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = -0.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = 0.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = -1.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = -0.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = 0.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = 0.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = -1.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = -0.5<br><b><\/b><br>fora do quadrado","Linha = 1.5<br>Coluna = 1.5<br>Tratamento (1=A … 4=D) = 1.5<br><b><\/b><br>fora do quadrado"],"hoverinfo":["text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text","text"],"marker":{"size":3,"color":"#c9ced6","opacity":0.5},"error_y":{"color":"rgba(148,103,189,1)"},"error_x":{"color":"rgba(148,103,189,1)"},"line":{"color":"rgba(148,103,189,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c4-cubo-ql)O quadrado latino 4 × 4 cíclico como fração do cubo linha × coluna × tratamento: os 16 pontos coloridos são as parcelas do quadrado, e os 48 pontos cinzentos são as combinações que o delineamento não usa.</p>
</div>

#### As três sombras do cubo

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-cubo-projecoes-1.png" alt="As três projeções (sombras) dos 16 pontos do quadrado latino nas faces do cubo: em cada face todas as 16 células aparecem uma vez, e a letra na célula é a terceira coordenada. As três sombras são quadrados latinos." width="96%" />
<p class="caption">(\#fig:c4-cubo-projecoes)As três projeções (sombras) dos 16 pontos do quadrado latino nas faces do cubo: em cada face todas as 16 células aparecem uma vez, e a letra na célula é a terceira coordenada. As três sombras são quadrados latinos.</p>
</div>

Cada face está **completa** (16 células, nenhuma vazia, nenhuma repetida) e o número na célula é a terceira coordenada. Consequência: as três "sombras" são, elas mesmas, quadrados latinos — linha, coluna e tratamento têm papéis **simétricos**. É por isso que o greco-latino (mais adiante) é a mesma ideia com uma quarta dimensão.

#### O preço da fração: as interações somem do mapa

No cubo completo ($t^3$ pontos) dá para estimar efeitos principais e as interações linha × coluna, linha × tratamento, coluna × tratamento. Na fração de $t^2$ pontos:

- a interação **linha × coluna** tem $t^2$ combinações, cada uma com **uma** observação: ela coincide com a própria unidade, ou seja, com o **erro**;
- **linha × tratamento** também tem $t^2$ combinações, cada uma vista **uma** vez: de novo coincide com a unidade;
- idem para **coluna × tratamento**.

Ou seja, as três interações duplas estão **confundidas entre si e com o erro**. Se houver interação real (por exemplo, um adubo que só funciona perto do rio), ela entra no $QM_{Erro}$ e, pior, pode contaminar a comparação de tratamentos. Daí o pressuposto de **aditividade estrita**, que verificaremos com o teste de não aditividade de Tukey.

### Aleatorização de um quadrado latino [@yates1933latin] {#ql-aleatorizacao}

#### Quadrados reduzidos: de onde se sorteia

**Definição.** **Reduzido** = primeira linha *e* primeira coluna em ordem alfabética.

$R_t$ cresce explosivamente:

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> t </th>
   <th style="text-align:right;"> Reduzidos (R) </th>
   <th style="text-align:right;"> Total de quadrados </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:right;"> 2 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:right;"> 12 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:right;"> 4 </td>
   <td style="text-align:right;"> 576 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:right;"> 56 </td>
   <td style="text-align:right;"> 161.280 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:right;"> 9.408 </td>
   <td style="text-align:right;"> 812.851.200 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 7 </td>
   <td style="text-align:right;"> 16.942.080 </td>
   <td style="text-align:right;"> 61.479.419.904.000 </td>
  </tr>
</tbody>
</table>

Total $= t!\,(t-1)!\,R_t$: cada reduzido gera $t!\,(t-1)!$ quadrados distintos.
<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Q 1 </th>
   <th style="text-align:center;"> Q 2 </th>
   <th style="text-align:center;"> Q 3 </th>
   <th style="text-align:center;"> Q 4 </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> A B C D </td>
   <td style="text-align:center;"> A B C D </td>
   <td style="text-align:center;"> A B C D </td>
   <td style="text-align:center;"> A B C D </td>
  </tr>
  <tr>
   <td style="text-align:center;"> B A D C </td>
   <td style="text-align:center;"> B A D C </td>
   <td style="text-align:center;"> B C D A </td>
   <td style="text-align:center;"> B D A C </td>
  </tr>
  <tr>
   <td style="text-align:center;"> C D A B </td>
   <td style="text-align:center;"> C D B A </td>
   <td style="text-align:center;"> C D A B </td>
   <td style="text-align:center;"> C A D B </td>
  </tr>
  <tr>
   <td style="text-align:center;"> D C B A </td>
   <td style="text-align:center;"> D C A B </td>
   <td style="text-align:center;"> D A B C </td>
   <td style="text-align:center;"> D C B A </td>
  </tr>
</tbody>
</table>
Os **4** reduzidos de ordem 4 — enumerados pelo R, não digitados.

#### Conjunto de transformação

**Definição.** Dois quadrados estão no mesmo **conjunto de transformação** se um se obtém do outro permutando letras, linhas e/ou colunas.


``` r
# Q_a e Q_b estão no mesmo conjunto? Testa todas as 24 x 24 permutações de linhas e colunas;
# a permutação de letras fica determinada pela 1a linha e só precisa ser conferida.
mesmo_conjunto <- function(A, B) {
  for (i in 1:nrow(P)) for (j in 1:nrow(P)) {
    M <- A[P[i, ], P[j, ]]
    f <- integer(4); f[M[1, ]] <- B[1, ]          # letra de M -> letra de B
    if (all(matrix(f[M], 4) == B)) return(TRUE)
  }
  FALSE
}
outer(1:4, 1:4, Vectorize(function(a, b) mesmo_conjunto(red[[a]], red[[b]])))
```

```
##       [,1]  [,2]  [,3]  [,4]
## [1,]  TRUE FALSE FALSE FALSE
## [2,] FALSE  TRUE  TRUE  TRUE
## [3,] FALSE  TRUE  TRUE  TRUE
## [4,] FALSE  TRUE  TRUE  TRUE
```



A matriz lógica mostra **2 conjuntos** (blocos de `TRUE`). Um deles contém o quadrado **cíclico** (tabela de soma módulo 4); o outro, o quadrado com estrutura de "duas trocas" (tabela do grupo de Klein). Para sortear bem, é preciso partir de **qualquer** um dos 4, não sempre do mesmo.

#### Aleatorização de Yates (1933)

Usar sempre o mesmo quadrado fixo reintroduz confusão (ex.: se A está sempre na diagonal, e a diagonal coincidir com algo não modelado). Procedimento em 4 passos:

1. **Sortear** um quadrado latino **reduzido** de ordem $n$.
2. Permutar **linhas** aleatoriamente.
3. Permutar **colunas** aleatoriamente.
4. Sortear quais **tratamentos reais** correspondem a cada símbolo.

O passo 1 costuma ser mal-entendido: partir **sempre** do mesmo quadrado (por exemplo, o cíclico) reintroduz pela porta dos fundos a confusão que os passos 2–4 tentam evitar. Para $t\le4$ basta sortear entre os reduzidos enumerados; para $t\ge5$ ($R_5=56$, $R_6=9408$) a prática usual é sortear dentro de um conjunto de transformação grande, ou gerar o quadrado por um algoritmo que já produz quadrados uniformes.

#### Aleatorização de Yates: implementação


``` r
aleatorizar_quadrado_latino <- function(reduzidos, tratamentos, seed = NULL, verbose = FALSE) {
  if (!is.null(seed)) set.seed(seed)
  t <- length(tratamentos)
  k   <- sample(length(reduzidos), 1)       # passo 1: qual reduzido
  pl  <- sample(t); pc <- sample(t)         # passos 2 e 3: linhas e colunas
  atr <- sample(tratamentos)                # passo 4: símbolo -> tratamento real
  M <- reduzidos[[k]][pl, pc]
  if (verbose) cat("reduzido sorteado: Q", k, "| linhas:", pl, "| colunas:", pc,
                   "| símbolos 1..4 ->", atr, "\n")
  matrix(atr[M], nrow = t)
}
quad_y <- aleatorizar_quadrado_latino(red, c("A","B","C","D"), seed = 2026, verbose = TRUE)
```

```
## reduzido sorteado: Q 1 | linhas: 2 1 3 4 | colunas: 2 3 1 4 | símbolos 1..4 -> C A B D
```

``` r
quad_y
```

```
##      [,1] [,2] [,3] [,4]
## [1,] "C"  "D"  "A"  "B" 
## [2,] "A"  "B"  "C"  "D" 
## [3,] "D"  "C"  "B"  "A" 
## [4,] "B"  "A"  "D"  "C"
```

Rodar de novo com outra semente produz outro arranjo, também válido — é esse espaço de arranjos que sustenta a distribuição de referência do teste $F$ (mesmo argumento de Neyman-Rubin da Seção \@ref(dbca-populacao), agora restrito por linha *e* coluna).

#### Os quatro passos, um de cada vez

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-yates-passos-1.png" alt="Os quatro passos da aleatorização de Yates num quadrado 4 × 4: sorteio de um quadrado reduzido, permutação das linhas, permutação das colunas e sorteio das letras." width="96%" />
<p class="caption">(\#fig:c4-yates-passos)Os quatro passos da aleatorização de Yates num quadrado 4 × 4: sorteio de um quadrado reduzido, permutação das linhas, permutação das colunas e sorteio das letras.</p>
</div>

- Passo 1 → 2: as linhas do reduzido trocam de lugar (ordem 2, 1, 3, 4); a regra "uma vez por coluna" continua valendo.
- Passo 2 → 3: as colunas trocam de lugar (ordem 2, 3, 1, 4); "uma vez por linha" continua valendo.
- Passo 3 → 4: cada símbolo é **renomeado** (A→C, B→A, C→B, D→D): é o sorteio de qual adubo real recebe cada símbolo.

Nenhuma operação quebra a propriedade latina; todas juntas espalham cada tratamento pelo campo de forma imprevisível.

#### Conferindo: todos os 576 quadrados são igualmente prováveis?


``` r
set.seed(1)
sorteios <- replicate(20000, paste(aleatorizar_quadrado_latino(red, 1:4), collapse = ""))
freq <- table(sorteios)
c(quadrados_distintos = length(freq), min = min(freq), max = max(freq),
  esperado = round(20000 / 576, 1), p_qui2 = round(chisq.test(as.numeric(freq))$p.value, 3))
```

```
## quadrados_distintos                 min                 max            esperado 
##             576.000              18.000              50.000              34.700 
##              p_qui2 
##               0.855
```

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-yates-uniforme-plot-1.png" alt="Quantas vezes cada um dos 576 quadrados latinos 4 × 4 saiu em 20 000 sorteios pela função de Yates; a linha tracejada é a frequência esperada sob uniformidade (cerca de 34,7)." width="75%" />
<p class="caption">(\#fig:c4-yates-uniforme-plot)Quantas vezes cada um dos 576 quadrados latinos 4 × 4 saiu em 20 000 sorteios pela função de Yates; a linha tracejada é a frequência esperada sob uniformidade (cerca de 34,7).</p>
</div>

Os 576 quadrados latinos $4\times4$ apareceram, cada um perto das 34,7 vezes esperadas (teste qui-quadrado de uniformidade: $p=$ 0,85). Com o reduzido fixo (só o cíclico), apenas 144 seriam alcançáveis.

#### Por que a uniformidade importa (Neyman-Rubin)

Cada unidade $u_{ij}$ tem $t$ **resultados potenciais** $Y_{ij}(A),\dots,Y_{ij}(D)$; o experimento revela **um**. O efeito causal médio de B contra A é

$$\tau_{BA}=\frac{1}{t^2}\sum_{i,j}\big[Y_{ij}(B)-Y_{ij}(A)\big].$$

- Com o sorteio uniforme de Yates, cada unidade tem a **mesma** probabilidade $1/t$ de receber cada tratamento, e cada par de unidades da mesma linha (ou coluna) nunca recebe o mesmo tratamento.
- Daí $\mathbb E_{\text{sorteio}}[\bar y_{B}-\bar y_{A}]=\tau_{BA}$: o contraste observado é **não viesado sobre a distribuição de aleatorização**, sem nenhuma suposição de normalidade.
- Com um quadrado **fixo**, a probabilidade de receber B depende de onde a unidade está: se houver uma variável não medida com o mesmo padrão espacial, o contraste fica viesado (simulação na Seção \@ref(ql-controle)).

### O modelo, a forma matricial e a ANOVA {#ql-modelo}

#### O modelo

$$Y_{ij(k)} = \mu + \rho_i + \gamma_j + \tau_k + \varepsilon_{ij(k)},\qquad i,j,k=1,\dots,t$$

- $\mu$: média geral; $\rho_i$: efeito da linha $i$; $\gamma_j$: efeito da coluna $j$; $\tau_k$: efeito do tratamento $k$;
- $\varepsilon_{ij(k)}\overset{\text{iid}}{\sim}N(0,\sigma^2)$: erro da unidade $u_{ij}$.
- O índice $k$ vai **entre parênteses** porque **não varia livremente**: é determinado por $(i,j)$ através do arranjo, $k=k(i,j)$. São $t^2$ observações, não $t^3$.

**Restrições de identificabilidade:** $\sum_i\rho_i=\sum_j\gamma_j=\sum_k\tau_k=0$.

Tabela de ANOVA e pressupostos seguem o tratamento padrão de (Montgomery, 2017).

#### Pressupostos, um por um

1. **Aditividade estrita:** $\mathbb E[Y_{ij(k)}]=\mu+\rho_i+\gamma_j+\tau_k$. Não há interação linha × coluna, linha × tratamento nem coluna × tratamento. Em resultados potenciais: o efeito $Y_{ij}(B)-Y_{ij}(A)$ é o **mesmo** em toda parcela.
2. **Independência:** $\operatorname{Cov}(\varepsilon_{ij(k)},\varepsilon_{i'j'(k')})=0$ para unidades distintas — garantida em boa parte pela aleatorização.
3. **Homocedasticidade:** $\operatorname{Var}(\varepsilon_{ij(k)})=\sigma^2$ em todas as unidades.
4. **Normalidade:** $\varepsilon_{ij(k)}\sim N(0,\sigma^2)$, necessária para a distribuição $F$ exata (a aleatorização dá uma justificativa aproximada mesmo sem ela).

O pressuposto 1 é o mais delicado no quadrado latino, porque o desenho **não tem gl para testar** as interações (elas estão confundidas com o erro). Só um teste com 1 gl, como o de Tukey, consegue sondar a não aditividade.

#### Forma matricial

$$\mathbf y=\mathbf 1\mu+X_L\boldsymbol\rho+X_C\boldsymbol\gamma+X_T\boldsymbol\tau+\boldsymbol\varepsilon,\qquad \boldsymbol\varepsilon\sim N_{t^2}(\mathbf 0,\sigma^2 I)$$

- $\mathbf y$ e $\boldsymbol\varepsilon$: $t^2\times1$; $X_L$, $X_C$, $X_T$: matrizes indicadoras $t^2\times t$ (cada linha tem um único 1).
- $X=[\mathbf 1\mid X_L\mid X_C\mid X_T]$ tem $1+3t$ colunas mas posto $1+3(t-1)=3t-2$; as restrições (ou contrastes no R) removem as $3$ dependências.

**A propriedade latina em uma linha de álgebra:**

$$X_L^\top X_T=X_C^\top X_T=X_L^\top X_C=J_t\quad(\text{matriz de uns } t\times t)$$

porque cada par (linha, tratamento) — e cada par (coluna, tratamento), (linha, coluna) — ocorre **exatamente uma vez**. Depois de centrar, $\tilde X_L^\top\tilde X_T=J_t-\tfrac{1}{t}J_t J_t=0$: os espaços de linha, coluna e tratamento são **ortogonais**. É isso que faz as somas de quadrados se somarem sem termos cruzados, e torna a ordem de entrada no `anova()` irrelevante.

#### Identidade algébrica

Cada desvio da média geral se decompõe em quatro pedaços:

$$y_{ij(k)}-\bar y_{\cdot\cdot\cdot}=(\bar y_{i\cdot\cdot}-\bar y_{\cdot\cdot\cdot})+(\bar y_{\cdot j\cdot}-\bar y_{\cdot\cdot\cdot})+(\bar y_{\cdot\cdot k}-\bar y_{\cdot\cdot\cdot})+e_{ij(k)}$$

$$e_{ij(k)}=y_{ij(k)}-\bar y_{i\cdot\cdot}-\bar y_{\cdot j\cdot}-\bar y_{\cdot\cdot k}+2\bar y_{\cdot\cdot\cdot}$$

Elevando ao quadrado e somando sobre as $t^2$ células, os **duplos produtos se anulam** (ortogonalidade da forma matricial acima; por exemplo, $\sum_{i,j}(\bar y_{i\cdot\cdot}-\bar y_{\cdot\cdot\cdot})(\bar y_{\cdot\cdot k(i,j)}-\bar y_{\cdot\cdot\cdot})=\sum_i(\bar y_{i\cdot\cdot}-\bar y_{\cdot\cdot\cdot})\sum_k(\bar y_{\cdot\cdot k}-\bar y_{\cdot\cdot\cdot})=0$, porque em cada linha $i$ o índice $k$ percorre todos os tratamentos uma vez):

$$SQ_{Total}=SQ_{Linha}+SQ_{Coluna}+SQ_{Trat}+SQ_{Erro}$$

com $SQ_{Linha}=t\sum_i(\bar y_{i\cdot\cdot}-\bar y_{\cdot\cdot\cdot})^2$, e análogas para coluna e tratamento; $SQ_{Erro}$ por diferença.

#### Tabela de ANOVA de ordem $t$

| Fonte | gl | SQ | QM | $\mathbb E[QM]$ |
|:---|:---:|:---|:---|:---|
| Linha | $t-1$ | $t\sum_i(\bar y_{i\cdot\cdot}-\bar y_{\cdot\cdot\cdot})^2$ | $SQ_L/(t-1)$ | $\sigma^2+\frac{t}{t-1}\sum_i\rho_i^2$ |
| Coluna | $t-1$ | $t\sum_j(\bar y_{\cdot j\cdot}-\bar y_{\cdot\cdot\cdot})^2$ | $SQ_C/(t-1)$ | $\sigma^2+\frac{t}{t-1}\sum_j\gamma_j^2$ |
| Tratamento | $t-1$ | $t\sum_k(\bar y_{\cdot\cdot k}-\bar y_{\cdot\cdot\cdot})^2$ | $SQ_T/(t-1)$ | $\sigma^2+\frac{t}{t-1}\sum_k\tau_k^2$ |
| Erro | $(t-1)(t-2)$ | por diferença | $SQ_E/[(t-1)(t-2)]$ | $\sigma^2$ |
| Total | $t^2-1$ | $\sum_{i,j}(y_{ij(k)}-\bar y_{\cdot\cdot\cdot})^2$ | | |

Conferência dos gl: $3(t-1)+(t-1)(t-2)=(t-1)(t+1)=t^2-1$. Com $t=4$: $3+3+3+6=15$.

#### Esperança dos quadrados médios e o teste $F$

Sob $\sum\rho_i=\sum\gamma_j=\sum\tau_k=0$:

$$\mathbb E[QM_{Trat}] = \sigma^2+\frac{t}{t-1}\sum_k\tau_k^2$$

- Se $H_0:\tau_1=\dots=\tau_t=0$ é verdadeira, $\mathbb E[QM_{Trat}]=\sigma^2=\mathbb E[QM_{Erro}]$, e a razão
$$F=\frac{QM_{Trat}}{QM_{Erro}}\sim F_{t-1,\,(t-1)(t-2)}\ \text{sob }H_0.$$
- Se há efeito de tratamento, o numerador ganha $\frac{t}{t-1}\sum\tau_k^2>0$ e $F$ tende a ser grande.
- O fator $t$ em $\frac{t}{t-1}$ é o número de repetições de cada tratamento (uma por linha).

Como no DBCA, linha e coluna foram *escolhidas* pelo delineamento, não sorteadas — seus quadrados médios servem para purificar o erro, não para serem testados. A razão $QM_L/QM_E$ é útil, porém, como **diagnóstico**: se for próxima de 1, aquele bloqueio não ajudou (e a eficiência relativa, adiante, quantifica isso).

### Diagrama de Hasse do quadrado latino {#ql-hasse}

#### O diagrama de Hasse do quadrado latino

<div class="figure" style="text-align: center">
<img src="figuras/hasse/c4-11-quadrado-latino.svg" alt="Diagrama de Hasse do quadrado latino 4 × 4 (N = 16): linha, coluna e tratamento cruzados dois a dois, todos ligados diretamente ao erro, com 1 + 3 + 3 + 3 + 6 = 16 graus de liberdade." width="62%" />
<p class="caption">(\#fig:c4-hasse-ql-11)Diagrama de Hasse do quadrado latino 4 × 4 (N = 16): linha, coluna e tratamento cruzados dois a dois, todos ligados diretamente ao erro, com 1 + 3 + 3 + 3 + 6 = 16 graus de liberdade.</p>
</div>

Linha e coluna (laranja) têm papel de **bloco**; tratamento (azul) é o fator de interesse. Os gl saem das classes: $\text{gl}=\text{classes}-\sum\text{gl dos termos acima}$. Linha: $4-1=3$; coluna e tratamento idem; Erro: $16-(1+3+3+3)=6$. Soma: $1+3+3+3+6=16=N=t^2$.

#### Por que esse Hasse é "esquemático"

No cruzamento completo, linha ∧ tratamento é um nó próprio (a interação). No quadrado latino ele tem 16 classes com **uma** observação cada: é a própria unidade.

<div class="figure" style="text-align: center">
<img src="figuras/hasse/c4-11-cubo-completo.svg" alt="Diagrama de Hasse do cubo completo 4 × 4 × 4 (N = 64), com as três interações duplas e a tripla: a estrutura de que o quadrado latino é uma fração." width="100%" />
<p class="caption">(\#fig:c4-hasse-fatorial-cubo)Diagrama de Hasse do cubo completo 4 × 4 × 4 (N = 64), com as três interações duplas e a tripla: a estrutura de que o quadrado latino é uma fração.</p>
</div>
<div class="figure" style="text-align: center">
<img src="figuras/hasse/c4-11-ql-esquematico.svg" alt="Diagrama de Hasse esquemático da fração latina (N = 16): as interações do cubo completo não cabem nos 16 pontos e ficam reunidas no nó do erro." width="80%" />
<p class="caption">(\#fig:c4-hasse-ql-esquematico)Diagrama de Hasse esquemático da fração latina (N = 16): as interações do cubo completo não cabem nos 16 pontos e ficam reunidas no nó do erro.</p>
</div>

Esquerda: o cubo inteiro (interações duplas com 9 gl, tripla com 27). Direita: na fração, as três interações duplas **colapsam num único nó** com o erro (convenção do curso para termos confundidos). Os 6 gl de erro são os 9 gl de linha × coluna menos os 3 que o tratamento ocupa.

#### Lendo o Hasse esquemático

- O diagrama da direita é **correto na contagem** (os gl fecham em 16) mas **esquemático na estrutura**: ele não diz que linha × tratamento existe e foi absorvida. Por isso o material de 2025 alertava que o Hasse "não representa" a amostra do quadrado latino — o nó do erro esconde três interações.
- A leitura certa: tudo o que não é efeito principal **mora no mesmo nó**. Se uma das interações for real, ela infla $QM_E$ (perda de poder) e, como não é ortogonal a tratamento em geral, pode também viesar contrastes.
- Compare com o DBCA (Seção \@ref(dbca)): lá, bloco × tratamento também coincidia com o erro (uma observação por célula). O quadrado latino faz o mesmo truque **duas vezes**, com linha e com coluna, e ainda funde linha × coluna.
- Moral: o Hasse ajuda a **contar** gl e ver o que está confundido; a validade da análise depende do pressuposto de aditividade, que o diagrama não testa.

### Eficiência relativa do quadrado latino frente ao DBCA e ao DCA {#eficiencia-ql}

Pergunta prática: e se tivéssemos usado um **DBCA** (blocos só nas linhas) ou um **DCA** (delineamento completamente aleatorizado)? A partir da própria ANOVA do quadrado estima-se o $QM_{Erro}$ que cada alternativa teria tido. Num ensaio em que a coluna **não** fosse bloco, sua variação e os $t-1$ gl de tratamento (que, sob $H_0$, também medem $\sigma^2$) teriam ido para o erro:

$$\hat\sigma^2_{DBCA(L)}=\frac{(t-1)QM_C+(t-1)QM_E+(t-1)(t-2)QM_E}{(t-1)+(t-1)+(t-1)(t-2)}=\frac{QM_C+(t-1)QM_E}{t}$$

$$\hat\sigma^2_{DCA}=\frac{QM_L+QM_C+(t-1)QM_E}{t+1}$$

$$ER_{QL:DBCA(L)}=\frac{QM_C+(t-1)QM_E}{t\,QM_E},\qquad ER_{QL:DCA}=\frac{QM_L+QM_C+(t-1)QM_E}{(t+1)\,QM_E}$$

$ER=2$ significa que o delineamento alternativo precisaria do **dobro** de unidades para a mesma precisão. Como o quadrado tem menos gl de erro, aplica-se ainda a correção de Fisher $\frac{(f_1+1)(f_2+3)}{(f_1+3)(f_2+1)}$, com $f_1=(t-1)(t-2)$ e $f_2$ o gl de erro da alternativa (Cochran e Cox, 1957).

### Quadrados latinos replicados {#ql-replicado}

#### Replicando o quadrado: o problema dos poucos gl

$(n-1)(n-2)$ graus de liberdade do erro é pouco para $n$ pequeno ($6$ para $n=4$, só $2$ para $n=3$):

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> t </th>
   <th style="text-align:center;"> gl Erro (1 quadrado) </th>
   <th style="text-align:center;"> F crítico (5%) </th>
   <th style="text-align:center;"> Poder (f = 0,4) </th>
   <th style="text-align:center;"> Poder (f = 0,8) </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 19,00 </td>
   <td style="text-align:center;"> 0,08 </td>
   <td style="text-align:center;"> 0,18 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> 4,76 </td>
   <td style="text-align:center;"> 0,15 </td>
   <td style="text-align:center;"> 0,48 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 12 </td>
   <td style="text-align:center;"> 3,26 </td>
   <td style="text-align:center;"> 0,23 </td>
   <td style="text-align:center;"> 0,76 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> 20 </td>
   <td style="text-align:center;"> 2,71 </td>
   <td style="text-align:center;"> 0,32 </td>
   <td style="text-align:center;"> 0,92 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 7 </td>
   <td style="text-align:center;"> 30 </td>
   <td style="text-align:center;"> 2,42 </td>
   <td style="text-align:center;"> 0,43 </td>
   <td style="text-align:center;"> 0,98 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 8 </td>
   <td style="text-align:center;"> 42 </td>
   <td style="text-align:center;"> 2,24 </td>
   <td style="text-align:center;"> 0,54 </td>
   <td style="text-align:center;"> 1,00 </td>
  </tr>
</tbody>
</table>

Com $t=3$ o valor crítico de $F$ é enorme (só 2 gl no denominador) e nem um efeito muito grande ($f=0{,}8$ de Cohen) é detectado com segurança. A saída é **replicar** o quadrado — mas há três maneiras de fazê-lo, e elas não dão os mesmos gl.

#### Três maneiras de replicar $r$ quadrados

Exemplo (2025): 3 aditivos de gasolina, linhas = motoristas, colunas = carros, $r=2$ réplicas (dois dias).

| | Cenário 1 | Cenário 2 | Cenário 3 |
|:---|:---:|:---:|:---:|
| Linhas (motoristas) | **as mesmas** nas réplicas | as mesmas | **novas** em cada réplica |
| Colunas (carros) | **as mesmas** | **novas** em cada réplica | novas |
| Estrutura | tudo cruzado | coluna aninhada na réplica | linha e coluna aninhadas |
| gl Erro | $(t-1)(rt+r-3)$ | $(t-1)(rt-2)$ | $(t-1)[r(t-1)-1]$ |
| $t=3$, $r=2$ | 10 | 8 | 6 |
| $t=4$, $r=2$ | 21 | 18 | 15 |

Quanto mais coisas são **reaproveitadas** entre réplicas, menos parâmetros de bloco se estimam e mais gl sobram para o erro. O preço: com as mesmas linhas e colunas, as conclusões valem para **esses** motoristas e carros.

#### Cenário 1: réplicas cruzadas

$$y_{hij(k)}=\mu+\alpha_h+\rho_i+\gamma_j+\tau_k+\varepsilon_{hij(k)},\qquad h=1,\dots,r$$

| Fonte | gl | $\mathbb E[QM]$ |
|:---|:---:|:---|
| Réplica | $r-1$ | $\sigma^2+\frac{t^2}{r-1}\sum\alpha_h^2$ |
| Linha | $t-1$ | $\sigma^2+\frac{rt}{t-1}\sum\rho_i^2$ |
| Coluna | $t-1$ | $\sigma^2+\frac{rt}{t-1}\sum\gamma_j^2$ |
| Tratamento | $t-1$ | $\sigma^2+\frac{rt}{t-1}\sum\tau_k^2$ |
| Erro | $(t-1)(rt+r-3)$ | $\sigma^2$ |
| Total | $rt^2-1$ | |
<div class="figure" style="text-align: center">
<img src="figuras/hasse/c4-11-cenario1.svg" alt="Diagrama de Hasse do cenário 1 de réplicas (t = 3, r = 2 quadrados): as mesmas linhas e as mesmas colunas em todas as réplicas, cruzadas com a réplica." width="100%" />
<p class="caption">(\#fig:c4-hasse-cen1)Diagrama de Hasse do cenário 1 de réplicas (t = 3, r = 2 quadrados): as mesmas linhas e as mesmas colunas em todas as réplicas, cruzadas com a réplica.</p>
</div>
Erro: $18-(1+1+2+2+2)=10$.

O erro absorve as interações réplica × linha, réplica × coluna, réplica × tratamento etc. — todas supostas nulas.

#### Cenário 2: colunas aninhadas na réplica

$$y_{hij(k)}=\mu+\alpha_h+\rho_i+\gamma_{j(h)}+\tau_k+\varepsilon_{hij(k)}$$

| Fonte | gl | $\mathbb E[QM]$ |
|:---|:---:|:---|
| Réplica | $r-1$ | $\sigma^2+\frac{t^2}{r-1}\sum\alpha_h^2$ |
| Linha | $t-1$ | $\sigma^2+\frac{rt}{t-1}\sum\rho_i^2$ |
| Coluna(Réplica) | $r(t-1)$ | $\sigma^2+\frac{t}{r(t-1)}\sum_{h,j}\gamma_{j(h)}^2$ |
| Tratamento | $t-1$ | $\sigma^2+\frac{rt}{t-1}\sum\tau_k^2$ |
| Erro | $(t-1)(rt-2)$ | $\sigma^2$ |
| Total | $rt^2-1$ | |
<div class="figure" style="text-align: center">
<img src="figuras/hasse/c4-11-cenario2.svg" alt="Diagrama de Hasse do cenário 2 de réplicas (t = 3, r = 2): linhas comuns às réplicas, colunas novas em cada réplica (coluna aninhada na réplica)." width="100%" />
<p class="caption">(\#fig:c4-hasse-cen2)Diagrama de Hasse do cenário 2 de réplicas (t = 3, r = 2): linhas comuns às réplicas, colunas novas em cada réplica (coluna aninhada na réplica).</p>
</div>
Carro(Réplica): $6-(1+1)=4$; Erro: $18-(1+1+2+4+2)=8$.

Típico quando a coluna se **desgasta** ou é consumida (lotes, carros alugados por dia).

#### Cenário 3: linhas e colunas aninhadas

$$y_{hij(k)}=\mu+\alpha_h+\rho_{i(h)}+\gamma_{j(h)}+\tau_k+\varepsilon_{hij(k)}$$

| Fonte | gl | $\mathbb E[QM]$ |
|:---|:---:|:---|
| Réplica | $r-1$ | $\sigma^2+\frac{t^2}{r-1}\sum\alpha_h^2$ |
| Linha(Réplica) | $r(t-1)$ | $\sigma^2+\frac{t}{r(t-1)}\sum_{h,i}\rho_{i(h)}^2$ |
| Coluna(Réplica) | $r(t-1)$ | $\sigma^2+\frac{t}{r(t-1)}\sum_{h,j}\gamma_{j(h)}^2$ |
| Tratamento | $t-1$ | $\sigma^2+\frac{rt}{t-1}\sum\tau_k^2$ |
| Erro | $(t-1)[r(t-1)-1]$ | $\sigma^2$ |
| Total | $rt^2-1$ | |
<div class="figure" style="text-align: center">
<img src="figuras/hasse/c4-11-cenario3.svg" alt="Diagrama de Hasse do cenário 3 de réplicas (t = 3, r = 2): linhas e colunas novas em cada réplica, ambas aninhadas na réplica." width="100%" />
<p class="caption">(\#fig:c4-hasse-cen3)Diagrama de Hasse do cenário 3 de réplicas (t = 3, r = 2): linhas e colunas novas em cada réplica, ambas aninhadas na réplica.</p>
</div>
Erro: $18-(1+1+4+4+2)=6$.

São, na prática, $r$ quadrados **independentes** que só compartilham os tratamentos — o caso de estudos multicêntricos (cada centro com seus próprios turnos e salas).

#### Escolhendo o cenário

| Aspecto | Cenário 1 | Cenário 2 | Cenário 3 |
|:---|:---|:---|:---|
| gl Erro ($t=3$, $r=2$) | 10 (máximo) | 8 | 6 (mínimo) |
| Recursos | 3 motoristas, 3 carros | 3 motoristas, 6 carros | 6 motoristas, 6 carros |
| Generalização | só esses motoristas e carros | carros vistos como amostra | motoristas e carros como amostra |
| Risco | interação réplica × linha/coluna vai para o erro | intermediário | menor (cada quadrado é autocontido) |

- O cenário **não se escolhe pela análise**: ele é ditado pelo que fisicamente se repete entre réplicas. Analisar um cenário 3 como cenário 1 inventaria gl que não existem (linhas diferentes rotuladas igual).
- Quando linhas e colunas são amostras de populações (motoristas, centros), o caminho natural é tratá-las como **efeitos aleatórios** — modelo misto, como o bloco aleatório da Seção \@ref(dbca-bloco-aleatorio).

#### Quantas réplicas? Análise de poder

$\lambda = Nf^2$ ($N=pn^2$, $f$ = tamanho de efeito de Cohen). Poder para detectar um efeito **grande** ($f=0{,}4$) em função de $p$, com $n=4$ (cenário 3, o mais conservador):


``` r
poder_ql_replicado <- function(n, p, alpha = 0.05, f = 0.4) {
  gl1 <- n - 1; gl2 <- (n - 1) * (p * (n - 1) - 1); N <- p * n^2
  f_crit <- qf(1 - alpha, gl1, gl2)
  1 - pf(f_crit, gl1, gl2, N * f^2)
}
tab_poder <- tibble(p = 1:6) %>% mutate(poder = poder_ql_replicado(4, p))
```

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-poder-ql-plot-1.png" alt="Poder do teste F de tratamentos em função do número de quadrados replicados (p), para o efeito e o desvio-padrão fixados no texto; a linha tracejada marca o poder de 80%." width="75%" />
<p class="caption">(\#fig:c4-poder-ql-plot)Poder do teste F de tratamentos em função do número de quadrados replicados (p), para o efeito e o desvio-padrão fixados no texto; a linha tracejada marca o poder de 80%.</p>
</div>

Com $p=1$: poder $=$ 15%. São necessárias 5 réplicas para poder $\ge0{,}80$ — replicar tem custo, e a análise de poder converte "quantas réplicas?" em conta explícita.

### Exemplo completo: quatro adubos com dois gradientes {#ql-exemplo-adubos}

**Linha** = posição no declive (1 = parte baixa); **coluna** = distância do rio (1 = perto); **tratamento** = 4 formulações de adubo (A,B,C,D). Resposta: produção de grãos (kg por parcela).

**Pergunta causal:** se *a mesma* parcela recebesse o adubo C em vez do A, quanto mudaria a produção, em média sobre as 16 parcelas? $\tau_{CA}=\frac1{16}\sum_{ij}[Y_{ij}(C)-Y_{ij}(A)]$.

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-ql-arranjo-1.png" alt="O quadrado latino 4 × 4 sorteado pela aleatorização de Yates para o ensaio de adubos: linhas = posição no declive, colunas = distância do rio, letras = adubos A, B, C e D." width="78%" />
<p class="caption">(\#fig:c4-ql-arranjo)O quadrado latino 4 × 4 sorteado pela aleatorização de Yates para o ensaio de adubos: linhas = posição no declive, colunas = distância do rio, letras = adubos A, B, C e D.</p>
</div>
O arranjo é o sorteado pela função de Yates acima (semente 2026), guardado em `quad`.

A diagonal principal tem C, B, B, C: nenhum adubo ocupa uma diagonal inteira, e o padrão não é o cíclico. O sorteio escolheu um dos 576 quadrados possíveis.

#### O que foi decidido pelo pesquisador neste campo

- **Linha** (declividade) e **coluna** (umidade) foram definidas pelos gradientes conhecidos do terreno.
- A posição de cada adubo no quadrado deve sair da **aleatorização de Yates**: sortear um quadrado reduzido, permutar linhas, colunas e letras.

**A versão não controlada:** um produtor que aplicou cada adubo numa faixa do terreno e anotou declividade e umidade. Mesmo com as duas medidas na planilha, os adubos não estariam balanceados nas linhas e colunas, e o efeito de cada adubo dependeria de quais gradientes ele pegou.

#### Gerando os dados


``` r
efeito_linha  <- c(2, 0.7, -0.7, -2)      # parte baixa do declive é mais fértil
efeito_coluna <- c(2.5, 0.8, -0.8, -2.5)  # perto do rio é mais fértil
efeito_trat   <- c(A = 0, B = 2, C = 3.5, D = 1)

set.seed(11)
dados_ql <- expand_grid(linha = 1:4, coluna = 1:4) %>%
  mutate(
    tratamento = factor(quad[cbind(linha, coluna)], levels = c("A","B","C","D")),
    resposta = round(20 + efeito_linha[linha] + efeito_coluna[coluna] +
                       efeito_trat[as.character(tratamento)] + rnorm(n(), 0, 1.2), 1),
    linha  = factor(linha), coluna = factor(coluna))
mod_ql <- aov(resposta ~ linha + coluna + tratamento, data = dados_ql)
```

Efeitos verdadeiros (desconhecidos na prática): linha $(2;\ 0{,}7;\ -0{,}7;\ -2)$, coluna $(2{,}5;\ 0{,}8;\ -0{,}8;\ -2{,}5)$, adubo A $=0$, B $=2$, C $=3{,}5$, D $=1$, erro com desvio-padrão $1{,}2$. Os gradientes do campo são **maiores** que as diferenças entre adubos — é o cenário em que o bloqueio duplo faz diferença.

#### Os dados: a resposta em cada célula do campo

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-ql-sim-grade-fig-1.png" alt="O campo do ensaio de adubos com o adubo e a produção (kg) de cada uma das 16 parcelas." width="46%" />
<p class="caption">(\#fig:c4-ql-sim-grade-fig)O campo do ensaio de adubos com o adubo e a produção (kg) de cada uma das 16 parcelas.</p>
</div>

Cada célula traz o adubo sorteado para ela e a produção medida. Repare que os maiores valores se concentram no **canto superior esquerdo** (parte baixa, perto do rio), seja qual for a letra: é o gradiente duplo aparecendo nos dados.

#### A mesma informação como planilha

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Linha </th>
   <th style="text-align:center;"> Col. 1 </th>
   <th style="text-align:center;"> Col. 2 </th>
   <th style="text-align:center;"> Col. 3 </th>
   <th style="text-align:center;"> Col. 4 </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> C: 29,1 </td>
   <td style="text-align:center;"> D: 25,2 </td>
   <td style="text-align:center;"> A: 21,0 </td>
   <td style="text-align:center;"> B: 22,3 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> A: 24,3 </td>
   <td style="text-align:center;"> B: 22,5 </td>
   <td style="text-align:center;"> C: 22,1 </td>
   <td style="text-align:center;"> D: 19,6 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> D: 22,9 </td>
   <td style="text-align:center;"> C: 20,9 </td>
   <td style="text-align:center;"> B: 21,2 </td>
   <td style="text-align:center;"> A: 17,5 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> B: 21,5 </td>
   <td style="text-align:center;"> A: 19,0 </td>
   <td style="text-align:center;"> D: 17,6 </td>
   <td style="text-align:center;"> C: 18,2 </td>
  </tr>
</tbody>
</table>
Formato **largo**: o desenho do campo.

``` r
head(as.data.frame(dados_ql), 8)   # 8 das 16 parcelas
```

```
##   linha coluna tratamento resposta
## 1     1      1          C     29.1
## 2     1      2          D     25.2
## 3     1      3          A     21.0
## 4     1      4          B     22.3
## 5     2      1          A     24.3
## 6     2      2          B     22.5
## 7     2      3          C     22.1
## 8     2      4          D     19.6
```
Formato **longo**: uma linha por parcela, o que o `aov()` lê.

#### Explorando: médias por linha, coluna e adubo

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-ql-explor-1.png" alt="Produção média (pontos coloridos) e observações (cinza) por linha, por coluna e por adubo no ensaio do quadrado latino; o tracejado é a média geral. Linha e coluna variam tanto quanto o adubo." width="96%" />
<p class="caption">(\#fig:c4-ql-explor)Produção média (pontos coloridos) e observações (cinza) por linha, por coluna e por adubo no ensaio do quadrado latino; o tracejado é a média geral. Linha e coluna variam tanto quanto o adubo.</p>
</div>



- Linhas: médias de 19,07 a 24,40 kg (amplitude 5,32); colunas: de 19,40 a 24,45 (amplitude 5,05). Os dois gradientes são nítidos.
- Adubos: de 20,45 (A) a 22,57 (C), amplitude 2,12 — **menor** que a dos gradientes. Os pontos cinza dentro de cada adubo estão muito espalhados: é a variação de linha e coluna, que o modelo vai remover.

#### A matriz de delineamento tem 3 blocos de colunas

$$X = \big[\,\mathbf 1 \mid X_{linha} \mid X_{coluna} \mid X_{trat}\,\big]$$

Sem colunas de produto (interação): 3 efeitos principais com só $n^2$ observações, e nenhuma interação estimável.


``` r
X_ql <- model.matrix(mod_ql)
dim(X_ql)   # 16 x 10: 1 + 3 (linha) + 3 (coluna) + 3 (tratamento)
```

```
## [1] 16 10
```

``` r
X_ql
```

```
##    (Intercept) linha2 linha3 linha4 coluna2 coluna3 coluna4 tratamentoB tratamentoC tratamentoD
## 1            1      0      0      0       0       0       0           0           1           0
## 2            1      0      0      0       1       0       0           0           0           1
## 3            1      0      0      0       0       1       0           0           0           0
## 4            1      0      0      0       0       0       1           1           0           0
## 5            1      1      0      0       0       0       0           0           0           0
## 6            1      1      0      0       1       0       0           1           0           0
## 7            1      1      0      0       0       1       0           0           1           0
## 8            1      1      0      0       0       0       1           0           0           1
## 9            1      0      1      0       0       0       0           0           0           1
## 10           1      0      1      0       1       0       0           0           1           0
## 11           1      0      1      0       0       1       0           1           0           0
## 12           1      0      1      0       0       0       1           0           0           0
## 13           1      0      0      1       0       0       0           1           0           0
## 14           1      0      0      1       1       0       0           0           0           0
## 15           1      0      0      1       0       1       0           0           0           1
## 16           1      0      0      1       0       0       1           0           1           0
## attr(,"assign")
##  [1] 0 1 1 1 2 2 2 3 3 3
## attr(,"contrasts")
## attr(,"contrasts")$linha
## [1] "contr.treatment"
## 
## attr(,"contrasts")$coluna
## [1] "contr.treatment"
## 
## attr(,"contrasts")$tratamento
## [1] "contr.treatment"
```

#### Conferindo a ortogonalidade no R


``` r
XL <- model.matrix(~ linha - 1, dados_ql); XC <- model.matrix(~ coluna - 1, dados_ql)
XT <- model.matrix(~ tratamento - 1, dados_ql)
crossprod(XL, XT)        # cada par (linha, adubo) aparece uma vez: J_4
```

```
##        tratamentoA tratamentoB tratamentoC tratamentoD
## linha1           1           1           1           1
## linha2           1           1           1           1
## linha3           1           1           1           1
## linha4           1           1           1           1
```

``` r
centra <- function(X) scale(X, scale = FALSE)
max(abs(crossprod(centra(XL), centra(XT))))   # zero (a menos de arredondamento)
```

```
## [1] 0
```

A matriz de uns é a assinatura do quadrado latino; depois de centrar, as colunas de linha e de adubo ficam ortogonais. Consequência prática: as somas de quadrados **não dependem da ordem** dos termos na fórmula (conferido a seguir).

#### A ANOVA do quadrado latino


``` r
summary(mod_ql)
```

```
##             Df Sum Sq Mean Sq F value  Pr(>F)   
## linha        3  61.74  20.579   17.12 0.00240 **
## coluna       3  57.24  19.081   15.87 0.00293 **
## tratamento   3   9.67   3.222    2.68 0.14047   
## Residuals    6   7.21   1.202                   
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```



Trocando a ordem dos termos (`tratamento + coluna + linha`), $SQ_{Trat}$ continua 9,67: igual à da tabela acima, como a ortogonalidade garante.

#### Interpretando cada linha da tabela

- **Adubo:** $F=$ 2,68 com 3 e 6 gl, $p=$ 0,140. Há diferença entre os adubos **depois** de descontar declive e distância do rio.
- **Erro:** $QM_E=$ 1,202, estimativa de $\sigma^2$ (verdadeiro: $1{,}2^2=1{,}44$); $\hat\sigma=$ 1,10 kg.
- **Linha e coluna:** $QM_L/QM_E=$ 17,12 e $QM_C/QM_E=$ 15,87, ambos muito acima de 1: os dois bloqueios **retiraram** variação grande do erro. Não são testes de hipótese científica — linha e coluna foram impostas pelo desenho —, mas mostram que valeu a pena bloquear.
- Só **6 gl de erro**: o valor crítico $F_{3,6;\,0{,}95}=$ 4,76 é alto. Com menos variação de bloco removida, o mesmo efeito de adubo poderia passar despercebido.
- Médias observadas de A, B, C, D: 20,45; 21,88; 22,57; 21,32. As verdadeiras são $20+\tau$: 20; 22; 23,5; 21. O balanceamento faz cada média passar uma vez por cada linha e coluna, e por isso ela não é contaminada por elas.

#### Somas de quadrados à mão (conferindo as fórmulas)


``` r
t <- 4; yb <- mean(dados_ql$resposta)
SQ_L <- t * sum((tapply(dados_ql$resposta, dados_ql$linha, mean) - yb)^2)
SQ_C <- t * sum((tapply(dados_ql$resposta, dados_ql$coluna, mean) - yb)^2)
SQ_T <- t * sum((tapply(dados_ql$resposta, dados_ql$tratamento, mean) - yb)^2)
SQ_Tot <- sum((dados_ql$resposta - yb)^2)
SQ_E <- SQ_Tot - SQ_L - SQ_C - SQ_T
round(c(SQ_L = SQ_L, SQ_C = SQ_C, SQ_T = SQ_T, SQ_E = SQ_E, SQ_Tot = SQ_Tot), 4)
```

```
##     SQ_L     SQ_C     SQ_T     SQ_E   SQ_Tot 
##  61.7369  57.2419   9.6669   7.2138 135.8594
```

``` r
# o resíduo da identidade algébrica, célula a célula, dá a mesma SQ_E
e <- with(dados_ql, resposta - ave(resposta, linha) - ave(resposta, coluna) - ave(resposta, tratamento) + 2 * yb)
round(c(soma_e2 = sum(e^2), max_dif_resid = max(abs(e - residuals(mod_ql)))), 6)
```

```
##       soma_e2 max_dif_resid 
##       7.21375       0.00000
```

As SQ batem com `summary(mod_ql)`, e o resíduo $e_{ij(k)}$ da identidade algébrica é **exatamente** o resíduo do `aov()`.

#### Médias ajustadas e comparações (Tukey)


``` r
em_ql <- emmeans(mod_ql, ~ tratamento)
em_ql
```

```
##  tratamento emmean    SE df lower.CL upper.CL
##  A            20.4 0.548  6     19.1     21.8
##  B            21.9 0.548  6     20.5     23.2
##  C            22.6 0.548  6     21.2     23.9
##  D            21.3 0.548  6     20.0     22.7
## 
## Results are averaged over the levels of: linha, coluna 
## Confidence level used: 0.95
```

``` r
pairs(em_ql, adjust = "tukey")
```

```
##  contrast estimate    SE df t.ratio p.value
##  A - B      -1.425 0.775  6  -1.838  0.3429
##  A - C      -2.125 0.775  6  -2.741  0.1175
##  A - D      -0.875 0.775  6  -1.129  0.6872
##  B - C      -0.700 0.775  6  -0.903  0.8044
##  B - D       0.550 0.775  6   0.709  0.8899
##  C - D       1.250 0.775  6   1.612  0.4384
## 
## Results are averaged over the levels of: linha, coluna 
## P value adjustment: tukey method for comparing a family of 4 estimates
```

#### Lendo as comparações

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-ql-emm-plot-1.png" alt="Diferenças de produção entre os pares de adubos com intervalos de confiança de 95% simultâneos de Tukey; intervalos que não cruzam o zero indicam pares que diferem." width="75%" />
<p class="caption">(\#fig:c4-ql-emm-plot)Diferenças de produção entre os pares de adubos com intervalos de confiança de 95% simultâneos de Tukey; intervalos que não cruzam o zero indicam pares que diferem.</p>
</div>

- As médias ajustadas (`emmean`) são **iguais** às médias observadas: num quadrado latino completo cada adubo vê todas as linhas e colunas, então não há o que ajustar. O erro-padrão é $\sqrt{QM_E/t}=$ 0,548 para todos.
- Contraste A − C: -2,12 kg, intervalo de confiança (IC) de 95% simultâneo [-4,81; 0,56]. É a estimativa de $-\tau_{CA}$ (verdadeiro: $-3{,}5$).
- 0 dos 6 pares têm $p<0{,}05$ após o ajuste de Tukey; intervalos que cruzam o zero indicam pares que estes 16 números não conseguem separar.

#### Tamanho de efeito


``` r
eta2_parcial <- SQ_T / (SQ_T + SQ_E)
f_cohen <- sqrt(eta2_parcial / (1 - eta2_parcial))
c(eta2_parcial = round(eta2_parcial, 3), f_cohen = round(f_cohen, 2))
```

```
## eta2_parcial      f_cohen 
##        0.573        1.160
```

- $\eta^2_{\text{parcial}}=SQ_T/(SQ_T+SQ_E)=$ 0,573: depois de tirar linha e coluna, 57% da variação restante é explicada pelos adubos.
- O $\eta^2$ "bruto", $SQ_T/SQ_{Tot}=$ 0,071, é bem menor porque o denominador inclui os gradientes. Em delineamentos com bloco, reporte o **parcial** — e diga qual é.
- $f$ de Cohen $=$ 1,16: efeito "grande" pela convenção usual ($f\ge0{,}4$).

#### Diagnóstico: resíduos

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-ql-diag-1.png" alt="Diagnóstico dos resíduos do quadrado latino dos adubos: resíduo contra ajustado, gráfico quantil-quantil normal e mapa dos resíduos na posição de cada parcela no campo." width="94%" />
<p class="caption">(\#fig:c4-ql-diag)Diagnóstico dos resíduos do quadrado latino dos adubos: resíduo contra ajustado, gráfico quantil-quantil normal e mapa dos resíduos na posição de cada parcela no campo.</p>
</div>

- Resíduo × ajustado sem funil nem curva; QQ próximo da reta (Shapiro-Wilk: $W=$ 0,979, $p=$ 0,959).
- **Mapa dos resíduos no campo**: se houvesse um gradiente não modelado (diagonal, mancha), apareceria como bloco de cores iguais. Aqui o padrão é misturado.
- Cautela: com 16 resíduos e só 6 gl, os resíduos são **correlacionados** entre si (somam zero em cada linha, coluna e adubo). Diagnóstico gráfico vale mais que teste formal.

#### Não aditividade: o teste de Tukey (1 gl)

Como as interações não têm gl próprios, Tukey (1949) propôs testar **uma** forma particular de não aditividade, $\lambda\,\rho_i\tau_k$ (e análogas), com 1 gl: acrescenta-se ao modelo o quadrado dos valores ajustados.


``` r
dados_ql$aj2 <- fitted(mod_ql)^2
mod_tukey <- lm(resposta ~ linha + coluna + tratamento + aj2, data = dados_ql)
anova(lm(resposta ~ linha + coluna + tratamento, data = dados_ql), mod_tukey)
```

```
## Analysis of Variance Table
## 
## Model 1: resposta ~ linha + coluna + tratamento
## Model 2: resposta ~ linha + coluna + tratamento + aj2
##   Res.Df    RSS Df Sum of Sq      F Pr(>F)
## 1      6 7.2138                           
## 2      5 4.5237  1    2.6901 2.9733 0.1453
```



$F=$ 2,97 com 1 e 5 gl, $p=$ 0,145: não há sinal de não aditividade multiplicativa. Isso **não prova** aditividade (o teste só enxerga essa forma de interação e tem pouco poder com 5 gl); prova apenas que os dados não a contradizem.

#### Eficiência relativa neste ensaio


``` r
q <- tab_ql[, "Mean Sq"]; names(q) <- rownames(tab_ql); t <- 4
corr <- function(f1, f2) (f1 + 1) * (f2 + 3) / ((f1 + 3) * (f2 + 1))   # correção de Fisher
f1 <- (t - 1) * (t - 2)
ER <- c(`DBCA (blocos = linhas)`  = (q["coluna"] + (t - 1) * q["Residuals"]) / (t * q["Residuals"]),
        `DBCA (blocos = colunas)` = (q["linha"]  + (t - 1) * q["Residuals"]) / (t * q["Residuals"]),
        DCA = (q["linha"] + q["coluna"] + (t - 1) * q["Residuals"]) / ((t + 1) * q["Residuals"]))
ER_corr <- ER * c(corr(f1, (t - 1)^2), corr(f1, (t - 1)^2), corr(f1, t * (t - 1)))
round(rbind(ER = ER, ER_corrigida = ER_corr), 2)
```

```
##              DBCA (blocos = linhas).coluna DBCA (blocos = colunas).linha
## ER                                    4.72                          5.03
## ER_corrigida                          4.40                          4.69
##              DCA.linha
## ER                7.20
## ER_corrigida      6.46
```

- Para igualar a precisão deste quadrado, um DBCA com blocos nas linhas precisaria de cerca de 4,4 vezes mais parcelas (70 em vez de 16); um DCA, de 6,5 vezes (103 parcelas).
- A correção de Fisher **reduz** a vantagem (o quadrado tem só 6 gl de erro contra 9 do DBCA e 12 do DCA), mas não a elimina: aqui os gradientes eram fortes.

#### E se tivéssemos ignorado um dos gradientes?


``` r
compara <- map_dfr(list(`Quadrado latino` = resposta ~ linha + coluna + tratamento,
                        `Só linhas (DBCA)` = resposta ~ linha + tratamento,
                        `Só colunas (DBCA)` = resposta ~ coluna + tratamento,
                        `Nenhum bloco (DCA)` = resposta ~ tratamento),
                   function(f) { a <- anova(lm(f, data = dados_ql))
                     tibble(gl_erro = a["Residuals", "Df"], QM_erro = a["Residuals", "Mean Sq"],
                            F_adubo = a["tratamento", "F value"], p_adubo = a["tratamento", "Pr(>F)"]) },
                   .id = "análise")
compara %>% mutate(across(where(is.double), ~ round(.x, 4)))
```

```
## # A tibble: 4 × 5
##   análise            gl_erro QM_erro F_adubo p_adubo
##   <chr>                <int>   <dbl>   <dbl>   <dbl>
## 1 Quadrado latino          6    1.20   2.68    0.140
## 2 Só linhas (DBCA)         9    7.16   0.450   0.724
## 3 Só colunas (DBCA)        9    7.66   0.421   0.743
## 4 Nenhum bloco (DCA)      12   10.5    0.306   0.820
```

Reanalisar os **mesmos** 16 números omitindo um bloqueio joga a variação dele no erro: o $QM_E$ sobe de 1,20 para até 10,52, e o $p$ do adubo sobe de 0,140 para até 0,820. (Não é o mesmo que ter **planejado** um DBCA, porque o sorteio teria sido outro — mas mostra de onde vem o ganho.)

#### O que a conclusão permite afirmar

- **Causal, para estas 16 parcelas:** a aleatorização de Yates torna a diferença entre médias de adubos um estimador não viesado do efeito causal médio; a estimativa de C contra A é 2,12 kg por parcela, com IC 95% simultâneo [-0,56; 4,81].
- **Condicionado à aditividade:** se um adubo rende mais perto do rio e menos longe (interação adubo × coluna), o número acima é uma média sobre as condições deste campo, e o $QM_E$ está inflado pela interação.
- **Não permite** extrapolar para campos sem esses gradientes, nem para doses fora das testadas.
- **Precisão:** só 6 gl de erro; um segundo quadrado (réplica) seria o próximo passo para estreitar os intervalos.

### Exemplo: réplicas de quadrados {#ql-exemplo-replicas}

#### Réplicas de quadrados: os dados dos aditivos

3 aditivos de gasolina (A, B, C), emissão de poluentes (menor é melhor); linhas = motoristas, colunas = carros; 2 réplicas em dias diferentes, **mesmo** quadrado.


``` r
dados_c1 <- tibble(
  replica   = factor(rep(1:2, each = 9)),
  motorista = factor(rep(rep(1:3, each = 3), 2)),
  carro     = factor(rep(1:3, 6)),
  aditivo   = factor(rep(c("B","C","A", "C","A","B", "A","B","C"), 2)),
  emissao   = c(14.2, 15.1, 12.8, 15.3, 13.2, 14.5, 13.0, 14.8, 15.5,
                13.8, 14.9, 12.5, 15.0, 12.9, 14.2, 12.7, 14.5, 15.2))
```

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Motorista </th>
   <th style="text-align:center;"> R1 carro 1 </th>
   <th style="text-align:center;"> R1 carro 2 </th>
   <th style="text-align:center;"> R1 carro 3 </th>
   <th style="text-align:center;"> R2 carro 1 </th>
   <th style="text-align:center;"> R2 carro 2 </th>
   <th style="text-align:center;"> R2 carro 3 </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> B: 14,2 </td>
   <td style="text-align:center;"> C: 15,1 </td>
   <td style="text-align:center;"> A: 12,8 </td>
   <td style="text-align:center;"> B: 13,8 </td>
   <td style="text-align:center;"> C: 14,9 </td>
   <td style="text-align:center;"> A: 12,5 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> C: 15,3 </td>
   <td style="text-align:center;"> A: 13,2 </td>
   <td style="text-align:center;"> B: 14,5 </td>
   <td style="text-align:center;"> C: 15,0 </td>
   <td style="text-align:center;"> A: 12,9 </td>
   <td style="text-align:center;"> B: 14,2 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> A: 13,0 </td>
   <td style="text-align:center;"> B: 14,8 </td>
   <td style="text-align:center;"> C: 15,5 </td>
   <td style="text-align:center;"> A: 12,7 </td>
   <td style="text-align:center;"> B: 14,5 </td>
   <td style="text-align:center;"> C: 15,2 </td>
  </tr>
</tbody>
</table>

Em cada réplica o aditivo A tem as menores emissões dentro de cada linha e coluna; C, as maiores.

#### Os mesmos 18 números sob os três cenários

Para ver **só** o efeito da estrutura sobre os gl, analisamos os mesmos números como se, no cenário 2, os carros do dia 2 fossem outros e, no cenário 3, também os motoristas:


``` r
d <- dados_c1 %>% mutate(carro_r = factor(paste(replica, carro, sep = "-")),
                         motorista_r = factor(paste(replica, motorista, sep = "-")))
m1 <- lm(emissao ~ replica + motorista + carro + aditivo, data = d)
m2 <- lm(emissao ~ replica + motorista + carro_r + aditivo, data = d)
m3 <- lm(emissao ~ replica + motorista_r + carro_r + aditivo, data = d)
map_dfr(list(`Cenário 1` = m1, `Cenário 2` = m2, `Cenário 3` = m3), function(m) {
  a <- anova(m); tibble(gl_erro = a["Residuals", "Df"], QM_erro = round(a["Residuals", "Mean Sq"], 4),
                        F_aditivo = round(a["aditivo", "F value"], 1), p_aditivo = signif(a["aditivo", "Pr(>F)"], 3)) },
  .id = "estrutura")
```

```
## # A tibble: 3 × 5
##   estrutura gl_erro QM_erro F_aditivo p_aditivo
##   <chr>       <int>   <dbl>     <dbl>     <dbl>
## 1 Cenário 1      10  0.0033     2478.  3.31e-14
## 2 Cenário 2       8  0.0037     2203.  1.08e-11
## 3 Cenário 3       6  0.005      1652.  5.95e- 9
```

O R reproduz os gl das fórmulas: 10, 8 e 6. A soma de quadrados do aditivo é a mesma nos três; muda o que vai para o erro e com quantos gl.

#### A ANOVA completa do cenário 1


``` r
anova(m1)
```

```
## Analysis of Variance Table
## 
## Response: emissao
##           Df  Sum Sq Mean Sq F value    Pr(>F)    
## replica    1  0.4050  0.4050   121.5 6.467e-07 ***
## motorista  2  0.5200  0.2600    78.0 7.933e-07 ***
## carro      2  0.1633  0.0817    24.5 0.0001399 ***
## aditivo    2 16.5233  8.2617  2478.5 3.308e-14 ***
## Residuals 10  0.0333  0.0033                      
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```



- **Aditivo:** $F=$ 2478,5 com 2 e 10 gl, $p=$ < 0,001. Médias de A, B, C: 12,85; 14,33; 15,17.
- **Réplica (dia):** $QM=$ 0,405: o dia 2 teve emissões ligeiramente menores em todas as células; o termo de réplica tira isso do erro.
- Com **um** quadrado só, o mesmo teste teria 2 gl no denominador; a réplica levou o erro a 10 gl e o valor crítico de $F$ de 19,00 para 4,10.

#### Duas réplicas de um quadrado $4\times4$ (cenário 3)


``` r
n <- 4; p <- 2
dados_rep <- map_dfr(1:p, function(rep_id) {
  expand_grid(linha = 1:4, coluna = 1:4) %>%
    mutate(replica = rep_id,
           tratamento = factor(quad[cbind(linha, coluna)], levels = c("A","B","C","D")),
           linha_id = factor(paste0(rep_id, "-", linha)),
           coluna_id = factor(paste0(rep_id, "-", coluna)))
})
set.seed(22)
dados_rep <- dados_rep %>%
  mutate(replica = factor(replica),
         resposta = round(20 + rnorm(n(), 0, 1) + efeito_trat[as.character(tratamento)] +
                      as.numeric(replica) * 1.5 + rnorm(n(), 0, 1.2), 2))
mod_rep <- aov(resposta ~ replica + linha_id + coluna_id + tratamento, data = dados_rep)
anova(mod_rep)["Residuals", "Df"]  # confira: (n-1)[p(n-1)-1] = 3*(2*3-1) = 15
```

```
## [1] 15
```

Na prática, a réplica 2 usaria um **novo** sorteio de Yates; aqui repetimos o arranjo apenas para simplificar o código.

#### O que a réplica compra: graus de liberdade de erro

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-plot-gl-rep-1.png" alt="Graus de liberdade do erro com um quadrado latino 4 × 4 (p = 1) e com dois quadrados replicados (p = 2) no cenário 3." width="75%" />
<p class="caption">(\#fig:c4-plot-gl-rep)Graus de liberdade do erro com um quadrado latino 4 × 4 (p = 1) e com dois quadrados replicados (p = 2) no cenário 3.</p>
</div>

Replicar elevou $gl_{Erro}$ de 6 (um quadrado) para 15 (dois quadrados): o valor crítico de $F_{3,\cdot}$ cai de 4,76 para 3,29.

### Um segundo exemplo completo: cinco variantes de checkout em e-commerce {#ql-exemplo-ecommerce}

Para fixar a notação matricial do quadrado latino em um domínio bem diferente da agricultura —
ciência de dados, o mesmo cenário que o Capítulo 8 retomará sob a ótica de testes A/B —, considere
um segundo exemplo completo, agora com $n=5$.

```{=html}
<div class="caixa-aplicacao">
<strong>Aplicação — Ciência de dados: cinco variantes de checkout, controlando hora do dia e dia
da semana</strong><br>
Uma equipe de produto quer comparar <strong>cinco variantes</strong> (A–E) do botão de finalizar
compra em um site de e-commerce, medindo a taxa de conversão (%). A conversão varia
sistematicamente tanto pela <strong>hora do dia</strong> (cinco faixas horárias) quanto pelo
<strong>dia da semana</strong> (cinco dias úteis) — duas fontes de bloqueio conhecidas e cruzadas,
o cenário exato de um quadrado latino $5\times5$: cada variante é exibida exatamente uma vez em
cada faixa horária e uma vez em cada dia da semana, ao longo de 25 janelas de exibição.
</div>
```

Hora e dia são as duas fontes conhecidas; o sorteio de qual variante vai a cada combinação hora ×
dia controla o resto. Lançar uma variante por dia, na ordem em que ficaram prontas, confundiria a
variante com o dia da semana, que é exatamente o que o quadrado latino evita.

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — construção, ajuste e notação matricial do quadrado latino 5x5</div>
```


``` r
n5 <- 5
quad5 <- matrix(LETTERS[outer(0:(n5-1), 0:(n5-1), function(i, j) ((i + j) %% n5) + 1)], nrow = n5)
quad5   # construção cíclica: quad5[i,j] = letra ((i+j) mod 5)
```

```
##      [,1] [,2] [,3] [,4] [,5]
## [1,] "A"  "B"  "C"  "D"  "E" 
## [2,] "B"  "C"  "D"  "E"  "A" 
## [3,] "C"  "D"  "E"  "A"  "B" 
## [4,] "D"  "E"  "A"  "B"  "C" 
## [5,] "E"  "A"  "B"  "C"  "D"
```

``` r
ef_hora <- c(0, 0.5, 1.2, 0.8, -0.3)             # efeito de faixa horária (pontos percentuais)
ef_dia  <- c(0, -0.4, 0.2, 0.6, -0.2)            # efeito de dia da semana
ef_var  <- c(A = 0, B = 0.9, C = 1.6, D = 0.4, E = -0.5)  # efeito de variante

set.seed(2025)
dados_ec <- expand_grid(hora = 1:n5, dia = 1:n5) %>%
  mutate(
    variante = factor(mapply(function(i, j) quad5[i, j], hora, dia), levels = LETTERS[1:5]),
    hora = factor(hora), dia = factor(dia),
    conversao = round(8 + ef_hora[as.integer(hora)] + ef_dia[as.integer(dia)] +
                 ef_var[as.character(variante)] + rnorm(n(), 0, 0.35), 3)
  )

mod_ec <- aov(conversao ~ hora + dia + variante, data = dados_ec)
anova(mod_ec) %>% broom::tidy() %>%
  kable(digits = 4, caption = "ANOVA do quadrado latino 5x5 (variantes de checkout)") %>%
  kable_styling(full_width = FALSE)
```

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:ql-ex2-construcao)ANOVA do quadrado latino 5x5 (variantes de checkout)</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> term </th>
   <th style="text-align:right;"> df </th>
   <th style="text-align:right;"> sumsq </th>
   <th style="text-align:right;"> meansq </th>
   <th style="text-align:right;"> statistic </th>
   <th style="text-align:right;"> p.value </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> hora </td>
   <td style="text-align:right;"> 4 </td>
   <td style="text-align:right;"> 7.7106 </td>
   <td style="text-align:right;"> 1.9276 </td>
   <td style="text-align:right;"> 16.1461 </td>
   <td style="text-align:right;"> 0.0001 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> dia </td>
   <td style="text-align:right;"> 4 </td>
   <td style="text-align:right;"> 1.6822 </td>
   <td style="text-align:right;"> 0.4206 </td>
   <td style="text-align:right;"> 3.5226 </td>
   <td style="text-align:right;"> 0.0401 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> variante </td>
   <td style="text-align:right;"> 4 </td>
   <td style="text-align:right;"> 9.7838 </td>
   <td style="text-align:right;"> 2.4460 </td>
   <td style="text-align:right;"> 20.4876 </td>
   <td style="text-align:right;"> 0.0000 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Residuals </td>
   <td style="text-align:right;"> 12 </td>
   <td style="text-align:right;"> 1.4326 </td>
   <td style="text-align:right;"> 0.1194 </td>
   <td style="text-align:right;"> NA </td>
   <td style="text-align:right;"> NA </td>
  </tr>
</tbody>
</table>

Como no exemplo anterior, a matriz de delineamento tem a forma em blocos de colunas
$X=[\mathbf 1\mid X_{hora}\mid X_{dia}\mid X_{variante}]$, agora com $n-1=4$ colunas indicadoras
para cada um dos três fatores (parametrização de referência): $1+4+4+4=13$ colunas para
$N=n^2=25$ observações.


``` r
X_ec <- model.matrix(mod_ec)
dim(X_ec)   # 25 linhas, 13 colunas
```

```
## [1] 25 13
```

O posto de $X$ tem que ser exatamente 13 — nenhuma coluna é combinação linear das demais, porque
não há produto cruzado entre os três blocos de colunas. A matriz de projeção
$H=X(X'X)^{-1}X'$ (Capítulo 2) confirma isso diretamente: seu traço, que mede a dimensão do
subespaço de $\mathbb R^{25}$ em que $Y$ é projetado, coincide com o posto de $X$.


``` r
H_ec <- X_ec %*% solve(t(X_ec) %*% X_ec) %*% t(X_ec)
c(traco_H = sum(diag(H_ec)), posto_X = qr(X_ec)$rank)
```

```
## traco_H posto_X 
##      13      13
```

Os três testes-$F$ são significativos — hora do dia ($F=$ 16.15,
$p=$ 10^{-4}), dia da semana ($F=$
3.52, $p=$ 0.0401) e,
principalmente, variante ($F=$ 20.49,
$p<0{,}001$) —, confirmando que as duas fontes de bloqueio de fato carregavam variação real (o
quadrado latino não gastou seus graus de liberdade à toa) e que as variantes diferem entre si.

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — médias ajustadas por variante, controlando hora e dia</div>
```


``` r
library(emmeans)
emm_var <- emmeans(mod_ec, ~ variante)
emm_df  <- as_tibble(emm_var)

ggplot(emm_df, aes(x = variante, y = emmean)) +
  geom_pointrange(aes(ymin = lower.CL, ymax = upper.CL), color = "#2a78d6", linewidth = 0.9) +
  labs(x = "Variante de checkout", y = "Conversão média ajustada (%)",
       title = "Médias ajustadas por variante (IC 95%, controlando hora e dia)") +
  theme_minimal(base_size = 12)
```

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/ql-ex2-emm-1.png" alt="Conversão média ajustada de cada variante de checkout no quadrado latino de e-commerce (controlando hora e dia), com intervalo de confiança de 95%. Os intervalos da variante C (a melhor) e da E (a pior) não se sobrepõem." width="75%" />
<p class="caption">(\#fig:ql-ex2-emm)Conversão média ajustada de cada variante de checkout no quadrado latino de e-commerce (controlando hora e dia), com intervalo de confiança de 95%. Os intervalos da variante C (a melhor) e da E (a pior) não se sobrepõem.</p>
</div>

As médias ajustadas separam claramente a variante C (9.82%,
a melhor) da variante E (7.97%, a pior) — os intervalos
de 95% não se sobrepõem entre as duas, evidência forte de que a diferença é real e não ruído de
amostragem. Note o paralelo direto com um teste A/B: se a equipe tivesse testado só C contra A sem
controlar hora e dia (um DCA disfarçado de "teste A/B simples"), o mesmo efeito real de variante
teria ficado misturado com a variação sistemática de tráfego ao longo do dia e da semana — o
Capítulo 8 retoma exatamente esse ponto ao discutir por que testes A/B ingênuos, sem nenhum
controle local, podem levar a conclusões erradas mesmo com milhares de observações.

### Quadrados de Youden: quando o quadrado latino não pode ser completo {#youden}

Um quadrado latino exige $n$ linhas *e* $n$ colunas — mas, às vezes, o número de "posições"
disponíveis em uma das duas direções é menor que o número de tratamentos: um viveiro tem $v=7$
variedades a comparar, mas a bancada de casa de vegetação só tem $r=3$ posições físicas por data de
plantio; um painel sensorial quer balancear $v$ produtos contra $v$ sessões, mas cada degustador
(linha) só avalia $r<v$ produtos por sessão. Um **quadrado de Youden** resolve exatamente esse
caso: é um quadrado latino **incompleto**, em que uma das duas dimensões de bloqueio (aqui,
coluna) tem menos níveis do que tratamentos.

Formalmente, um quadrado de Youden com parâmetros $(v,r)$, $r<v$, é um arranjo retangular de $r$
linhas por $v$ colunas, com $v$ tratamentos, tal que:

1. cada **linha** contém cada um dos $v$ tratamentos exatamente uma vez — como em um quadrado
   latino completo, a linha não é incompleta;
2. cada **coluna** contém apenas $r$ dos $v$ tratamentos, e o conjunto de tratamentos que aparece
   em cada coluna forma um bloco de um delineamento em blocos incompletos balanceados (Seção
   \@ref(bib)) **simétrico**, com parâmetros $t=b=v$, $k=r$ e
   $\lambda = \dfrac{r(r-1)}{v-1}$.

Em outras palavras: um quadrado de Youden é, ao mesmo tempo, um quadrado latino em relação a
linha$\times$tratamento (ortogonalidade completa) e um BIB em relação a coluna$\times$tratamento
(balanceamento incompleto) — as duas estruturas dos capítulos anterior e desta seção, combinadas em
um único delineamento. Com $N=rv$ unidades em vez das $v^2$ que um quadrado latino completo
exigiria, o modelo é
$$
Y_{ijk} = \mu + \rho_i + \gamma_j + \tau_k + \varepsilon_{ijk}, \qquad i=1,\dots,r,\ \ j=1,\dots,v,
$$
com $k$ novamente determinado pelo arranjo, não livre. Como linha é ortogonal a tratamento (item 1
acima), a soma de quadrados de tratamento **não** precisa de ajuste em relação à linha — só em
relação à coluna, exatamente com a fórmula de $Q_i$ e $SQ_{Trat(ajustada)}$ da Seção \@ref(bib),
usando $T_{i\cdot}$ (soma do tratamento $i$) e $B_{\cdot j}$ (soma da coluna $j$) no lugar de bloco:
$$
Q_i = T_{i\cdot} - \frac{1}{r}\sum_{j:\, i\,\in\,\text{coluna }j} B_{\cdot j}, \qquad
SQ_{\text{Trat(ajustada)}} = \frac{r\sum_{i=1}^v Q_i^2}{\lambda v}.
$$

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:tabela-anova-youden)Tabela de ANOVA do quadrado de Youden</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> Fonte de variação </th>
   <th style="text-align:left;"> Graus de liberdade </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> Linha </td>
   <td style="text-align:left;"> $r-1$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Coluna </td>
   <td style="text-align:left;"> $v-1$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Tratamento (ajustado) </td>
   <td style="text-align:left;"> $v-1$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Erro </td>
   <td style="text-align:left;"> $(v-1)(r-2)$ </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Total </td>
   <td style="text-align:left;"> $rv-1$ </td>
  </tr>
</tbody>
</table>

```{=html}
<div class="caixa-aplicacao">
<strong>Aplicação — Agricultura: sete genótipos de soja, três posições por data de plantio</strong><br>
Um experimento de casa de vegetação compara <strong>sete genótipos</strong> de soja ($v=7$) ao
longo de <strong>sete datas de plantio</strong> (colunas), mas a bancada só comporta
<strong>três</strong> vasos por data ($r=3$). Cada genótipo ainda deve aparecer exatamente uma vez
em cada "posição" (linha) da bancada, e cada par de genótipos deve coocorrer no mesmo número de
datas — a estrutura de um quadrado de Youden $(v,r)=(7,3)$.
</div>
```

A construção clássica parte de um **conjunto de diferenças perfeito** — aqui, $D=\{1,2,4\}\pmod 7$
(os resíduos quadráticos módulo 7): a célula $(i,j)$ recebe o tratamento $(d_i+j)\bmod 7$, para
$d_i\in D$ (na ordem fixa $1,2,4$) e $j=0,\dots,6$. Ler ao longo de uma linha $i$ fixa faz $j$
percorrer $0,\dots,6$ e, portanto, $(d_i+j)\bmod7$ percorre todos os 7 tratamentos — a propriedade
(1) acima. Ler ao longo de uma coluna $j$ fixa dá o bloco $D+j\pmod7$, uma translação cíclica de
$D$: como $D$ é um conjunto de diferenças perfeito, todo par de tratamentos coocorre em exatamente
$\lambda=1$ coluna — a propriedade (2).

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — construção e verificação do quadrado de Youden (7,3)</div>
```


``` r
v_y <- 7; r_y <- 3
D <- c(1, 2, 4)                                  # resíduos quadráticos mod 7 (conjunto de diferenças)
genotipos <- paste0("G", 1:7)

Y <- matrix(NA_integer_, nrow = r_y, ncol = v_y)
for (i in 1:r_y) for (j in 0:(v_y - 1)) Y[i, j + 1] <- (D[i] + j) %% v_y + 1
rownames(Y) <- paste0("linha", 1:r_y); colnames(Y) <- paste0("data", 1:v_y)
matrix(genotipos[Y], nrow = r_y, dimnames = dimnames(Y))
```

```
##        data1 data2 data3 data4 data5 data6 data7
## linha1 "G2"  "G3"  "G4"  "G5"  "G6"  "G7"  "G1" 
## linha2 "G3"  "G4"  "G5"  "G6"  "G7"  "G1"  "G2" 
## linha3 "G5"  "G6"  "G7"  "G1"  "G2"  "G3"  "G4"
```

``` r
# verificação: cada linha e uma permutação dos 7 genotipos; cada par coocorre 1 vez
linhas_ok <- all(apply(Y, 1, function(lin) length(unique(lin)) == v_y))
pares <- combn(1:v_y, 2)
lambda_obs <- range(apply(pares, 2, function(p) sum(sapply(1:v_y, function(j) all(p %in% Y[, j])))))
c(linhas_sao_permutacoes = linhas_ok, lambda_min = lambda_obs[1], lambda_max = lambda_obs[2])
```

```
## linhas_sao_permutacoes             lambda_min             lambda_max 
##                      1                      1                      1
```

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/youden-heatmap-1.png" alt="Quadrado de Youden com v = 7 genótipos em 3 linhas (posições na bancada) e 7 colunas (datas de plantio). Cada linha contém os 7 genótipos; cada coluna, só 3; e todo par de genótipos aparece junto em exatamente uma coluna." width="75%" />
<p class="caption">(\#fig:youden-heatmap)Quadrado de Youden com v = 7 genótipos em 3 linhas (posições na bancada) e 7 colunas (datas de plantio). Cada linha contém os 7 genótipos; cada coluna, só 3; e todo par de genótipos aparece junto em exatamente uma coluna.</p>
</div>

O contraste com o quadrado latino completo salta aos olhos: cada **linha** ainda contém todos os 7
genótipos (lida na horizontal, a figura mostra os 7 rótulos diferentes), mas cada **coluna** só
mostra 3 dos 7 (a "incompletude" que dá nome ao delineamento) — e ainda assim, por construção via o
conjunto de diferenças, todo par de genótipos aparece junto em exatamente uma coluna.


``` r
ef_trat_y  <- c(G1 = 0, G2 = 1.5, G3 = 3, G4 = -1, G5 = 2, G6 = 0.5, G7 = -2)
ef_linha_y <- c(0, 1, -1)
ef_col_y   <- c(0, 0.5, -0.5, 1, -1, 0.3, -0.3)

set.seed(48)
dados_youden <- expand_grid(linha = 1:r_y, coluna = 1:v_y) %>%
  mutate(
    trat  = factor(genotipos[mapply(function(i, j) Y[i, j], linha, coluna)], levels = genotipos),
    linha = factor(linha), coluna = factor(coluna),
    altura = round(30 + ef_linha_y[as.integer(linha)] + ef_col_y[as.integer(coluna)] +
               ef_trat_y[as.character(trat)] + rnorm(n(), 0, 1), 2)
  )

mod_youden <- aov(altura ~ linha + coluna + trat, data = dados_youden)
anova(mod_youden) %>% broom::tidy() %>%
  kable(digits = 4, caption = "ANOVA do quadrado de Youden (7,3): altura de plântulas de soja") %>%
  kable_styling(full_width = FALSE)
```

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:youden-analise)ANOVA do quadrado de Youden (7,3): altura de plântulas de soja</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> term </th>
   <th style="text-align:right;"> df </th>
   <th style="text-align:right;"> sumsq </th>
   <th style="text-align:right;"> meansq </th>
   <th style="text-align:right;"> statistic </th>
   <th style="text-align:right;"> p.value </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> linha </td>
   <td style="text-align:right;"> 2 </td>
   <td style="text-align:right;"> 4.5325 </td>
   <td style="text-align:right;"> 2.2662 </td>
   <td style="text-align:right;"> 1.5338 </td>
   <td style="text-align:right;"> 0.2897 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> coluna </td>
   <td style="text-align:right;"> 6 </td>
   <td style="text-align:right;"> 27.8023 </td>
   <td style="text-align:right;"> 4.6337 </td>
   <td style="text-align:right;"> 3.1361 </td>
   <td style="text-align:right;"> 0.0950 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> trat </td>
   <td style="text-align:right;"> 6 </td>
   <td style="text-align:right;"> 54.7238 </td>
   <td style="text-align:right;"> 9.1206 </td>
   <td style="text-align:right;"> 6.1728 </td>
   <td style="text-align:right;"> 0.0217 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Residuals </td>
   <td style="text-align:right;"> 6 </td>
   <td style="text-align:right;"> 8.8654 </td>
   <td style="text-align:right;"> 1.4776 </td>
   <td style="text-align:right;"> NA </td>
   <td style="text-align:right;"> NA </td>
  </tr>
</tbody>
</table>


``` r
lambda_y <- r_y * (r_y - 1) / (v_y - 1)   # = 1 para (v,r) = (7,3)

T_trat  <- tapply(dados_youden$altura, dados_youden$trat, sum)
B_col   <- tapply(dados_youden$altura, dados_youden$coluna, sum)
soma_col_do_trat <- sapply(genotipos, function(g) {
  cols <- unique(dados_youden$coluna[dados_youden$trat == g])
  sum(B_col[as.character(cols)])
})

Q_y <- T_trat - soma_col_do_trat / r_y
SQ_trat_ajustada_y <- r_y * sum(Q_y^2) / (lambda_y * v_y)

c(SQ_trat_formula_Qi = SQ_trat_ajustada_y,
  SQ_trat_aov         = anova(mod_youden)["trat", "Sum Sq"])
```

```
## SQ_trat_formula_Qi        SQ_trat_aov 
##           54.72383           54.72383
```

Os dois valores coincidem, exatamente como no BIB da Seção \@ref(bib) — a diferença é que aqui a
linha, por ser ortogonal a tratamento, pode entrar no modelo em qualquer ordem sem alterar a soma
de quadrados de tratamento; só a coluna exige o ajuste de $Q_i$. Com apenas $N=rv=21$ unidades (bem
menos que as $v^2=49$ de um quadrado latino $7\times7$ completo), o quadrado de Youden ainda separa
com clareza os efeitos de linha, coluna e genótipo, ao custo de $(v-1)(r-2)=6$ graus de liberdade
de erro — a mesma troca entre economia de unidades experimentais e graus de liberdade de erro já
vista para o BIB e para o quadrado latino replicado.

W. J. Youden introduziu esse delineamento em 1937, em ensaios agrícolas de campo; a referência
ainda não consta em `Livro/refs.bib`, então nenhuma citação foi inserida aqui para evitar uma
chave bibliográfica quebrada no PDF/HTML final.

## Delineamento em quadrado greco-latino {#quadrado-greco-latino}

Quando há **três** fontes de bloqueio cruzadas — ou, equivalentemente, duas fontes de bloqueio e
um segundo fator de tratamento que se deseja controlar simultaneamente à primeira — o **quadrado
greco-latino** sobrepõe dois quadrados latinos **ortogonais** de ordem $n$: um com letras romanas
(A, B, C, ...) e outro com letras gregas ($\alpha,\beta,\gamma,\dots$), construídos de modo que
**cada par (letra romana, letra grega) ocorra exatamente uma vez** no quadrado $n\times n$. Isso só
é possível quando existe um **par de quadrados latinos ortogonais** de ordem $n$ — a próxima
subseção formaliza para quais $n$ isso vale, e conta a história de sua exceção mais famosa.

### Quadrados latinos mutuamente ortogonais (MOLS): existência e o problema de Euler {#mols}

Dois quadrados latinos $L_1$ e $L_2$ de ordem $n$ são **ortogonais** se, ao sobrepô-los, cada um
dos $n^2$ pares ordenados de símbolos $(L_1(i,j), L_2(i,j))$ ocorre exatamente uma vez — a
propriedade exigida na construção do quadrado greco-latino acima. Um conjunto de $k$ quadrados
latinos de ordem $n$, ortogonais dois a dois, é chamado de **MOLS** de ordem $n$ (*mutually
orthogonal Latin squares*), denotado $\text{MOLS}(n,k)$.

**Cota superior.** O número máximo $N(n)$ de quadrados latinos de ordem $n$ mutuamente ortogonais
satisfaz
$$
N(n) \le n-1
$$
[@montgomery2017design; @dean2017design]. Esse máximo é **atingido** — existe um conjunto completo
de $n-1$ MOLS — sempre que $n$ é uma potência de primo: identificando os $n$ símbolos com os
elementos do corpo de Galois $GF(n)$, os $n-1$ quadrados $L_a(x,y) = ax+y$ (aritmética em $GF(n)$),
para $a\in GF(n)\setminus\{0\}$, são ortogonais dois a dois — duas linhas $x,x'$ de $L_a$ coincidem
em coluna $y$ apenas se $ax+y=ax'+y$, ou seja $x=x'$, e o mesmo argumento aplicado a
$L_a(x,y)-L_{a'}(x,y)=(a-a')x$ garante que $L_a$ e $L_{a'}$ ($a\ne a'$) nunca repetem um par
$(s,t)$. Essa é exatamente a construção por trás dos exemplos de quadrado greco-latino desta seção
(que usam $n=4=2^2$, potência de primo).

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — construindo e verificando um conjunto completo de MOLS de ordem 5</div>
```


``` r
n_mols <- 5   # primo: GF(5) = Z_5 com aritmetica usual
mols5 <- lapply(1:(n_mols - 1), function(a) {
  outer(0:(n_mols - 1), 0:(n_mols - 1), function(x, y) (a * x + y) %% n_mols)
})

ortogonais <- function(A, B) length(unique(paste(A, B))) == n_mols^2
pares_idx  <- combn(1:(n_mols - 1), 2)
todos_ortogonais <- all(apply(pares_idx, 2, function(p) ortogonais(mols5[[p[1]]], mols5[[p[2]]])))

c(quadrados_construidos = length(mols5), maximo_teorico = n_mols - 1,
  todos_pares_ortogonais = todos_ortogonais)
```

```
##  quadrados_construidos         maximo_teorico todos_pares_ortogonais 
##                      4                      4                      1
```

Os 4 quadrados $L_1,\dots,L_4$ atingem exatamente a cota $N(5)\le4$ — um conjunto
completo de MOLS de ordem 5.

**A exceção de Euler: o problema dos 36 oficiais ($n=6$).** Em 1782, Euler propôs o problema dos
*36 oficiais*: arranjar 36 oficiais, provenientes de 6 regimentos e com 6 postos distintos — um
oficial de cada posto por regimento —, em uma formação $6\times6$ de modo que cada fileira e cada
coluna contenha exatamente um oficial de cada posto **e** um de cada regimento. Isso é, exatamente,
um quadrado greco-latino de ordem 6 (postos = letras romanas, regimentos = letras gregas), e
portanto exige um **par** de quadrados latinos ortogonais de ordem 6, ou seja, $N(6)\ge2$. Euler
não encontrou solução e conjecturou que não existe nenhuma; Tarry [-@tarry1900] confirmou a conjectura por
enumeração exaustiva de todos os quadrados latinos de ordem 6: $N(6)=1$ — não há sequer **um** par
de quadrados latinos ortogonais de ordem 6, o único caso, entre todas as ordens $n\ge3$, em que o
quadrado greco-latino é impossível de construir.

**O caso geral.** Euler foi além do caso $n=6$ e conjecturou que $N(n)=1$ (nenhum par ortogonal)
para **todo** $n\equiv2\pmod4$, isto é, $n=2,6,10,14,18,\dots$ — o caso $n=2$ é trivial (só existe
um quadrado latino de ordem 2, a menos de renomear símbolos, então nada pode ser ortogonal a ele).
Essa conjectura mais geral permaneceu em aberto por quase 180 anos, até que Bose, Shrikhande e
Parker [-@boseshrikhandeparker1960] a **refutaram**: construíram explicitamente pares de quadrados latinos
ortogonais para **todo** $n\equiv2\pmod4$ com $n\ge10$ — ficando conhecidos, por isso, como os
"Euler spoilers". Combinando esse resultado com a verificação direta de Tarry para $n=6$ e a
trivialidade de $n=2$, o quadro completo é
$$
N(n)\ge2 \quad \text{para todo } n\ge3 \text{ exceto } n=6.
$$
Ou seja: $n=6$ não é apenas um exemplo de dificuldade — é a **única** ordem, entre todas as
possíveis, em que o quadrado greco-latino simplesmente não existe [@tarry1900; @boseshrikhandeparker1960].

### Ortogonalidade e construção por corpos finitos {#glq-construcao-gf}

#### Três fontes de bloqueio: o quadrado greco-latino

Sobrepõe dois quadrados latinos **ortogonais** de ordem $n$: um com letras romanas (A,B,C,...), outro com letras gregas ($\alpha,\beta,\gamma,\dots$), tais que **cada par (romana, grega) ocorra exatamente uma vez** — extensão natural dos quadrados latinos de Fisher para uma terceira fonte de bloqueio (Fisher, 1935).

$$Y_{ijkl} = \mu + \rho_i + \gamma_j + \tau_k + \omega_l + \varepsilon_{ijkl}$$

Existe para todo $n\ge3$ **exceto** $n=6$ (problema dos 36 oficiais de Euler, sem solução). Cada uma das 4 fontes consome $n-1$ graus de liberdade; sobram $(n-1)(n-3)$ para o erro — em $n=4$, só 3.

#### Ortogonalidade, com um exemplo $4\times4$

**Definição.** Dois quadrados latinos $L$ e $G$ de ordem $t$ são **ortogonais** se, superpostos, cada um dos $t^2$ pares ordenados $(L_{ij},G_{ij})$ ocorre exatamente uma vez.

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Linha </th>
   <th style="text-align:center;"> Coluna 1 </th>
   <th style="text-align:center;"> Coluna 2 </th>
   <th style="text-align:center;"> Coluna 3 </th>
   <th style="text-align:center;"> Coluna 4 </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> Aα </td>
   <td style="text-align:center;"> Bβ </td>
   <td style="text-align:center;"> Cγ </td>
   <td style="text-align:center;"> Dδ </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> Bγ </td>
   <td style="text-align:center;"> Aδ </td>
   <td style="text-align:center;"> Dα </td>
   <td style="text-align:center;"> Cβ </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> Cδ </td>
   <td style="text-align:center;"> Dγ </td>
   <td style="text-align:center;"> Aβ </td>
   <td style="text-align:center;"> Bα </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> Dβ </td>
   <td style="text-align:center;"> Cα </td>
   <td style="text-align:center;"> Bδ </td>
   <td style="text-align:center;"> Aγ </td>
  </tr>
</tbody>
</table>

- As letras romanas sozinhas formam um quadrado latino; as gregas também.
- $A$ encontra $\alpha$, $\beta$, $\gamma$, $\delta$ uma vez cada; o mesmo para $B$, $C$, $D$: os 16 pares são distintos.
- Em termos do cubo: agora são **quatro** eixos (linha, coluna, romana, grega) e os 16 pontos têm **todas as seis** projeções 2D completas.

#### Construção: quadrados a partir de um corpo finito

Para $t$ **primo**, os quadrados

$$L_m(i,j)=(i+m\,j)\bmod t,\qquad m=1,\dots,t-1,\quad i,j=0,\dots,t-1$$

são $t-1$ quadrados latinos **mutuamente ortogonais**. Prova curta: se $L_m$ e $L_{m'}$ ($m\ne m'$) repetissem um par nas células $(i,j)\ne(i',j')$, então $i+mj\equiv i'+mj'$ e $i+m'j\equiv i'+m'j'$; subtraindo, $(m-m')(j-j')\equiv0$, e como $t$ é primo e $m\ne m'$, $j=j'$, logo $i=i'$. Contradição.

Para $t=p^s$ (potência de primo, como $4=2^2$ ou $8=2^3$) a mesma fórmula funciona trocando a aritmética módulo $t$ pela de um **corpo finito** $GF(t)$. Em $GF(4)=\lbrace 0,1,x,x+1\rbrace$ a soma é o "ou exclusivo" dos bits e o produto segue $x^2=x+1$.

**Existência:** Euler (1782) conjecturou que não há greco-latino para $t\equiv2\pmod 4$. Para $t=6$ ele tinha razão (Tarry, 1900, por enumeração), mas a conjectura caiu em 1959: Bose, Shrikhande e Parker construíram greco-latinos para todo $t\ge3$, $t\ne6$.

#### Construção em R: $GF(4)$ e $t=5$


``` r
gf4_mult <- matrix(c(0,0,0,0, 0,1,2,3, 0,2,3,1, 0,3,1,2), 4, byrow = TRUE)  # x = 2, x+1 = 3
quadrado_gf4 <- function(m) outer(0:3, 0:3, function(i, j) bitwXor(i, gf4_mult[cbind(m + 1, j + 1)])) + 1
ortogonais <- function(A, B) length(unique(paste(A, B))) == length(A)
G1 <- quadrado_gf4(1); G2 <- quadrado_gf4(2); G3 <- quadrado_gf4(3)
c(G1_G2 = ortogonais(G1, G2), G1_G3 = ortogonais(G1, G3), G2_G3 = ortogonais(G2, G3))
```

```
## G1_G2 G1_G3 G2_G3 
##  TRUE  TRUE  TRUE
```

``` r
quadrado_primo <- function(t, m) outer(0:(t - 1), 0:(t - 1), function(i, j) (i + m * j) %% t) + 1
c(t5_m1_m2 = ortogonais(quadrado_primo(5, 1), quadrado_primo(5, 2)),
  t6_m1_m2 = ortogonais(quadrado_primo(6, 1), quadrado_primo(6, 2)))  # 6 não é primo: falha
```

```
## t5_m1_m2 t6_m1_m2 
##     TRUE     TRUE
```

Em ordem 4 obtêm-se **3** quadrados mutuamente ortogonais (o máximo possível é $t-1$). A fórmula módulo 6 **falha**, como esperado — e, para $t=6$, nenhuma outra construção funciona.

### O modelo do greco-latino {#glq-modelo}

#### Modelo e ANOVA do greco-latino

$$Y_{ij(kl)}=\mu+\rho_i+\gamma_j+\tau_k+\omega_l+\varepsilon_{ij(kl)},\qquad \sum\rho_i=\sum\gamma_j=\sum\tau_k=\sum\omega_l=0$$

Matricialmente, $\mathbf y=\mathbf 1\mu+X_L\boldsymbol\rho+X_C\boldsymbol\gamma+X_T\boldsymbol\tau+X_G\boldsymbol\omega+\boldsymbol\varepsilon$, com $X_a^\top X_b=J_t$ para **todo** par de fatores distintos (ortogonalidade dos quadrados).

| Fonte | gl | $\mathbb E[QM]$ |
|:---|:---:|:---|
| Linha | $t-1$ | $\sigma^2+\frac{t}{t-1}\sum\rho_i^2$ |
| Coluna | $t-1$ | $\sigma^2+\frac{t}{t-1}\sum\gamma_j^2$ |
| Letra romana (tratamento) | $t-1$ | $\sigma^2+\frac{t}{t-1}\sum\tau_k^2$ |
| Letra grega | $t-1$ | $\sigma^2+\frac{t}{t-1}\sum\omega_l^2$ |
| Erro | $(t-1)(t-3)$ | $\sigma^2$ |
| Total | $t^2-1$ | |

Identidade algébrica: o resíduo passa a ser $y-\bar y_{i\cdots}-\bar y_{\cdot j\cdot\cdot}-\bar y_{\cdot\cdot k\cdot}-\bar y_{\cdots l}+3\bar y_{\cdots}$. Com $t=3$ o erro tem **zero** gl: o greco-latino $3\times3$ não deixa nada para estimar $\sigma^2$.

#### Hasse do greco-latino

<div class="figure" style="text-align: center">
<img src="figuras/hasse/c4-11-greco-latino.svg" alt="Diagrama de Hasse do quadrado greco-latino 4 × 4 (N = 16): linha, coluna, letra romana e letra grega cruzadas, ligadas ao erro, com 1 + 3 + 3 + 3 + 3 + 3 = 16 graus de liberdade." width="66%" />
<p class="caption">(\#fig:c4-hasse-glq)Diagrama de Hasse do quadrado greco-latino 4 × 4 (N = 16): linha, coluna, letra romana e letra grega cruzadas, ligadas ao erro, com 1 + 3 + 3 + 3 + 3 + 3 = 16 graus de liberdade.</p>
</div>

Três fatores com papel de **bloco** e um de tratamento, todos cruzados dois a dois. Erro: $16-(1+3+3+3+3)=3$ gl. A cada fonte de ruído controlada, o erro perde $t-1$ gl: o greco-latino só vale a pena quando a terceira fonte é **grande**, ou quando se pode replicar.

#### O greco-latino no cubo (gire com o mouse na versão HTML)

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-d0f7cfa385f6556f7fdf" style="width:75%;height:400px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-d0f7cfa385f6556f7fdf">{"x":{"visdat":{"1012c6a4c55a1":["function () ","plotlyVisDat"]},"cur_data":"1012c6a4c55a1","attrs":{"1012c6a4c55a1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1.5,-0.5,0.5,1.5],"y":[-1.5,0.5,1.5,-0.5],"z":[-1.5,1.5,-0.5,0.5],"type":"scatter3d","mode":"markers+text","name":"Grega α","text":["Aα","Dα","Bα","Cα"],"textposition":"top center","textfont":{"size":13},"hovertext":["Linha = -1.5<br>Coluna = -1.5<br>Letra romana = -1.5<br><b>Aα<\/b><br>cor = letra grega","Linha = -0.5<br>Coluna = 0.5<br>Letra romana = 1.5<br><b>Dα<\/b><br>cor = letra grega","Linha = 0.5<br>Coluna = 1.5<br>Letra romana = -0.5<br><b>Bα<\/b><br>cor = letra grega","Linha = 1.5<br>Coluna = -0.5<br>Letra romana = 0.5<br><b>Cα<\/b><br>cor = letra grega"],"hoverinfo":"text","marker":{"size":9,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true},"1012c6a4c55a1.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1.5,-0.5,0.5,1.5],"y":[-0.5,1.5,0.5,-1.5],"z":[-0.5,0.5,-1.5,1.5],"type":"scatter3d","mode":"markers+text","name":"Grega β","text":["Bβ","Cβ","Aβ","Dβ"],"textposition":"top center","textfont":{"size":13},"hovertext":["Linha = -1.5<br>Coluna = -0.5<br>Letra romana = -0.5<br><b>Bβ<\/b><br>cor = letra grega","Linha = -0.5<br>Coluna = 1.5<br>Letra romana = 0.5<br><b>Cβ<\/b><br>cor = letra grega","Linha = 0.5<br>Coluna = 0.5<br>Letra romana = -1.5<br><b>Aβ<\/b><br>cor = letra grega","Linha = 1.5<br>Coluna = -1.5<br>Letra romana = 1.5<br><b>Dβ<\/b><br>cor = letra grega"],"hoverinfo":"text","marker":{"size":9,"color":"#c46a00","line":{"color":"white","width":1}},"inherit":true},"1012c6a4c55a1.2":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1.5,-0.5,0.5,1.5],"y":[0.5,-1.5,-0.5,1.5],"z":[0.5,-0.5,1.5,-1.5],"type":"scatter3d","mode":"markers+text","name":"Grega γ","text":["Cγ","Bγ","Dγ","Aγ"],"textposition":"top center","textfont":{"size":13},"hovertext":["Linha = -1.5<br>Coluna = 0.5<br>Letra romana = 0.5<br><b>Cγ<\/b><br>cor = letra grega","Linha = -0.5<br>Coluna = -1.5<br>Letra romana = -0.5<br><b>Bγ<\/b><br>cor = letra grega","Linha = 0.5<br>Coluna = -0.5<br>Letra romana = 1.5<br><b>Dγ<\/b><br>cor = letra grega","Linha = 1.5<br>Coluna = 1.5<br>Letra romana = -1.5<br><b>Aγ<\/b><br>cor = letra grega"],"hoverinfo":"text","marker":{"size":9,"color":"#2e8b57","line":{"color":"white","width":1}},"inherit":true},"1012c6a4c55a1.3":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1.5,-0.5,0.5,1.5],"y":[1.5,-0.5,-1.5,0.5],"z":[1.5,-1.5,0.5,-0.5],"type":"scatter3d","mode":"markers+text","name":"Grega δ","text":["Dδ","Aδ","Cδ","Bδ"],"textposition":"top center","textfont":{"size":13},"hovertext":["Linha = -1.5<br>Coluna = 1.5<br>Letra romana = 1.5<br><b>Dδ<\/b><br>cor = letra grega","Linha = -0.5<br>Coluna = -0.5<br>Letra romana = -1.5<br><b>Aδ<\/b><br>cor = letra grega","Linha = 0.5<br>Coluna = -1.5<br>Letra romana = 0.5<br><b>Cδ<\/b><br>cor = letra grega","Linha = 1.5<br>Coluna = 0.5<br>Letra romana = -0.5<br><b>Bδ<\/b><br>cor = letra grega"],"hoverinfo":"text","marker":{"size":9,"color":"#b03030","line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":400,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"Linha","range":[-2,2],"zeroline":false,"tickvals":[-1.5,-0.5,0.5,1.5],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea","ticktext":["1","2","3","4"]},"yaxis":{"title":"Coluna","range":[-2,2],"zeroline":false,"tickvals":[-1.5,-0.5,0.5,1.5],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea","ticktext":["1","2","3","4"]},"zaxis":{"title":"Letra romana","range":[-2,2],"zeroline":false,"tickvals":[-1.5,-0.5,0.5,1.5],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea","ticktext":["1","2","3","4"]},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"legend":{"orientation":"h","y":-0.02},"hovermode":"closest","showlegend":true},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false,"modeBarButtonsToRemove":["toImage"]},"data":[{"x":[-1.5,-0.5,0.5,1.5],"y":[-1.5,0.5,1.5,-0.5],"z":[-1.5,1.5,-0.5,0.5],"type":"scatter3d","mode":"markers+text","name":"Grega α","text":["Aα","Dα","Bα","Cα"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["Linha = -1.5<br>Coluna = -1.5<br>Letra romana = -1.5<br><b>Aα<\/b><br>cor = letra grega","Linha = -0.5<br>Coluna = 0.5<br>Letra romana = 1.5<br><b>Dα<\/b><br>cor = letra grega","Linha = 0.5<br>Coluna = 1.5<br>Letra romana = -0.5<br><b>Bα<\/b><br>cor = letra grega","Linha = 1.5<br>Coluna = -0.5<br>Letra romana = 0.5<br><b>Cα<\/b><br>cor = letra grega"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#1f6fb2","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"line":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[-1.5,-0.5,0.5,1.5],"y":[-0.5,1.5,0.5,-1.5],"z":[-0.5,0.5,-1.5,1.5],"type":"scatter3d","mode":"markers+text","name":"Grega β","text":["Bβ","Cβ","Aβ","Dβ"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["Linha = -1.5<br>Coluna = -0.5<br>Letra romana = -0.5<br><b>Bβ<\/b><br>cor = letra grega","Linha = -0.5<br>Coluna = 1.5<br>Letra romana = 0.5<br><b>Cβ<\/b><br>cor = letra grega","Linha = 0.5<br>Coluna = 0.5<br>Letra romana = -1.5<br><b>Aβ<\/b><br>cor = letra grega","Linha = 1.5<br>Coluna = -1.5<br>Letra romana = 1.5<br><b>Dβ<\/b><br>cor = letra grega"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#c46a00","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null},{"x":[-1.5,-0.5,0.5,1.5],"y":[0.5,-1.5,-0.5,1.5],"z":[0.5,-0.5,1.5,-1.5],"type":"scatter3d","mode":"markers+text","name":"Grega γ","text":["Cγ","Bγ","Dγ","Aγ"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["Linha = -1.5<br>Coluna = 0.5<br>Letra romana = 0.5<br><b>Cγ<\/b><br>cor = letra grega","Linha = -0.5<br>Coluna = -1.5<br>Letra romana = -0.5<br><b>Bγ<\/b><br>cor = letra grega","Linha = 0.5<br>Coluna = -0.5<br>Letra romana = 1.5<br><b>Dγ<\/b><br>cor = letra grega","Linha = 1.5<br>Coluna = 1.5<br>Letra romana = -1.5<br><b>Aγ<\/b><br>cor = letra grega"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#2e8b57","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(44,160,44,1)"},"error_x":{"color":"rgba(44,160,44,1)"},"line":{"color":"rgba(44,160,44,1)"},"frame":null},{"x":[-1.5,-0.5,0.5,1.5],"y":[1.5,-0.5,-1.5,0.5],"z":[1.5,-1.5,0.5,-0.5],"type":"scatter3d","mode":"markers+text","name":"Grega δ","text":["Dδ","Aδ","Cδ","Bδ"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["Linha = -1.5<br>Coluna = 1.5<br>Letra romana = 1.5<br><b>Dδ<\/b><br>cor = letra grega","Linha = -0.5<br>Coluna = -0.5<br>Letra romana = -1.5<br><b>Aδ<\/b><br>cor = letra grega","Linha = 0.5<br>Coluna = -1.5<br>Letra romana = 0.5<br><b>Cδ<\/b><br>cor = letra grega","Linha = 1.5<br>Coluna = 0.5<br>Letra romana = -0.5<br><b>Bδ<\/b><br>cor = letra grega"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#b03030","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(214,39,40,1)"},"error_x":{"color":"rgba(214,39,40,1)"},"line":{"color":"rgba(214,39,40,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c4-cubo-glq)O quadrado greco-latino 4 × 4 no cubo linha × coluna × letra romana, com a cor de cada ponto indicando a letra grega: cada par (romana, grega) aparece uma única vez.</p>
</div>

Os 16 pontos são um quadrado latino no cubo (linha, coluna, romana); a **cor** é a quarta dimensão (grega). Olhando qualquer face, cada cor aparece uma vez por fileira: as gregas também estão balanceadas contra linha, coluna e romana.

### Exemplo: polímeros com três fontes de ruído {#glq-polimeros}

Indústria de plásticos: comparar **4 formulações** de polímero (A, B, C, D) quanto à resistência à tração (MPa). Três fontes de ruído conhecidas:

- **Lote** de matéria-prima (linha, 4 lotes);
- **Operador** que prepara o corpo de prova (coluna, 4 operadores);
- **Máquina** de ensaio (letra grega, 4 máquinas com calibrações diferentes).

Com um quadrado latino, a máquina ficaria no erro (ou confundida com algo). Com o greco-latino, cada formulação é testada uma vez em cada lote, por cada operador **e** em cada máquina, com só 16 corpos de prova.

**Pergunta causal:** quanto a formulação A muda a resistência em relação às demais, com lote, operador e máquina mantidos balanceados?

#### Construindo e sorteando o greco-latino


``` r
set.seed(123)
pl <- sample(4); pc <- sample(4)                     # permuta linhas e colunas dos DOIS quadrados
rom <- sample(LETTERS[1:4]); gre <- sample(c("α", "β", "γ", "δ"))   # sorteia os símbolos
Q_rom <- matrix(rom[G1[pl, pc]], 4); Q_gre <- matrix(gre[G2[pl, pc]], 4)
matrix(paste0(Q_rom, Q_gre), 4)
```

```
##      [,1] [,2] [,3] [,4]
## [1,] "Cδ" "Aβ" "Bγ" "Dα"
## [2,] "Dβ" "Bδ" "Aα" "Cγ"
## [3,] "Aγ" "Cα" "Dδ" "Bβ"
## [4,] "Bα" "Dγ" "Cβ" "Aδ"
```

``` r
ortogonais(Q_rom, Q_gre)      # a permutação conjunta preserva a ortogonalidade
```

```
## [1] TRUE
```

Parte-se de $G_1$ e $G_2$ (os quadrados de $GF(4)$ construídos antes) e aplicam-se **as mesmas** permutações de linhas e colunas aos dois — permutá-los separadamente destruiria a ortogonalidade. As letras de cada alfabeto são sorteadas de forma independente.

#### Os dados dos polímeros


``` r
ef_lote <- c(-2, 1, 0, 1); ef_oper <- c(-1, 0, 1, 0)
ef_maq  <- c(α = 0.8, β = -0.8, γ = 0.8, δ = -0.8); ef_form <- c(A = 3, B = -1, C = -1, D = -1)
set.seed(2025)
dados_pol <- expand_grid(lote = 1:4, operador = 1:4) %>%
  mutate(formulacao = factor(Q_rom[cbind(lote, operador)]),
         maquina    = factor(Q_gre[cbind(lote, operador)], levels = c("α", "β", "γ", "δ")),
         resistencia = round(50 + ef_lote[lote] + ef_oper[operador] + ef_maq[as.character(maquina)] +
                               ef_form[as.character(formulacao)] + rnorm(n(), 0, 1), 1),
         lote = factor(lote), operador = factor(operador))
```

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-pol-grade-1.png" alt="O greco-latino sorteado para o ensaio de polímeros: lote (linha), operador (coluna), formulação (letra romana), máquina (letra grega) e a resistência à tração medida (MPa) em cada corpo de prova." width="44%" />
<p class="caption">(\#fig:c4-pol-grade)O greco-latino sorteado para o ensaio de polímeros: lote (linha), operador (coluna), formulação (letra romana), máquina (letra grega) e a resistência à tração medida (MPa) em cada corpo de prova.</p>
</div>

Cor e letra romana = formulação; letra grega = máquina; número = resistência (MPa).

#### ANOVA do greco-latino dos polímeros


``` r
mod_pol <- lm(resistencia ~ lote + operador + maquina + formulacao, data = dados_pol)
anova(mod_pol)
```

```
## Analysis of Variance Table
## 
## Response: resistencia
##            Df Sum Sq Mean Sq F value   Pr(>F)   
## lote        3 32.035 10.6783 33.0258 0.008478 **
## operador    3  2.255  0.7517  2.3247 0.253221   
## maquina     3  9.695  3.2317  9.9948 0.045274 * 
## formulacao  3 54.195 18.0650 55.8711 0.003937 **
## Residuals   3  0.970  0.3233                    
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```



- **Formulação:** $F=$ 55,87 com 3 e 3 gl, $p=$ 0,004. Médias: A = 53,00; B = 49,02; C = 48,58; D = 48,70 MPa.
- **Erro:** só 3 gl, $QM_E=$ 0,323 (verdadeiro $\sigma^2=1$). O valor crítico $F_{3,3;\,0{,}95}=$ 9,28 é enorme: só efeitos grandes passam.
- **Máquina:** $QM/QM_E=$ 9,99. Se for próximo de 1, o terceiro bloqueio custou 3 gl sem retirar variação — exatamente o dilema do greco-latino pequeno.

#### Formulações: comparações e o que concluir


``` r
em_pol <- emmeans(mod_pol, ~ formulacao)
contrast(em_pol, method = "trt.vs.ctrl", ref = "A", adjust = "dunnett")
```

```
##  contrast estimate    SE df t.ratio p.value
##  B - A       -3.98 0.402  3  -9.886  0.0052
##  C - A       -4.42 0.402  3 -11.005  0.0038
##  D - A       -4.30 0.402  3 -10.694  0.0041
## 
## Results are averaged over the levels of: lote, operador, maquina 
## P value adjustment: dunnettx method for 3 tests
```



Comparando cada formulação com a A (ajuste de Dunnett): as diferenças estimadas vão de -4,43 a -3,97 MPa (verdadeiro: $-4$ para todas), com erro-padrão 0,402. Mesmo efeitos de 4 desvios-padrão do erro ficam com intervalos largos por causa dos 3 gl. **Lição:** o greco-latino $4\times4$ é um delineamento para efeitos grandes ou para ser **replicado**.

### A letra grega como segundo fator de tratamento {#glq-dois-fatores}


``` r
romanos <- c("A","B","C","D"); gregos <- c("alpha","beta","gamma","delta")
dados_glq <- expand_grid(linha = 1:4, coluna = 1:4) %>%
  mutate(roman = factor(mapply(function(i, j) romanos[L1[i, j]], linha, coluna), levels = romanos),
         grego = factor(mapply(function(i, j) gregos[L2[i, j]],  linha, coluna), levels = gregos),
         linha = factor(linha), coluna = factor(coluna))
n_distinct(paste(dados_glq$roman, dados_glq$grego))  # 16: todo par aparece 1 vez
```

```
## [1] 16
```

Variedade (romana) × adubo (grega): dois fatores de tratamento num só quadrado. Só funciona se **não houver interação** variedade × adubo — a interação, que um fatorial estimaria, aqui está confundida com o erro.

#### ANOVA do quadrado greco-latino (variedade × adubo)


``` r
set.seed(33)
ef_roman <- c(A = 0, B = 2, C = 4, D = 1)
ef_grego <- c(alpha = 0, beta = 1, gamma = -1, delta = 2)
dados_glq <- dados_glq %>%
  mutate(resposta = round(30 + ef_roman[as.character(roman)] + ef_grego[as.character(grego)] +
               rnorm(n(), 0, 1.5), 2))
mod_glq <- aov(resposta ~ linha + coluna + roman + grego, data = dados_glq)
```

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> term </th>
   <th style="text-align:right;"> df </th>
   <th style="text-align:right;"> sumsq </th>
   <th style="text-align:right;"> meansq </th>
   <th style="text-align:right;"> statistic </th>
   <th style="text-align:right;"> p.value </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> linha </td>
   <td style="text-align:right;"> 3 </td>
   <td style="text-align:right;"> 4.4095 </td>
   <td style="text-align:right;"> 1.4698 </td>
   <td style="text-align:right;"> 0.4009 </td>
   <td style="text-align:right;"> 0.7637 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> coluna </td>
   <td style="text-align:right;"> 3 </td>
   <td style="text-align:right;"> 11.1784 </td>
   <td style="text-align:right;"> 3.7261 </td>
   <td style="text-align:right;"> 1.0162 </td>
   <td style="text-align:right;"> 0.4949 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> roman </td>
   <td style="text-align:right;"> 3 </td>
   <td style="text-align:right;"> 43.7752 </td>
   <td style="text-align:right;"> 14.5917 </td>
   <td style="text-align:right;"> 3.9796 </td>
   <td style="text-align:right;"> 0.1432 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> grego </td>
   <td style="text-align:right;"> 3 </td>
   <td style="text-align:right;"> 23.5117 </td>
   <td style="text-align:right;"> 7.8372 </td>
   <td style="text-align:right;"> 2.1375 </td>
   <td style="text-align:right;"> 0.2744 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Residuals </td>
   <td style="text-align:right;"> 3 </td>
   <td style="text-align:right;"> 10.9999 </td>
   <td style="text-align:right;"> 3.6666 </td>
   <td style="text-align:right;"> NA </td>
   <td style="text-align:right;"> NA </td>
  </tr>
</tbody>
</table>



Só 3 graus de liberdade para o erro: testes pouco sensíveis (variedade $p=$ 0,14, adubo $p=$ 0,27) mesmo com efeitos reais simulados (variedade A, B, C, D $= 0, 2, 4, 1$; adubo $= 0, 1, -1, 2$).

### Quadrado fixo ou sorteado: o que o balanceamento não controla {#ql-controle}

**Duas fontes conhecidas, e o resto?**

O quadrado latino controla **duas** fontes **conhecidas** (linha e coluna). O que não está nelas, só o **sorteio** controla.
É o mesmo padrão da Seção \@ref(cnc-cap4) (adubo em áreas de viveiro): ajustar pelo que foi medido não basta; a simulação daquela seção mostra isso em números.


Por isso o quadrado latino ainda precisa de **aleatorização** (sortear linhas, colunas e letras): o balanceamento protege contra as fontes que você conhece, e o sorteio, contra as que você não conhece.

#### Quadrado fixo × sorteado: um canal oculto

Simulação: campo $4\times4$ com os dois gradientes **e** um canal de irrigação na **anti-diagonal** (fonte não registrada, não aditiva em linha e coluna). **Nenhum** adubo tem efeito ($\tau_k=0$). Comparamos o quadrado cíclico fixo (D cai sempre na anti-diagonal) com o sorteio de Yates.


``` r
sim_diag <- function(sortear, n_rep = 2000) {
  set.seed(2026)
  canal <- outer(1:4, 1:4, function(i, j) 3 * exp(-(i + j - 5)^2))    # máximo na anti-diagonal
  grad  <- outer(c(2, 0.7, -0.7, -2), c(2.5, 0.8, -0.8, -2.5), "+")
  map_dfr(1:n_rep, function(r) {
    Q <- if (sortear) aleatorizar_quadrado_latino(red, LETTERS[1:4]) else quad_cic
    d <- expand_grid(linha = 1:4, coluna = 1:4) %>%
      mutate(trat = factor(Q[cbind(linha, coluna)], levels = LETTERS[1:4]),
             y = 20 + grad[cbind(linha, coluna)] + canal[cbind(linha, coluna)] + rnorm(16, 0, 1),
             linha = factor(linha), coluna = factor(coluna))
    a <- anova(lm(y ~ linha + coluna + trat, data = d)); m <- tapply(d$y, d$trat, mean)
    tibble(contraste_D = m["D"] - mean(m[c("A", "B", "C")]), rejeita = a["trat", "Pr(>F)"] < 0.05)
  })
}
r_fixo <- sim_diag(FALSE); r_sort <- sim_diag(TRUE)
```

#### O que a simulação mostra

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/c4-cnc-diagonal-plot-1.png" alt="Estimativas de D − média(A, B, C) em experimentos simulados sem efeito de tratamento, com um canal oculto ao longo da diagonal do campo: quadrado cíclico fixo (enviesado) contra quadrado sorteado por Yates (sem viés). O valor verdadeiro é 0." width="86%" />
<p class="caption">(\#fig:c4-cnc-diagonal-plot)Estimativas de D − média(A, B, C) em experimentos simulados sem efeito de tratamento, com um canal oculto ao longo da diagonal do campo: quadrado cíclico fixo (enviesado) contra quadrado sorteado por Yates (sem viés). O valor verdadeiro é 0.</p>
</div>

- **Fixo:** média das estimativas 2,45 (viés!) e o teste $F$ rejeita $H_0$ verdadeira em 67% das vezes, em vez de 5%.
- **Sorteado:** média -0,022 (sem viés) e rejeição em 13%. O canal continua lá — aumenta a variância e infla o $QM_E$ —, mas deixa de se passar por efeito de adubo.
- O balanceamento em linha e coluna é idêntico nos dois regimes. **Só o sorteio** protegeu contra a fonte que ninguém registrou. (Simulação local deste deck; ver `controle_helpers.R` para as demais aulas.)

#### Onde mais o quadrado latino aparece

- **Psicologia (contrabalanceamento):** linha = participante, coluna = **posição** na sequência (1ª, 2ª, … tarefa), tratamento = condição experimental. Cada condição aparece uma vez em cada posição, removendo efeitos de cansaço/aprendizagem. Cuidado: se há **efeito residual** (a condição anterior contamina a seguinte), o quadrado comum não basta; os quadrados de Williams (Williams, 1949) equilibram também quem vem antes de quem.
- **Indústria:** linha = lote de matéria-prima, coluna = operador ou dia; o greco-latino entra quando há máquina ou turno.
- **Ciência de dados:** testes A/B com usuários em linhas e janelas de tempo em colunas, quando cada usuário vê várias versões em períodos diferentes (Cap. 8 do livro).
- **Limitação comum a todos:** número de linhas = de colunas = de tratamentos. Quando isso não se encaixa, existem **retângulos latinos** (Youden) e blocos incompletos (Seção \@ref(bib)).

### Quadrado latino e greco-latino no R {#ql-no-r}

#### Verificando a validade de um quadrado latino


``` r
eh_latino <- function(Q) {
  t <- nrow(Q)
  linhas_ok  <- all(apply(Q, 1, function(r) length(unique(r)) == t))
  colunas_ok <- all(apply(Q, 2, function(cl) length(unique(cl)) == t))
  c(linhas_ok = linhas_ok, colunas_ok = colunas_ok)
}
eh_latino(quad)                     # o quadrado sorteado do exemplo
```

```
##  linhas_ok colunas_ok 
##       TRUE       TRUE
```

``` r
eh_reduzido <- function(Q) all(Q[1, ] == sort(Q[1, ])) && all(Q[, 1] == sort(Q[, 1]))
sapply(red, function(Q) eh_reduzido(matrix(LETTERS[Q], 4)))
```

```
## [1] TRUE TRUE TRUE TRUE
```

#### Verificando ortogonalidade (greco-latino)


``` r
# ortogonalidade: os n² pares (romano, grego) devem ser todos distintos
pares <- paste(dados_glq$roman, dados_glq$grego)
length(unique(pares)) == length(pares)  # TRUE => construção válida
```

```
## [1] TRUE
```

``` r
# o mesmo, no greco-latino sorteado dos polímeros
table(dados_pol$formulacao, dados_pol$maquina)   # tabela 4 x 4 de uns
```

```
##    
##     α β γ δ
##   A 1 1 1 1
##   B 1 1 1 1
##   C 1 1 1 1
##   D 1 1 1 1
```

A tabela cruzada de **uns** é a forma mais legível de conferir: cada formulação encontra cada máquina exatamente uma vez.

#### Pacote `agricolae`: sorteio pronto


``` r
lsd <- agricolae::design.lsd(LETTERS[1:4], seed = 2026, serie = 1)
head(lsd$book, 8)
```

```
##   plots row col LETTERS[1:4]
## 1    11   1   1            A
## 2    12   1   2            C
## 3    13   1   3            D
## 4    14   1   4            B
## 5    21   2   1            B
## 6    22   2   2            D
## 7    23   2   3            A
## 8    24   2   4            C
```

``` r
lsd$sketch
```

```
##      [,1] [,2] [,3] [,4]
## [1,] "A"  "C"  "D"  "B" 
## [2,] "B"  "D"  "A"  "C" 
## [3,] "C"  "A"  "B"  "D" 
## [4,] "D"  "B"  "C"  "A"
```

``` r
gls <- agricolae::design.graeco(LETTERS[1:4], c("α", "β", "γ", "δ"), seed = 2026, serie = 1)
gls$sketch
```

```
##      [,1]  [,2]  [,3]  [,4] 
## [1,] "A γ" "B α" "C δ" "D β"
## [2,] "B δ" "A β" "D γ" "C α"
## [3,] "C β" "D δ" "A α" "B γ"
## [4,] "D α" "C γ" "B β" "A δ"
```

#### Roteiro completo de análise


``` r
# 1. planejar e sortear (Yates)
Q <- aleatorizar_quadrado_latino(red, c("A","B","C","D"), seed = 2026)
# 2. montar a planilha longa: uma linha por parcela, com linha, coluna, tratamento, resposta
# 3. explorar: médias por linha, coluna e tratamento; mapa do campo
# 4. ajustar e ler a ANOVA (a ordem dos termos não importa no quadrado completo)
fit <- aov(resposta ~ linha + coluna + tratamento, data = dados)
summary(fit)
# 5. médias e comparações
emmeans::emmeans(fit, ~ tratamento) |> pairs(adjust = "tukey")
# 6. diagnóstico: resíduos x ajustados, QQ, mapa dos resíduos, Tukey (1 gl)
# 7. eficiência relativa: (QM_C + (t-1) QM_E) / (t QM_E) etc.
# 8. réplicas: escolher a fórmula conforme o cenário físico
#    cenário 3:  aov(resposta ~ replica + linha_id + coluna_id + tratamento)
```

## Parcelas subdivididas (*split-plot*) {#split-plot}

```{=html}
<div class="caixa-discussao"><strong>Além do programa do semestre</strong> — esta seção não
corresponde a nenhuma das Aulas 09–11: é material extra, na mesma linha do Capítulo 8, que estende
o Capítulo 4 além do que cabe em três aulas.</div>
```

Todas as seções anteriores deste capítulo assumem que **um único** mecanismo de aleatorização
atribui tratamentos a unidades experimentais. Em muitos experimentos de campo — a origem histórica
deste delineamento, em Rothamsted, nos anos 1920 e 1930 [@yates1937design] —, isso é
logisticamente inviável: certos fatores só podem ser aplicados a **parcelas grandes** (um sistema
de irrigação cobre uma faixa inteira de terreno; não há como irrigar diferentemente cada metro
quadrado), enquanto outros fatores variam livremente em **parcelas pequenas** dentro de cada
parcela grande (a variedade plantada pode mudar a cada poucos metros). O delineamento em
**parcelas subdivididas** (*split-plot*) formaliza exatamente essa restrição prática — não é uma
escolha de conveniência estatística, é a estrutura que o próprio processo físico de aleatorização
impõe [@montgomery2017design].

```{=html}
<div class="caixa-aplicacao">
<strong>Aplicação — Agricultura: irrigação e variedade na produção de sorgo</strong><br>
Um experimento compara 3 métodos de irrigação e 4 variedades de sorgo. O terreno é dividido em
4 blocos (homogêneos internamente); dentro de cada bloco, o método de irrigação é sorteado a
<strong>3 parcelas principais</strong> — faixas grandes de terra, porque cada sistema de irrigação
exige uma faixa contígua. Cada parcela principal é então subdividida em <strong>4 subparcelas</strong>,
e a variedade é sorteada às subparcelas dentro de cada parcela principal. Produção (kg/parcela) é
medida em cada subparcela.
</div>
```

### Dois erros experimentais, não um

A restrição prática acima tem uma consequência estatística direta: **há dois processos de
aleatorização independentes**, um em cada nível (aleatorizar irrigação às parcelas principais
dentro de cada bloco; aleatorizar variedade às subparcelas dentro de cada parcela principal) — e
cada aleatorização gera seu próprio erro experimental. O modelo precisa de **dois** termos de erro
distintos, não um:

$$
Y_{ijk} = \mu + \rho_i + \alpha_j + \underbrace{\delta_{ij}}_{\text{erro da parcela principal}}
+ \beta_k + (\alpha\beta)_{jk} + \underbrace{\varepsilon_{ijk}}_{\text{erro da subparcela}},
$$

com $i=1,\ldots,r$ blocos, $j=1,\ldots,a$ níveis do fator de parcela principal (irrigação),
$k=1,\ldots,b$ níveis do fator de subparcela (variedade), $\delta_{ij}\overset{iid}\sim
N(0,\sigma^2_\delta)$ (iid: independentes e identicamente distribuídos) o erro da parcela principal (a variação entre parcelas principais dentro do
mesmo bloco, não explicada por irrigação) e $\varepsilon_{ijk}\overset{iid}\sim N(0,\sigma^2_\varepsilon)$
o erro da subparcela (a variação entre subparcelas dentro da mesma parcela principal), independente
de $\delta_{ij}$. $\rho_i$ (bloco) e $\alpha_j$ (irrigação) são efeitos fixos sujeitos às
restrições usuais de soma zero, assim como $\beta_k$ (variedade) e $(\alpha\beta)_{jk}$
(interação).


``` r
nos_sp <- tibble(
  termo   = c("Média", "Bloco", "Irrigação", "Variedade", "Erro(a)\n(parcela principal)",
              "Irrigação\n×Variedade", "Erro(b)\n(subparcela)"),
  classes = c(1, 4, 3, 4, 4*3, 3*4, 4*3*4)
)
arestas_sp <- tibble(
  de   = c("Média", "Média", "Média", "Bloco", "Irrigação", "Irrigação", "Variedade",
           "Erro(a)\n(parcela principal)", "Irrigação\n×Variedade"),
  para = c("Bloco", "Irrigação", "Variedade", "Erro(a)\n(parcela principal)",
           "Erro(a)\n(parcela principal)", "Irrigação\n×Variedade",
           "Irrigação\n×Variedade", "Erro(b)\n(subparcela)", "Erro(b)\n(subparcela)")
)

knitr::include_graphics(
  hasse_svg(nos_sp, arestas_sp,
            arquivo = "figuras/hasse/split-plot.svg",
            titulo  = "Split-plot: r=4, a=3, b=4 (N=48)",
            tamanho = c(5.5, 4))
)
```

<div class="figure" style="text-align: center">
<img src="figuras/hasse/split-plot.svg" alt="Diagrama de Hasse do split-plot: r=4 blocos, a=3 métodos de irrigação (parcela principal), b=4 variedades (subparcela), N=48. Note os DOIS nós de erro -- Erro(a), que fecha o estrato da parcela principal, e Erro(b), que fecha o estrato da subparcela -- em vez do único nó de Erro do DBCA (Figura anterior)." width="85%" />
<p class="caption">(\#fig:hasse-split-plot)Diagrama de Hasse do split-plot: r=4 blocos, a=3 métodos de irrigação (parcela principal), b=4 variedades (subparcela), N=48. Note os DOIS nós de erro -- Erro(a), que fecha o estrato da parcela principal, e Erro(b), que fecha o estrato da subparcela -- em vez do único nó de Erro do DBCA (Figura anterior).</p>
</div>

A soma de todos os $gl$ é $1+3+2+3+6+6+27=48=N$ — dois nós de erro em vez de um, exatamente porque
há dois estratos de aleatorização, cada um com sua própria variação residual. $gl(\text{Erro(a)}) =
ra - 1 - gl(\text{Bloco}) - gl(\text{Irrigação}) = 12-1-3-2=6=(r-1)(a-1)$; $gl(\text{Erro(b)}) =
rab - [\text{soma dos } gl \text{ de todos os outros seis nós}] = 48-21=27=a(r-1)(b-1)$.

### Por que o teste de irrigação usa um erro diferente do teste de variedade

A esperança dos quadrados médios torna explícito por que dois erros são necessários, e não apenas
uma curiosidade algébrica do diagrama:

$$
\mathbb E[QM_{\text{Erro(a)}}] = \sigma^2_\varepsilon + b\,\sigma^2_\delta, \qquad
\mathbb E[QM_{\text{Irrigação}}] = \sigma^2_\varepsilon + b\,\sigma^2_\delta +
\frac{rb}{a-1}\sum_j \alpha_j^2,
$$
$$
\mathbb E[QM_{\text{Erro(b)}}] = \sigma^2_\varepsilon, \qquad
\mathbb E[QM_{\text{Variedade}}] = \sigma^2_\varepsilon + \frac{ra}{b-1}\sum_k \beta_k^2.
$$

O termo $b\,\sigma^2_\delta$ aparece em $QM_{\text{Irrigação}}$ **e** em $QM_{\text{Erro(a)}}$, mas
**não** em $QM_{\text{Erro(b)}}$: por isso o teste de irrigação precisa usar
$F=QM_{\text{Irrigação}}/QM_{\text{Erro(a)}}$, nunca $QM_{\text{Erro(b)}}$ — usar o erro errado no
denominador (um engano comum, fácil de cometer se o código não especificar a estrutura de erro)
infla artificialmente a estatística $F$ do fator de parcela principal, porque $QM_{\text{Erro(b)}}$
não contém a variação entre parcelas principais que também afeta $QM_{\text{Irrigação}}$. O teste
de variedade (e da interação) usa corretamente $QM_{\text{Erro(b)}}$, sem $\sigma^2_\delta$ em
nenhum dos dois lados da razão.

Consequência prática, não só teórica: como $\sigma^2_\delta$ tipicamente excede $\sigma^2_\varepsilon$
(parcelas principais variam mais entre si do que subparcelas dentro da mesma parcela principal), o
fator de parcela principal é estimado com **menos** precisão que o fator de subparcela — mesmo
com o mesmo número de observações. É um trade-off deliberado do delineamento: ganha-se viabilidade
logística ao custo de precisão no fator que a logística obrigou a ficar na parcela principal.

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — split-plot com <code>aov(..., Error(bloco/irrigacao))</code></div>
```


``` r
set.seed(48)
r <- 4; a <- 3; b <- 4
dados_sp <- expand_grid(variedade = factor(1:b), irrigacao = factor(1:a), bloco = factor(1:r))

efeito_irrig <- c(0, 3, 6)[dados_sp$irrigacao]
efeito_var   <- c(0, 1, 2, 4)[dados_sp$variedade]
erro_a <- rnorm(r * a, 0, 2)[interaction(dados_sp$bloco, dados_sp$irrigacao, drop = TRUE) %>% as.integer()]

dados_sp$producao <- 20 + efeito_irrig + efeito_var + erro_a + rnorm(nrow(dados_sp), 0, 1)

mod_sp <- aov(producao ~ irrigacao * variedade + Error(bloco/irrigacao), data = dados_sp)
summary(mod_sp)
```

```
## 
## Error: bloco
##           Df Sum Sq Mean Sq F value Pr(>F)
## Residuals  3   16.4   5.468               
## 
## Error: bloco:irrigacao
##           Df Sum Sq Mean Sq F value Pr(>F)  
## irrigacao  2 197.53   98.77   6.971 0.0272 *
## Residuals  6  85.01   14.17                 
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Error: Within
##                     Df Sum Sq Mean Sq F value   Pr(>F)    
## variedade            3 102.11   34.04  35.073 1.86e-09 ***
## irrigacao:variedade  6   2.21    0.37   0.379    0.886    
## Residuals           27  26.20    0.97                     
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

Os graus de liberdade batem exatamente com o diagrama de Hasse acima: 3 (bloco), 2 e 6
(irrigação e seu erro, no estrato `bloco:irrigacao`), e 3, 6, 27 (variedade, interação e o erro de
subparcela, no estrato `Within`) — o `Error(bloco/irrigacao)` do R **é** a declaração explícita dos
dois estratos de aleatorização do diagrama, não uma opção de sintaxe arbitrária.

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/split-plot-plot-1.png" alt="Produção de sorgo por variedade, separada por método de irrigação. Retas quase paralelas entre os três painéis indicam ausência de interação irrigação-variedade -- consistente com o p-valor não significativo da interação na tabela acima." width="75%" />
<p class="caption">(\#fig:split-plot-plot)Produção de sorgo por variedade, separada por método de irrigação. Retas quase paralelas entre os três painéis indicam ausência de interação irrigação-variedade -- consistente com o p-valor não significativo da interação na tabela acima.</p>
</div>



Neste conjunto de dados simulado, irrigação é significativa
($F_{2,6}=7$, $p=0.027$) mas testada com apenas 6 gl de erro;
variedade é fortemente significativa ($F_{3,27}=35.1$,
$p<0{,}001$), testada com 27 gl de erro —
precisão bem maior, exatamente o padrão que a análise das esperanças dos quadrados médios, $\mathbb E[QM]$, previu. A interação não é
significativa ($p=0.89$), visível no gráfico como retas aproximadamente paralelas
entre os três níveis de irrigação.

## Controlado × não controlado: o que o bloco controla e o que só o sorteio controla {#cnc-cap4}

Este capítulo acrescentou uma segunda forma de controle à aleatorização: o **controle local**.
Vale separar com cuidado o que cada uma faz, porque num estudo observacional é tentador achar que
"ajustar pelo bloco" equivale a ter blocado.

- O **bloco** controla uma fonte de variação **conhecida e registrada** (a área do viveiro, o
  sujeito, a máquina): cada tratamento aparece o mesmo número de vezes em cada bloco, as colunas de
  tratamento e de bloco de $\mathbf X$ ficam ortogonais, e a variação entre blocos sai do erro.
- O **sorteio dentro do bloco** controla tudo o que **não foi registrado** (a drenagem de cada
  parcela, o humor do sujeito naquele dia): nenhuma característica da unidade decide qual
  tratamento ela recebe.

Um estudo observacional pode imitar a primeira forma de controle, estratificando ou ajustando pela
variável conhecida depois da coleta. Não pode imitar a segunda.

```{=html}
<div class="caixa-aplicacao">
<strong>Aplicação — Agricultura: adubo novo em oito áreas de viveiro</strong><br>
Oito áreas de um viveiro (blocos), com fertilidade muito diferente entre si, têm quatro parcelas
cada. O adubo novo (T) aumenta a altura das mudas em 3 cm em relação ao padrão (C). Cada parcela
tem ainda uma qualidade de drenagem que <strong>ninguém mediu</strong>.
<strong>DBCA (delineamento em blocos completos aleatorizados):</strong> em cada área, duas parcelas
são sorteadas para T e duas para C. <strong>Observacional:</strong> o gerente do viveiro aplicou o
adubo novo onde achou melhor: mais vezes nas áreas férteis e, dentro de cada área, nas parcelas
que "pareciam melhores" (as bem drenadas). Com os dados observacionais, calculam-se duas
estimativas: a diferença simples de médias e o coeficiente de T em <code>lm(y ~ trat + bloco)</code>,
que ajusta pela área.
</div>
```


``` r
cnc4 <- cnc_cap4()                          # 3.000 viveiros em cada regime
res4 <- resumo_estimador(cnc4$est, cnc4$tau)
res4
```

```
## # A tibble: 3 × 5
##   regime                           media    vies    dp  reqm
##   <fct>                            <dbl>   <dbl> <dbl> <dbl>
## 1 DBCA: sorteio dentro da área      2.98 -0.0163 0.876 0.876
## 2 Observacional, sem ajuste        10.1   7.09   1.75  7.30 
## 3 Observacional, ajustado por área  5.35  2.35   1.05  2.58
```

<div class="figure" style="text-align: center">
<img src="04-blocos_files/figure-html/cnc-cap4-graf-1.png" alt="Efeito estimado do adubo novo em 3.000 viveiros simulados (efeito verdadeiro: 3 cm, linha tracejada). Azul: DBCA, com sorteio dentro de cada área. Laranja: dados observacionais, diferença simples de médias, contaminada pela fertilidade das áreas e pela drenagem das parcelas. Roxo: os mesmos dados observacionais ajustados por área; o ajuste remove a parte do viés que vinha da área, que foi registrada, mas não a que vinha da drenagem, que não foi." width="75%" />
<p class="caption">(\#fig:cnc-cap4-graf)Efeito estimado do adubo novo em 3.000 viveiros simulados (efeito verdadeiro: 3 cm, linha tracejada). Azul: DBCA, com sorteio dentro de cada área. Laranja: dados observacionais, diferença simples de médias, contaminada pela fertilidade das áreas e pela drenagem das parcelas. Roxo: os mesmos dados observacionais ajustados por área; o ajuste remove a parte do viés que vinha da área, que foi registrada, mas não a que vinha da drenagem, que não foi.</p>
</div>

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:cnc-cap4-tab)Efeito estimado do adubo novo (cm), efeito verdadeiro 3. DP = desvio-padrão entre os 3.000 viveiros; REQM = raiz do erro quadrático médio.</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> Estimador </th>
   <th style="text-align:right;"> Média </th>
   <th style="text-align:right;"> Viés </th>
   <th style="text-align:right;"> DP </th>
   <th style="text-align:right;"> REQM </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> DBCA: sorteio dentro da área </td>
   <td style="text-align:right;"> 2,98 </td>
   <td style="text-align:right;"> -0,02 </td>
   <td style="text-align:right;"> 0,88 </td>
   <td style="text-align:right;"> 0,88 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Observacional, sem ajuste </td>
   <td style="text-align:right;"> 10,09 </td>
   <td style="text-align:right;"> 7,09 </td>
   <td style="text-align:right;"> 1,75 </td>
   <td style="text-align:right;"> 7,30 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Observacional, ajustado por área </td>
   <td style="text-align:right;"> 5,35 </td>
   <td style="text-align:right;"> 2,35 </td>
   <td style="text-align:right;"> 1,05 </td>
   <td style="text-align:right;"> 2,58 </td>
  </tr>
</tbody>
</table>

A tabela separa as duas camadas de controle. Ajustar pela área reduz o viés de
7,09 para 2,35 cm: é o que um analista cuidadoso consegue
fazer com dados observacionais quando a variável de confusão foi registrada. Os
2,35 cm que sobram vêm da drenagem, que não está em nenhuma coluna da planilha, e
nenhum modelo os remove. O DBCA chega a -0,02 cm de viés e ao menor desvio-padrão
dos três: o bloco tirou do erro a variação entre áreas (precisão), e o sorteio impediu que a
drenagem decidisse o tratamento (ausência de viés).

Há ainda uma diferença de **álgebra**. No DBCA, cada área tem exatamente duas parcelas de cada
tratamento, de modo que as colunas de tratamento e de bloco de $\mathbf X$ são ortogonais e as somas
de quadrados de tratamento e de bloco não dependem da ordem de entrada no modelo. Nos dados
observacionais, o número de parcelas tratadas varia de área para área, as colunas deixam de ser
ortogonais e a estimativa do efeito do adubo passa a depender de quais termos estão no modelo, o
mesmo fenômeno que a Seção \@ref(fwl) do Capítulo 2 descreveu com o teorema de Frisch-Waugh-Lovell.

```{=html}
<div class="caixa-discussao">
<strong>Para discutir — controlado × não controlado</strong>
<ol>
<li>Em medidas repetidas, o bloco é o próprio sujeito. Num estudo observacional em que cada pessoa
escolhe em que ordem experimenta duas terapias, o bloco "sujeito" continua ajudando? O que a falta
de sorteio da ordem pode confundir com o efeito da terapia?</li>
<li>O quadrado latino controla duas fontes conhecidas (linhas e colunas). Por que ele ainda precisa
de sorteio (Seção sobre a aleatorização do quadrado latino), se as duas fontes já estão
balanceadas?</li>
</ol>
</div>
```

## Resumo do capítulo

- Sem controle algum, um fator de ruído pode ficar **completamente confundido** com o tratamento
  (alocação não aleatória) — falha que nenhuma quantidade de dados resolve. O DBCA evita isso
  agrupando unidades por uma fonte de ruído conhecida em blocos e **sorteando** os tratamentos
  dentro de cada bloco, generalizando o DCA ao controlar **uma** fonte de variação sistemática sem
  estimar interação tratamento$\times$bloco; a ANOVA separa $SQ_{Total}$ em tratamento, bloco e
  erro, e a esperança dos quadrados médios mostra formalmente por que não se testa o bloco.
- Um valor perdido pode ser estimado pela fórmula de Yates, ao custo de 1 grau de liberdade do
  erro e de um pequeno viés (corrigível) na soma de quadrados de tratamentos.
- A eficiência relativa quantifica se a blocagem valeu a pena; ela só compensa quando os blocos
  de fato capturam heterogeneidade real entre unidades.
- O teste de Friedman é a alternativa não paramétrica ao DBCA, especialmente útil em desenhos de
  medidas repetidas (bloco = sujeito) com respostas não normais.
- Blocos incompletos balanceados (BIB) resolvem o caso em que o bloco não comporta todos os
  tratamentos, desde que seja possível arranjar os blocos para que todo par de tratamentos
  coocorra com a mesma frequência $\lambda$.
- O quadrado latino controla **duas** fontes de bloqueio cruzadas com apenas $n^2$ unidades,
  eliminando gradientes ortogonais que nenhum bloqueio de um único fator resolveria sozinho; sua
  aleatorização (Yates, 1933) permuta linhas, colunas e a atribuição de tratamentos de um quadrado
  reduzido, garantindo uma distribuição de referência válida para o teste $F$. A eficiência
  relativa se estende ao caso de duas fontes de bloqueio (quadrado latino contra DCA e contra um
  DBCA de uma só fonte), decompondo exatamente quanto cada gradiente contribuiu, e um segundo
  exemplo completo (checkout de e-commerce) fixa a mesma notação matricial $X=[\mathbf1\mid
  X_{linha}\mid X_{coluna}\mid X_{trat}]$ em um domínio de dados. Quando uma das duas dimensões de
  bloqueio não comporta todos os tratamentos, o **quadrado de Youden** combina a estrutura de
  quadrado latino (linha) com a de um BIB simétrico (coluna) em $N=rv<n^2$ unidades. O quadrado
  greco-latino controla **três** fontes, sobrepondo um par de quadrados latinos **mutuamente
  ortogonais (MOLS)** — que existe sempre que $n$ é potência de primo e, de fato, para toda ordem
  $n\ge3$ exceto a célebre exceção de Euler, $n=6$ (o problema dos 36 oficiais, $N(6)=1$) — ao
  custo de graus de liberdade do erro, recuperáveis por replicação; a análise de poder converte
  "quantas réplicas?" em uma conta explícita a partir do menor efeito relevante a detectar.
- *(Além do programa do semestre)* Quando um fator só pode ser aleatorizado a **parcelas
  grandes** e outro a **parcelas pequenas** dentro delas, o delineamento em **parcelas
  subdivididas** (*split-plot*) exige **dois** erros experimentais distintos — um por estrato de
  aleatorização —, e não um só: o diagrama de Hasse ganha um segundo nó de erro, e a esperança dos
  quadrados médios mostra por que o fator de parcela principal precisa do seu próprio erro no
  denominador do teste $F$, nunca o erro (mais preciso) da subparcela.
- **Controlado × não controlado:** o bloco (e a linha e a coluna do quadrado latino) controla
  as fontes de variação conhecidas; o sorteio dentro do bloco controla todo o resto. Dados
  observacionais ajustados por bloco corrigem só a primeira parte.

Até aqui, cada capítulo tratou de **um único fator de tratamento** (ainda que controlado por uma
ou mais fontes de bloqueio). O Capítulo 5 introduz o caso em que **dois ou mais fatores de
tratamento** são cruzados deliberadamente no mesmo experimento — os arranjos fatoriais —,
permitindo não só estimar o efeito de cada fator, mas também se o efeito de um depende do nível do
outro.

