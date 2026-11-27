# Fatoriais avançados: confusão, fracionamento e superfície de resposta {#fatoriais-avancado}










O Capítulo 5 tratou fatoriais com número arbitrário de níveis por fator. Este capítulo se
concentra no caso particular — e de longe o mais usado na prática industrial e científica — em
que **todos os fatores têm exatamente dois níveis**: os fatoriais $2^k$. Sua popularidade não é
acidente: com apenas duas configurações por fator (tipicamente um nível "baixo" e um "alto"), um
fatorial $2^k$ estima todos os efeitos principais e interações com o menor número de corridas
possível, e sua álgebra é simples o bastante para ser feita à mão — uma vantagem que continua
relevante mesmo com software disponível, porque torna transparente *o que* está sendo estimado.
O Capítulo 7 dá sequência a este, trocando a pergunta "o que importa?" pela pergunta "qual é o
ótimo?" — a **metodologia de superfície de resposta**.


```{=html}
<div class="caixa-aviso">
<strong>O que este capítulo controla, e o que não controla</strong><br>
No $2^k$ o pesquisador controla até a confusão. Ele escolhe os pontos para que todas as colunas de
$\mathbf X$ sejam ortogonais; ao dividir as corridas em blocos ou ao rodar só uma fração, escolhe
qual efeito sacrificar e sabe exatamente o que ficou misturado com o quê (a relação definidora).
Ele não controla o valor das interações que decidiu confundir: supõe que são desprezíveis. Num
estudo não controlado também há confusão, mas acidental, sem mapa, como mostra a seção final.
</div>
```

## Fatoriais $2^k$: notação e análise de variância (ANOVA) {#fatoriais-2k}

Com $k$ fatores de dois níveis cada, há $2^k$ tratamentos distintos. Por convenção, codificamos
o nível baixo como $-1$ e o alto como $+1$ (ou, na notação clássica de Yates, o nível baixo de um
fator recebe a letra minúscula ausente e o alto a letra presente: `(1)`, `a`, `b`, `ab` para
$k=2$). Um **efeito** — principal ou de interação — é definido como a diferença média na resposta
ao mover o(s) fator(es) envolvido(s) do nível baixo ao alto, e pode ser calculado diretamente como
duas vezes o coeficiente de uma regressão da resposta sobre as colunas codificadas em $\pm 1$
(e suas interações, construídas por produto de colunas):

$$
\text{efeito}_A = \bar{y}(A{=}{+}1) - \bar{y}(A{=}{-}1) = 2\hat{\beta}_A, \qquad
\text{efeito}_{AB} = 2\hat{\beta}_{AB}, \ \ldots
$$

Com $r$ repetições por tratamento, a ANOVA de um $2^k$ é um caso especial da tabela do Capítulo 5:
cada efeito principal e cada interação (de ordem 2 até ordem $k$) tem exatamente **1 grau de
liberdade** (porque cada fator só tem 2 níveis), e o erro tem $2^k(r-1)$ graus de liberdade. Isso
faz a tabela de ANOVA de um $2^k$ replicado ser simples de ler: cada linha é uma pergunta binária
sobre um único contraste.

```{=html}
<div class="caixa-aplicacao">
<strong>Aplicação — Engenharia química: rendimento de biodiesel em um fatorial 2⁴</strong><br>
Uma planta piloto de biodiesel testa quatro fatores de processo, cada um em dois níveis
codificados ($-1$/$+1$): razão molar álcool:óleo (<code>Relacion</code>), tipo de catalisador
(<code>Catalizador</code>), temperatura de reação (<code>Temperatura</code>) e agente de
purificação (<code>Agente</code>). O fatorial $2^4$ completo (16 tratamentos) foi executado com
<strong>duas repetições</strong> (32 corridas), medindo o rendimento percentual de biodiesel.
</div>
```

As 16 combinações foram todas rodadas, duas vezes cada, e é isso que dá ortogonalidade e erro
puro. A ordem das 32 corridas deve ser sorteada, para que uma deriva do reator não se confunda com
nenhum efeito. Com 32 lotes do histórico da usina, em que os operadores mudam razão e temperatura
juntas, várias combinações nem apareceriam.

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — ANOVA completa do 2⁴ replicado</div>
```


``` r
# Mantemos os quatro fatores em sua codificação numérica original (-1/+1), em vez de
# convertê-los para factor(): a seção "Ortogonalidade da matriz de desenho" mostra que é exatamente essa
# codificação simétrica que faz X'X ser diagonal. A tabela de ANOVA abaixo não muda em nada
# — soma de quadrados de um fatorial 2^k balanceado não depende de como cada fator é codificado —
# mas as próximas seções (contraste de Yates, Lenth) dependem disso de forma essencial.
biodiesel <- read_csv("data/biodiesel.csv", show_col_types = FALSE)

modelo_2k <- aov(Rendimiento ~ Relacion * Catalizador * Temperatura * Agente, data = biodiesel)
broom::tidy(modelo_2k) %>%
  filter(p.value < 0.10 | is.na(p.value)) %>%
  mutate(across(where(is.numeric), ~round(., 4))) %>%
  kable(caption = "Termos com p < 0,10 na ANOVA completa do fatorial 2⁴ (rendimento de biodiesel)") %>%
  kable_styling(full_width = FALSE)
```

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:biodiesel-anova)Termos com p &lt; 0,10 na ANOVA completa do fatorial 2⁴ (rendimento de biodiesel)</caption>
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
   <td style="text-align:left;"> Temperatura </td>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:right;"> 216.8403 </td>
   <td style="text-align:right;"> 216.8403 </td>
   <td style="text-align:right;"> 10.4857 </td>
   <td style="text-align:right;"> 0.0051 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Relacion:Catalizador </td>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:right;"> 63.5628 </td>
   <td style="text-align:right;"> 63.5628 </td>
   <td style="text-align:right;"> 3.0737 </td>
   <td style="text-align:right;"> 0.0987 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Relacion:Temperatura </td>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:right;"> 224.1903 </td>
   <td style="text-align:right;"> 224.1903 </td>
   <td style="text-align:right;"> 10.8411 </td>
   <td style="text-align:right;"> 0.0046 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Relacion:Agente </td>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:right;"> 137.3653 </td>
   <td style="text-align:right;"> 137.3653 </td>
   <td style="text-align:right;"> 6.6425 </td>
   <td style="text-align:right;"> 0.0203 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Catalizador:Agente </td>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:right;"> 94.8753 </td>
   <td style="text-align:right;"> 94.8753 </td>
   <td style="text-align:right;"> 4.5879 </td>
   <td style="text-align:right;"> 0.0479 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Relacion:Catalizador:Temperatura </td>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:right;"> 334.7578 </td>
   <td style="text-align:right;"> 334.7578 </td>
   <td style="text-align:right;"> 16.1878 </td>
   <td style="text-align:right;"> 0.0010 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Relacion:Catalizador:Agente </td>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:right;"> 71.7003 </td>
   <td style="text-align:right;"> 71.7003 </td>
   <td style="text-align:right;"> 3.4672 </td>
   <td style="text-align:right;"> 0.0811 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Residuals </td>
   <td style="text-align:right;"> 16 </td>
   <td style="text-align:right;"> 330.8750 </td>
   <td style="text-align:right;"> 20.6797 </td>
   <td style="text-align:right;"> NA </td>
   <td style="text-align:right;"> NA </td>
  </tr>
</tbody>
</table>

Com as duas repetições, cinco termos emergem como estatisticamente relevantes ($p<0{,}05$): o
efeito principal da **temperatura**, as interações duplas
**razão:temperatura**, **razão:agente** e **catalisador:agente**, e — o efeito dominante — a
**interação tripla razão:catalisador:temperatura** ($p \approx 0{,}001$). Voltaremos a este
mesmo conjunto de dados na próxima seção, mas fingindo, por um momento, que só tínhamos rodado
**uma** repetição — o cenário mais comum na prática, porque cada corrida de um fatorial $2^k$
completo já é cara, e dobrar o número de corridas para obter uma repetição raramente é viável
quando $k$ é grande.

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/biodiesel-interacao-catag-1.png" alt="Rendimento médio de biodiesel por nível do agente de purificação, separado por nível do catalisador (média sobre os demais fatores e as duas repetições): as retas se cruzam, isto é, o efeito do agente muda de sinal conforme o catalisador." width="80%" />
<p class="caption">(\#fig:biodiesel-interacao-catag)Rendimento médio de biodiesel por nível do agente de purificação, separado por nível do catalisador (média sobre os demais fatores e as duas repetições): as retas se cruzam, isto é, o efeito do agente muda de sinal conforme o catalisador.</p>
</div>

A interação **catalisador:agente** é a mais fácil de enxergar (Figura
\@ref(fig:biodiesel-interacao-catag)): trocar o agente de purificação **aumenta** o rendimento com o
catalisador no nível $-1$ e o **reduz** com o catalisador no nível $+1$. O efeito do agente não tem
um sinal único — depende do catalisador —, e é exatamente essa inversão que o termo de interação da
ANOVA formaliza. Falar do "efeito do agente", isoladamente, seria enganoso.

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/biodiesel-efeitos-plot-1.png" alt="Os quinze efeitos estimados do fatorial 2⁴ replicado (duas repetições cada). Barras vermelhas marcam os cinco termos com p&lt;0,05 na ANOVA completa: o efeito principal de temperatura, três interações duplas e a interação tripla dominante." width="80%" />
<p class="caption">(\#fig:biodiesel-efeitos-plot)Os quinze efeitos estimados do fatorial 2⁴ replicado (duas repetições cada). Barras vermelhas marcam os cinco termos com p<0,05 na ANOVA completa: o efeito principal de temperatura, três interações duplas e a interação tripla dominante.</p>
</div>

O painel deixa visível, de um só golpe, o que a tabela de p-valores só confirma termo a termo: a
interação tripla razão:catalisador:temperatura não é apenas "significativa" — é, em magnitude, o
maior de todos os quinze efeitos, maior até que o efeito principal da temperatura sozinho. Os
outros dez efeitos não destacados (barras cinzas) se acumulam perto de zero, um padrão visual que
antecipa exatamente o que a Seção \@ref(nao-replicado) explora a seguir: a maioria dos efeitos de
um fatorial $2^k$ tende a ser pequena, e só uns poucos se destacam — o princípio da esparsidade dos
efeitos, aqui visto com a repetição completa disponível, antes de precisarmos de qualquer método
que dispense repetição para enxergá-lo.

### O $2^3$ como cubo: efeitos e interações em três dimensões {#cubo-2k}

#### Por que estudar a série $2^k$?

Todos os $k$ fatores em **dois níveis** (baixo $-1$ e alto $+1$), e os **tratamentos** são **todas** as $2^k$ combinações. Um experimento fatorial, sem outro adjetivo, quer dizer: estrutura fatorial de tratamentos, executada num delineamento completamente casualizado (DCA). Com blocos, diz-se "fatorial em blocos".

- **Poucas corridas por fator:** cada corrida informa sobre **todos** os fatores ao mesmo tempo (contrário de "um fator de cada vez").
- **Cada efeito tem 1 grau de liberdade (gl):** é um único contraste, com álgebra simples o bastante para fazer à mão.
- **Interpretação direta:** cada efeito é uma diferença de duas médias.
- **Fatores quantitativos:** dois níveis não mostram curvatura, mas apontam a **direção** promissora para o próximo experimento (Seção \@ref(msr-introducao) e Capítulo 7). Pontos centrais testam se há curvatura.
- **Base dos fracionados** $2^{k-p}$ e da **experimentação sequencial**: começa-se com poucos fatores e se acrescentam corridas.

#### Notação de Yates e ordem padrão

Letra **minúscula presente** = fator no nível alto; ausente = nível baixo. $(1)$ = todos no nível baixo.

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Nº </th>
   <th style="text-align:center;"> Tratamento </th>
   <th style="text-align:center;"> A </th>
   <th style="text-align:center;"> B </th>
   <th style="text-align:center;"> C </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> (1) </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> a </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> b </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> ab </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> c </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> ac </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 7 </td>
   <td style="text-align:center;"> bc </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 8 </td>
   <td style="text-align:center;"> abc </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
  </tr>
</tbody>
</table>
**Ordem padrão (de Yates):** a coluna de $A$ alterna a cada linha, a de $B$ a cada 2, a de $C$ a cada 4.

Para ir de $2^3$ a $2^4$: escreva as 8 linhas com $D-$ e repita-as multiplicando por $d$:
$(1), a, b, ab, c, ac, bc, abc,$ $d, ad, bd, abd, cd, acd, bcd, abcd$.

A ordem padrão **não** é a ordem de execução: as corridas devem ser **sorteadas**. Ela é só a ordem em que se **organiza** a análise.

#### O $2^3$ como um cubo

Cada tratamento é um **vértice**; cada **aresta** liga dois tratamentos que diferem em **um único** fator.

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-cubo-notacao-1.png" alt="Os oito tratamentos do 2³ nos vértices do cubo [−1, 1]³, na notação de Yates: a letra minúscula presente indica o fator no nível alto, e (1) é o tratamento com os três fatores no nível baixo." width="62%" />
<p class="caption">(\#fig:c6-cubo-notacao)Os oito tratamentos do 2³ nos vértices do cubo [−1, 1]³, na notação de Yates: a letra minúscula presente indica o fator no nível alto, e (1) é o tratamento com os três fatores no nível baixo.</p>
</div>

Andar ao longo de uma aresta na direção de $A$ é mudar **só** $A$: é a comparação "tudo o mais constante" que um efeito causal exige.

#### O mesmo cubo, para girar

Gire o cubo com o mouse: procure as **4 arestas paralelas ao eixo A** — elas ligam $(1)\to a$, $b\to ab$, $c\to ac$, $bc\to abc$. São 4 réplicas internas da comparação entre $A$ alto e $A$ baixo.

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-764da3539994ea4277f1" style="width:80%;height:360px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-764da3539994ea4277f1">{"x":{"visdat":{"1be1b74ece1cd":["function () ","plotlyVisDat"]},"cur_data":"1be1b74ece1cd","attrs":{"1be1b74ece1cd":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b74ece1cd.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,-1,1,-1,1,-1,1],"y":[-1,-1,1,1,-1,-1,1,1],"z":[-1,-1,-1,-1,1,1,1,1],"type":"scatter3d","mode":"markers+text","name":"Tratamentos","text":["(1)","a","b","ab","c","ac","bc","abc"],"textposition":"top center","textfont":{"size":13},"hovertext":["A = -1<br>B = -1<br>C = -1<br><b>(1)<\/b>","A = 1<br>B = -1<br>C = -1<br><b>a<\/b>","A = -1<br>B = 1<br>C = -1<br><b>b<\/b>","A = 1<br>B = 1<br>C = -1<br><b>ab<\/b>","A = -1<br>B = -1<br>C = 1<br><b>c<\/b>","A = 1<br>B = -1<br>C = 1<br><b>ac<\/b>","A = -1<br>B = 1<br>C = 1<br><b>bc<\/b>","A = 1<br>B = 1<br>C = 1<br><b>abc<\/b>"],"hoverinfo":"text","marker":{"size":9,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":360,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"A","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"B","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"C","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"legend":{"orientation":"h","y":-0.02},"hovermode":"closest","showlegend":false},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false,"modeBarButtonsToRemove":["toImage"]},"data":[{"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[-1,1,-1,1,-1,1,-1,1],"y":[-1,-1,1,1,-1,-1,1,1],"z":[-1,-1,-1,-1,1,1,1,1],"type":"scatter3d","mode":"markers+text","name":"Tratamentos","text":["(1)","a","b","ab","c","ac","bc","abc"],"textposition":["top center","top center","top center","top center","top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["A = -1<br>B = -1<br>C = -1<br><b>(1)<\/b>","A = 1<br>B = -1<br>C = -1<br><b>a<\/b>","A = -1<br>B = 1<br>C = -1<br><b>b<\/b>","A = 1<br>B = 1<br>C = -1<br><b>ab<\/b>","A = -1<br>B = -1<br>C = 1<br><b>c<\/b>","A = 1<br>B = -1<br>C = 1<br><b>ac<\/b>","A = -1<br>B = 1<br>C = 1<br><b>bc<\/b>","A = 1<br>B = 1<br>C = 1<br><b>abc<\/b>"],"hoverinfo":["text","text","text","text","text","text","text","text"],"marker":{"color":"#1f6fb2","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c6-cubo3d-notacao)O mesmo cubo do 2³ em três dimensões, com os rótulos de Yates em cada vértice; na versão HTML, o gráfico pode ser girado com o mouse.</p>
</div>

#### Efeito principal: definição

O **efeito principal** de $A$ é a variação média da resposta quando $A$ passa do nível baixo ao alto:

$$A = \bar z(A_+) - \bar z(A_-) = \frac{a + ab + ac + abc}{4} - \frac{(1) + b + c + bc}{4}$$

(cada símbolo de Yates denota, aqui, a **média** da resposta naquele tratamento).

**Leitura equivalente**, aresta por aresta: é a média das 4 diferenças simples ao longo das arestas paralelas a $A$:

$$A = \tfrac14\big\{[a-(1)] + [ab-b] + [ac-c] + [abc-bc]\big\}$$

Cada diferença compara dois tratamentos que só diferem em $A$; a média delas vale para **todas** as condições de $B$ e $C$ estudadas — é a "base ampla de inferência" de Fisher.

**Leitura causal (Neyman-Rubin):** se cada corrida tivesse resultados potenciais $Y(\text{trat})$, $A$ é a média, sobre as 4 combinações de $(B,C)$, de $Y(A_+, B, C) - Y(A_-, B, C)$. A casualização garante que $\bar z(A_+) - \bar z(A_-)$ estima isso sem viés.

#### Efeitos principais: face contra face

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-cubo-principais-1.png" alt="Efeitos principais do 2³ como faces opostas do cubo: para A, B e C, os vértices com sinal + (laranja) formam uma face e os com sinal − (azul) a face oposta; o efeito é a média de uma face menos a da outra." width="80%" />
<p class="caption">(\#fig:c6-cubo-principais)Efeitos principais do 2³ como faces opostas do cubo: para A, B e C, os vértices com sinal + (laranja) formam uma face e os com sinal − (azul) a face oposta; o efeito é a média de uma face menos a da outra.</p>
</div>

Laranja = vértices com sinal $+$ no contraste; azul = sinal $-$. Cada efeito principal é a **média da face laranja menos a média da face azul**. As três faces de cada par são **paralelas**: cada efeito principal usa os 8 vértices, 4 com cada sinal.

#### Efeito principal de A, em 3D

Gire até olhar o cubo **de frente para o eixo A**: os 4 vértices laranja ($+$) formam uma face, e os 4 azuis ($-$), a face **oposta, paralela**. O efeito de $A$ é a média de uma face menos a da outra.

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-1cc2748700b9fad88500" style="width:80%;height:360px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-1cc2748700b9fad88500">{"x":{"visdat":{"1be1b199f7e5c":["function () ","plotlyVisDat"]},"cur_data":"1be1b199f7e5c","attrs":{"1be1b199f7e5c":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b199f7e5c.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,-1,-1,-1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"sinal − em A","text":["(1)","b","c","bc"],"textposition":"top center","textfont":{"size":13},"hovertext":["A = -1<br>B = -1<br>C = -1<br><b>(1)<\/b>","A = -1<br>B = 1<br>C = -1<br><b>b<\/b>","A = -1<br>B = -1<br>C = 1<br><b>c<\/b>","A = -1<br>B = 1<br>C = 1<br><b>bc<\/b>"],"hoverinfo":"text","marker":{"size":9,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true},"1be1b199f7e5c.2":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[1,1,1,1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"sinal + em A","text":["a","ab","ac","abc"],"textposition":"top center","textfont":{"size":13},"hovertext":["A = 1<br>B = -1<br>C = -1<br><b>a<\/b>","A = 1<br>B = 1<br>C = -1<br><b>ab<\/b>","A = 1<br>B = -1<br>C = 1<br><b>ac<\/b>","A = 1<br>B = 1<br>C = 1<br><b>abc<\/b>"],"hoverinfo":"text","marker":{"size":9,"color":"#c46a00","line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":360,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"A","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"B","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"C","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"legend":{"orientation":"h","y":-0.02},"hovermode":"closest","showlegend":true},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false,"modeBarButtonsToRemove":["toImage"]},"data":[{"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[-1,-1,-1,-1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"sinal − em A","text":["(1)","b","c","bc"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["A = -1<br>B = -1<br>C = -1<br><b>(1)<\/b>","A = -1<br>B = 1<br>C = -1<br><b>b<\/b>","A = -1<br>B = -1<br>C = 1<br><b>c<\/b>","A = -1<br>B = 1<br>C = 1<br><b>bc<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#1f6fb2","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null},{"x":[1,1,1,1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"sinal + em A","text":["a","ab","ac","abc"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["A = 1<br>B = -1<br>C = -1<br><b>a<\/b>","A = 1<br>B = 1<br>C = -1<br><b>ab<\/b>","A = 1<br>B = -1<br>C = 1<br><b>ac<\/b>","A = 1<br>B = 1<br>C = 1<br><b>abc<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#c46a00","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(44,160,44,1)"},"error_x":{"color":"rgba(44,160,44,1)"},"line":{"color":"rgba(44,160,44,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c6-cubo3d-A)O efeito principal de A em três dimensões: os quatro vértices com A no nível alto contra os quatro com A no nível baixo.</p>
</div>

#### Interação dupla: definição

$AB$ mede quanto o efeito de $B$ **muda** quando $A$ passa de $-$ a $+$:

$$AB = \tfrac12\big[\bar z(B_+ \mid A_+) - \bar z(B_- \mid A_+)\big] - \tfrac12\big[\bar z(B_+ \mid A_-) - \bar z(B_- \mid A_-)\big]$$

Reagrupando os 8 vértices pelo **produto** dos sinais de $A$ e $B$:

$$AB = \frac{(1) + ab + c + abc}{4} - \frac{a + b + ac + bc}{4}$$

- Vértices com $A\cdot B = +1$: $A$ e $B$ **no mesmo nível** (ambos baixos ou ambos altos).
- Vértices com $A\cdot B = -1$: $A$ e $B$ em níveis **opostos**.

A definição é simétrica: é também a metade da mudança no efeito de $A$ quando $B$ passa de $-$ a $+$. Se $AB=0$, os efeitos de $A$ e $B$ **somam**; se não, falar do "efeito de $A$" sem dizer em que nível está $B$ é enganoso.

#### Interações duplas: planos diagonais

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-cubo-duplas-1.png" alt="Interações duplas do 2³ como planos diagonais: para AB, AC e BC, os vértices de sinal + e de sinal − formam dois retângulos diagonais que atravessam o cubo." width="80%" />
<p class="caption">(\#fig:c6-cubo-duplas)Interações duplas do 2³ como planos diagonais: para AB, AC e BC, os vértices de sinal + e de sinal − formam dois retângulos diagonais que atravessam o cubo.</p>
</div>

Agora os 4 vértices de cada sinal **não** formam uma face: formam um **retângulo diagonal** que atravessa o cubo. Os dois retângulos ($+$ e $-$) se **cruzam** no centro do cubo. Comparar faces paralelas mede um efeito principal; comparar planos diagonais mede uma interação.

#### Interação AB, em 3D

Gire até olhar **ao longo do eixo C** (de cima para baixo no eixo C): os dois retângulos viram as **duas diagonais** do quadrado $A\times B$ — laranja liga $(1)$ a $ab$, azul liga $a$ a $b$. Em seguida gire de lado e veja os retângulos atravessando o cubo inteiro.

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-6dc161ada2d0023fcee1" style="width:80%;height:360px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-6dc161ada2d0023fcee1">{"x":{"visdat":{"1be1b3753d989":["function () ","plotlyVisDat"]},"cur_data":"1be1b3753d989","attrs":{"1be1b3753d989":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b3753d989.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[1,-1,1,-1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"AB = − (níveis opostos)","text":["a","b","ac","bc"],"textposition":"top center","textfont":{"size":13},"hovertext":["A = 1<br>B = -1<br>C = -1<br><b>a<\/b>","A = -1<br>B = 1<br>C = -1<br><b>b<\/b>","A = 1<br>B = -1<br>C = 1<br><b>ac<\/b>","A = -1<br>B = 1<br>C = 1<br><b>bc<\/b>"],"hoverinfo":"text","marker":{"size":9,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true},"1be1b3753d989.2":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,-1,1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"AB = + (A e B no mesmo nível)","text":["(1)","ab","c","abc"],"textposition":"top center","textfont":{"size":13},"hovertext":["A = -1<br>B = -1<br>C = -1<br><b>(1)<\/b>","A = 1<br>B = 1<br>C = -1<br><b>ab<\/b>","A = -1<br>B = -1<br>C = 1<br><b>c<\/b>","A = 1<br>B = 1<br>C = 1<br><b>abc<\/b>"],"hoverinfo":"text","marker":{"size":9,"color":"#c46a00","line":{"color":"white","width":1}},"inherit":true},"1be1b3753d989.3":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[1,-1,null,1,1,null,-1,-1,null,1,-1,null],"y":[-1,1,null,-1,-1,null,1,1,null,-1,1,null],"z":[-1,-1,null,-1,1,null,-1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#1f6fb2","width":5},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b3753d989.4":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,1,null,-1,-1,null,1,1,null,-1,1,null],"z":[-1,-1,null,-1,1,null,-1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#c46a00","width":5},"hoverinfo":"skip","showlegend":false,"inherit":true}},"layout":{"height":360,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"A","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"B","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"C","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"legend":{"orientation":"h","y":-0.02},"hovermode":"closest","showlegend":true},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false,"modeBarButtonsToRemove":["toImage"]},"data":[{"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[1,-1,1,-1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"AB = − (níveis opostos)","text":["a","b","ac","bc"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["A = 1<br>B = -1<br>C = -1<br><b>a<\/b>","A = -1<br>B = 1<br>C = -1<br><b>b<\/b>","A = 1<br>B = -1<br>C = 1<br><b>ac<\/b>","A = -1<br>B = 1<br>C = 1<br><b>bc<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#1f6fb2","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null},{"x":[-1,1,-1,1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"AB = + (A e B no mesmo nível)","text":["(1)","ab","c","abc"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["A = -1<br>B = -1<br>C = -1<br><b>(1)<\/b>","A = 1<br>B = 1<br>C = -1<br><b>ab<\/b>","A = -1<br>B = -1<br>C = 1<br><b>c<\/b>","A = 1<br>B = 1<br>C = 1<br><b>abc<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#c46a00","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(44,160,44,1)"},"error_x":{"color":"rgba(44,160,44,1)"},"line":{"color":"rgba(44,160,44,1)"},"frame":null},{"x":[1,-1,null,1,1,null,-1,-1,null,1,-1],"y":[-1,1,null,-1,-1,null,1,1,null,-1,1],"z":[-1,-1,null,-1,1,null,-1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#1f6fb2","width":5},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(214,39,40,1)","line":{"color":"rgba(214,39,40,1)"}},"error_y":{"color":"rgba(214,39,40,1)"},"error_x":{"color":"rgba(214,39,40,1)"},"frame":null},{"x":[-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,1,null,-1,-1,null,1,1,null,-1,1],"z":[-1,-1,null,-1,1,null,-1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#c46a00","width":5},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(148,103,189,1)","line":{"color":"rgba(148,103,189,1)"}},"error_y":{"color":"rgba(148,103,189,1)"},"error_x":{"color":"rgba(148,103,189,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c6-cubo3d-AB)A interação AB em três dimensões: os vértices em que A e B estão no mesmo nível (sinal +) contra aqueles em que estão em níveis opostos (sinal −), com as arestas de cada plano diagonal destacadas.</p>
</div>

#### Interação tripla: dois tetraedros

$$ABC = \tfrac12\big[AB \mid C_+ \;-\; AB \mid C_-\big] = \frac{a + b + c + abc}{4} - \frac{(1) + ab + ac + bc}{4}$$

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-cubo-tripla-1.png" alt="A interação tripla ABC: os vértices com número ímpar de letras formam um tetraedro (sinal +, laranja) e os com número par formam o outro (sinal −, azul)." width="80%" />
<p class="caption">(\#fig:c6-cubo-tripla)A interação tripla ABC: os vértices com número ímpar de letras formam um tetraedro (sinal +, laranja) e os com número par formam o outro (sinal −, azul).</p>
</div>
- $ABC$ mede quanto a **interação** $AB$ muda com $C$ (ou, por simetria, $AC$ com $B$, ou $BC$ com $A$).
- Vértices $+$: número **ímpar** de letras ($a, b, c, abc$). Vértices $-$: número **par** ($(1), ab, ac, bc$).
- Nenhum par de vértices do mesmo sinal compartilha aresta: cada conjunto é um **tetraedro regular** inscrito no cubo.
- É exatamente esse contraste que se sacrifica ao dividir um $2^3$ em **dois blocos** (adiante).

#### Interação tripla, em 3D

Gire o cubo devagar: os dois tetraedros **se entrelaçam** e nenhum vértice laranja é vizinho (por aresta do cubo) de outro laranja. É por isso que $ABC$ não tem leitura de "face" nem de "plano" — é a comparação mais "espalhada" possível.

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-81bf987ab7e2a3af63cc" style="width:80%;height:360px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-81bf987ab7e2a3af63cc">{"x":{"visdat":{"1be1b3e06b11":["function () ","plotlyVisDat"]},"cur_data":"1be1b3e06b11","attrs":{"1be1b3e06b11":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b3e06b11.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,1,-1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"ABC = − (nº par de letras)","text":["(1)","ab","ac","bc"],"textposition":"top center","textfont":{"size":13},"hovertext":["A = -1<br>B = -1<br>C = -1<br><b>(1)<\/b>","A = 1<br>B = 1<br>C = -1<br><b>ab<\/b>","A = 1<br>B = -1<br>C = 1<br><b>ac<\/b>","A = -1<br>B = 1<br>C = 1<br><b>bc<\/b>"],"hoverinfo":"text","marker":{"size":9,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true},"1be1b3e06b11.2":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[1,-1,-1,1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"ABC = + (nº ímpar de letras)","text":["a","b","c","abc"],"textposition":"top center","textfont":{"size":13},"hovertext":["A = 1<br>B = -1<br>C = -1<br><b>a<\/b>","A = -1<br>B = 1<br>C = -1<br><b>b<\/b>","A = -1<br>B = -1<br>C = 1<br><b>c<\/b>","A = 1<br>B = 1<br>C = 1<br><b>abc<\/b>"],"hoverinfo":"text","marker":{"size":9,"color":"#c46a00","line":{"color":"white","width":1}},"inherit":true},"1be1b3e06b11.3":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,1,null,-1,-1,null,1,1,null,1,-1,null,1,-1,null],"y":[-1,1,null,-1,-1,null,-1,1,null,1,-1,null,1,1,null,-1,1,null],"z":[-1,-1,null,-1,1,null,-1,1,null,-1,1,null,-1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#1f6fb2","width":5},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b3e06b11.4":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[1,-1,null,1,-1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null],"y":[-1,1,null,-1,-1,null,-1,1,null,1,-1,null,1,1,null,-1,1,null],"z":[-1,-1,null,-1,1,null,-1,1,null,-1,1,null,-1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#c46a00","width":5},"hoverinfo":"skip","showlegend":false,"inherit":true}},"layout":{"height":360,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"A","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"B","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"C","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"legend":{"orientation":"h","y":-0.02},"hovermode":"closest","showlegend":true},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false,"modeBarButtonsToRemove":["toImage"]},"data":[{"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[-1,1,1,-1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"ABC = − (nº par de letras)","text":["(1)","ab","ac","bc"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["A = -1<br>B = -1<br>C = -1<br><b>(1)<\/b>","A = 1<br>B = 1<br>C = -1<br><b>ab<\/b>","A = 1<br>B = -1<br>C = 1<br><b>ac<\/b>","A = -1<br>B = 1<br>C = 1<br><b>bc<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#1f6fb2","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null},{"x":[1,-1,-1,1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"ABC = + (nº ímpar de letras)","text":["a","b","c","abc"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["A = 1<br>B = -1<br>C = -1<br><b>a<\/b>","A = -1<br>B = 1<br>C = -1<br><b>b<\/b>","A = -1<br>B = -1<br>C = 1<br><b>c<\/b>","A = 1<br>B = 1<br>C = 1<br><b>abc<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#c46a00","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(44,160,44,1)"},"error_x":{"color":"rgba(44,160,44,1)"},"line":{"color":"rgba(44,160,44,1)"},"frame":null},{"x":[-1,1,null,-1,1,null,-1,-1,null,1,1,null,1,-1,null,1,-1],"y":[-1,1,null,-1,-1,null,-1,1,null,1,-1,null,1,1,null,-1,1],"z":[-1,-1,null,-1,1,null,-1,1,null,-1,1,null,-1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#1f6fb2","width":5},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(214,39,40,1)","line":{"color":"rgba(214,39,40,1)"}},"error_y":{"color":"rgba(214,39,40,1)"},"error_x":{"color":"rgba(214,39,40,1)"},"frame":null},{"x":[1,-1,null,1,-1,null,1,1,null,-1,-1,null,-1,1,null,-1,1],"y":[-1,1,null,-1,-1,null,-1,1,null,1,-1,null,1,1,null,-1,1],"z":[-1,-1,null,-1,1,null,-1,1,null,-1,1,null,-1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#c46a00","width":5},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(148,103,189,1)","line":{"color":"rgba(148,103,189,1)"}},"error_y":{"color":"rgba(148,103,189,1)"},"error_x":{"color":"rgba(148,103,189,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c6-cubo3d-ABC)Os dois tetraedros entrelaçados da interação tripla ABC em três dimensões.</p>
</div>

#### A tabela de sinais completa do $2^3$

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Trat </th>
   <th style="text-align:center;"> I </th>
   <th style="text-align:center;"> A </th>
   <th style="text-align:center;"> B </th>
   <th style="text-align:center;"> AB </th>
   <th style="text-align:center;"> C </th>
   <th style="text-align:center;"> AC </th>
   <th style="text-align:center;"> BC </th>
   <th style="text-align:center;"> ABC </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;font-weight: bold;"> (1) </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
  </tr>
  <tr>
   <td style="text-align:center;font-weight: bold;"> a </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
  </tr>
  <tr>
   <td style="text-align:center;font-weight: bold;"> b </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
  </tr>
  <tr>
   <td style="text-align:center;font-weight: bold;"> ab </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
  </tr>
  <tr>
   <td style="text-align:center;font-weight: bold;"> c </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
  </tr>
  <tr>
   <td style="text-align:center;font-weight: bold;"> ac </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
  </tr>
  <tr>
   <td style="text-align:center;font-weight: bold;"> bc </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
  </tr>
  <tr>
   <td style="text-align:center;font-weight: bold;"> abc </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
  </tr>
</tbody>
</table>

Regras de construção: colunas $A, B, C$ vêm da ordem padrão; **cada interação é o produto, linha a linha**, das colunas dos seus fatores. Note a ordem das colunas ($I, A, B, AB, C, AC, BC, ABC$): é a mesma ordem padrão, agora dos **efeitos**.

#### Três propriedades da tabela de sinais

1. **Equilíbrio.** Toda coluna exceto $I$ tem quatro $+$ e quatro $-$: a soma de cada coluna é zero.
2. **Fechamento.** O produto de duas colunas é outra coluna, com expoentes reduzidos módulo 2: $A\cdot AB = A^2B = B$, $AB\cdot BC = AB^2C = AC$. A coluna $I$ é a identidade ($A\cdot A = I$). As 8 colunas formam um **grupo**.
3. **Ortogonalidade.** O produto interno de duas colunas distintas é a soma da coluna-produto, que pela propriedade 2 é outra coluna diferente de $I$, e pela propriedade 1 soma zero:

$$\mathbf x_j'\mathbf x_l = \sum_{i=1}^{8} x_{ij}x_{il} = \sum_{i=1}^{8} (\mathbf x_j \odot \mathbf x_l)_i = 0, \qquad j \neq l.$$

Essas três propriedades valem para qualquer $k$; a demonstração é a mesma, palavra por palavra.

#### Ortogonalidade: $\mathbf X'\mathbf X = N\,\mathbf I$, mostrado

A matriz de sinais **é** a matriz de delineamento $\mathbf X$ do modelo de regressão com todas as interações. No $2^3$ com uma réplica ($N=8$):


``` r
X8 <- as.matrix(grade[, -1])
rownames(X8) <- grade$Trat
t(X8) %*% X8
```

```
##     I A B AB C AC BC ABC
## I   8 0 0  0 0  0  0   0
## A   0 8 0  0 0  0  0   0
## B   0 0 8  0 0  0  0   0
## AB  0 0 0  8 0  0  0   0
## C   0 0 0  0 8  0  0   0
## AC  0 0 0  0 0  8  0   0
## BC  0 0 0  0 0  0  8   0
## ABC 0 0 0  0 0  0  0   8
```
- Fora da diagonal: **zero** (colunas ortogonais).
- Na diagonal: $\mathbf x_j'\mathbf x_j = \sum (\pm1)^2 = N = 8$.
- Com $r$ réplicas, $N = r\,2^k$ e $\mathbf X'\mathbf X = r\,2^k\,\mathbf I$.

Consequência: $(\mathbf X'\mathbf X)^{-1} = \mathbf I/N$ **sem inverter nada**, e as equações normais se **desacoplam**: cada coeficiente se estima sozinho.

#### Do contraste ao efeito e ao coeficiente

Modelo de regressão do $2^k$ em unidades codificadas, escalar e matricial:

$$y_i = \beta_0 + \sum_j \beta_j x_{ij} + \sum_{j<l}\beta_{jl}x_{ij}x_{il} + \dots + \varepsilon_i, \qquad \mathbf Y = \mathbf X\boldsymbol\beta + \boldsymbol\varepsilon,\ \ \boldsymbol\varepsilon \sim N(\mathbf 0, \sigma^2\mathbf I)$$

Com $\mathbf X'\mathbf X = N\mathbf I$, os mínimos quadrados ordinários (MQO) dão

$$\hat{\boldsymbol\beta} = (\mathbf X'\mathbf X)^{-1}\mathbf X'\mathbf Y = \tfrac1N\mathbf X'\mathbf Y \quad\Longrightarrow\quad \hat\beta_j = \frac{\mathbf x_j'\mathbf Y}{N} = \frac{\text{contraste}_j}{N}.$$

O **efeito** é a diferença de duas médias, cada uma sobre $N/2$ observações:

$$\text{efeito}_j = \bar y(+) - \bar y(-) = \frac{\sum_{+} y_i - \sum_{-} y_i}{N/2} = \frac{\text{contraste}_j}{N/2} = 2\hat\beta_j.$$

O fator 2 é geométrico: $\beta_j$ é a variação por **unidade** codificada; o efeito é a variação de $-1$ a $+1$, isto é, sobre **duas** unidades.

#### Variância de um efeito e soma de quadrados

Como $\text{Var}(\hat{\boldsymbol\beta}) = \sigma^2(\mathbf X'\mathbf X)^{-1} = \frac{\sigma^2}{N}\mathbf I$:

$$\text{Var}(\text{efeito}_j) = 4\,\text{Var}(\hat\beta_j) = \frac{4\sigma^2}{N} = \frac{\sigma^2}{r\,2^{k-2}}, \qquad \text{Cov}(\text{efeito}_j, \text{efeito}_l) = 0.$$

Mesma conta pela definição: $\text{Var}[\bar y(+) - \bar y(-)] = \sigma^2\big(\frac{1}{N/2} + \frac{1}{N/2}\big) = \frac{4\sigma^2}{N}$.

**Soma de quadrados (SQ)** de cada efeito, com 1 gl:

$$SQ_j = \hat\beta_j^2\,\mathbf x_j'\mathbf x_j = \frac{(\text{contraste}_j)^2}{N} = \frac{N}{4}\,\text{efeito}_j^2.$$

E como as colunas são ortogonais, as SQ **somam** exatamente a SQ total corrigida, sem depender da ordem de entrada no modelo.

Sob normalidade, efeitos com $\text{Cov}=0$ são **independentes**: é isso que justifica o gráfico meio-normal (mais adiante).

### Ortogonalidade da matriz de desenho {#ortogonalidade-2k}

A Seção \@ref(matriz-axb) mostrou que a matriz $\mathbf{X}$ de um fatorial A×B se monta em blocos
$[\mathbf{1}\ |\ \mathbf{X}_A\ |\ \mathbf{X}_B\ |\ \mathbf{X}_A \odot \mathbf{X}_B]$. No $2^k$
codificado em $\{-1,+1\}$, essa construção ganha uma propriedade extra e muito especial: **todas
as colunas de $\mathbf{X}$ — incluindo o intercepto e todas as colunas de interação, de qualquer
ordem — são mutuamente ortogonais**, isto é, $\mathbf{X}'\mathbf{X}$ é uma matriz **diagonal**
(cada entrada fora da diagonal é o produto interno de duas colunas de $\pm1$'s, que se cancela
exatamente quando o desenho é balanceado). Isso não é uma coincidência do desenho — é uma
consequência direta de cada coluna assumir apenas os valores $\pm1$ em proporções iguais e de
forma cruzada.

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — verificando que X'X é diagonal no 2⁴</div>
```


``` r
X <- model.matrix(~ Relacion * Catalizador * Temperatura * Agente, data = biodiesel)
XtX <- t(X) %*% X

# Todas as entradas fora da diagonal são zero?
all(XtX[upper.tri(XtX)] == 0)
```

```
## [1] TRUE
```

``` r
# A diagonal inteira vale n = 32 (o número de corridas)
range(diag(XtX))
```

```
## [1] 32 32
```

Quando $\mathbf{X}'\mathbf{X}$ é diagonal, sua inversa também é diagonal — basta inverter cada
elemento — e as equações normais $\mathbf{X}'\mathbf{X}\hat{\boldsymbol{\beta}} =
\mathbf{X}'\mathbf{Y}$ do Capítulo 2 (Seção \@ref(minimos-quadrados)) se **desacoplam**
completamente: cada coeficiente $\hat\beta_j$ passa a ter uma fórmula fechada que não depende de
nenhum outro coeficiente,

$$
\hat\beta_j = \frac{\mathbf{x}_j'\mathbf{Y}}{\mathbf{x}_j'\mathbf{x}_j}
= \frac{\mathbf{x}_j'\mathbf{Y}}{n}, \qquad
\text{efeito}_j = 2\hat\beta_j = \frac{2}{n}\,\mathbf{x}_j'\mathbf{Y}
= \frac{2}{n}\sum_{i=1}^n (\pm 1)\, y_i,
$$

isto é, cada efeito é (duas vezes) o **produto interno** da coluna de sinais $\mathbf{x}_j$ com a
resposta, normalizado pela norma ao quadrado da coluna. Essa é exatamente a fórmula clássica do
"contraste de Yates" — soma da resposta com sinal $+$ menos soma com sinal $-$, dividida pela
metade do número de corridas — só que agora obtida como caso particular da álgebra de mínimos
quadrados do Capítulo 2, não como uma regra memorizada à parte.


``` r
y  <- biodiesel$Rendimiento
xa <- X[, "Relacion"]                      # coluna de sinais ±1 do fator Relação

efeito_via_produto_interno <- 2 * sum(xa * y) / sum(xa * xa)
efeito_via_regressao <- 2 * coef(lm(Rendimiento ~ Relacion * Catalizador *
                                       Temperatura * Agente, data = biodiesel))["Relacion"]

c(produto_interno = efeito_via_produto_interno,
  regressao        = unname(efeito_via_regressao))
```

```
## produto_interno       regressao 
##        -1.99375        -1.99375
```

A ortogonalidade tem uma segunda consequência, agora sobre a ANOVA: como as colunas são
ortogonais, a soma de quadrados de cada efeito é $SQ_j = n\,\hat\beta_j^2$ e a soma de quadrados
total se decompõe **exatamente** na soma das $SQ_j$ de todos os efeitos — sem nenhum termo
cruzado. É por isso que, em um $2^k$ balanceado, é possível estimar e testar cada efeito
isoladamente, um de cada vez, sem que a ordem em que os fatores entram no modelo afete o
resultado (ao contrário de desenhos desbalanceados, em que $\mathbf{X}'\mathbf{X}$ deixa de ser
diagonal e a soma de quadrados de cada termo passa a depender de quais outros termos já estão no
modelo — o problema das "somas de quadrados Tipo I vs. Tipo III" que volta a aparecer sempre que
o balanceamento se perde).

### O algoritmo tabular de Yates {#algoritmo-yates}

A Seção anterior obteve cada efeito como um produto interno, $\text{efeito}_j = \tfrac{2}{n}
\mathbf{x}_j'\mathbf{Y}$. Antes de existirem pacotes estatísticos, essa conta era feita literalmente
assim, à mão: monta-se uma tabela com uma coluna de sinais $\pm1$ para cada efeito — principais e
interações —, multiplica-se cada coluna pela resposta média do tratamento correspondente, somam-se
os produtos e divide-se pelo divisor apropriado. O exemplo clássico a seguir — um $2^3$ com fatores
de processo $T$, $C$ e $K$, cada um em dois níveis, com duas réplicas — é reproduzido do material
de aula do curso e ilustra esse procedimento numericamente, antes de o formalizarmos como um
algoritmo mais rápido e o reproduzirmos em R sobre os próprios dados do biodiesel.

<div class="figure" style="text-align: center">
<img src="../Aulas2026/assets/images/dadosyates.png" alt="Um 2³ clássico com fatores T, C e K (duas réplicas cada, I e II). As colunas de sinais (-/+) definem os oito tratamentos em ordem-padrão; as colunas à direita resumem média, amplitude e variância de cada tratamento." width="70%" />
<p class="caption">(\#fig:yates-dados-classicos)Um 2³ clássico com fatores T, C e K (duas réplicas cada, I e II). As colunas de sinais (-/+) definem os oito tratamentos em ordem-padrão; as colunas à direita resumem média, amplitude e variância de cada tratamento.</p>
</div>

<div class="figure" style="text-align: center">
<img src="../Aulas2026/assets/images/yatesout.png" alt="A tabela de sinais e contrastes para o 2³ acima: cada coluna (T, C, K, T x C, T x K, C x K, T x C x K) é a coluna de sinais ±1 daquele efeito, multiplicada pela Produção Média de cada tratamento (última coluna) e somada; o resultado, dividido pelo divisor do rodapé, é o efeito estimado -- exatamente o produto interno da Seção 6.1.1." width="65%" />
<p class="caption">(\#fig:yates-tabela-classica)A tabela de sinais e contrastes para o 2³ acima: cada coluna (T, C, K, T x C, T x K, C x K, T x C x K) é a coluna de sinais ±1 daquele efeito, multiplicada pela Produção Média de cada tratamento (última coluna) e somada; o resultado, dividido pelo divisor do rodapé, é o efeito estimado -- exatamente o produto interno da Seção 6.1.1.</p>
</div>

<div class="figure" style="text-align: center">
<img src="../Aulas2026/assets/images/Efeito_TK_yates.svg" alt="Cálculo manual do efeito de interação dupla T x C (temperatura x catalisador) no mesmo exemplo 2^3: as quatro combinações com sinal '+' (diagonal do cubo) contra as quatro com sinal '-' produzem a mesma conta que a coluna 'T x C' da tabela de sinais -- a leitura geométrica (planos diagonais do cubo, seção sobre o cubo do 2 ao cubo do Capítulo 5) e a leitura tabular (produto de colunas de sinais) chegam ao mesmo número." width="55%" />
<p class="caption">(\#fig:yates-efeito-tk)Cálculo manual do efeito de interação dupla T x C (temperatura x catalisador) no mesmo exemplo 2^3: as quatro combinações com sinal '+' (diagonal do cubo) contra as quatro com sinal '-' produzem a mesma conta que a coluna 'T x C' da tabela de sinais -- a leitura geométrica (planos diagonais do cubo, seção sobre o cubo do 2 ao cubo do Capítulo 5) e a leitura tabular (produto de colunas de sinais) chegam ao mesmo número.</p>
</div>

Essa tabela é a versão numérica, célula a célula, da fórmula algébrica $\text{efeito}_j =
\tfrac{2}{n}\mathbf{x}_j'\mathbf{Y}$: cada coluna de sinais é uma coluna $\mathbf{x}_j$ diferente
(a de "T" é o efeito principal do fator $T$; a de "T×C" é o produto elemento a elemento das colunas
de $T$ e $C$, exatamente como a Seção \@ref(matriz-axb) descreveu para o caso geral A×B); a soma dos
produtos sinal$\times$resposta é o numerador do produto interno; e o "Divisor" do rodapé — $4$ para
qualquer efeito neste $2^3$ — é $2^{k-1}$, a metade do número de tratamentos, que aparece porque a
tabela já trabalha com a **produção média** de cada tratamento (a média das duas réplicas), não com
o total. Montar essa tabela inteira, coluna a coluna, é exatamente o que os pesquisadores faziam
antes de qualquer software — e é exatamente o que `model.matrix()` faz por trás dos panos hoje.

Montar a tabela de sinais completa fica caro rapidamente: um $2^k$ tem $2^k-1$ colunas de sinal,
cada uma com $2^k$ entradas. Yates [-@yates1937design] percebeu que **não é preciso montar a
tabela inteira**:
os mesmos $2^k$ contrastes podem ser obtidos com apenas $k$ passadas sucessivas de somas e
diferenças sobre os totais de tratamento dispostos em ordem-padrão (`(1), a, b, ab, c, ac, bc,
abc, ...`, em que cada letra sucessiva repete o bloco de tratamentos já listado, acrescentando-o
com o novo fator no nível alto). Em cada passada: (i) a primeira metade do novo vetor é a soma de
pares consecutivos do vetor anterior; (ii) a segunda metade é a diferença (segundo menos primeiro)
desses mesmos pares. Depois de $k$ passadas, a primeira entrada do vetor final é o total geral, e
cada entrada seguinte é o contraste de um efeito — na mesma ordem-padrão dos rótulos —, pronto
para ser dividido por $n\,2^{k-1}$ (obtendo o efeito) ou elevado ao quadrado e dividido por
$n\,2^k$ (obtendo sua soma de quadrados, a mesma $SQ_j = n\hat\beta_j^2$ da Seção
\@ref(ortogonalidade-2k)). O ganho é computacional, não conceitual: $k\,2^k$ somas/diferenças no
total, contra a ordem $2^k(2^k-1)$ de operações da tabela de sinais completa — uma economia que
importava muito com lápis e papel, e que hoje sobrevive sobretudo por seu valor didático.

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — implementando o algoritmo tabular de Yates e
verificando-o contra os efeitos já calculados do biodiesel</div>
```


``` r
# Uma passada do algoritmo: metade inferior = somas de pares consecutivos,
# metade superior = diferencas (segundo menos primeiro) dos mesmos pares
passada_yates <- function(v) {
  n <- length(v)
  somas       <- v[seq(1, n, by = 2)] + v[seq(2, n, by = 2)]
  diferencas  <- v[seq(2, n, by = 2)] - v[seq(1, n, by = 2)]
  c(somas, diferencas)
}

algoritmo_yates <- function(totais, k) {
  v <- totais
  for (passo in seq_len(k)) v <- passada_yates(v)
  v
}

# Reaproveitando o 2^4 do biodiesel (secao "Fatoriais 2^k: notacao e ANOVA"): totais de tratamento
# em ordem-padrao (1, a, b, ab, c, ac, ..., abcd), construida a partir dos 4 bits do indice
k <- 4
ordem_padrao <- tibble(idx = 0:(2^k - 1)) %>%
  mutate(
    Relacion    = if_else(bitwAnd(idx, 1L) > 0,  1, -1),
    Catalizador = if_else(bitwAnd(idx, 2L) > 0,  1, -1),
    Temperatura = if_else(bitwAnd(idx, 4L) > 0,  1, -1),
    Agente      = if_else(bitwAnd(idx, 8L) > 0,  1, -1)
  )

totais_trat <- ordem_padrao %>%
  left_join(
    biodiesel %>% group_by(Relacion, Catalizador, Temperatura, Agente) %>%
      summarise(total = sum(Rendimiento), n = n(), .groups = "drop"),
    by = c("Relacion", "Catalizador", "Temperatura", "Agente")
  )

v_final <- algoritmo_yates(totais_trat$total, k)
r <- unique(totais_trat$n)                          # 2 replicas por tratamento
efeitos_yates <- v_final[-1] / (r * 2^(k - 1))        # descarta o total geral (posicao 1)

# Efeitos ja calculados via produto interno / regressao (secao "Ortogonalidade da matriz de desenho")
efeitos_regressao <- 2 * coef(lm(Rendimiento ~ Relacion * Catalizador * Temperatura * Agente,
                                  data = biodiesel))[-1]

max(abs(sort(efeitos_yates) - sort(efeitos_regressao)))
```

```
## [1] 1.676437e-14
```

A diferença máxima entre os 15 efeitos calculados pelo algoritmo tabular e os mesmos 15 efeitos
obtidos por regressão é numericamente zero: as duas rotas — produto interno de colunas de sinais e
somas/diferenças sucessivas — chegam exatamente ao mesmo resultado, porque são, algebricamente, a
mesma conta organizada de duas formas diferentes. A vantagem do algoritmo de Yates nunca foi
precisão adicional, e sim **custo computacional**: $k$ passadas de $2^{k-1}$ somas e
$2^{k-1}$ diferenças cada ($k\,2^k$ operações ao todo) contra o cálculo de $2^k-1$ produtos
internos de comprimento $2^k$ cada (proporcional a $2^k(2^k-1)$ operações) — uma economia que
importava muito quando as contas eram feitas à mão ou em calculadoras mecânicas, e que hoje
sobrevive sobretudo por seu valor didático: tornar visível, coluna a coluna, como cada efeito de
ordem crescente nasce dos efeitos de ordem menor já calculados.

### Um exemplo feito à mão: a planta piloto {#planta-piloto}

#### Um exemplo pequeno, feito à mão: a planta piloto

Um engenheiro químico quer saber como **temperatura** (T), **concentração** (C) e **catalisador** (K) afetam a **produção** (em g) de uma substância. Cada um dos 8 tratamentos foi rodado **duas vezes**, em ordem sorteada (exemplo do material de 2025 do curso).

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Fator </th>
   <th style="text-align:center;"> Nível − </th>
   <th style="text-align:center;"> Nível + </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> T: temperatura (°C) </td>
   <td style="text-align:center;"> 160 </td>
   <td style="text-align:center;"> 180 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> C: concentração (%) </td>
   <td style="text-align:center;"> 20 </td>
   <td style="text-align:center;"> 40 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> K: catalisador </td>
   <td style="text-align:center;"> A </td>
   <td style="text-align:center;"> B </td>
  </tr>
</tbody>
</table>

**Pergunta causal:** para cada tratamento há um resultado potencial de produção; queremos as diferenças médias entre esses resultados potenciais (efeitos), e saber se o efeito da temperatura **depende** do catalisador.
<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Trat </th>
   <th style="text-align:center;"> T </th>
   <th style="text-align:center;"> C </th>
   <th style="text-align:center;"> K </th>
   <th style="text-align:center;"> Rep. I </th>
   <th style="text-align:center;"> Rep. II </th>
   <th style="text-align:center;"> Média </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> (1) </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> 59 </td>
   <td style="text-align:center;"> 61 </td>
   <td style="text-align:center;"> 60 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> t </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> 74 </td>
   <td style="text-align:center;"> 70 </td>
   <td style="text-align:center;"> 72 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> c </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> 50 </td>
   <td style="text-align:center;"> 58 </td>
   <td style="text-align:center;"> 54 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> tc </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> 69 </td>
   <td style="text-align:center;"> 67 </td>
   <td style="text-align:center;"> 68 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> k </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> 50 </td>
   <td style="text-align:center;"> 54 </td>
   <td style="text-align:center;"> 52 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> tk </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> 81 </td>
   <td style="text-align:center;"> 85 </td>
   <td style="text-align:center;"> 83 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> ck </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> 46 </td>
   <td style="text-align:center;"> 44 </td>
   <td style="text-align:center;"> 45 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> tck </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> 79 </td>
   <td style="text-align:center;"> 81 </td>
   <td style="text-align:center;"> 80 </td>
  </tr>
</tbody>
</table>

#### As médias da planta piloto no cubo

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-piloto-cubo-est-1.png" alt="Produção média (g) de cada tratamento da planta piloto (temperatura T, concentração C e catalisador K) nos vértices do cubo." width="60%" />
<p class="caption">(\#fig:c6-piloto-cubo-est)Produção média (g) de cada tratamento da planta piloto (temperatura T, concentração C e catalisador K) nos vértices do cubo.</p>
</div>

Antes de qualquer conta: a face da direita (T alto) tem valores claramente maiores que a da esquerda; e a diferença entre as duas faces é **maior atrás** (catalisador B) que **na frente** (catalisador A) — primeiro sinal de interação TK.

#### As mesmas médias em 3D

Gire o cubo e passe o mouse nos vértices: a cor é a produção média. Observe que os 4 vértices mais claros (maiores) estão **todos** na face T $= +$, e que os dois maiores ($tk$ e $tck$) estão **atrás**, com catalisador B.

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-2f79fac7a28e7b98892b" style="width:80%;height:360px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-2f79fac7a28e7b98892b">{"x":{"visdat":{"1be1b5edc1bbc":["function () ","plotlyVisDat"]},"cur_data":"1be1b5edc1bbc","attrs":{"1be1b5edc1bbc":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":4},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b5edc1bbc.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,-1,1,-1,1,-1,1],"y":[-1,-1,1,1,-1,-1,1,1],"z":[-1,-1,-1,-1,1,1,1,1],"type":"scatter3d","mode":"markers+text","text":["(1): 60.0","t: 72.0","c: 54.0","tc: 68.0","k: 52.0","tk: 83.0","ck: 45.0","tck: 80.0"],"textposition":"top center","textfont":{"size":13},"hovertext":["<b>(1)<\/b><br>T (temperatura) = -1, C (concentração) = -1, K (catalisador) = -1<br>média = 60 (n = 2)","<b>t<\/b><br>T (temperatura) = +1, C (concentração) = -1, K (catalisador) = -1<br>média = 72 (n = 2)","<b>c<\/b><br>T (temperatura) = -1, C (concentração) = +1, K (catalisador) = -1<br>média = 54 (n = 2)","<b>tc<\/b><br>T (temperatura) = +1, C (concentração) = +1, K (catalisador) = -1<br>média = 68 (n = 2)","<b>k<\/b><br>T (temperatura) = -1, C (concentração) = -1, K (catalisador) = +1<br>média = 52 (n = 2)","<b>tk<\/b><br>T (temperatura) = +1, C (concentração) = -1, K (catalisador) = +1<br>média = 83 (n = 2)","<b>ck<\/b><br>T (temperatura) = -1, C (concentração) = +1, K (catalisador) = +1<br>média = 45 (n = 2)","<b>tck<\/b><br>T (temperatura) = +1, C (concentração) = +1, K (catalisador) = +1<br>média = 80 (n = 2)"],"hoverinfo":"text","showlegend":false,"marker":{"size":11,"color":[60,72,54,68,52,83,45,80],"colorscale":"Viridis","showscale":true,"colorbar":{"title":"y","len":0.59999999999999998},"line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":360,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"T (temperatura)","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"C (concentração)","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"K (catalisador)","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"hovermode":"closest","showlegend":false},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false},"data":[{"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":4},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[-1,1,-1,1,-1,1,-1,1],"y":[-1,-1,1,1,-1,-1,1,1],"z":[-1,-1,-1,-1,1,1,1,1],"type":"scatter3d","mode":"markers+text","text":["(1): 60.0","t: 72.0","c: 54.0","tc: 68.0","k: 52.0","tk: 83.0","ck: 45.0","tck: 80.0"],"textposition":["top center","top center","top center","top center","top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["<b>(1)<\/b><br>T (temperatura) = -1, C (concentração) = -1, K (catalisador) = -1<br>média = 60 (n = 2)","<b>t<\/b><br>T (temperatura) = +1, C (concentração) = -1, K (catalisador) = -1<br>média = 72 (n = 2)","<b>c<\/b><br>T (temperatura) = -1, C (concentração) = +1, K (catalisador) = -1<br>média = 54 (n = 2)","<b>tc<\/b><br>T (temperatura) = +1, C (concentração) = +1, K (catalisador) = -1<br>média = 68 (n = 2)","<b>k<\/b><br>T (temperatura) = -1, C (concentração) = -1, K (catalisador) = +1<br>média = 52 (n = 2)","<b>tk<\/b><br>T (temperatura) = +1, C (concentração) = -1, K (catalisador) = +1<br>média = 83 (n = 2)","<b>ck<\/b><br>T (temperatura) = -1, C (concentração) = +1, K (catalisador) = +1<br>média = 45 (n = 2)","<b>tck<\/b><br>T (temperatura) = +1, C (concentração) = +1, K (catalisador) = +1<br>média = 80 (n = 2)"],"hoverinfo":["text","text","text","text","text","text","text","text"],"showlegend":false,"marker":{"color":[60,72,54,68,52,83,45,80],"size":11,"colorscale":"Viridis","showscale":true,"colorbar":{"title":"y","len":0.59999999999999998},"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c6-piloto-cubo3d)As médias da planta piloto no cubo em três dimensões, com as duas repetições de cada tratamento.</p>
</div>

#### Efeito da temperatura: duas leituras

**Face contra face:**

$\bar z(T_+) = (72+68+83+80)/4 =$ 75,75

$\bar z(T_-) = (60+54+52+45)/4 =$ 52,75

$T =$ 23,00

**Aresta por aresta** (as 4 diferenças na direção T):

$t-(1) =$ 12, $tc - c =$ 14, $tk - k =$ 31, $tck - ck =$ 35; média $=$ 23,00.
<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-piloto-T-plot-1.png" alt="As quatro diferenças de produção entre 180 °C e 160 °C na planta piloto, uma para cada combinação de concentração e catalisador: duas perto de 13 g (catalisador A) e duas perto de 33 g (catalisador B). O efeito de T é a média delas." width="80%" />
<p class="caption">(\#fig:c6-piloto-T-plot)As quatro diferenças de produção entre 180 °C e 160 °C na planta piloto, uma para cada combinação de concentração e catalisador: duas perto de 13 g (catalisador A) e duas perto de 33 g (catalisador B). O efeito de T é a média delas.</p>
</div>

As 4 diferenças **não** são parecidas: duas perto de 13 (catalisador A, frente) e duas perto de 33 (catalisador B, atrás). O efeito médio 23,00 esconde essa heterogeneidade — é a interação TK falando.

#### Efeito da temperatura, em 3D

Gire até ver a face **T = +** (laranja) e a face **T = −** (azul) paralelas uma à outra. Passe o mouse e confira: cada vértice laranja tem um vizinho azul na mesma aresta; as 4 diferenças são 12, 14, 31, 35.

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-6c76f7520bf6341de17e" style="width:80%;height:360px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-6c76f7520bf6341de17e">{"x":{"visdat":{"1be1b5e9b7660":["function () ","plotlyVisDat"]},"cur_data":"1be1b5e9b7660","attrs":{"1be1b5e9b7660":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b5e9b7660.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,-1,-1,-1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"T = − (160 °C)","text":["(1): 60","c: 54","k: 52","ck: 45"],"textposition":"top center","textfont":{"size":13},"hovertext":["T = -1<br>C = -1<br>K = -1<br><b>(1): 60<\/b>","T = -1<br>C = 1<br>K = -1<br><b>c: 54<\/b>","T = -1<br>C = -1<br>K = 1<br><b>k: 52<\/b>","T = -1<br>C = 1<br>K = 1<br><b>ck: 45<\/b>"],"hoverinfo":"text","marker":{"size":9,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true},"1be1b5e9b7660.2":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[1,1,1,1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"T = + (180 °C)","text":["t: 72","tc: 68","tk: 83","tck: 80"],"textposition":"top center","textfont":{"size":13},"hovertext":["T = 1<br>C = -1<br>K = -1<br><b>t: 72<\/b>","T = 1<br>C = 1<br>K = -1<br><b>tc: 68<\/b>","T = 1<br>C = -1<br>K = 1<br><b>tk: 83<\/b>","T = 1<br>C = 1<br>K = 1<br><b>tck: 80<\/b>"],"hoverinfo":"text","marker":{"size":9,"color":"#c46a00","line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":360,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"T","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"C","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"K","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"legend":{"orientation":"h","y":-0.02},"hovermode":"closest","showlegend":true},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false,"modeBarButtonsToRemove":["toImage"]},"data":[{"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[-1,-1,-1,-1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"T = − (160 °C)","text":["(1): 60","c: 54","k: 52","ck: 45"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["T = -1<br>C = -1<br>K = -1<br><b>(1): 60<\/b>","T = -1<br>C = 1<br>K = -1<br><b>c: 54<\/b>","T = -1<br>C = -1<br>K = 1<br><b>k: 52<\/b>","T = -1<br>C = 1<br>K = 1<br><b>ck: 45<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#1f6fb2","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null},{"x":[1,1,1,1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"T = + (180 °C)","text":["t: 72","tc: 68","tk: 83","tck: 80"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["T = 1<br>C = -1<br>K = -1<br><b>t: 72<\/b>","T = 1<br>C = 1<br>K = -1<br><b>tc: 68<\/b>","T = 1<br>C = -1<br>K = 1<br><b>tk: 83<\/b>","T = 1<br>C = 1<br>K = 1<br><b>tck: 80<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#c46a00","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(44,160,44,1)"},"error_x":{"color":"rgba(44,160,44,1)"},"line":{"color":"rgba(44,160,44,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c6-piloto3d-T)O efeito da temperatura na planta piloto em três dimensões: a face T = + (180 °C) contra a face T = − (160 °C), com a média de cada vértice.</p>
</div>

#### Concentração, em 3D

Gire até ver a face **C = +** (laranja, em cima) contra a face **C = −** (azul, embaixo). Efeito $C =$ -5,00: subir a concentração **reduz** a produção. Confira que as 4 diferenças verticais (azul → laranja) são todas negativas e parecidas: -6, -4, -7, -3 — sem interação com C.

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-3c5b6fda1cfe20d700cd" style="width:80%;height:360px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-3c5b6fda1cfe20d700cd">{"x":{"visdat":{"1be1b5e05e552":["function () ","plotlyVisDat"]},"cur_data":"1be1b5e05e552","attrs":{"1be1b5e05e552":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b5e05e552.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,-1,1],"y":[-1,-1,-1,-1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"C = − (20%)","text":["(1): 60","t: 72","k: 52","tk: 83"],"textposition":"top center","textfont":{"size":13},"hovertext":["T = -1<br>C = -1<br>K = -1<br><b>(1): 60<\/b>","T = 1<br>C = -1<br>K = -1<br><b>t: 72<\/b>","T = -1<br>C = -1<br>K = 1<br><b>k: 52<\/b>","T = 1<br>C = -1<br>K = 1<br><b>tk: 83<\/b>"],"hoverinfo":"text","marker":{"size":9,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true},"1be1b5e05e552.2":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,-1,1],"y":[1,1,1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"C = + (40%)","text":["c: 54","tc: 68","ck: 45","tck: 80"],"textposition":"top center","textfont":{"size":13},"hovertext":["T = -1<br>C = 1<br>K = -1<br><b>c: 54<\/b>","T = 1<br>C = 1<br>K = -1<br><b>tc: 68<\/b>","T = -1<br>C = 1<br>K = 1<br><b>ck: 45<\/b>","T = 1<br>C = 1<br>K = 1<br><b>tck: 80<\/b>"],"hoverinfo":"text","marker":{"size":9,"color":"#c46a00","line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":360,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"T","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"C","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"K","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"legend":{"orientation":"h","y":-0.02},"hovermode":"closest","showlegend":true},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false,"modeBarButtonsToRemove":["toImage"]},"data":[{"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[-1,1,-1,1],"y":[-1,-1,-1,-1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"C = − (20%)","text":["(1): 60","t: 72","k: 52","tk: 83"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["T = -1<br>C = -1<br>K = -1<br><b>(1): 60<\/b>","T = 1<br>C = -1<br>K = -1<br><b>t: 72<\/b>","T = -1<br>C = -1<br>K = 1<br><b>k: 52<\/b>","T = 1<br>C = -1<br>K = 1<br><b>tk: 83<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#1f6fb2","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null},{"x":[-1,1,-1,1],"y":[1,1,1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"C = + (40%)","text":["c: 54","tc: 68","ck: 45","tck: 80"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["T = -1<br>C = 1<br>K = -1<br><b>c: 54<\/b>","T = 1<br>C = 1<br>K = -1<br><b>tc: 68<\/b>","T = -1<br>C = 1<br>K = 1<br><b>ck: 45<\/b>","T = 1<br>C = 1<br>K = 1<br><b>tck: 80<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#c46a00","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(44,160,44,1)"},"error_x":{"color":"rgba(44,160,44,1)"},"line":{"color":"rgba(44,160,44,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c6-piloto3d-C)O efeito da concentração na planta piloto em três dimensões: a face C = + (40%) contra a face C = − (20%).</p>
</div>

#### Catalisador, em 3D

Face **K = +** (catalisador B, atrás) contra **K = −** (A, frente). Efeito $K =$ 1,50: quase nulo **em média**. Mas gire e compare as arestas da frente para trás: à esquerda (T = 160 °C) o catalisador B **piora** a produção (-8, -9); à direita (180 °C), **melhora** (11, 12).

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-69a0f8ec5ed28ec67e53" style="width:80%;height:360px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-69a0f8ec5ed28ec67e53">{"x":{"visdat":{"1be1b736aa503":["function () ","plotlyVisDat"]},"cur_data":"1be1b736aa503","attrs":{"1be1b736aa503":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b736aa503.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,-1,1],"y":[-1,-1,1,1],"z":[-1,-1,-1,-1],"type":"scatter3d","mode":"markers+text","name":"K = − (catalisador A)","text":["(1): 60","t: 72","c: 54","tc: 68"],"textposition":"top center","textfont":{"size":13},"hovertext":["T = -1<br>C = -1<br>K = -1<br><b>(1): 60<\/b>","T = 1<br>C = -1<br>K = -1<br><b>t: 72<\/b>","T = -1<br>C = 1<br>K = -1<br><b>c: 54<\/b>","T = 1<br>C = 1<br>K = -1<br><b>tc: 68<\/b>"],"hoverinfo":"text","marker":{"size":9,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true},"1be1b736aa503.2":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,-1,1],"y":[-1,-1,1,1],"z":[1,1,1,1],"type":"scatter3d","mode":"markers+text","name":"K = + (catalisador B)","text":["k: 52","tk: 83","ck: 45","tck: 80"],"textposition":"top center","textfont":{"size":13},"hovertext":["T = -1<br>C = -1<br>K = 1<br><b>k: 52<\/b>","T = 1<br>C = -1<br>K = 1<br><b>tk: 83<\/b>","T = -1<br>C = 1<br>K = 1<br><b>ck: 45<\/b>","T = 1<br>C = 1<br>K = 1<br><b>tck: 80<\/b>"],"hoverinfo":"text","marker":{"size":9,"color":"#c46a00","line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":360,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"T","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"C","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"K","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"legend":{"orientation":"h","y":-0.02},"hovermode":"closest","showlegend":true},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false,"modeBarButtonsToRemove":["toImage"]},"data":[{"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[-1,1,-1,1],"y":[-1,-1,1,1],"z":[-1,-1,-1,-1],"type":"scatter3d","mode":"markers+text","name":"K = − (catalisador A)","text":["(1): 60","t: 72","c: 54","tc: 68"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["T = -1<br>C = -1<br>K = -1<br><b>(1): 60<\/b>","T = 1<br>C = -1<br>K = -1<br><b>t: 72<\/b>","T = -1<br>C = 1<br>K = -1<br><b>c: 54<\/b>","T = 1<br>C = 1<br>K = -1<br><b>tc: 68<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#1f6fb2","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null},{"x":[-1,1,-1,1],"y":[-1,-1,1,1],"z":[1,1,1,1],"type":"scatter3d","mode":"markers+text","name":"K = + (catalisador B)","text":["k: 52","tk: 83","ck: 45","tck: 80"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["T = -1<br>C = -1<br>K = 1<br><b>k: 52<\/b>","T = 1<br>C = -1<br>K = 1<br><b>tk: 83<\/b>","T = -1<br>C = 1<br>K = 1<br><b>ck: 45<\/b>","T = 1<br>C = 1<br>K = 1<br><b>tck: 80<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#c46a00","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(44,160,44,1)"},"error_x":{"color":"rgba(44,160,44,1)"},"line":{"color":"rgba(44,160,44,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c6-piloto3d-K)O efeito do catalisador na planta piloto em três dimensões: a face K = + (catalisador B) contra a face K = − (catalisador A).</p>
</div>

#### Interação temperatura × catalisador

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-piloto-TK-quad-1.png" alt="As quatro médias de produção da planta piloto no quadrado temperatura × catalisador (médias sobre a concentração)." width="80%" />
<p class="caption">(\#fig:c6-piloto-TK-quad)As quatro médias de produção da planta piloto no quadrado temperatura × catalisador (médias sobre a concentração).</p>
</div>
<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-piloto-TK-plot-1.png" alt="Gráfico de perfil da interação temperatura × catalisador na planta piloto: subir a temperatura rende muito mais com o catalisador B do que com o A." width="80%" />
<p class="caption">(\#fig:c6-piloto-TK-plot)Gráfico de perfil da interação temperatura × catalisador na planta piloto: subir a temperatura rende muito mais com o catalisador B do que com o A.</p>
</div>

Com o catalisador A, subir a temperatura rende 13; com o B, rende 33. A interação é **metade da diferença** entre esses dois efeitos condicionais: $TK = (33 - 13)/2 =$ 10,00. As retas não são paralelas.

#### Interação TK, em 3D: os planos diagonais com dados

Olhe **ao longo do eixo C**: o retângulo laranja (T e K no mesmo nível: 60, 54, 83, 80) e o azul (opostos: 72, 68, 52, 45) viram as diagonais do quadrado T × K. $TK$ = média laranja − média azul $=$ 69,25 $-$ 59,25 $=$ 10,00.

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-784cec5c3ee29376ffee" style="width:80%;height:330px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-784cec5c3ee29376ffee">{"x":{"visdat":{"1be1bcf4dfb4":["function () ","plotlyVisDat"]},"cur_data":"1be1bcf4dfb4","attrs":{"1be1bcf4dfb4":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1bcf4dfb4.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[1,1,-1,-1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"TK = − (níveis opostos)","text":["t: 72","tc: 68","k: 52","ck: 45"],"textposition":"top center","textfont":{"size":13},"hovertext":["T = 1<br>C = -1<br>K = -1<br><b>t: 72<\/b>","T = 1<br>C = 1<br>K = -1<br><b>tc: 68<\/b>","T = -1<br>C = -1<br>K = 1<br><b>k: 52<\/b>","T = -1<br>C = 1<br>K = 1<br><b>ck: 45<\/b>"],"hoverinfo":"text","marker":{"size":9,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true},"1be1bcf4dfb4.2":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,-1,1,1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"TK = + (mesmo nível)","text":["(1): 60","c: 54","tk: 83","tck: 80"],"textposition":"top center","textfont":{"size":13},"hovertext":["T = -1<br>C = -1<br>K = -1<br><b>(1): 60<\/b>","T = -1<br>C = 1<br>K = -1<br><b>c: 54<\/b>","T = 1<br>C = -1<br>K = 1<br><b>tk: 83<\/b>","T = 1<br>C = 1<br>K = 1<br><b>tck: 80<\/b>"],"hoverinfo":"text","marker":{"size":9,"color":"#c46a00","line":{"color":"white","width":1}},"inherit":true},"1be1bcf4dfb4.3":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[1,1,null,1,-1,null,1,-1,null,-1,-1,null],"y":[-1,1,null,-1,-1,null,1,1,null,-1,1,null],"z":[-1,-1,null,-1,1,null,-1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#1f6fb2","width":5},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1bcf4dfb4.4":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,-1,null,-1,1,null,-1,1,null,1,1,null],"y":[-1,1,null,-1,-1,null,1,1,null,-1,1,null],"z":[-1,-1,null,-1,1,null,-1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#c46a00","width":5},"hoverinfo":"skip","showlegend":false,"inherit":true}},"layout":{"height":330,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"T","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"C","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"K","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"legend":{"orientation":"h","y":-0.02},"hovermode":"closest","showlegend":true},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false,"modeBarButtonsToRemove":["toImage"]},"data":[{"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[1,1,-1,-1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"TK = − (níveis opostos)","text":["t: 72","tc: 68","k: 52","ck: 45"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["T = 1<br>C = -1<br>K = -1<br><b>t: 72<\/b>","T = 1<br>C = 1<br>K = -1<br><b>tc: 68<\/b>","T = -1<br>C = -1<br>K = 1<br><b>k: 52<\/b>","T = -1<br>C = 1<br>K = 1<br><b>ck: 45<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#1f6fb2","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null},{"x":[-1,-1,1,1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"TK = + (mesmo nível)","text":["(1): 60","c: 54","tk: 83","tck: 80"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["T = -1<br>C = -1<br>K = -1<br><b>(1): 60<\/b>","T = -1<br>C = 1<br>K = -1<br><b>c: 54<\/b>","T = 1<br>C = -1<br>K = 1<br><b>tk: 83<\/b>","T = 1<br>C = 1<br>K = 1<br><b>tck: 80<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#c46a00","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(44,160,44,1)"},"error_x":{"color":"rgba(44,160,44,1)"},"line":{"color":"rgba(44,160,44,1)"},"frame":null},{"x":[1,1,null,1,-1,null,1,-1,null,-1,-1],"y":[-1,1,null,-1,-1,null,1,1,null,-1,1],"z":[-1,-1,null,-1,1,null,-1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#1f6fb2","width":5},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(214,39,40,1)","line":{"color":"rgba(214,39,40,1)"}},"error_y":{"color":"rgba(214,39,40,1)"},"error_x":{"color":"rgba(214,39,40,1)"},"frame":null},{"x":[-1,-1,null,-1,1,null,-1,1,null,1,1],"y":[-1,1,null,-1,-1,null,1,1,null,-1,1],"z":[-1,-1,null,-1,1,null,-1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#c46a00","width":5},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(148,103,189,1)","line":{"color":"rgba(148,103,189,1)"}},"error_y":{"color":"rgba(148,103,189,1)"},"error_x":{"color":"rgba(148,103,189,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c6-piloto3d-TK)A interação TK na planta piloto em três dimensões: os vértices com T e K no mesmo nível contra os com níveis opostos, os dois planos diagonais com as médias observadas.</p>
</div>

#### A interação tripla TCK no piloto

$TCK$ pergunta: a interação $TK$ é a mesma nos dois níveis de concentração?



- Com $C-$: $TK \mid C_- = \frac12[(83-52) - (72-60)] =$ 9,50.
- Com $C+$: $TK \mid C_+ = \frac12[(80-45) - (68-54)] =$ 10,50.
- $TCK = \frac12(10,50 - 9,50) =$ 0,50.

Pelos tetraedros: $TCK = \frac{t + c + k + tck}{4} - \frac{(1) + tc + tk + ck}{4} = \frac{72+54+52+80}{4} - \frac{60+68+83+45}{4} =$ 0,50.

A interação $TK$ praticamente **não muda** com a concentração: a tripla é desprezível. É o padrão mais comum — e é por isso que se escolhe a tripla (ou a de ordem mais alta) para sacrificar num bloco.

#### Todos os efeitos de uma vez: tabela de sinais × médias

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Trat </th>
   <th style="text-align:center;"> I </th>
   <th style="text-align:center;"> T </th>
   <th style="text-align:center;"> C </th>
   <th style="text-align:center;"> TC </th>
   <th style="text-align:center;"> K </th>
   <th style="text-align:center;"> TK </th>
   <th style="text-align:center;"> CK </th>
   <th style="text-align:center;"> TCK </th>
   <th style="text-align:center;"> Média (g) </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> (1) </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;font-weight: bold;"> 60 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> t </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;font-weight: bold;"> 72 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> c </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;font-weight: bold;"> 54 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> tc </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;font-weight: bold;"> 68 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> k </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;font-weight: bold;"> 52 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> tk </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;font-weight: bold;"> 83 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> ck </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;font-weight: bold;"> 45 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> tck </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;font-weight: bold;"> 80 </td>
  </tr>
  <tr>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> <b>Contraste</b> </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 514 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 92 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> -20 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 6 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 6 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 40 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 0 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 2 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;font-weight: bold;">  </td>
  </tr>
  <tr>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> <b>Divisor</b> </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 8 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 4 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 4 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 4 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 4 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 4 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 4 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 4 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;font-weight: bold;">  </td>
  </tr>
  <tr>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> <b>Efeito</b> </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 64,25 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 23,00 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> -5,00 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 1,50 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 1,50 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 10,00 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 0,00 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;"> 0,50 </td>
   <td style="text-align:center;background-color: rgba(243, 244, 246, 1) !important;font-weight: bold;">  </td>
  </tr>
</tbody>
</table>

Cada coluna: multiplica-se o sinal pela média, soma-se (contraste) e divide-se por $2^{k-1} = 4$ (por $2^k = 8$ na coluna $I$, que dá a média geral). Sete efeitos com **uma** tabela.

#### O algoritmo de Yates (1937)

Atalho para obter **todos** os contrastes com somas e diferenças. Respostas (médias ou totais) na **ordem padrão**; repita $k$ vezes:

- **metade de cima** da nova coluna = somas dos pares consecutivos $(y_1+y_2), (y_3+y_4), \dots$
- **metade de baixo** = diferenças (segundo menos primeiro) dos mesmos pares $(y_2-y_1), (y_4-y_3), \dots$



<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Trat </th>
   <th style="text-align:center;"> y </th>
   <th style="text-align:center;"> (1) </th>
   <th style="text-align:center;"> (2) </th>
   <th style="text-align:center;"> (3) </th>
   <th style="text-align:center;"> Efeito </th>
   <th style="text-align:center;"> ÷ </th>
   <th style="text-align:center;"> Estimativa </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> (1) </td>
   <td style="text-align:center;"> 60 </td>
   <td style="text-align:center;"> 132 </td>
   <td style="text-align:center;"> 254 </td>
   <td style="text-align:center;font-weight: bold;"> 514 </td>
   <td style="text-align:center;"> I </td>
   <td style="text-align:center;"> 8 </td>
   <td style="text-align:center;"> 64,25 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> t </td>
   <td style="text-align:center;"> 72 </td>
   <td style="text-align:center;"> 122 </td>
   <td style="text-align:center;"> 260 </td>
   <td style="text-align:center;font-weight: bold;"> 92 </td>
   <td style="text-align:center;"> T </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 23,00 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> c </td>
   <td style="text-align:center;"> 54 </td>
   <td style="text-align:center;"> 135 </td>
   <td style="text-align:center;"> 26 </td>
   <td style="text-align:center;font-weight: bold;"> -20 </td>
   <td style="text-align:center;"> C </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> -5,00 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> tc </td>
   <td style="text-align:center;"> 68 </td>
   <td style="text-align:center;"> 125 </td>
   <td style="text-align:center;"> 66 </td>
   <td style="text-align:center;font-weight: bold;"> 6 </td>
   <td style="text-align:center;"> TC </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 1,50 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> k </td>
   <td style="text-align:center;"> 52 </td>
   <td style="text-align:center;"> 12 </td>
   <td style="text-align:center;"> -10 </td>
   <td style="text-align:center;font-weight: bold;"> 6 </td>
   <td style="text-align:center;"> K </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 1,50 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> tk </td>
   <td style="text-align:center;"> 83 </td>
   <td style="text-align:center;"> 14 </td>
   <td style="text-align:center;"> -10 </td>
   <td style="text-align:center;font-weight: bold;"> 40 </td>
   <td style="text-align:center;"> TK </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 10,00 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> ck </td>
   <td style="text-align:center;"> 45 </td>
   <td style="text-align:center;"> 31 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;font-weight: bold;"> 0 </td>
   <td style="text-align:center;"> CK </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 0,00 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> tck </td>
   <td style="text-align:center;"> 80 </td>
   <td style="text-align:center;"> 35 </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;font-weight: bold;"> 2 </td>
   <td style="text-align:center;"> TCK </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 0,50 </td>
  </tr>
</tbody>
</table>
Depois de $k = 3$ passadas, a coluna (3) traz os **contrastes**, já na ordem padrão dos efeitos ($I, T, C, TC, K, \dots$).

**Por que funciona:** cada passada aplica a matriz $\begin{bmatrix}1 & 1\\-1 & 1\end{bmatrix}$ a um fator; $k$ passadas aplicam o produto de Kronecker dessas matrizes, que é exatamente $\mathbf X'$ (a tabela de sinais transposta).

#### Yates conferido com `lm()`


``` r
ef_yates <- yt[[4]][-1] / 4                       # contrastes / 2^(k-1)
ef_lm    <- 2 * coef(lm(y ~ T * C * K, data = piloto_longo))[-1]   # efeito = 2 * beta
round(cbind(Yates = ef_yates, lm = ef_lm, `Tabela de sinais` = ef_pil[-1]), 3)
```

```
##       Yates   lm Tabela de sinais
## T      23.0 23.0             23.0
## C      -5.0 -5.0             -5.0
## K       1.5  1.5              1.5
## T:C     1.5  1.5              1.5
## T:K    10.0 10.0             10.0
## C:K     0.0  0.0              0.0
## T:C:K   0.5  0.5              0.5
```

Três contas, o mesmo número: o "algoritmo de Yates" e a tabela de sinais **são** mínimos quadrados com $\mathbf X'\mathbf X$ diagonal, não regras à parte. (Note que `lm()` ordena os termos de outra forma: $T, C, K, TC, TK, CK, TCK$; os rótulos das linhas são os de Yates.)

#### Como se fazia no papel

Antes do computador, a planilha do piloto e a tabela de sinais eram montadas à mão — é a mesma conta das seções anteriores, em formato de formulário:

<div class="figure" style="text-align: center">
<img src="../Aulas2026/assets/images/dadosyates.png" alt="Uma tabela de dados no formato usado para o algoritmo de Yates feito à mão." width="80%" />
<p class="caption">(\#fig:c6-yates-tabela-classica-img)Uma tabela de dados no formato usado para o algoritmo de Yates feito à mão.</p>
</div>
<div class="figure" style="text-align: center">
<img src="../Aulas2026/assets/images/yatesout.png" alt="O algoritmo de Yates em formulário: as colunas de somas e diferenças sucessivas levam dos totais de tratamento aos contrastes de cada efeito." width="100%" />
<p class="caption">(\#fig:c6-yates-sinais-img)O algoritmo de Yates em formulário: as colunas de somas e diferenças sucessivas levam dos totais de tratamento aos contrastes de cada efeito.</p>
</div>

Cada coluna ($T, C, K, T{\times}C, \dots, T{\times}C{\times}K$) é um vetor $\mathbf x_j$ de sinais $\pm1$, multiplicado pela produção média e somado.

#### Variância do erro com repetições

Com $n_i$ repetições do tratamento $i$, a variância **dentro** do tratamento, $S_i^2$, tem $\nu_i = n_i - 1$ gl. Combinando os $g$ tratamentos:

$$S^2 = \frac{\nu_1S_1^2 + \dots + \nu_gS_g^2}{\nu_1 + \dots + \nu_g}.$$

Com **duas** repetições, $S_i^2 = d_i^2/2$ (onde $d_i$ é a diferença entre as duas) e $\nu_i = 1$:

$$S^2 = \frac{\sum_{i=1}^{g} d_i^2}{2g}, \qquad g \text{ gl}.$$

No piloto, as diferenças são 2, -4, 8, -2, 4, 4, -2, 2: $\sum d_i^2 =$ 128 e $S^2 = \sum d_i^2/16 =$ 8,00, com 8 gl ($S \approx$ 2,83 g).

Isso é **erro puro**: só usa a discordância entre repetições do **mesmo** tratamento, e não depende de nenhuma hipótese sobre quais efeitos são nulos.

#### Erro-padrão (EP) dos efeitos e distribuição de referência

Cada efeito é a diferença de duas médias de 8 observações:

$$\widehat{\text{Var}}(\text{efeito}) = \Big(\frac18 + \frac18\Big)S^2 = 2,00, \qquad \widehat{\text{EP}} = 1,41.$$

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Efeito </th>
   <th style="text-align:center;"> Estimativa ± EP </th>
   <th style="text-align:center;"> t </th>
   <th style="text-align:center;"> p </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> T </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 23,00 ± 1,41 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 16,26 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> &lt; 0,001 </td>
  </tr>
  <tr>
   <td style="text-align:left;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> C </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> -5,00 ± 1,41 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> -3,54 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 0,008 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> TC </td>
   <td style="text-align:center;"> 1,50 ± 1,41 </td>
   <td style="text-align:center;"> 1,06 </td>
   <td style="text-align:center;"> 0,320 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> K </td>
   <td style="text-align:center;"> 1,50 ± 1,41 </td>
   <td style="text-align:center;"> 1,06 </td>
   <td style="text-align:center;"> 0,320 </td>
  </tr>
  <tr>
   <td style="text-align:left;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> TK </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 10,00 ± 1,41 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 7,07 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> &lt; 0,001 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> CK </td>
   <td style="text-align:center;"> 0,00 ± 1,41 </td>
   <td style="text-align:center;"> 0,00 </td>
   <td style="text-align:center;"> 1,000 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> TCK </td>
   <td style="text-align:center;"> 0,50 ± 1,41 </td>
   <td style="text-align:center;"> 0,35 </td>
   <td style="text-align:center;"> 0,733 </td>
  </tr>
</tbody>
</table>

Sob erros normais, independentes e identicamente distribuídos (NIID), efeito/EP $\sim t_8$. Com $t_{0{,}975;\,8} =$ 2,306, é "real" ao nível de 5% todo efeito com $|\text{efeito}| >$ 2,306 $\times$ 1,41 $=$ 3,26 (em laranja: $T$, $C$ e $TK$).

#### Os efeitos contra a distribuição de referência

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-piloto-ref-1.png" alt="Os sete efeitos estimados da planta piloto contra a distribuição de referência de um efeito nulo (t com 8 graus de liberdade escalado pelo erro-padrão do efeito)." width="80%" />
<p class="caption">(\#fig:c6-piloto-ref)Os sete efeitos estimados da planta piloto contra a distribuição de referência de um efeito nulo (t com 8 graus de liberdade escalado pelo erro-padrão do efeito).</p>
</div>

A curva é o que se esperaria ver de um efeito **nulo** (só ruído). $K$, $TC$, $CK$ e $TCK$ caem no meio dela; $C$ fica na cauda; $T$ e $TK$ estão muito além de qualquer valor plausível sob ruído.

#### Conclusões do piloto

1. **Concentração:** subir de 20% para 40% **reduz** a produção em cerca de 5,0 g, e não há evidência de que isso dependa de T ou K ($TC$ e $CK$ pequenos).
2. **Temperatura e catalisador não podem ser lidos separadamente** ($TK =$ 10,00): com o catalisador A, subir de 160 para 180 °C rende 13 g; com o B, rende 33 g. O "efeito de K" (1,50) é quase nulo **em média** porque o catalisador B piora a 160 °C e melhora a 180 °C.
3. **Regra de interpretação:** um efeito principal só se interpreta isoladamente se não houver interação envolvendo o fator. Havendo, lê-se o efeito **condicional** (tabela de dupla entrada ou gráfico de interação).

O que **permite** afirmar: efeitos causais **na região estudada** (160–180 °C, 20–40%, catalisadores A e B), graças ao sorteio. O que **não** permite: extrapolar para 200 °C, nem dizer se o efeito da temperatura é linear entre 160 e 180 °C (dois níveis não veem curvatura).

### O $2^k$ replicado: diagrama de Hasse e ANOVA {#hasse-2k}

#### Diagrama de Hasse do $2^3$ com repetições

<div class="figure" style="text-align: center">
<img src="figuras/hasse/c6-13-piloto.svg" alt="Diagrama de Hasse do fatorial 2³ com r = 2 repetições (N = 16): cada efeito principal e cada interação com 1 grau de liberdade e 8 graus de liberdade de erro puro." width="100%" />
<p class="caption">(\#fig:c6-hasse-piloto)Diagrama de Hasse do fatorial 2³ com r = 2 repetições (N = 16): cada efeito principal e cada interação com 1 grau de liberdade e 8 graus de liberdade de erro puro.</p>
</div>
Cada nó é uma **partição** das 16 corridas; a cor diz o papel do termo (legenda embaixo). Uma linha liga um termo a outro que o **refina**.

gl = classes menos os gl de **todos** os termos acima:

- efeito principal: $2-1=1$;
- dupla: $4-1-1-1=1$;
- tripla: $8-7=1$;
- erro (corrida): $16-8=8$.

Soma: $1+3+3+1+8=16=N$. Os 8 gl do erro são os mesmos 8 gl de $S^2$ calculado pelas duplicatas.

#### ANOVA do $2^k$ replicado, em geral

Na tabela, QM é o quadrado médio (SQ dividida pelos gl).

| Fonte | gl | SQ | Esperança do QM |
|---|---|---|---|
| cada efeito principal | 1 | $N\,\text{efeito}^2/4$ | $\sigma^2 + N\beta_j^2$ |
| cada interação (de ordem 2 a $k$) | 1 | $N\,\text{efeito}^2/4$ | $\sigma^2 + N\beta_{jl\dots}^2$ |
| Erro puro | $2^k(r-1)$ | $\sum_i\sum_t (y_{it} - \bar y_{i\cdot})^2$ | $\sigma^2$ |
| Total | $N-1$ | | |

QM = quadrado médio. São $2^k - 1$ linhas de efeitos, cada uma um **teste** $F_{1,\,2^k(r-1)}$ de uma pergunta binária — equivalente ao teste $t$ da distribuição de referência acima ($F = t^2$).


``` r
anova(fit_pil)
```

```
## Analysis of Variance Table
## 
## Response: y
##           Df Sum Sq Mean Sq F value    Pr(>F)    
## T          1   2116    2116 264.500 2.055e-07 ***
## C          1    100     100  12.500  0.007670 ** 
## K          1      9       9   1.125  0.319813    
## T:C        1      9       9   1.125  0.319813    
## T:K        1    400     400  50.000  0.000105 ***
## C:K        1      0       0   0.000  1.000000    
## T:C:K      1      1       1   0.125  0.732810    
## Residuals  8     64       8                      
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

## Análise de um fatorial $2^k$ não replicado {#nao-replicado}

Sem repetição, não há graus de liberdade sobrando para estimar $\sigma^2$ diretamente — o modelo
saturado (todos os $2^k - 1$ efeitos) consome todos os graus de liberdade disponíveis, e não
sobra um "erro puro" para comparar. A saída clássica [@daniel1959use; @boxhunterhunter2005]
explora um fato empírico: **a maioria dos efeitos de ordem alta é, de fato, próxima de zero**
(o chamado *princípio da esparsidade dos efeitos*), então os efeitos verdadeiramente nulos se
comportam como ruído aproximadamente normal em torno de zero, enquanto os poucos efeitos reais se
destacam como discrepantes dessa distribuição.

### Gráfico de probabilidade normal (half-normal plot)

O dispositivo gráfico proposto por Daniel [-@daniel1959use] para essa situação é simples e eficaz:
se ordenarmos os $2^k - 1$ efeitos estimados por valor absoluto e os colocarmos contra os
quantis teóricos de uma normal-meio (half-normal, já que só nos importa a magnitude), os efeitos
nulos devem cair aproximadamente sobre uma reta que passa pela origem; efeitos reais se afastam
dela, tipicamente no canto superior direito do gráfico.

### Gráfico de Pareto dos efeitos

Uma alternativa mais direta é ordenar as magnitudes dos efeitos do maior para o menor em um
gráfico de barras — o "gráfico de Pareto dos efeitos" — sobrepondo uma linha de referência
(a margem de erro de Lenth, descrita a seguir) para separar visualmente o que é "grande demais
para ser ruído" do que não é.

### Margem de erro pelo método de Lenth

O método de Lenth [-@lenth1989quick] fornece uma margem de erro formal sem exigir repetição,
usando a **mediana** dos efeitos como uma estimativa robusta de escala (pouco sensível aos
próprios efeitos grandes que queremos detectar). O resultado é o pseudo erro-padrão (PSE, *pseudo standard error*):

$$
s_0 = 1{,}5 \cdot \text{mediana}_i |c_i|, \qquad
\text{PSE} = 1{,}5 \cdot \text{mediana}_{\{i:\, |c_i| < 2{,}5 s_0\}} |c_i|,
$$

onde $c_i$ percorre os $m = 2^k - 1$ efeitos estimados. O primeiro passo ($s_0$) dá uma
estimativa inicial e grosseira de escala; o segundo passo refina essa estimativa — batizada de
**erro-padrão pseudo** (PSE) — usando só os efeitos que já parecem "pequenos" segundo $s_0$,
descartando os candidatos a efeito real. A margem de erro (ME) usa esse PSE como se fosse um
erro-padrão comum, com $d = m/3$ graus de liberdade (uma aproximação heurística validada por
simulação no artigo original):

$$
\text{ME} = t_{0{,}975;\, d} \cdot \text{PSE}.
$$

Um efeito é declarado "grande" se $|c_i| > \text{ME}$.

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — método de Lenth, half-normal e Pareto em uma
única repetição do 2⁴</div>
```


``` r
# Simulando o cenário mais comum: apenas UMA repetição por tratamento
rep_unica <- biodiesel %>%
  distinct(Relacion, Catalizador, Temperatura, Agente, .keep_all = TRUE)

modelo_saturado <- lm(Rendimiento ~ Relacion * Catalizador * Temperatura * Agente,
                       data = rep_unica)
efeitos <- 2 * coef(modelo_saturado)[-1]   # exclui o intercepto
efeitos <- sort(efeitos, decreasing = TRUE)

# --- Método de Lenth ---
s0  <- 1.5 * median(abs(efeitos))
pse <- 1.5 * median(abs(efeitos)[abs(efeitos) < 2.5 * s0])
m   <- length(efeitos)
d   <- m / 3
me  <- qt(0.975, d) * pse

cat("PSE =", round(pse, 3), " | graus de liberdade efetivos =", d,
    " | margem de erro (ME) =", round(me, 3), "\n")
```

```
## PSE = 2.588  | graus de liberdade efetivos = 5  | margem de erro (ME) = 6.651
```

``` r
efeitos[abs(efeitos) > me]
```

```
## Relacion:Catalizador:Temperatura 
##                           8.2875
```

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/biodiesel-halfnormal-1.png" alt="Gráfico meio-normal (half-normal) dos 15 efeitos do 2⁴ do biodiesel sem repetição: valor absoluto de cada efeito contra o quantil teórico da meia-normal. Efeitos que são só ruído se alinham perto da origem; em vermelho, o efeito acima da margem de erro de Lenth, que se destaca da reta dos demais." width="80%" />
<p class="caption">(\#fig:biodiesel-halfnormal)Gráfico meio-normal (half-normal) dos 15 efeitos do 2⁴ do biodiesel sem repetição: valor absoluto de cada efeito contra o quantil teórico da meia-normal. Efeitos que são só ruído se alinham perto da origem; em vermelho, o efeito acima da margem de erro de Lenth, que se destaca da reta dos demais.</p>
</div>

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/biodiesel-pareto-1.png" alt="Gráfico de Pareto dos mesmos 15 efeitos, em ordem de valor absoluto, com a margem de erro (ME) de Lenth tracejada. Só uma barra ultrapassa a ME; a segunda maior fica abaixo de metade dela." width="80%" />
<p class="caption">(\#fig:biodiesel-pareto)Gráfico de Pareto dos mesmos 15 efeitos, em ordem de valor absoluto, com a margem de erro (ME) de Lenth tracejada. Só uma barra ultrapassa a ME; a segunda maior fica abaixo de metade dela.</p>
</div>

O gráfico de Pareto mostra a mesma informação do half-normal em outra forma: uma única barra
ultrapassa a linha tracejada da margem de erro de Lenth. A segunda maior barra (a interação de
quarta ordem razão:catalisador:temperatura:agente, $|c|\approx3{,}0$) já fica a menos da metade da
margem de erro ($\text{ME}\approx6{,}7$) — um contraste nítido que deixa claro, visualmente, por
que só um efeito é sinalizado como "grande demais para ser ruído".

Com uma única repetição, o único efeito que ultrapassa a margem de erro de Lenth é a **interação
tripla razão:catalisador:temperatura** — que é, coincidentemente, o efeito de maior magnitude
também na análise completa com duas repetições da Seção \@ref(fatoriais-2k). O método acerta o
efeito dominante, mas — de forma esperada e didaticamente importante — é conservador demais para
sinalizar os outros quatro efeitos moderados que a repetição completa havia revelado como
estatisticamente significativos. Esse é o preço de dispensar a repetição: ganha-se em economia de
corridas, perde-se em poder para detectar efeitos de magnitude intermediária.

```{=html}
<div class="caixa-discussao">
<strong>Para discutir</strong>
<ol>
<li>Por que a mediana, e não o desvio-padrão amostral, é a escolha certa para estimar a escala
dos efeitos no método de Lenth? O que aconteceria se um dos poucos efeitos realmente grandes
entrasse no cálculo de $s_0$ sem qualquer proteção?</li>
<li>Se um fatorial $2^5$ não replicado (31 efeitos) tivesse, por acaso, um único efeito
verdadeiramente grande e os outros 30 exatamente nulos, o que você esperaria ver no gráfico de
probabilidade normal? E se dois terços dos 31 efeitos fossem moderadamente grandes?</li>
</ol>
</div>
```

### Sem repetição: esparsidade, Daniel e Lenth {#esparsidade}

#### Sem repetição: por que não há erro puro

Com $r=1$, há $N = 2^k$ observações e $2^k$ parâmetros ($\beta_0$ e $2^k-1$ efeitos): o modelo completo **interpola** os dados.




``` r
fit_sat <- lm(y ~ T * C * K, data = uma_rep)   # só a repetição I do piloto
c(gl_residuo = fit_sat$df.residual, SQ_residuo = sum(resid(fit_sat)^2))
```

```
## gl_residuo SQ_residuo 
##          0          0
```

``` r
summary(fit_sat)$coefficients[1:3, ]           # erro-padrão: NaN
```

```
##             Estimate Std. Error t value Pr(>|t|)
## (Intercept)    63.50        NaN     NaN      NaN
## T              12.25        NaN     NaN      NaN
## C              -2.50        NaN     NaN      NaN
```

Zero gl de resíduo: **não há como estimar** $\sigma^2$ dentro do modelo. As saídas possíveis:

1. **Agrupar** interações de ordem alta no erro (supondo que são nulas — perigoso: ver o biodiesel).
2. **Gráfico meio-normal** (Daniel, 1959): deixa os efeitos nulos formarem a referência.
3. **Método de Lenth** (1989): um "erro-padrão" robusto calculado dos próprios efeitos.
4. **Pontos centrais**: repetições baratas que dão erro puro (e testam curvatura).

#### O princípio da esparsidade dos efeitos

As saídas 1–3 se apoiam em três regularidades empíricas (Box, Hunter & Hunter, 2005; Wu & Hamada, 2009):

- **Esparsidade:** só uma minoria dos $2^k - 1$ efeitos é grande; a maioria é ruído.
- **Hierarquia:** efeitos principais tendem a ser maiores que interações duplas, que tendem a ser maiores que triplas.
- **Hereditariedade:** uma interação grande costuma envolver fatores com efeito principal grande.

Se os efeitos nulos são a **maioria**, eles próprios servem de amostra do ruído: sob $H_0$, cada efeito é $N(0,\ 4\sigma^2/N)$ e, pela ortogonalidade, **independentes**. Os efeitos nulos se comportam como uma amostra normal de média zero; os efeitos reais aparecem como **discrepantes** dessa amostra.

São hipóteses, não teoremas: o biodiesel adiante tem uma interação **tripla** dominante — uma violação da hierarquia que custa caro a quem agrupa as triplas no erro.

#### Gráfico meio-normal (Daniel, 1959)

Ordene os $m = 2^k - 1$ efeitos pelo valor **absoluto**, $|e|_{(1)} \le \dots \le |e|_{(m)}$, e plote contra os quantis da distribuição meio-normal:

$$q_i = \Phi^{-1}\Big(0{,}5 + 0{,}5\cdot\frac{i - 0{,}5}{m}\Big), \qquad i = 1, \dots, m.$$

- Se $e \sim N(0, \tau^2)$, então $|e|$ é meio-normal com escala $\tau$: os pontos caem numa **reta pela origem** com inclinação $\tau = 2\sigma/\sqrt N$.
- Efeitos **reais** saem da reta **para cima**, no canto direito.
- Por que o valor absoluto: o sinal de um efeito depende de qual nível se chamou de "+", que é arbitrário; o absoluto dobra a resolução da cauda.

O gráfico de **Pareto** mostra o mesmo ranking como barras, com a margem de erro de Lenth como linha de corte.

#### Margem de erro de Lenth

Lenth (1989) estima o EP dos efeitos com uma **mediana**, que os poucos efeitos grandes não conseguem inflar:

$$s_0 = 1{,}5\cdot\text{med}_i|e_i|, \qquad \text{PSE} = 1{,}5\cdot\underset{\{i:\ |e_i| < 2{,}5\,s_0\}}{\text{med}}|e_i|.$$

PSE = pseudo erro-padrão (*pseudo standard error*). O $1{,}5$ vem de: para $e \sim N(0,\tau^2)$, $\text{med}|e| = 0{,}6745\,\tau$, e $1/0{,}6745 \approx 1{,}5$. O segundo passo descarta os efeitos suspeitos de serem reais ($> 2{,}5\,s_0$) e recalcula. Com ele saem a margem de erro (ME), para cada efeito isolado, e a margem de erro simultânea (SME), que controla o erro para todos os efeitos de uma vez:

$$\text{ME} = t_{0{,}975;\,d}\cdot\text{PSE}, \qquad \text{SME} = t_{\gamma;\,d}\cdot\text{PSE}, \qquad d = \frac m3, \quad \gamma = \frac{1 + 0{,}95^{1/m}}{2}.$$

- **ME** (margem de erro): controla o erro tipo I de **cada** efeito.
- **SME** (margem de erro simultânea): controla a chance de **algum** dos $m$ efeitos nulos passar do limite (correção tipo Šidák).
- $|e_i| > \text{SME}$: ativo com segurança; entre ME e SME: "possivelmente ativo".

## Confusão em $2^k$: designação de tratamentos a blocos {#confusao-2k}

Fatoriais $2^k$ crescem rápido: um $2^6$ já tem 64 tratamentos. Se uma única unidade de bloqueio
(um lote de matéria-prima, um turno de operação, um dia) só comporta metade das corridas, o
fatorial completo precisa ser dividido em blocos — e queremos que a divisão **não contamine** os
efeitos que nos interessam. A técnica de **confusão** (do inglês *confounding*) escolhe
deliberadamente um efeito de interação — normalmente de ordem alta, o que consideramos menos
provável de ser grande e mais fácil de "sacrificar" — para ficar indistinguível do efeito de
bloco.

### Esquema de designação: o contraste definidor

Para dividir um $2^k$ em 2 blocos de $2^{k-1}$ corridas, escolhemos um efeito — o **contraste
definidor** — e calculamos seu sinal (produto dos níveis codificados $\pm1$ dos fatores
envolvidos) para cada tratamento. Tratamentos com sinal $+1$ vão para um bloco; com sinal $-1$,
para o outro.

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — confundindo ABCD com o bloco no 2⁴ do biodiesel
(construção didática)</div>
```


``` r
# Suponha que as 16 combinações do 2^4 só coubessem em 2 lotes de solvente (bloco),
# de 8 corridas cada, e que quiséssemos "sacrificar" a interação de quarta ordem ABCD.
# rep_unica já está na codificação numérica -1/+1 (seção "Ortogonalidade da matriz de desenho"), então o
# sinal de ABCD é só o produto direto das quatro colunas.
combinacoes <- rep_unica %>%
  mutate(ABCD = Relacion * Catalizador * Temperatura * Agente,
         bloco = if_else(ABCD > 0, "Bloco 1", "Bloco 2"))

count(combinacoes, bloco)
```

```
## # A tibble: 2 × 2
##   bloco       n
##   <chr>   <int>
## 1 Bloco 1     8
## 2 Bloco 2     8
```

Como o sinal de $ABCD$ é constante *dentro* de cada bloco e varia *entre* blocos, a diferença
entre as médias dos dois blocos é algebricamente idêntica à estimativa do efeito $ABCD$ — os dois
ficam **totalmente confundidos**: é impossível, a partir dos dados, separar "efeito do lote de
solvente" de "interação de quarta ordem entre os quatro fatores". Isso é aceitável precisamente
porque escolhemos confundir um efeito que, a priori, julgamos pouco provável de ser grande (efeitos
de ordem 3 ou 4 raramente dominam, pelo princípio da esparsidade da Seção \@ref(nao-replicado)) —
mas seria um erro grave confundir um efeito principal ou uma interação dupla dessa forma.

### Confusão como colinearidade em $\mathbf{X}$ {#confusao-projecao}

A Seção \@ref(ortogonalidade-2k) mostrou que a força do $2^k$ vem de $\mathbf{X}'\mathbf{X}$ ser
diagonal — cada efeito, incluindo $ABCD$, ocupa sua própria coluna, ortogonal a todas as outras.
Confundir $ABCD$ com o bloco é, em termos exatamente matriciais, **construir a coluna de bloco
$\mathbf{x}_{bloco}$ para ser idêntica à coluna $\mathbf{x}_{ABCD}$** (a menos de uma
reescala/sinal): ambas separam as mesmas 8 corridas do mesmo lado. O efeito é que, se
tentássemos colocar as duas colunas simultaneamente na matriz de desenho, $\mathbf{X}$ deixaria de
ter posto coluna completo — exatamente a situação de deficiência de posto do Capítulo 2 (Seção
\@ref(estimabilidade)) — e $(\mathbf{X}'\mathbf{X})^{-1}$ deixaria de existir.

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — a colinearidade exata entre bloco e ABCD</div>
```


``` r
combinacoes <- combinacoes %>%
  mutate(bloco_num = if_else(bloco == "Bloco 1", 1, -1))

# A coluna de bloco é, literalmente, a coluna ABCD (correlação perfeita)
cor(combinacoes$ABCD, combinacoes$bloco_num)
```

```
## [1] 1
```

``` r
# Ao incluir as duas no mesmo modelo, R %>% lm() detecta a colinearidade exata
# e descarta uma delas, reportando coeficiente NA:
dados_conf <- rep_unica %>% bind_cols(bloco = factor(combinacoes$bloco))
mod_confundido <- lm(Rendimiento ~ Relacion * Catalizador * Temperatura * Agente + bloco,
                      data = dados_conf)
coef(mod_confundido)[c("blocoBloco 2", "Relacion:Catalizador:Temperatura:Agente")]
```

```
##                            blocoBloco 2 Relacion:Catalizador:Temperatura:Agente 
##                                  3.0375                                      NA
```

O `NA` no coeficiente da interação de quarta ordem não é um erro numérico — é o R relatando, da
única forma possível, que **não existe informação nos dados capaz de distinguir** "efeito de
bloco" de "interação $ABCD$": as duas colunas de $\mathbf{X}$ apontam exatamente na mesma direção
do espaço-coluna, e $\mathbf{P}_X$ (Seção \@ref(matriz-projecao)) não consegue projetar
separadamente sobre duas direções que coincidem. Esta é a face matricial, concreta, de uma ideia
que de outra forma permanece abstrata: **confundir é, literalmente, fazer duas colunas do modelo
colidirem**, e a escolha de qual efeito confundir é a escolha de qual coluna estamos dispostos a
sacrificar.

### Confusão total vs. confusão parcial

O esquema acima é **confusão total**: o mesmo efeito é sacrificado em *todas* as repetições do
experimento. Quando há mais de uma repetição (como no biodiesel, com 2 réplicas), uma alternativa
melhor é a **confusão parcial**: usar um contraste definidor diferente em cada repetição (por
exemplo, $ABCD$ na repetição 1 e $ABC$ na repetição 2). Cada efeito confundido perde informação
apenas na repetição em que foi sacrificado — nas demais, permanece estimável a partir das
comparações intra-bloco — de modo que **nenhum efeito é totalmente perdido**, ao custo de uma
análise ligeiramente mais elaborada (a informação de cada efeito parcialmente confundido é
recuperada combinando as repetições em que ele não foi sacrificado, com peso proporcional à
informação disponível). A confusão parcial é preferível sempre que o número de repetições permite,
justamente porque nenhuma pergunta de pesquisa fica inteiramente sem resposta.

### Visualizando a confusão com um diagrama de Hasse {#hasse-confusao}

A Seção \@ref(hasse) (Capítulo 2) definiu o diagrama de Hasse pela regra de que os graus de
liberdade de todos os termos, somados, esgotam exatamente $N$ — nenhum termo novo pode entrar no
diagrama sem "tomar" seus graus de liberdade de algum lugar. É exatamente essa contabilidade
rígida que torna a confusão visualmente clara: o desenho de réplica única do $2^4$ (`rep_unica`,
$N=16$) é **saturado** — a Seção \@ref(nao-replicado) já observou que os $2^4-1=15$ efeitos mais a
média esgotam os 16 graus de liberdade disponíveis, sem sobrar nenhum para um termo de erro. Um
diagrama de Hasse desse desenho (agrupando, por clareza visual, os quatro efeitos principais em um
só nó, as seis interações duplas em outro, e as quatro triplas em um terceiro — mantendo apenas
$ABCD$ em destaque, o termo que a próxima figura vai confundir) tem exatamente esta forma:

```{=html}
<div class="caixa-r"><strong>Uso do R</strong> — Hasse do 2⁴ saturado, sem e com bloco confundido
com ABCD</div>
```

<div class="figure" style="text-align: center">
<img src="figuras/hasse/confusao-sem-bloco.svg" alt="Esquerda: diagrama de Hasse do 2^4 de réplica única (N=16), saturado -- todos os 16 graus de liberdade já estão ocupados por Média, efeitos principais, duplas, triplas e ABCD, sem sobra para Erro nem para Bloco. Direita: para incluir um termo de Bloco (2 blocos de 8 corridas), a confusão faz Bloco e ABCD ocuparem a mesma posição relativa na estrutura -- o mesmo único grau de liberdade, com dois rótulos possíveis, em vez de um grau de liberdade roubado de outro termo." width="96%" />
<p class="caption">(\#fig:hasse-confusao-1)Esquerda: diagrama de Hasse do 2^4 de réplica única (N=16), saturado -- todos os 16 graus de liberdade já estão ocupados por Média, efeitos principais, duplas, triplas e ABCD, sem sobra para Erro nem para Bloco. Direita: para incluir um termo de Bloco (2 blocos de 8 corridas), a confusão faz Bloco e ABCD ocuparem a mesma posição relativa na estrutura -- o mesmo único grau de liberdade, com dois rótulos possíveis, em vez de um grau de liberdade roubado de outro termo.</p>
</div><div class="figure" style="text-align: center">
<img src="figuras/hasse/confusao-com-bloco.svg" alt="Esquerda: diagrama de Hasse do 2^4 de réplica única (N=16), saturado -- todos os 16 graus de liberdade já estão ocupados por Média, efeitos principais, duplas, triplas e ABCD, sem sobra para Erro nem para Bloco. Direita: para incluir um termo de Bloco (2 blocos de 8 corridas), a confusão faz Bloco e ABCD ocuparem a mesma posição relativa na estrutura -- o mesmo único grau de liberdade, com dois rótulos possíveis, em vez de um grau de liberdade roubado de outro termo." width="96%" />
<p class="caption">(\#fig:hasse-confusao-2)Esquerda: diagrama de Hasse do 2^4 de réplica única (N=16), saturado -- todos os 16 graus de liberdade já estão ocupados por Média, efeitos principais, duplas, triplas e ABCD, sem sobra para Erro nem para Bloco. Direita: para incluir um termo de Bloco (2 blocos de 8 corridas), a confusão faz Bloco e ABCD ocuparem a mesma posição relativa na estrutura -- o mesmo único grau de liberdade, com dois rótulos possíveis, em vez de um grau de liberdade roubado de outro termo.</p>
</div>

O painel esquerdo é o retrato do problema: com réplica única, todo grau de liberdade do desenho já
tem dono, incluindo o próprio $ABCD$ — não existe espaço "livre" para um termo de Bloco entrar sem
que algum outro termo perca graus de liberdade. O painel direito mostra a solução da confusão, e é
aqui que o diagrama de Hasse ganha um significado que a tabela de ANOVA sozinha não deixa tão
explícito: **Bloco** e **ABCD** aparecem lado a lado, no mesmo nível, ambos descendo do mesmo nó de
interações triplas — não porque sejam dois termos novos de 1 grau de liberdade cada (o que somaria
17, estourando $N=16$), mas porque são **o mesmo** grau de liberdade, com dois rótulos possíveis
para a mesma coluna de $\mathbf{X}$ (exatamente a colinearidade exata demonstrada algebricamente
acima, Seção \@ref(confusao-projecao)). Somando o diagrama corretamente — contando o par
Bloco/ABCD como um único grau de liberdade compartilhado, não dois —, a contabilidade volta a
fechar: $1+4+6+4+1=16=N$, a mesma soma do painel sem bloco, só que agora um dos 16 "lugares" tem
duas etiquetas em vez de uma. É essa disputa por espaço no diagrama — não uma analogia, mas a
mesma regra de contagem de graus de liberdade da Seção \@ref(hasse) aplicada literalmente — que
explica por que confusão sempre sacrifica *algum* termo: adicionar uma fonte de variação a um
desenho saturado nunca é gratuito, e a única escolha real é *qual* termo aceita dividir sua coluna
com o novo bloco.

### A confusão no cubo do piloto {#confusao-piloto}

#### Confusão: por que blocos num $2^k$

Às vezes as $2^k$ corridas **não cabem** num bloco homogêneo (um lote de matéria-prima rende 4 corridas; um dia de laboratório, 8). Usa-se então **blocos incompletos** de $2^{k-p}$ tratamentos.

Ideia: escolher um efeito que se aceita perder — o **contraste definidor** — e separar os tratamentos pelo **sinal** dele. A diferença entre blocos fica **misturada** (confundida) com esse efeito, e **só** com ele.

Para o $2^3$ em dois blocos de 4, confundindo $ABC$:

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Trat </th>
   <th style="text-align:center;"> A </th>
   <th style="text-align:center;"> B </th>
   <th style="text-align:center;"> C </th>
   <th style="text-align:center;"> ABC </th>
   <th style="text-align:center;"> L = x₁+x₂+x₃ </th>
   <th style="text-align:center;"> L mod 2 </th>
   <th style="text-align:center;"> Bloco </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> (1) </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 1 (principal) </td>
  </tr>
  <tr>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> a </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> 2 </td>
  </tr>
  <tr>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> b </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> 2 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> ab </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 1 (principal) </td>
  </tr>
  <tr>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> c </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> 2 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> ac </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 1 (principal) </td>
  </tr>
  <tr>
   <td style="text-align:center;"> bc </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;"> <span style="font-weight: bold;    color: rgba(31, 111, 178, 1) !important;">−</span> </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 1 (principal) </td>
  </tr>
  <tr>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> abc </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> <span style="font-weight: bold;    color: rgba(196, 106, 0, 1) !important;">+</span> </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> 3 </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> 1 </td>
   <td style="text-align:center;background-color: rgba(253, 241, 227, 1) !important;"> 2 </td>
  </tr>
</tbody>
</table>

#### Contraste definidor, blocos principal e alternativo

**Regra de Kempthorne:** com o contraste definidor $A^{\alpha_1}B^{\alpha_2}C^{\alpha_3}$ e $x_j \in \{0, 1\}$ (0 = baixo, 1 = alto),

$$L = \alpha_1x_1 + \alpha_2x_2 + \alpha_3x_3 \pmod 2.$$

Para $ABC$: $L = x_1 + x_2 + x_3 \bmod 2$. $L = 0$: bloco 1 $= \{(1), ab, ac, bc\}$; $L = 1$: bloco 2 $= \{a, b, c, abc\}$.

- **Bloco principal:** o que contém $(1)$. É um **subgrupo**: o produto (expoentes mod 2) de dois tratamentos dele fica nele: $ab \cdot ac = a^2bc = bc$.
- **Bloco alternativo:** multiplica-se o principal por qualquer tratamento fora dele: $a\cdot\{(1), ab, ac, bc\} = \{a, b, c, abc\}$.
- Com $2^p$ blocos, escolhem-se $p$ contrastes independentes; suas **interações generalizadas** (produtos mod 2) também ficam confundidas. Ex.: $ABC$ e $AB$ confundem também $ABC\cdot AB = C$ — péssimo.

#### Os dois blocos do $2^3$, em 3D

Gire o cubo: o bloco 1 (azul) e o bloco 2 (laranja) são **os mesmos dois tetraedros** da interação $ABC$. Dentro de cada bloco, cada fator aparece 2 vezes em $+$ e 2 em $-$ — por isso os efeitos principais e as duplas comparam tratamentos **dentro** dos blocos e não "veem" a diferença entre eles.

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-682db01c2f2530a249d1" style="width:80%;height:360px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-682db01c2f2530a249d1">{"x":{"visdat":{"1be1b166d51fe":["function () ","plotlyVisDat"]},"cur_data":"1be1b166d51fe","attrs":{"1be1b166d51fe":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b166d51fe.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,1,-1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"Bloco 1 (ABC = −)","text":["(1)","ab","ac","bc"],"textposition":"top center","textfont":{"size":13},"hovertext":["A = -1<br>B = -1<br>C = -1<br><b>(1)<\/b>","A = 1<br>B = 1<br>C = -1<br><b>ab<\/b>","A = 1<br>B = -1<br>C = 1<br><b>ac<\/b>","A = -1<br>B = 1<br>C = 1<br><b>bc<\/b>"],"hoverinfo":"text","marker":{"size":9,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true},"1be1b166d51fe.2":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[1,-1,-1,1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"Bloco 2 (ABC = +)","text":["a","b","c","abc"],"textposition":"top center","textfont":{"size":13},"hovertext":["A = 1<br>B = -1<br>C = -1<br><b>a<\/b>","A = -1<br>B = 1<br>C = -1<br><b>b<\/b>","A = -1<br>B = -1<br>C = 1<br><b>c<\/b>","A = 1<br>B = 1<br>C = 1<br><b>abc<\/b>"],"hoverinfo":"text","marker":{"size":9,"color":"#c46a00","line":{"color":"white","width":1}},"inherit":true},"1be1b166d51fe.3":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,1,null,-1,-1,null,1,1,null,1,-1,null,1,-1,null],"y":[-1,1,null,-1,-1,null,-1,1,null,1,-1,null,1,1,null,-1,1,null],"z":[-1,-1,null,-1,1,null,-1,1,null,-1,1,null,-1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#1f6fb2","width":5},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b166d51fe.4":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[1,-1,null,1,-1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null],"y":[-1,1,null,-1,-1,null,-1,1,null,1,-1,null,1,1,null,-1,1,null],"z":[-1,-1,null,-1,1,null,-1,1,null,-1,1,null,-1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#c46a00","width":5},"hoverinfo":"skip","showlegend":false,"inherit":true}},"layout":{"height":360,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"A","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"B","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"C","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"legend":{"orientation":"h","y":-0.02},"hovermode":"closest","showlegend":true},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false,"modeBarButtonsToRemove":["toImage"]},"data":[{"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[-1,1,1,-1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"Bloco 1 (ABC = −)","text":["(1)","ab","ac","bc"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["A = -1<br>B = -1<br>C = -1<br><b>(1)<\/b>","A = 1<br>B = 1<br>C = -1<br><b>ab<\/b>","A = 1<br>B = -1<br>C = 1<br><b>ac<\/b>","A = -1<br>B = 1<br>C = 1<br><b>bc<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#1f6fb2","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null},{"x":[1,-1,-1,1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"Bloco 2 (ABC = +)","text":["a","b","c","abc"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["A = 1<br>B = -1<br>C = -1<br><b>a<\/b>","A = -1<br>B = 1<br>C = -1<br><b>b<\/b>","A = -1<br>B = -1<br>C = 1<br><b>c<\/b>","A = 1<br>B = 1<br>C = 1<br><b>abc<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#c46a00","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(44,160,44,1)"},"error_x":{"color":"rgba(44,160,44,1)"},"line":{"color":"rgba(44,160,44,1)"},"frame":null},{"x":[-1,1,null,-1,1,null,-1,-1,null,1,1,null,1,-1,null,1,-1],"y":[-1,1,null,-1,-1,null,-1,1,null,1,-1,null,1,1,null,-1,1],"z":[-1,-1,null,-1,1,null,-1,1,null,-1,1,null,-1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#1f6fb2","width":5},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(214,39,40,1)","line":{"color":"rgba(214,39,40,1)"}},"error_y":{"color":"rgba(214,39,40,1)"},"error_x":{"color":"rgba(214,39,40,1)"},"frame":null},{"x":[1,-1,null,1,-1,null,1,1,null,-1,-1,null,-1,1,null,-1,1],"y":[-1,1,null,-1,-1,null,-1,1,null,1,-1,null,1,1,null,-1,1],"z":[-1,-1,null,-1,1,null,-1,1,null,-1,1,null,-1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#c46a00","width":5},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(148,103,189,1)","line":{"color":"rgba(148,103,189,1)"}},"error_y":{"color":"rgba(148,103,189,1)"},"error_x":{"color":"rgba(148,103,189,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c6-blocos3d)Os dois blocos do 2³ quando ABC é confundido: o bloco 1 (ABC = −) e o bloco 2 (ABC = +) são os dois tetraedros da interação tripla.</p>
</div>

#### O que se perde, e o que não se perde

Suponha um efeito de bloco aditivo: tudo no bloco 2 sobe $\delta$. Então

$$E[\text{contraste}_{ABC}] = \text{contraste}_{ABC}^{\text{sem bloco}} + 4\delta \quad\Rightarrow\quad \widehat{ABC} \text{ estima } ABC + \delta.$$

Para qualquer outro efeito $j$, a coluna $\mathbf x_j$ é **ortogonal** à coluna de bloco ($=\mathbf x_{ABC}$), então $\mathbf x_j'(\delta\,\mathbf 1_{\text{bloco 2}}) = \frac{\delta}{2}\,\mathbf x_j'(\mathbf 1 + \mathbf x_{ABC}) = 0$: **nenhum** outro efeito se altera.


``` r
y_bl <- uma_rep$y + ifelse(with(uma_rep, T * C * K) > 0, 6, 0)   # bloco 2 sobe 6 g
rbind(sem_bloco = 2 * coef(lm(y ~ T * C * K, data = uma_rep))[-1],
      com_bloco = 2 * coef(lm(y_bl ~ T * C * K, data = uma_rep))[-1])
```

```
##              T  C K T:C T:K C:K T:C:K
## sem_bloco 24.5 -5 1 1.5 7.5   2  -0.5
## com_bloco 24.5 -5 1 1.5 7.5   2   5.5
```

Só $TCK$ mudou, e exatamente em $\delta = 6$. Perde-se a capacidade de separar $ABC$ do bloco; ganha-se a remoção da variação entre blocos de **todos** os outros efeitos.

#### Hasse: o bloco ocupa o lugar de $ABC$

<div class="figure" style="text-align: center">
<img src="figuras/hasse/c6-13-23-sem-bloco.svg" alt="Diagrama de Hasse do 2³ sem blocos (N = 8, uma corrida por tratamento): os sete efeitos com 1 grau de liberdade cada e nenhum erro puro." width="100%" />
<p class="caption">(\#fig:c6-hasse-sem-bloco)Diagrama de Hasse do 2³ sem blocos (N = 8, uma corrida por tratamento): os sete efeitos com 1 grau de liberdade cada e nenhum erro puro.</p>
</div>
<div class="figure" style="text-align: center">
<img src="figuras/hasse/c6-13-23-blocos.svg" alt="Diagrama de Hasse do 2³ em 2 blocos com ABC confundido (N = 8): o bloco ocupa o nó de ABC, rotulado Bloco ≡ A×B×C, e os demais efeitos não mudam." width="100%" />
<p class="caption">(\#fig:c6-hasse-com-bloco)Diagrama de Hasse do 2³ em 2 blocos com ABC confundido (N = 8): o bloco ocupa o nó de ABC, rotulado Bloco ≡ A×B×C, e os demais efeitos não mudam.</p>
</div>

O nó de $A{\times}B{\times}C$ (8 classes, 1 gl) passa a ter **dois rótulos**: o único gl que sobra depois de média, efeitos principais e duplas ($8 - 7 = 1$) é disputado por bloco e $ABC$. Não são dois termos de 1 gl (somaria 9 > 8): é **um** gl com dois nomes.

#### Confusão total × parcial

Com $r$ repetições, cada repetição é dividida em blocos. Duas estratégias:

- **Confusão total:** o mesmo contraste definidor em **todas** as repetições. O efeito confundido **não é estimável** — perdido por completo.
- **Confusão parcial:** contrastes **diferentes** em cada repetição (ex.: $ABC$ na rep. I, $AB$ na rep. II). Cada efeito é estimado nas repetições em que **não** foi confundido.

Preço da confusão parcial: o efeito confundido numa fração $f$ das repetições é estimado com **informação relativa** $1 - f$; sua variância cresce por $1/(1-f)$. Com 2 repetições e cada efeito confundido em uma: informação $1/2$, EP multiplicado por $\sqrt 2 \approx 1{,}41$.

No piloto, fingindo que cada repetição foi rodada em 2 dias (blocos de 4 corridas): rep. I confunde $TCK$; rep. II confunde $TC$.

#### Confusão parcial × total no piloto


``` r
pp <- piloto_longo %>% mutate(
  bloco_par = paste(rep, ifelse(rep == "I", T * C * K, T * C) > 0),   # parcial: TCK na I, TC na II
  bloco_tot = paste(rep, T * C * K > 0))                              # total: TCK nas duas
m_par <- lm(y ~ factor(bloco_par) + T * C * K, data = pp)
m_tot <- lm(y ~ factor(bloco_tot) + T * C * K, data = pp)
cbind(efeito_parcial = 2 * coef(m_par)[-(1:4)], EP_parcial = 2 * coef(summary(m_par))[-(1:4), 2],
      efeito_total = 2 * coef(m_tot)[-(1:4)])
```

```
##       efeito_parcial EP_parcial  efeito_total
## T       2.300000e+01   1.596872  2.300000e+01
## C      -5.000000e+00   1.596872 -5.000000e+00
## K       1.500000e+00   1.596872  1.500000e+00
## T:C     1.500000e+00   2.258318  1.500000e+00
## T:K     1.000000e+01   1.596872  1.000000e+01
## C:K     3.469447e-15   1.596872  3.996803e-15
## T:C:K   1.500000e+00   2.258318            NA
```

Parcial: $TC$ e $TCK$ são estimados (cada um numa só repetição) com EP $=$ 2,26, contra 1,60 dos demais — razão 1,41 $=\sqrt2$. Total: $TCK$ vira `NA`, irrecuperável.

### Pontos centrais: curvatura e erro puro baratos {#pontos-centrais-2k}

#### Ponto central: curvatura e erro puro baratos

Dois níveis só enxergam um modelo **plano** (com torções das interações). Para saber se há curvatura, acrescentam-se $n_C$ corridas no **centro** ($x_j = 0$ para todos os fatores quantitativos).

- Se a superfície for plana, $E[\bar y_F] = E[\bar y_C] = \beta_0$ ($F$ = pontos fatoriais).
- Se houver termos quadráticos, $E[\bar y_F - \bar y_C] = \sum_j \beta_{jj}$.

$$SQ_{\text{curv}} = \frac{n_F\,n_C\,(\bar y_F - \bar y_C)^2}{n_F + n_C} \quad (1 \text{ gl}), \qquad S^2_{\text{puro}} = \frac{\sum_{c}(y_c - \bar y_C)^2}{n_C - 1}.$$

- As corridas centrais **não alteram** as estimativas dos efeitos (coluna $x_j$ vale 0 nelas: ortogonalidade preservada).
- Dão $n_C - 1$ gl de **erro puro** sem repetir nenhum vértice — a saída mais barata para o $2^k$ sem repetição.
- Só valem para fatores **quantitativos**: catalisador A/B não tem "meio". Com fatores qualitativos, repete-se o centro em cada nível deles.
- Detecta que **há** curvatura, não **em qual** fator: para isso, superfície de resposta (Seção \@ref(msr-introducao)).

#### Ponto central: um exemplo



Rendimento (%) de uma reação em função de tempo ($x_1$) e temperatura ($x_2$): um $2^2$ com 2 repetições (8 corridas) e $n_C = 5$ corridas no centro (dados simulados com curvatura conhecida).


``` r
fit_c <- lm(y ~ x1 * x2 + I(tipo == "centro"), data = cen)   # indicador do centro = curvatura
anova(fit_c)
```

```
## Analysis of Variance Table
## 
## Response: y
##                     Df  Sum Sq Mean Sq F value    Pr(>F)    
## x1                   1 114.226 114.226 105.231 7.015e-06 ***
## x2                   1  41.628  41.628  38.349 0.0002615 ***
## I(tipo == "centro")  1 109.434 109.434 100.816 8.235e-06 ***
## x1:x2                1  21.325  21.325  19.646 0.0021901 ** 
## Residuals            8   8.684   1.085                      
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

A ANOVA acima usa o erro puro dos vértices e do centro juntos (8 gl).

$\bar y_F =$ 54,71, $\bar y_C =$ 60,68: o centro rende **mais** que a média dos vértices. $SQ_{\text{curv}} =$ 109,43; com o erro puro só do centro ($S^2_{\text{puro}} =$ 1,45, 4 gl), $F =$ 75,26 e $p =$ < 0,001. Há curvatura: o máximo pode estar **dentro** da região, e um modelo de primeira ordem não basta.

## Exemplo completo: rendimento de biodiesel em um $2^4$ {#biodiesel-2k}

### Os dados e o modelo {#biodiesel-dados}

#### Rendimento de biodiesel: o problema

Uma planta piloto de biodiesel testa **quatro fatores** de processo em dois níveis codificados:

| Fator | Variável | Letra de Yates |
|---|---|---|
| A — razão molar álcool:óleo | `Relacion` | $a$ |
| B — tipo de catalisador | `Catalizador` | $b$ |
| C — temperatura de reação | `Temperatura` | $c$ |
| D — agente de purificação | `Agente` | $d$ |

Fatorial $2^4$ completo: 16 tratamentos, **duas repetições** cada (32 corridas). Resposta: rendimento de biodiesel (%).

**Pergunta causal:** para cada corrida há 16 resultados potenciais $Y(\text{trat})$, um por tratamento; queremos as diferenças médias entre eles (efeitos principais e interações), para decidir a combinação de processo com maior rendimento. As corridas foram feitas em ordem sorteada, e é isso que faz $\bar y(+) - \bar y(-)$ estimar a diferença causal.

#### Os dados na ordem padrão



<table class="table" style="font-size: 12.5px; width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Trat </th>
   <th style="text-align:center;"> A </th>
   <th style="text-align:center;"> B </th>
   <th style="text-align:center;"> C </th>
   <th style="text-align:center;"> D </th>
   <th style="text-align:center;"> Rep. 1 </th>
   <th style="text-align:center;"> Rep. 2 </th>
   <th style="text-align:center;"> Média </th>
   <th style="text-align:center;"> Dif. </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> (1) </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> 69.5 </td>
   <td style="text-align:center;"> 77.5 </td>
   <td style="text-align:center;"> 73.50 </td>
   <td style="text-align:center;"> 8.0 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> a </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> 81.9 </td>
   <td style="text-align:center;"> 74.1 </td>
   <td style="text-align:center;"> 78.00 </td>
   <td style="text-align:center;"> -7.8 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> b </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> 88.0 </td>
   <td style="text-align:center;"> 95.3 </td>
   <td style="text-align:center;"> 91.65 </td>
   <td style="text-align:center;"> 7.3 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> ab </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> 70.4 </td>
   <td style="text-align:center;"> 63.0 </td>
   <td style="text-align:center;"> 66.70 </td>
   <td style="text-align:center;"> -7.4 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> c </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> 83.2 </td>
   <td style="text-align:center;"> 82.7 </td>
   <td style="text-align:center;"> 82.95 </td>
   <td style="text-align:center;"> -0.5 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> ac </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> 73.4 </td>
   <td style="text-align:center;"> 82.2 </td>
   <td style="text-align:center;"> 77.80 </td>
   <td style="text-align:center;"> 8.8 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> bc </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> 79.6 </td>
   <td style="text-align:center;"> 86.9 </td>
   <td style="text-align:center;"> 83.25 </td>
   <td style="text-align:center;"> 7.3 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> abc </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> 85.1 </td>
   <td style="text-align:center;"> 83.5 </td>
   <td style="text-align:center;"> 84.30 </td>
   <td style="text-align:center;"> -1.6 </td>
  </tr>
</tbody>
</table>
<table class="table" style="font-size: 12.5px; width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Trat </th>
   <th style="text-align:center;"> A </th>
   <th style="text-align:center;"> B </th>
   <th style="text-align:center;"> C </th>
   <th style="text-align:center;"> D </th>
   <th style="text-align:center;"> Rep. 1 </th>
   <th style="text-align:center;"> Rep. 2 </th>
   <th style="text-align:center;"> Média </th>
   <th style="text-align:center;"> Dif. </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> d </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> 80.5 </td>
   <td style="text-align:center;"> 79.9 </td>
   <td style="text-align:center;"> 80.20 </td>
   <td style="text-align:center;"> -0.6 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> ad </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> 80.9 </td>
   <td style="text-align:center;"> 78.5 </td>
   <td style="text-align:center;"> 79.70 </td>
   <td style="text-align:center;"> -2.4 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> bd </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> 83.1 </td>
   <td style="text-align:center;"> 73.8 </td>
   <td style="text-align:center;"> 78.45 </td>
   <td style="text-align:center;"> -9.3 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> abd </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> 75.2 </td>
   <td style="text-align:center;"> 65.3 </td>
   <td style="text-align:center;"> 70.25 </td>
   <td style="text-align:center;"> -9.9 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> cd </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> 81.2 </td>
   <td style="text-align:center;"> 81.6 </td>
   <td style="text-align:center;"> 81.40 </td>
   <td style="text-align:center;"> 0.4 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> acd </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> 80.9 </td>
   <td style="text-align:center;"> 90.8 </td>
   <td style="text-align:center;"> 85.85 </td>
   <td style="text-align:center;"> 9.9 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> bcd </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> 75.2 </td>
   <td style="text-align:center;"> 76.5 </td>
   <td style="text-align:center;"> 75.85 </td>
   <td style="text-align:center;"> 1.3 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> abcd </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> 87.6 </td>
   <td style="text-align:center;"> 89.8 </td>
   <td style="text-align:center;"> 88.70 </td>
   <td style="text-align:center;"> 2.2 </td>
  </tr>
</tbody>
</table>

A metade da esquerda é um $2^3$ em $A, B, C$ com $D-$; a da direita, o mesmo $2^3$ com $D+$. Rendimentos de 63,0% a 95,3%. As diferenças entre repetições chegam a 9,9 pontos ($ab$): o ruído não é pequeno.

#### Primeira olhada: as 32 corridas

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-bio-explor-1.png" alt="As 32 corridas do 2⁴ do biodiesel em ordem padrão: os pontos são as duas repetições de cada tratamento e o traço é a média do tratamento." width="80%" />
<p class="caption">(\#fig:c6-bio-explor)As 32 corridas do 2⁴ do biodiesel em ordem padrão: os pontos são as duas repetições de cada tratamento e o traço é a média do tratamento.</p>
</div>

Cada traço é a média do tratamento; os pontos são as duas repetições. Não há um fator que, sozinho, separe as médias altas das baixas: os melhores ($b$, 91,7%; $abcd$, 88,7%) e os piores ($ab$, 66,7%) diferem em vários fatores ao mesmo tempo. Sinal de **interações**.

#### O cubo de A, B, C (média sobre D)

Gire o cubo: cada vértice é a média de 4 corridas (2 níveis de D × 2 repetições). Procure o padrão de **tetraedros**: os vértices $a, b, c, abc$ (número ímpar de letras) contra $(1), ab, ac, bc$ — se um tetraedro for sistematicamente mais alto, há interação tripla $ABC$.

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-47a5d40bb72d3dde194e" style="width:80%;height:360px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-47a5d40bb72d3dde194e">{"x":{"visdat":{"1be1b37518a59":["function () ","plotlyVisDat"]},"cur_data":"1be1b37518a59","attrs":{"1be1b37518a59":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":4},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b37518a59.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,-1,1,-1,1,-1,1],"y":[-1,-1,1,1,-1,-1,1,1],"z":[-1,-1,-1,-1,1,1,1,1],"type":"scatter3d","mode":"markers+text","text":["(1): 76.8","a: 78.8","b: 85.0","ab: 68.5","c: 82.2","ac: 81.8","bc: 79.6","abc: 86.5"],"textposition":"top center","textfont":{"size":13},"hovertext":["<b>(1)<\/b><br>A: razão molar = -1, B: catalisador = -1, C: temperatura = -1<br>média = 76.85 (n = 4)","<b>a<\/b><br>A: razão molar = +1, B: catalisador = -1, C: temperatura = -1<br>média = 78.85 (n = 4)","<b>b<\/b><br>A: razão molar = -1, B: catalisador = +1, C: temperatura = -1<br>média = 85.05 (n = 4)","<b>ab<\/b><br>A: razão molar = +1, B: catalisador = +1, C: temperatura = -1<br>média = 68.475 (n = 4)","<b>c<\/b><br>A: razão molar = -1, B: catalisador = -1, C: temperatura = +1<br>média = 82.175 (n = 4)","<b>ac<\/b><br>A: razão molar = +1, B: catalisador = -1, C: temperatura = +1<br>média = 81.825 (n = 4)","<b>bc<\/b><br>A: razão molar = -1, B: catalisador = +1, C: temperatura = +1<br>média = 79.55 (n = 4)","<b>abc<\/b><br>A: razão molar = +1, B: catalisador = +1, C: temperatura = +1<br>média = 86.5 (n = 4)"],"hoverinfo":"text","showlegend":false,"marker":{"size":11,"color":[76.849999999999994,78.849999999999994,85.049999999999997,68.474999999999994,82.174999999999997,81.825000000000003,79.549999999999997,86.5],"colorscale":"Viridis","showscale":true,"colorbar":{"title":"Rendimiento","len":0.59999999999999998},"line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":360,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"A: razão molar","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"B: catalisador","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"C: temperatura","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"hovermode":"closest","showlegend":false},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false},"data":[{"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":4},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[-1,1,-1,1,-1,1,-1,1],"y":[-1,-1,1,1,-1,-1,1,1],"z":[-1,-1,-1,-1,1,1,1,1],"type":"scatter3d","mode":"markers+text","text":["(1): 76.8","a: 78.8","b: 85.0","ab: 68.5","c: 82.2","ac: 81.8","bc: 79.6","abc: 86.5"],"textposition":["top center","top center","top center","top center","top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["<b>(1)<\/b><br>A: razão molar = -1, B: catalisador = -1, C: temperatura = -1<br>média = 76.85 (n = 4)","<b>a<\/b><br>A: razão molar = +1, B: catalisador = -1, C: temperatura = -1<br>média = 78.85 (n = 4)","<b>b<\/b><br>A: razão molar = -1, B: catalisador = +1, C: temperatura = -1<br>média = 85.05 (n = 4)","<b>ab<\/b><br>A: razão molar = +1, B: catalisador = +1, C: temperatura = -1<br>média = 68.475 (n = 4)","<b>c<\/b><br>A: razão molar = -1, B: catalisador = -1, C: temperatura = +1<br>média = 82.175 (n = 4)","<b>ac<\/b><br>A: razão molar = +1, B: catalisador = -1, C: temperatura = +1<br>média = 81.825 (n = 4)","<b>bc<\/b><br>A: razão molar = -1, B: catalisador = +1, C: temperatura = +1<br>média = 79.55 (n = 4)","<b>abc<\/b><br>A: razão molar = +1, B: catalisador = +1, C: temperatura = +1<br>média = 86.5 (n = 4)"],"hoverinfo":["text","text","text","text","text","text","text","text"],"showlegend":false,"marker":{"color":[76.849999999999994,78.849999999999994,85.049999999999997,68.474999999999994,82.174999999999997,81.825000000000003,79.549999999999997,86.5],"size":11,"colorscale":"Viridis","showscale":true,"colorbar":{"title":"Rendimiento","len":0.59999999999999998},"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c6-bio-cubo3d)O cubo de razão molar (A), catalisador (B) e temperatura (C) do biodiesel, com o rendimento médio em cada vértice (média sobre o agente de purificação D).</p>
</div>

#### O $2^4$ inteiro: dois cubos lado a lado

Gire: o cubo da **esquerda** é $D-$ e o da **direita** é $D+$ (mesmas posições de $A$, $B$, $C$). Passe o mouse para ver a média de cada tratamento. Compare o mesmo vértice nos dois cubos: a diferença é o efeito de $D$ naquele tratamento, e ela **muda de sinal** de vértice para vértice.

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-6661cda164f877c3eeac" style="width:80%;height:360px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-6661cda164f877c3eeac">{"x":{"visdat":{"1be1b4d215c81":["function () ","plotlyVisDat"]},"cur_data":"1be1b4d215c81","attrs":{"1be1b4d215c81":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-4,-2,-4,-2,-4,-2,-4,-2],"y":[-1,-1,1,1,-1,-1,1,1],"z":[-1,-1,-1,-1,1,1,1,1],"type":"scatter3d","mode":"markers+text","name":"D − (cubo da esquerda)","text":["(1)","a","b","ab","c","ac","bc","abc"],"textposition":"top center","textfont":{"size":13},"hovertext":["A (deslocado por D) = -4<br>B = -1<br>C = -1<br><b>(1)<\/b><br>média = 73,50%","A (deslocado por D) = -2<br>B = -1<br>C = -1<br><b>a<\/b><br>média = 78,00%","A (deslocado por D) = -4<br>B = 1<br>C = -1<br><b>b<\/b><br>média = 91,65%","A (deslocado por D) = -2<br>B = 1<br>C = -1<br><b>ab<\/b><br>média = 66,70%","A (deslocado por D) = -4<br>B = -1<br>C = 1<br><b>c<\/b><br>média = 82,95%","A (deslocado por D) = -2<br>B = -1<br>C = 1<br><b>ac<\/b><br>média = 77,80%","A (deslocado por D) = -4<br>B = 1<br>C = 1<br><b>bc<\/b><br>média = 83,25%","A (deslocado por D) = -2<br>B = 1<br>C = 1<br><b>abc<\/b><br>média = 84,30%"],"hoverinfo":"text","marker":{"size":9,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true},"1be1b4d215c81.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[2,4,2,4,2,4,2,4],"y":[-1,-1,1,1,-1,-1,1,1],"z":[-1,-1,-1,-1,1,1,1,1],"type":"scatter3d","mode":"markers+text","name":"D + (cubo da direita)","text":["d","ad","bd","abd","cd","acd","bcd","abcd"],"textposition":"top center","textfont":{"size":13},"hovertext":["A (deslocado por D) = 2<br>B = -1<br>C = -1<br><b>d<\/b><br>média = 80,20%","A (deslocado por D) = 4<br>B = -1<br>C = -1<br><b>ad<\/b><br>média = 79,70%","A (deslocado por D) = 2<br>B = 1<br>C = -1<br><b>bd<\/b><br>média = 78,45%","A (deslocado por D) = 4<br>B = 1<br>C = -1<br><b>abd<\/b><br>média = 70,25%","A (deslocado por D) = 2<br>B = -1<br>C = 1<br><b>cd<\/b><br>média = 81,40%","A (deslocado por D) = 4<br>B = -1<br>C = 1<br><b>acd<\/b><br>média = 85,85%","A (deslocado por D) = 2<br>B = 1<br>C = 1<br><b>bcd<\/b><br>média = 75,85%","A (deslocado por D) = 4<br>B = 1<br>C = 1<br><b>abcd<\/b><br>média = 88,70%"],"hoverinfo":"text","marker":{"size":9,"color":"#c46a00","line":{"color":"white","width":1}},"inherit":true},"1be1b4d215c81.2":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-4,-2,null,-4,-4,null,-4,-4,null,-2,-2,null,-2,-2,null,-4,-2,null,-4,-4,null,-2,-2,null,-4,-2,null,-4,-4,null,-2,-2,null,-4,-2,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b4d215c81.3":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[2,4,null,2,2,null,2,2,null,4,4,null,4,4,null,2,4,null,2,2,null,4,4,null,2,4,null,2,2,null,4,4,null,2,4,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":"skip","showlegend":false,"inherit":true}},"layout":{"height":360,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"A  (esq.: D−  |  dir.: D+)","range":[-4.5999999999999996,4.5999999999999996],"zeroline":false,"tickvals":[-4,-2,2,4],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"B","range":[-1.5,1.5],"zeroline":false,"tickvals":[],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"C","range":[-1.5,1.5],"zeroline":false,"tickvals":[],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"data","camera":{"eye":{"x":0.40000000000000002,"y":-2,"z":0.90000000000000002}}},"legend":{"orientation":"h","y":-0.02},"hovermode":"closest","showlegend":true},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false,"modeBarButtonsToRemove":["toImage"]},"data":[{"x":[-4,-2,-4,-2,-4,-2,-4,-2],"y":[-1,-1,1,1,-1,-1,1,1],"z":[-1,-1,-1,-1,1,1,1,1],"type":"scatter3d","mode":"markers+text","name":"D − (cubo da esquerda)","text":["(1)","a","b","ab","c","ac","bc","abc"],"textposition":["top center","top center","top center","top center","top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["A (deslocado por D) = -4<br>B = -1<br>C = -1<br><b>(1)<\/b><br>média = 73,50%","A (deslocado por D) = -2<br>B = -1<br>C = -1<br><b>a<\/b><br>média = 78,00%","A (deslocado por D) = -4<br>B = 1<br>C = -1<br><b>b<\/b><br>média = 91,65%","A (deslocado por D) = -2<br>B = 1<br>C = -1<br><b>ab<\/b><br>média = 66,70%","A (deslocado por D) = -4<br>B = -1<br>C = 1<br><b>c<\/b><br>média = 82,95%","A (deslocado por D) = -2<br>B = -1<br>C = 1<br><b>ac<\/b><br>média = 77,80%","A (deslocado por D) = -4<br>B = 1<br>C = 1<br><b>bc<\/b><br>média = 83,25%","A (deslocado por D) = -2<br>B = 1<br>C = 1<br><b>abc<\/b><br>média = 84,30%"],"hoverinfo":["text","text","text","text","text","text","text","text"],"marker":{"color":"#1f6fb2","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"line":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[2,4,2,4,2,4,2,4],"y":[-1,-1,1,1,-1,-1,1,1],"z":[-1,-1,-1,-1,1,1,1,1],"type":"scatter3d","mode":"markers+text","name":"D + (cubo da direita)","text":["d","ad","bd","abd","cd","acd","bcd","abcd"],"textposition":["top center","top center","top center","top center","top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["A (deslocado por D) = 2<br>B = -1<br>C = -1<br><b>d<\/b><br>média = 80,20%","A (deslocado por D) = 4<br>B = -1<br>C = -1<br><b>ad<\/b><br>média = 79,70%","A (deslocado por D) = 2<br>B = 1<br>C = -1<br><b>bd<\/b><br>média = 78,45%","A (deslocado por D) = 4<br>B = 1<br>C = -1<br><b>abd<\/b><br>média = 70,25%","A (deslocado por D) = 2<br>B = -1<br>C = 1<br><b>cd<\/b><br>média = 81,40%","A (deslocado por D) = 4<br>B = -1<br>C = 1<br><b>acd<\/b><br>média = 85,85%","A (deslocado por D) = 2<br>B = 1<br>C = 1<br><b>bcd<\/b><br>média = 75,85%","A (deslocado por D) = 4<br>B = 1<br>C = 1<br><b>abcd<\/b><br>média = 88,70%"],"hoverinfo":["text","text","text","text","text","text","text","text"],"marker":{"color":"#c46a00","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null},{"x":[-4,-2,null,-4,-4,null,-4,-4,null,-2,-2,null,-2,-2,null,-4,-2,null,-4,-4,null,-2,-2,null,-4,-2,null,-4,-4,null,-2,-2,null,-4,-2],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(44,160,44,1)","line":{"color":"rgba(44,160,44,1)"}},"error_y":{"color":"rgba(44,160,44,1)"},"error_x":{"color":"rgba(44,160,44,1)"},"frame":null},{"x":[2,4,null,2,2,null,2,2,null,4,4,null,4,4,null,2,4,null,2,2,null,4,4,null,2,4,null,2,2,null,4,4,null,2,4],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(214,39,40,1)","line":{"color":"rgba(214,39,40,1)"}},"error_y":{"color":"rgba(214,39,40,1)"},"error_x":{"color":"rgba(214,39,40,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c6-bio-2cubos)O 2⁴ do biodiesel inteiro como dois cubos lado a lado: o da esquerda com o agente D no nível baixo e o da direita com D no nível alto.</p>
</div>

#### O modelo, escalar e matricial

Com $x_{1}, \dots, x_{4} \in \{-1, +1\}$ e $t = 1, 2$ repetições:

$$y_{it} = \beta_0 + \sum_{j}\beta_j x_{ij} + \sum_{j<l}\beta_{jl}x_{ij}x_{il} + \sum_{j<l<m}\beta_{jlm}x_{ij}x_{il}x_{im} + \beta_{1234}x_{i1}x_{i2}x_{i3}x_{i4} + \varepsilon_{it}$$

$\mathbf Y = \mathbf X\boldsymbol\beta + \boldsymbol\varepsilon$, com $\mathbf X$ de dimensão $32 \times 16$ (intercepto + 4 + 6 + 4 + 1 colunas):


``` r
X <- model.matrix(~ Relacion * Catalizador * Temperatura * Agente, data = bio24)
dim(X)
```

```
## [1] 32 16
```

``` r
XtX <- t(X) %*% X
c(fora_da_diagonal_todos_zero = all(XtX[upper.tri(XtX)] == 0), diagonal = unique(diag(XtX)))
```

```
## fora_da_diagonal_todos_zero                    diagonal 
##                           1                          32
```

$\mathbf X'\mathbf X = 32\,\mathbf I_{16}$: cada um dos 16 coeficientes é $\hat\beta_j = \mathbf x_j'\mathbf Y/32$, independente dos outros.

#### Da ortogonalidade ao contraste, nos dados


``` r
xa <- X[, "Relacion"]
y  <- bio24$Rendimiento
c(contraste = sum(xa * y),
  efeito_por_contraste = sum(xa * y) / (32 / 2),
  efeito_por_lm = 2 * unname(coef(lm(Rendimiento ~ Relacion * Catalizador * Temperatura * Agente,
                                       data = bio24))["Relacion"]))
```

```
##            contraste efeito_por_contraste        efeito_por_lm 
##            -31.90000             -1.99375             -1.99375
```

O mesmo número, por duas contas: contraste $/(N/2)$ e $2\hat\beta$. Agora o algoritmo de Yates nas 16 médias da ordem padrão:


``` r
ef_y16 <- yates(bio_cel$media)[[5]] / 8          # 4 passadas; contraste de médias / 2^(k-1)
names(ef_y16) <- c("Média", bio_cel$trat[-1] %>% toupper())
fit_full <- lm(Rendimiento ~ Relacion * Catalizador * Temperatura * Agente, data = bio24)
max(abs(sort(ef_y16[-1]) - sort(2 * coef(fit_full)[-1])))   # diferença máxima: zero
```

```
## [1] 1.676437e-14
```

#### As 15 estimativas



<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Termo </th>
   <th style="text-align:center;"> Contraste </th>
   <th style="text-align:center;"> Efeito </th>
   <th style="text-align:center;"> β̂ </th>
   <th style="text-align:center;"> SQ </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> A </td>
   <td style="text-align:center;"> -31,9 </td>
   <td style="text-align:center;"> -1,994 </td>
   <td style="text-align:center;"> -0,997 </td>
   <td style="text-align:center;"> 31,80 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> B </td>
   <td style="text-align:center;"> -0,5 </td>
   <td style="text-align:center;"> -0,031 </td>
   <td style="text-align:center;"> -0,016 </td>
   <td style="text-align:center;"> 0,01 </td>
  </tr>
  <tr>
   <td style="text-align:left;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> C </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 83,3 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 5,206 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 2,603 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 216,84 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> D </td>
   <td style="text-align:center;"> 4,5 </td>
   <td style="text-align:center;"> 0,281 </td>
   <td style="text-align:center;"> 0,141 </td>
   <td style="text-align:center;"> 0,63 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> AB </td>
   <td style="text-align:center;"> -45,1 </td>
   <td style="text-align:center;"> -2,819 </td>
   <td style="text-align:center;"> -1,409 </td>
   <td style="text-align:center;"> 63,56 </td>
  </tr>
  <tr>
   <td style="text-align:left;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> AC </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 84,7 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 5,294 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 2,647 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 224,19 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> BC </td>
   <td style="text-align:center;"> 16,9 </td>
   <td style="text-align:center;"> 1,056 </td>
   <td style="text-align:center;"> 0,528 </td>
   <td style="text-align:center;"> 8,93 </td>
  </tr>
  <tr>
   <td style="text-align:left;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> AD </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 66,3 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 4,144 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 2,072 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 137,37 </td>
  </tr>
</tbody>
</table>
<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Termo </th>
   <th style="text-align:center;"> Contraste </th>
   <th style="text-align:center;"> Efeito </th>
   <th style="text-align:center;"> β̂ </th>
   <th style="text-align:center;"> SQ </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> BD </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> -55,1 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> -3,444 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> -1,722 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 94,88 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> CD </td>
   <td style="text-align:center;"> 9,5 </td>
   <td style="text-align:center;"> 0,594 </td>
   <td style="text-align:center;"> 0,297 </td>
   <td style="text-align:center;"> 2,82 </td>
  </tr>
  <tr>
   <td style="text-align:left;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> ABC </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 103,5 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 6,469 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 3,234 </td>
   <td style="text-align:center;font-weight: bold;color: rgba(196, 106, 0, 1) !important;"> 334,76 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ABD </td>
   <td style="text-align:center;"> 47,9 </td>
   <td style="text-align:center;"> 2,994 </td>
   <td style="text-align:center;"> 1,497 </td>
   <td style="text-align:center;"> 71,70 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ACD </td>
   <td style="text-align:center;"> 19,3 </td>
   <td style="text-align:center;"> 1,206 </td>
   <td style="text-align:center;"> 0,603 </td>
   <td style="text-align:center;"> 11,64 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> BCD </td>
   <td style="text-align:center;"> 17,1 </td>
   <td style="text-align:center;"> 1,069 </td>
   <td style="text-align:center;"> 0,534 </td>
   <td style="text-align:center;"> 9,14 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ABCD </td>
   <td style="text-align:center;"> -39,1 </td>
   <td style="text-align:center;"> -2,444 </td>
   <td style="text-align:center;"> -1,222 </td>
   <td style="text-align:center;"> 47,78 </td>
  </tr>
</tbody>
</table>

Efeito $=$ contraste $/16 = 2\hat\beta$; SQ $=$ contraste $^2/32$. Em laranja, $p < 0{,}05$ na ANOVA. O maior efeito é a tripla $ABC$ (6,47), seguido de $AC$ (5,29) e $C$ (5,21).

#### ANOVA completa do $2^4$ replicado


``` r
anova(fit_full)
```

```
## Analysis of Variance Table
## 
## Response: Rendimiento
##                                         Df Sum Sq Mean Sq F value    Pr(>F)    
## Relacion                                 1  31.80   31.80  1.5378 0.2328312    
## Catalizador                              1   0.01    0.01  0.0004 0.9847330    
## Temperatura                              1 216.84  216.84 10.4857 0.0051477 ** 
## Agente                                   1   0.63    0.63  0.0306 0.8633287    
## Relacion:Catalizador                     1  63.56   63.56  3.0737 0.0987034 .  
## Relacion:Temperatura                     1 224.19  224.19 10.8411 0.0045905 ** 
## Catalizador:Temperatura                  1   8.93    8.93  0.4316 0.5205445    
## Relacion:Agente                          1 137.37  137.37  6.6425 0.0202521 *  
## Catalizador:Agente                       1  94.88   94.88  4.5879 0.0479308 *  
## Temperatura:Agente                       1   2.82    2.82  0.1364 0.7167476    
## Relacion:Catalizador:Temperatura         1 334.76  334.76 16.1878 0.0009825 ***
## Relacion:Catalizador:Agente              1  71.70   71.70  3.4672 0.0810674 .  
## Relacion:Temperatura:Agente              1  11.64   11.64  0.5629 0.4639905    
## Catalizador:Temperatura:Agente           1   9.14    9.14  0.4419 0.5156868    
## Relacion:Catalizador:Temperatura:Agente  1  47.78   47.78  2.3103 0.1480368    
## Residuals                               16 330.88   20.68                      
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

Cada linha tem 1 gl; o resíduo tem $2^4(2-1) = 16$ gl e é **erro puro** (só discordância entre repetições). $QM_{\text{Res}} =$ 20,68.

#### Lendo a ANOVA



Com $\alpha = 0{,}05$ são significativos 5 termos:

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Termo </th>
   <th style="text-align:left;"> Nome </th>
   <th style="text-align:center;"> Efeito </th>
   <th style="text-align:center;"> F </th>
   <th style="text-align:center;"> p </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> ABC </td>
   <td style="text-align:left;"> razão:catalisador:temperatura </td>
   <td style="text-align:center;"> 6,47 </td>
   <td style="text-align:center;"> 16,19 </td>
   <td style="text-align:center;"> &lt; 0,001 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> AC </td>
   <td style="text-align:left;"> razão:temperatura </td>
   <td style="text-align:center;"> 5,29 </td>
   <td style="text-align:center;"> 10,84 </td>
   <td style="text-align:center;"> 0,005 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> C </td>
   <td style="text-align:left;"> temperatura </td>
   <td style="text-align:center;"> 5,21 </td>
   <td style="text-align:center;"> 10,49 </td>
   <td style="text-align:center;"> 0,005 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> AD </td>
   <td style="text-align:left;"> razão:agente </td>
   <td style="text-align:center;"> 4,14 </td>
   <td style="text-align:center;"> 6,64 </td>
   <td style="text-align:center;"> 0,020 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> BD </td>
   <td style="text-align:left;"> catalisador:agente </td>
   <td style="text-align:center;"> -3,44 </td>
   <td style="text-align:center;"> 4,59 </td>
   <td style="text-align:center;"> 0,048 </td>
  </tr>
</tbody>
</table>

- A tripla **razão × catalisador × temperatura** ($ABC$) domina: $F =$ 16,19. Pela regra de interpretação, nenhum de $A$, $B$, $C$, $AB$, $AC$, $BC$ pode ser lido isoladamente.
- $A$ e $B$ isolados têm $p =$ 0,233 e 0,985: **não** quer dizer que razão e catalisador "não importam" — quer dizer que seus efeitos **trocam de sinal** conforme os outros fatores e se cancelam na média.
- $D$ (agente) não tem efeito médio ($p =$ 0,863), mas interage com $A$ e com $B$.

#### Erro puro a partir das duplicatas

Com 2 repetições por tratamento, $S^2 = \sum d_i^2 / (2g)$ com $g = 16$ gl — o mesmo $QM_{\text{Res}}$ do modelo saturado:


``` r
g  <- nrow(bio_cel)
S2 <- sum(bio_cel$d^2) / (2 * g)
c(g = g, S2_pelas_diferencas = S2, QM_residuo_anova = an_full["Residuals", "Mean Sq"])
```

```
##                   g S2_pelas_diferencas    QM_residuo_anova 
##            16.00000            20.67969            20.67969
```

Não é coincidência: o modelo saturado ajusta exatamente a média de cada tratamento, e o resíduo $y_{it} - \bar y_{i\cdot} = \pm d_i/2$. Então $SQ_{\text{Res}} = \sum_i 2(d_i/2)^2 = \sum_i d_i^2/2$ — a **mesma** soma, organizada de outro jeito.

#### EP de um efeito e o limite de significância

$$\text{Var}(\text{efeito})=\sigma^2\left(\frac{1}{2^{k-1}r}+\frac{1}{2^{k-1}r}\right)=\frac{\sigma^2}{2^{k-2}r}$$


``` r
k <- 4; r <- 2
var_ef <- S2 * (2 / (2^(k - 1) * r))
EP     <- sqrt(var_ef)
lim    <- qt(0.975, g) * EP
c(EP = EP, t_crit = qt(0.975, g), limite = lim)
```

```
##       EP   t_crit   limite 
## 1.607781 2.119905 3.408344
```
Cada razão efeito $/\,\widehat{\text{EP}}$ segue $t_{16}$ sob $H_0$. Critério:

$|\text{efeito}| >$ 2,120 $\times$ 1,61 $=$ 3,41.

Direto, sem esparsidade, sem mediana de efeitos: é o luxo de ter repetição. $F = (\text{efeito}/\text{EP})^2$ reproduz a ANOVA: para $ABC$, $(6,47/1,61)^2 =$ 16,19.

#### Os 15 efeitos em barras

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-biodiesel-efeitos-plot-1.png" alt="Os 15 efeitos estimados do 2⁴ replicado do biodiesel; em laranja os significativos a 5% pelo teste t com erro puro, e as linhas tracejadas marcam o limite de significância." width="80%" />
<p class="caption">(\#fig:c6-biodiesel-efeitos-plot)Os 15 efeitos estimados do 2⁴ replicado do biodiesel; em laranja os significativos a 5% pelo teste t com erro puro, e as linhas tracejadas marcam o limite de significância.</p>
</div>

Linhas tracejadas: $\pm$ 3,41 (limite $t$ com erro puro). Os 10 efeitos cinza se amontoam perto de zero: é a **esparsidade** vista com a repetição disponível — o que os métodos sem repetição vão explorar adiante.

#### Gráficos de efeitos principais

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-bio-principais-1.png" alt="Rendimento médio do biodiesel nos níveis baixo e alto de cada um dos quatro fatores (gráficos de efeitos principais)." width="80%" />
<p class="caption">(\#fig:c6-bio-principais)Rendimento médio do biodiesel nos níveis baixo e alto de cada um dos quatro fatores (gráficos de efeitos principais).</p>
</div>

Só a temperatura tem um efeito médio visível (5,21 pontos). Mas **atenção**: com interações grandes, esse gráfico é uma média de efeitos condicionais muito diferentes — as linhas quase horizontais de $A$, $B$ e $D$ escondem efeitos que trocam de sinal. O gráfico de efeitos principais é o **último**, não o primeiro, a ser lido.

#### Gráficos de interação: as seis duplas

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-bio-interacoes-1.png" alt="Gráficos das seis interações duplas do biodiesel: rendimento médio no primeiro fator, com uma linha para cada nível do segundo." width="80%" />
<p class="caption">(\#fig:c6-bio-interacoes)Gráficos das seis interações duplas do biodiesel: rendimento médio no primeiro fator, com uma linha para cada nível do segundo.</p>
</div>

Retas que se cruzam: $A{\times}C$ (a razão alta ajuda com temperatura alta e atrapalha com baixa), $A{\times}D$ e $B{\times}D$. Quase paralelas: $B{\times}C$, $C{\times}D$. $A{\times}B$ parece moderada, mas ela própria **muda com C** — é a tripla.

#### A interação tripla ABC: AB em cada temperatura

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-bio-abc-1.png" alt="A interação tripla ABC do biodiesel: o perfil razão molar × catalisador em cada temperatura. O padrão se inverte de uma temperatura para a outra." width="80%" />
<p class="caption">(\#fig:c6-bio-abc)A interação tripla ABC do biodiesel: o perfil razão molar × catalisador em cada temperatura. O padrão se inverte de uma temperatura para a outra.</p>
</div>

Com temperatura baixa, aumentar a razão **ajuda** com o catalisador 1 e **derruba** o rendimento com o catalisador 2; com temperatura alta, o padrão **se inverte**. $ABC = (3,65 - (-9,29))/2 =$ 6,47 — o mesmo número da tabela de efeitos.

#### A tripla, em 3D: os tetraedros do biodiesel

Gire: laranja = tetraedro $ABC = +$ ($a, b, c, abc$), azul = $ABC = -$ ($(1), ab, ac, bc$), com a média (sobre D e repetições) em cada vértice. O laranja tem média 83,14% e o azul 76,67%: a diferença é o efeito $ABC$.

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-24eac6302dc9790a3e2f" style="width:760px;height:360px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-24eac6302dc9790a3e2f">{"x":{"visdat":{"1be1b374831f6":["function () ","plotlyVisDat"]},"cur_data":"1be1b374831f6","attrs":{"1be1b374831f6":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b374831f6.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,-1,1],"y":[-1,1,1,-1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"ABC = −","text":["(1): 76,8","ab: 68,5","bc: 79,5","ac: 81,8"],"textposition":"top center","textfont":{"size":13},"hovertext":["A: razão = -1<br>B: catalisador = -1<br>C: temperatura = -1<br><b>(1): 76,8<\/b>","A: razão = 1<br>B: catalisador = 1<br>C: temperatura = -1<br><b>ab: 68,5<\/b>","A: razão = -1<br>B: catalisador = 1<br>C: temperatura = 1<br><b>bc: 79,5<\/b>","A: razão = 1<br>B: catalisador = -1<br>C: temperatura = 1<br><b>ac: 81,8<\/b>"],"hoverinfo":"text","marker":{"size":9,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true},"1be1b374831f6.2":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,-1,1],"y":[1,-1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"ABC = +","text":["b: 85,0","a: 78,8","c: 82,2","abc: 86,5"],"textposition":"top center","textfont":{"size":13},"hovertext":["A: razão = -1<br>B: catalisador = 1<br>C: temperatura = -1<br><b>b: 85,0<\/b>","A: razão = 1<br>B: catalisador = -1<br>C: temperatura = -1<br><b>a: 78,8<\/b>","A: razão = -1<br>B: catalisador = -1<br>C: temperatura = 1<br><b>c: 82,2<\/b>","A: razão = 1<br>B: catalisador = 1<br>C: temperatura = 1<br><b>abc: 86,5<\/b>"],"hoverinfo":"text","marker":{"size":9,"color":"#c46a00","line":{"color":"white","width":1}},"inherit":true},"1be1b374831f6.3":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,1,null,1,-1,null,1,1,null,-1,1,null],"y":[-1,1,null,-1,1,null,-1,-1,null,1,1,null,1,-1,null,1,-1,null],"z":[-1,-1,null,-1,1,null,-1,1,null,-1,1,null,-1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#1f6fb2","width":5},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b374831f6.4":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,1,null,1,-1,null,1,1,null,-1,1,null],"y":[1,-1,null,1,-1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null],"z":[-1,-1,null,-1,1,null,-1,1,null,-1,1,null,-1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#c46a00","width":5},"hoverinfo":"skip","showlegend":false,"inherit":true}},"layout":{"width":760,"height":360,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"A: razão","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"B: catalisador","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"C: temperatura","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"legend":{"orientation":"h","y":-0.02},"hovermode":"closest","showlegend":true},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false,"modeBarButtonsToRemove":["toImage"]},"data":[{"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[-1,1,-1,1],"y":[-1,1,1,-1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"ABC = −","text":["(1): 76,8","ab: 68,5","bc: 79,5","ac: 81,8"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["A: razão = -1<br>B: catalisador = -1<br>C: temperatura = -1<br><b>(1): 76,8<\/b>","A: razão = 1<br>B: catalisador = 1<br>C: temperatura = -1<br><b>ab: 68,5<\/b>","A: razão = -1<br>B: catalisador = 1<br>C: temperatura = 1<br><b>bc: 79,5<\/b>","A: razão = 1<br>B: catalisador = -1<br>C: temperatura = 1<br><b>ac: 81,8<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#1f6fb2","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null},{"x":[-1,1,-1,1],"y":[1,-1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"ABC = +","text":["b: 85,0","a: 78,8","c: 82,2","abc: 86,5"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["A: razão = -1<br>B: catalisador = 1<br>C: temperatura = -1<br><b>b: 85,0<\/b>","A: razão = 1<br>B: catalisador = -1<br>C: temperatura = -1<br><b>a: 78,8<\/b>","A: razão = -1<br>B: catalisador = -1<br>C: temperatura = 1<br><b>c: 82,2<\/b>","A: razão = 1<br>B: catalisador = 1<br>C: temperatura = 1<br><b>abc: 86,5<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#c46a00","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(44,160,44,1)"},"error_x":{"color":"rgba(44,160,44,1)"},"line":{"color":"rgba(44,160,44,1)"},"frame":null},{"x":[-1,1,null,-1,-1,null,-1,1,null,1,-1,null,1,1,null,-1,1],"y":[-1,1,null,-1,1,null,-1,-1,null,1,1,null,1,-1,null,1,-1],"z":[-1,-1,null,-1,1,null,-1,1,null,-1,1,null,-1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#1f6fb2","width":5},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(214,39,40,1)","line":{"color":"rgba(214,39,40,1)"}},"error_y":{"color":"rgba(214,39,40,1)"},"error_x":{"color":"rgba(214,39,40,1)"},"frame":null},{"x":[-1,1,null,-1,-1,null,-1,1,null,1,-1,null,1,1,null,-1,1],"y":[1,-1,null,1,-1,null,1,1,null,-1,-1,null,-1,1,null,-1,1],"z":[-1,-1,null,-1,1,null,-1,1,null,-1,1,null,-1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#c46a00","width":5},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(148,103,189,1)","line":{"color":"rgba(148,103,189,1)"}},"error_y":{"color":"rgba(148,103,189,1)"},"error_x":{"color":"rgba(148,103,189,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c6-bio-abc3d)A interação tripla ABC do biodiesel em três dimensões: os dois tetraedros, com o rendimento médio em cada vértice.</p>
</div>

#### Modelo reduzido (hierárquico)

Mantemos os termos significativos e, pela **hierarquia**, todos os termos de ordem menor contidos neles ($ABC$ exige $A, B, C, AB, AC, BC$; $AD$ e $BD$ exigem $D$):


``` r
fit_red <- lm(Rendimiento ~ Relacion * Catalizador * Temperatura + Agente +
                Relacion:Agente + Catalizador:Agente, data = bio24)
anova(fit_red, fit_full)          # os 5 termos retirados, juntos
```

```
## Analysis of Variance Table
## 
## Model 1: Rendimiento ~ Relacion * Catalizador * Temperatura + Agente + 
##     Relacion:Agente + Catalizador:Agente
## Model 2: Rendimiento ~ Relacion * Catalizador * Temperatura * Agente
##   Res.Df    RSS Df Sum of Sq      F Pr(>F)
## 1     21 473.95                           
## 2     16 330.88  5    143.07 1.3837 0.2822
```

O teste conjunto dos 5 termos retirados ($ABD$, $ACD$, $BCD$, $ABCD$, $CD$) dá $F =$ 1,38 e $p =$ 0,282: não há evidência contra a redução. $R^2$ cai de 0,79 para 0,70.

#### O modelo reduzido: coeficientes


``` r
summary(fit_red)
```

```
## 
## Call:
## lm(formula = Rendimiento ~ Relacion * Catalizador * Temperatura + 
##     Agente + Relacion:Agente + Catalizador:Agente, data = bio24)
## 
## Residuals:
##    Min     1Q Median     3Q    Max 
## -7.597 -2.783 -0.025  2.922  6.984 
## 
## Coefficients:
##                                  Estimate Std. Error t value Pr(>|t|)    
## (Intercept)                      79.90938    0.83981  95.152  < 2e-16 ***
## Relacion                         -0.99687    0.83981  -1.187 0.248473    
## Catalizador                      -0.01562    0.83981  -0.019 0.985332    
## Temperatura                       2.60313    0.83981   3.100 0.005427 ** 
## Agente                            0.14063    0.83981   0.167 0.868619    
## Relacion:Catalizador             -1.40938    0.83981  -1.678 0.108128    
## Relacion:Temperatura              2.64687    0.83981   3.152 0.004812 ** 
## Catalizador:Temperatura           0.52812    0.83981   0.629 0.536220    
## Relacion:Agente                   2.07187    0.83981   2.467 0.022306 *  
## Catalizador:Agente               -1.72188    0.83981  -2.050 0.053024 .  
## Relacion:Catalizador:Temperatura  3.23437    0.83981   3.851 0.000926 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Residual standard error: 4.751 on 21 degrees of freedom
## Multiple R-squared:  0.7013,	Adjusted R-squared:  0.5591 
## F-statistic: 4.931 on 10 and 21 DF,  p-value: 0.001019
```

**Pela ortogonalidade, nenhuma estimativa mudou**: $2\hat\beta_{ABC} =$ 6,469 no reduzido e no completo. Muda o resíduo: 21 gl, $QM =$ 22,57 (erro puro + os 5 termos retirados).

#### Diagnóstico do modelo reduzido

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-bio-diag-1.png" alt="Diagnóstico do modelo reduzido do biodiesel: resíduos padronizados contra ajustados, gráfico quantil-quantil normal e resíduos por repetição." width="80%" />
<p class="caption">(\#fig:c6-bio-diag)Diagnóstico do modelo reduzido do biodiesel: resíduos padronizados contra ajustados, gráfico quantil-quantil normal e resíduos por repetição.</p>
</div>

- **Resíduos × ajustados:** sem funil nem curva; variância aproximadamente constante.
- **QQ normal:** pontos próximos da reta; Shapiro-Wilk $W =$ 0,976, $p =$ 0,668.
- **Por repetição:** a repetição 2 não está sistematicamente acima ou abaixo da 1 (média dos resíduos: -0,05 e 0,05), o que sugere que não houve deriva grande entre as duas rodadas. O arquivo não traz a ordem de execução, então a independência no tempo **não** pode ser verificada diretamente.

#### Que combinação escolher?

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Trat </th>
   <th style="text-align:center;"> A </th>
   <th style="text-align:center;"> B </th>
   <th style="text-align:center;"> C </th>
   <th style="text-align:center;"> D </th>
   <th style="text-align:center;"> Média observada </th>
   <th style="text-align:center;"> Previsto (reduzido) </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> b </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> 91,65 </td>
   <td style="text-align:center;"> 88,70 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> abcd </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> 88,70 </td>
   <td style="text-align:center;"> 86,99 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> abc </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> 84,30 </td>
   <td style="text-align:center;"> 86,01 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> acd </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> 85,85 </td>
   <td style="text-align:center;"> 85,76 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> bc </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> 83,25 </td>
   <td style="text-align:center;"> 83,20 </td>
  </tr>
</tbody>
</table>

O modelo reduzido aponta b (previsto 88,70%, intervalo de confiança (IC) de 95% para a média: 82,91 a 94,50%), seguido de perto por abcd e abc. As diferenças entre os primeiros colocados são menores que o EP de uma média prevista — **não** há um vencedor claro, e uma confirmação com novas corridas nessas condições é o passo seguinte natural.

### O mesmo $2^4$ sem repetição {#biodiesel-sem-repeticao}

#### Fingindo uma única repetição

Na prática, rodar o $2^4$ duas vezes é caro. Usemos **só a repetição 1** e vejamos o que os métodos sem repetição recuperam:


``` r
rep1    <- bio24 %>% filter(rep == 1)
mod_sat <- lm(Rendimiento ~ Relacion * Catalizador * Temperatura * Agente, data = rep1)
mod_sat$df.residual                   # zero gl de resíduo: não há erro puro
```

```
## [1] 0
```

``` r
ef <- sort(2 * coef(mod_sat)[-1], decreasing = TRUE)
names(ef) <- rot_ef(names(ef))
round(ef, 2)
```

```
##   ABC    AC   ABD   ACD     C    AD     D     B    BC   BCD     A    CD    AB 
##  8.29  2.56  2.39  2.34  2.09  1.76  1.69  1.59  0.61  0.34 -0.61 -0.79 -1.29 
##    BD  ABCD 
## -2.19 -3.04
```

#### Saída 1, agrupar as interações altas: um erro instrutivo

Se supusermos que todas as triplas e a quádrupla são nulas, elas viram um "erro" de 5 gl:


``` r
mod_pool <- lm(Rendimiento ~ (Relacion + Catalizador + Temperatura + Agente)^2, data = rep1)
anova(mod_pool)[, c("Df", "F value", "Pr(>F)")] %>% round(3)
```

```
##                         Df F value Pr(>F)
## Relacion                 1   0.021  0.890
## Catalizador              1   0.141  0.722
## Temperatura              1   0.244  0.642
## Agente                   1   0.160  0.706
## Relacion:Catalizador     1   0.093  0.773
## Relacion:Temperatura     1   0.368  0.571
## Relacion:Agente          1   0.174  0.694
## Catalizador:Temperatura  1   0.021  0.890
## Catalizador:Agente       1   0.268  0.627
## Temperatura:Agente       1   0.035  0.859
## Residuals                5
```

Resultado: **nada** é significativo, e o maior efeito ($ABC =$ 8,29) foi **jogado dentro do erro**, inflando o $QM$ residual para 71,35 (contra 20,68 de erro puro). A hipótese de hierarquia, aqui, é falsa — e agrupar às cegas apaga exatamente o que importava.

#### Saída 2: gráfico meio-normal de Daniel

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-halfnormal-1.png" alt="Gráfico meio-normal de Daniel dos 15 efeitos do biodiesel calculados só com a repetição 1; a reta tracejada passa pela origem com inclinação igual ao pseudoerro-padrão de Lenth." width="80%" />
<p class="caption">(\#fig:c6-halfnormal)Gráfico meio-normal de Daniel dos 15 efeitos do biodiesel calculados só com a repetição 1; a reta tracejada passa pela origem com inclinação igual ao pseudoerro-padrão de Lenth.</p>
</div>

Os 14 menores efeitos seguem aproximadamente uma reta pela origem: são compatíveis com ruído. **Só** $ABC$ (8,29) se descola claramente para cima. $ABCD$, $AC$ e as demais ficam na reta ou perto dela.

#### Saída 3: Lenth, à mão

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> i </th>
   <th style="text-align:center;"> Termo </th>
   <th style="text-align:center;"> |efeito| </th>
   <th style="text-align:center;">  </th>
   <th style="text-align:center;"> i </th>
   <th style="text-align:center;"> Termo </th>
   <th style="text-align:center;"> |efeito| </th>
   <th style="text-align:center;">  </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> BCD </td>
   <td style="text-align:center;"> 0,34 </td>
   <td style="text-align:center;">  </td>
   <td style="text-align:center;"> 9 </td>
   <td style="text-align:center;"> C </td>
   <td style="text-align:center;"> 2,09 </td>
   <td style="text-align:center;">  </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> BC </td>
   <td style="text-align:center;"> 0,61 </td>
   <td style="text-align:center;">  </td>
   <td style="text-align:center;"> 10 </td>
   <td style="text-align:center;"> BD </td>
   <td style="text-align:center;"> 2,19 </td>
   <td style="text-align:center;">  </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> A </td>
   <td style="text-align:center;"> 0,61 </td>
   <td style="text-align:center;">  </td>
   <td style="text-align:center;"> 11 </td>
   <td style="text-align:center;"> ACD </td>
   <td style="text-align:center;"> 2,34 </td>
   <td style="text-align:center;">  </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> CD </td>
   <td style="text-align:center;"> 0,79 </td>
   <td style="text-align:center;">  </td>
   <td style="text-align:center;"> 12 </td>
   <td style="text-align:center;"> ABD </td>
   <td style="text-align:center;"> 2,39 </td>
   <td style="text-align:center;">  </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> AB </td>
   <td style="text-align:center;"> 1,29 </td>
   <td style="text-align:center;">  </td>
   <td style="text-align:center;"> 13 </td>
   <td style="text-align:center;"> AC </td>
   <td style="text-align:center;"> 2,56 </td>
   <td style="text-align:center;">  </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> B </td>
   <td style="text-align:center;"> 1,59 </td>
   <td style="text-align:center;">  </td>
   <td style="text-align:center;"> 14 </td>
   <td style="text-align:center;"> ABCD </td>
   <td style="text-align:center;"> 3,04 </td>
   <td style="text-align:center;">  </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 7 </td>
   <td style="text-align:center;"> D </td>
   <td style="text-align:center;"> 1,69 </td>
   <td style="text-align:center;">  </td>
   <td style="text-align:center;"> 15 </td>
   <td style="text-align:center;"> ABC </td>
   <td style="text-align:center;"> 8,29 </td>
   <td style="text-align:center;">  </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 8 </td>
   <td style="text-align:center;"> AD </td>
   <td style="text-align:center;"> 1,76 </td>
   <td style="text-align:center;"> ← mediana </td>
   <td style="text-align:center;">  </td>
   <td style="text-align:center;">  </td>
   <td style="text-align:center;">  </td>
   <td style="text-align:center;">  </td>
  </tr>
</tbody>
</table>

1. Mediana dos 15 $|e_i|$ (o 8º) $=$ 1,76, e $s_0 = 1{,}5\times$ 1,76 $=$ 2,644.
2. Corte $2{,}5\,s_0 =$ 6,61: sai só ABC; mediana dos 14 restantes $=$ 1,725, e $\text{PSE} =$ 2,588.
3. $d = 15/3 = 5$ gl: $\text{ME} = t_{0{,}975;5}\times\text{PSE} =$ 2,571 $\times$ 2,588 $=$ 6,65; $\gamma =$ 0,9983, $\text{SME} = t_{\gamma;5}\times\text{PSE} =$ 5,219 $\times$ 2,588 $=$ 13,50.

#### Lenth: Pareto com ME e SME

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-pareto-1.png" alt="Gráfico de Pareto dos valores absolutos dos 15 efeitos (só a repetição 1), com a margem de erro (ME) e a margem de erro simultânea (SME) de Lenth." width="80%" />
<p class="caption">(\#fig:c6-pareto)Gráfico de Pareto dos valores absolutos dos 15 efeitos (só a repetição 1), com a margem de erro (ME) e a margem de erro simultânea (SME) de Lenth.</p>
</div>

$ABC$ (8,29) passa da ME (6,65) mas **não** da SME (13,50): "possivelmente ativo". Nenhum outro passa da ME.

#### Com uma repetição × com duas: o que se perdeu

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Termo </th>
   <th style="text-align:center;"> 2 rep.: efeito </th>
   <th style="text-align:center;"> 2 rep.: p </th>
   <th style="text-align:center;"> 1 rep.: efeito </th>
   <th style="text-align:center;"> 1 rep.: Lenth </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> ABC </td>
   <td style="text-align:center;"> 6,47 </td>
   <td style="text-align:center;"> &lt; 0,001 </td>
   <td style="text-align:center;"> 8,29 </td>
   <td style="text-align:center;"> &gt; ME </td>
  </tr>
  <tr>
   <td style="text-align:left;"> AC </td>
   <td style="text-align:center;"> 5,29 </td>
   <td style="text-align:center;"> 0,005 </td>
   <td style="text-align:center;"> 2,56 </td>
   <td style="text-align:center;"> — </td>
  </tr>
  <tr>
   <td style="text-align:left;"> C </td>
   <td style="text-align:center;"> 5,21 </td>
   <td style="text-align:center;"> 0,005 </td>
   <td style="text-align:center;"> 2,09 </td>
   <td style="text-align:center;"> — </td>
  </tr>
  <tr>
   <td style="text-align:left;"> AD </td>
   <td style="text-align:center;"> 4,14 </td>
   <td style="text-align:center;"> 0,020 </td>
   <td style="text-align:center;"> 1,76 </td>
   <td style="text-align:center;"> — </td>
  </tr>
  <tr>
   <td style="text-align:left;"> BD </td>
   <td style="text-align:center;"> -3,44 </td>
   <td style="text-align:center;"> 0,048 </td>
   <td style="text-align:center;"> -2,19 </td>
   <td style="text-align:center;"> — </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ABD </td>
   <td style="text-align:center;"> 2,99 </td>
   <td style="text-align:center;"> 0,081 </td>
   <td style="text-align:center;"> 2,39 </td>
   <td style="text-align:center;"> — </td>
  </tr>
  <tr>
   <td style="text-align:left;"> AB </td>
   <td style="text-align:center;"> -2,82 </td>
   <td style="text-align:center;"> 0,099 </td>
   <td style="text-align:center;"> -1,29 </td>
   <td style="text-align:center;"> — </td>
  </tr>
</tbody>
</table>

- Com duas repetições (erro puro, 16 gl), 5 termos têm $p < 0{,}05$. Com uma só, Lenth acerta o dominante ($ABC$) e perde os outros quatro.
- Não é defeito do método: com 16 corridas e $\sigma \approx$ 4,5, o EP de um efeito é 2,27, e efeitos de 4–5 pontos simplesmente não se distinguem do ruído. É **poder**, não viés.
- E os efeitos da repetição 1 **não** são os do conjunto completo (ex.: $AC$ caiu para 2,56): uma repetição é uma amostra mais ruidosa da mesma realidade.

### Confusão no biodiesel {#biodiesel-confusao}

#### Confusão no biodiesel: 2 blocos de 8, ABCD confundido

Suponha que as 16 corridas de uma repetição só coubessem em **2 lotes de óleo** de 8 corridas. Contraste definidor $ABCD$: $L = x_1 + x_2 + x_3 + x_4 \bmod 2$.

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Bloco </th>
   <th style="text-align:left;"> Tratamentos </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> Bloco 1 (principal, ABCD = +) </td>
   <td style="text-align:left;"> (1), ab, ac, bc, ad, bd, cd, abcd </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Bloco 2 (alternativo, ABCD = −) </td>
   <td style="text-align:left;"> a, b, c, abc, d, abd, acd, bcd </td>
  </tr>
</tbody>
</table>

- O bloco principal tem $(1)$ e todo tratamento com número **par** de letras; o alternativo, os de número ímpar ($a\cdot$ principal).
- Cada bloco é um $2^{4-1}$: dentro dele, cada efeito principal e cada dupla e tripla aparecem balanceados.
- Perde-se só $ABCD$, que na análise com duas repetições tinha $p =$ 0,148 — escolha coerente com a hierarquia.

#### Confusão do ABCD com o bloco: colinearidade em ação


``` r
comb <- rep1 %>%
  mutate(ABCD  = Relacion * Catalizador * Temperatura * Agente,
         bloco = factor(if_else(ABCD > 0, "Bloco 1", "Bloco 2")))

cor(comb$ABCD, as.numeric(comb$bloco))   # correlação perfeita (em módulo): mesma coluna
```

```
## [1] -1
```

``` r
mod_conf <- lm(Rendimiento ~ Relacion * Catalizador * Temperatura * Agente + bloco, data = comb)
coef(mod_conf)[c("blocoBloco 2", "Relacion:Catalizador:Temperatura:Agente")]
```

```
##                            blocoBloco 2 Relacion:Catalizador:Temperatura:Agente 
##                                  3.0375                                      NA
```

O `NA` na interação de 4ª ordem é o R relatando que as duas colunas de $\mathbf X$ colidem (o `lm()` descarta a coluna **mais nova** na ordem da fórmula). **Não existe** informação nos dados para separar o efeito de bloco do efeito $ABCD$.

#### E se tivéssemos escolhido mal o gerador?

$\mathbf X'\mathbf X$ não distingue "efeito sem importância" de "efeito crucial" — só a escolha do gerador decide. Suponha que, por logística, as corridas de temperatura alta fossem feitas numa segunda-feira e as de temperatura baixa numa terça: **dia** e **Temperatura** viram a mesma coluna.


``` r
comb_ruim <- rep1 %>% mutate(dia = factor(if_else(Temperatura > 0, "Segunda", "Terca")))

mod_so_temp <- lm(Rendimiento ~ Relacion * Catalizador * Temperatura * Agente, data = comb_ruim)
mod_so_dia  <- lm(Rendimiento ~ Relacion * Catalizador * Agente * dia, data = comb_ruim)

max(abs(fitted(mod_so_temp) - fitted(mod_so_dia)))   # zero: previsões idênticas, ponto a ponto
```

```
## [1] 0
```

Os dois modelos preveem **exatamente o mesmo valor** em cada corrida. Diferente de confundir $ABCD$ (que ninguém esperava ser grande), aqui não há como saber, **nem em princípio**, se o ganho de rendimento veio da temperatura ou de algo que mudou de um dia para o outro (calibração, umidade do ar). O próprio desenho apagou a distinção.

#### Confusão parcial com as duas repetições do biodiesel

Agora cada repetição em 2 blocos de 8, com geradores **diferentes**: $ABCD$ na repetição 1 e $ABC$ na repetição 2 (4 blocos ao todo).


``` r
bio_bl <- bio24 %>% mutate(
  gerador = ifelse(rep == 1, Relacion * Catalizador * Temperatura * Agente,
                             Relacion * Catalizador * Temperatura),
  bloco = factor(paste0("rep", rep, ifelse(gerador > 0, "+", "-"))))
table(bio_bl$bloco)
```

```
## 
## rep1- rep1+ rep2- rep2+ 
##     8     8     8     8
```

``` r
fit_parc <- lm(Rendimiento ~ bloco + Relacion * Catalizador * Temperatura * Agente, data = bio_bl)
ep <- 2 * coef(summary(fit_parc))[, "Std. Error"]
round(ep[c("Relacion", "Relacion:Catalizador:Temperatura", "Relacion:Catalizador:Temperatura:Agente")], 3)
```

```
##                                Relacion        Relacion:Catalizador:Temperatura 
##                                   1.700                                   2.404 
## Relacion:Catalizador:Temperatura:Agente 
##                                   2.404
```

$ABC$ e $ABCD$ continuam estimáveis, cada um com a informação de **uma** repetição: EP 2,40 contra 1,70 dos demais (razão 1,41).

## Fatoriais $3^k$: ideia geral e confusão com $AB^2$ {#fatoriais-3k}

Quando um fator tem três níveis igualmente espaçados (por exemplo, para permitir a estimação de
curvatura, não só de tendência linear), o fatorial correspondente é um $3^k$: $3^k$ tratamentos,
cada efeito principal com $3-1=2$ graus de liberdade (que podem, por sua vez, ser decompostos em
componentes linear e quadrático — ver polinômios ortogonais, Capítulo 3), e interações com graus
de liberdade multiplicativos — por exemplo, $2 \times 2 = 4$ graus de liberdade para uma interação
dupla $A{\times}B$ em um $3^2$.

```{=html}
<div class="caixa-aplicacao">
<strong>Aplicação — Usinagem: velocidade de corte e ângulo em um 3²</strong><br>
Um experimento de usinagem mede a energia de corte consumida em função da <strong>velocidade de
corte</strong> (três níveis: 2,3, 3,4 e 4,5 m/s) e do <strong>ângulo de saída da ferramenta</strong>
(três níveis: 20°, 40° e 60°) — um $3^2$ completo, com quatro repetições por combinação (36
corridas). Retomaremos este mesmo conjunto de dados no capítulo sobre superfície de resposta.
</div>
```

As três velocidades e os três ângulos variam independentemente, cada combinação repetida, o que
permite estimar a curvatura em cada direção. Na oficina, o operador aumenta o ângulo quando aumenta
a velocidade, para não queimar a ferramenta; os registros cairiam sobre uma faixa estreita e a
forma da superfície ficaria invisível.

Assim como no $2^k$, dividir um $3^k$ em blocos exige confundir algum efeito com o bloco. A
construção decompõe a interação em **componentes ortogonais de dois graus de liberdade cada**,
$AB$ e $AB^2$ (ou, equivalentemente, $A^2B$), em vez de tratar $A{\times}B$ como um bloco único:
a interação dupla de um $3^2$ tem $2\times2=4$ graus de liberdade, que se repartem exatamente
nesses dois componentes ($2+2=4$). Como o bloco consome $3-1=2$ graus de liberdade, é
preciso escolher *um* componente específico para confundir, e a notação $AB^2$ indica o contraste
$L = i + 2j \pmod 3$, onde $i$ e $j$ são os níveis (codificados $0,1,2$) de $A$ e $B$. Valores de
$L$ iguais a $0$, $1$ e $2$ definem três blocos de tamanho $3^{k-1}$:

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:tabela-ab2)Designação de blocos por AB² em um 3² (ilustração conceitual)</caption>
 <thead>
  <tr>
   <th style="text-align:right;"> A </th>
   <th style="text-align:right;"> B </th>
   <th style="text-align:right;"> L </th>
   <th style="text-align:left;"> Bloco </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:right;"> 0 </td>
   <td style="text-align:right;"> 0 </td>
   <td style="text-align:right;"> 0 </td>
   <td style="text-align:left;"> Bloco 1 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:right;"> 0 </td>
   <td style="text-align:left;"> Bloco 1 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 2 </td>
   <td style="text-align:right;"> 2 </td>
   <td style="text-align:right;"> 0 </td>
   <td style="text-align:left;"> Bloco 1 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 0 </td>
   <td style="text-align:right;"> 2 </td>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:left;"> Bloco 2 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:right;"> 0 </td>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:left;"> Bloco 2 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 2 </td>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:left;"> Bloco 2 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 0 </td>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:right;"> 2 </td>
   <td style="text-align:left;"> Bloco 3 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 1 </td>
   <td style="text-align:right;"> 2 </td>
   <td style="text-align:right;"> 2 </td>
   <td style="text-align:left;"> Bloco 3 </td>
  </tr>
  <tr>
   <td style="text-align:right;"> 2 </td>
   <td style="text-align:right;"> 0 </td>
   <td style="text-align:right;"> 2 </td>
   <td style="text-align:left;"> Bloco 3 </td>
  </tr>
</tbody>
</table>

A lógica é a mesma do $2^k$: o contraste $AB^2$ (que mistura um componente da interação
$A{\times}B$) fica confundido com o bloco, e o custo é aceitável se julgarmos, a priori, que esse
componente específico da interação é o menos relevante para a pergunta de pesquisa. Fatoriais
$3^k$ com $k \geq 3$ seguem a mesma lógica, usando geradores da forma $AB^2C$, e são discutidos em
detalhe por @montgomery2017design (Cap. 9) e @boxhunterhunter2005.

### Por que três níveis, polinômios ortogonais e a energia de corte {#energia-corte-3k}

#### Por que três níveis? Dois pontos não veem curvatura

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-tres-niveis-intuicao-1.png" alt="Três respostas verdadeiras diferentes (linear, côncava e convexa) que passam pelos mesmos dois pontos nos níveis −1 e +1: com dois níveis, a curvatura é invisível." width="100%" />
<p class="caption">(\#fig:c6-tres-niveis-intuicao)Três respostas verdadeiras diferentes (linear, côncava e convexa) que passam pelos mesmos dois pontos nos níveis −1 e +1: com dois níveis, a curvatura é invisível.</p>
</div>

Três respostas verdadeiras **completamente diferentes** passam pelos **mesmos** dois pontos pretos. Um desenho de dois níveis só observa os pontos pretos: não distingue as três formas, nem com mil repetições. O ponto branco no nível **médio** é o que separa as três. Com $m$ níveis estima-se um polinômio de grau $m-1$; com 3 níveis, até a **parábola** — o mínimo para falar de máximo ou mínimo interior.

#### O fatorial $3^k$: notação e graus de liberdade

Cada fator em três níveis igualmente espaçados, codificados $0, 1, 2$ (baixo, médio, alto) ou $-1, 0, +1$. Um tratamento é uma sequência de dígitos: no $3^3$, `021` = $A$ baixo, $B$ alto, $C$ médio.

<table class="table table-condensed" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> k </th>
   <th style="text-align:center;"> Tratamentos (3^k) </th>
   <th style="text-align:center;"> gl de cada efeito principal </th>
   <th style="text-align:center;"> gl de cada interação dupla </th>
   <th style="text-align:center;"> gl de cada interação tripla </th>
   <th style="text-align:center;"> Componentes de 2 gl, (3^k - 1)/2 </th>
   <th style="text-align:center;"> Corridas de um 2^k </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 9 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> — </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 4 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 27 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 8 </td>
   <td style="text-align:center;"> 13 </td>
   <td style="text-align:center;"> 8 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 81 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 8 </td>
   <td style="text-align:center;"> 40 </td>
   <td style="text-align:center;"> 16 </td>
  </tr>
</tbody>
</table>

- Um efeito principal tem $3-1=2$ graus de liberdade (gl); uma interação de $r$ fatores, $2^r$ gl.
- Os $3^k - 1$ gl de tratamento se repartem em $(3^k-1)/2$ **componentes de 2 gl cada** — é essa a unidade de trabalho do $3^k$ (no $2^k$, era o contraste de 1 gl).
- O custo cresce depressa: um $3^4$ tem 81 tratamentos contra 16 do $2^4$. Daí o interesse em blocos e frações.

#### O $3^3$ completo no espaço: gire o cubo

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-c71140a6fc6c712207c4" style="width:80%;height:370px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-c71140a6fc6c712207c4">{"x":{"visdat":{"1be1b1229b7e4":["function () ","plotlyVisDat"]},"cur_data":"1be1b1229b7e4","attrs":{"1be1b1229b7e4":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b1229b7e4.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,-1,1,-1,1,-1,1],"y":[-1,-1,1,1,-1,-1,1,1],"z":[-1,-1,-1,-1,1,1,1,1],"type":"scatter3d","mode":"markers","name":"Vértices (o 2³)","hovertext":["A = -1<br>B = -1<br>C = -1<br>tratamento 000","A = 1<br>B = -1<br>C = -1<br>tratamento 200","A = -1<br>B = 1<br>C = -1<br>tratamento 020","A = 1<br>B = 1<br>C = -1<br>tratamento 220","A = -1<br>B = -1<br>C = 1<br>tratamento 002","A = 1<br>B = -1<br>C = 1<br>tratamento 202","A = -1<br>B = 1<br>C = 1<br>tratamento 022","A = 1<br>B = 1<br>C = 1<br>tratamento 222"],"hoverinfo":"text","marker":{"size":9,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true},"1be1b1229b7e4.2":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[0,-1,1,0,-1,1,-1,1,0,-1,1,0],"y":[-1,0,0,1,-1,-1,1,1,-1,0,0,1],"z":[-1,-1,-1,-1,0,0,0,0,1,1,1,1],"type":"scatter3d","mode":"markers","name":"Meio das arestas","hovertext":["A = 0<br>B = -1<br>C = -1<br>tratamento 100","A = -1<br>B = 0<br>C = -1<br>tratamento 010","A = 1<br>B = 0<br>C = -1<br>tratamento 210","A = 0<br>B = 1<br>C = -1<br>tratamento 120","A = -1<br>B = -1<br>C = 0<br>tratamento 001","A = 1<br>B = -1<br>C = 0<br>tratamento 201","A = -1<br>B = 1<br>C = 0<br>tratamento 021","A = 1<br>B = 1<br>C = 0<br>tratamento 221","A = 0<br>B = -1<br>C = 1<br>tratamento 102","A = -1<br>B = 0<br>C = 1<br>tratamento 012","A = 1<br>B = 0<br>C = 1<br>tratamento 212","A = 0<br>B = 1<br>C = 1<br>tratamento 122"],"hoverinfo":"text","marker":{"size":9,"color":"#c46a00","line":{"color":"white","width":1}},"inherit":true},"1be1b1229b7e4.3":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[0,0,-1,1,0,0],"y":[0,-1,0,0,1,0],"z":[-1,0,0,0,0,1],"type":"scatter3d","mode":"markers","name":"Centro das faces","hovertext":["A = 0<br>B = 0<br>C = -1<br>tratamento 110","A = 0<br>B = -1<br>C = 0<br>tratamento 101","A = -1<br>B = 0<br>C = 0<br>tratamento 011","A = 1<br>B = 0<br>C = 0<br>tratamento 211","A = 0<br>B = 1<br>C = 0<br>tratamento 121","A = 0<br>B = 0<br>C = 1<br>tratamento 112"],"hoverinfo":"text","marker":{"size":9,"color":"#2e8b57","line":{"color":"white","width":1}},"inherit":true},"1be1b1229b7e4.4":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":0,"y":0,"z":0,"type":"scatter3d","mode":"markers","name":"Centro","hovertext":"A = 0<br>B = 0<br>C = 0<br>tratamento 111","hoverinfo":"text","marker":{"size":9,"color":"#b03030","line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":370,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"A","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"B","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"C","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"legend":{"orientation":"h","y":-0.02},"hovermode":"closest","showlegend":true},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false,"modeBarButtonsToRemove":["toImage"]},"data":[{"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[-1,1,-1,1,-1,1,-1,1],"y":[-1,-1,1,1,-1,-1,1,1],"z":[-1,-1,-1,-1,1,1,1,1],"type":"scatter3d","mode":"markers","name":"Vértices (o 2³)","hovertext":["A = -1<br>B = -1<br>C = -1<br>tratamento 000","A = 1<br>B = -1<br>C = -1<br>tratamento 200","A = -1<br>B = 1<br>C = -1<br>tratamento 020","A = 1<br>B = 1<br>C = -1<br>tratamento 220","A = -1<br>B = -1<br>C = 1<br>tratamento 002","A = 1<br>B = -1<br>C = 1<br>tratamento 202","A = -1<br>B = 1<br>C = 1<br>tratamento 022","A = 1<br>B = 1<br>C = 1<br>tratamento 222"],"hoverinfo":["text","text","text","text","text","text","text","text"],"marker":{"color":"#1f6fb2","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null},{"x":[0,-1,1,0,-1,1,-1,1,0,-1,1,0],"y":[-1,0,0,1,-1,-1,1,1,-1,0,0,1],"z":[-1,-1,-1,-1,0,0,0,0,1,1,1,1],"type":"scatter3d","mode":"markers","name":"Meio das arestas","hovertext":["A = 0<br>B = -1<br>C = -1<br>tratamento 100","A = -1<br>B = 0<br>C = -1<br>tratamento 010","A = 1<br>B = 0<br>C = -1<br>tratamento 210","A = 0<br>B = 1<br>C = -1<br>tratamento 120","A = -1<br>B = -1<br>C = 0<br>tratamento 001","A = 1<br>B = -1<br>C = 0<br>tratamento 201","A = -1<br>B = 1<br>C = 0<br>tratamento 021","A = 1<br>B = 1<br>C = 0<br>tratamento 221","A = 0<br>B = -1<br>C = 1<br>tratamento 102","A = -1<br>B = 0<br>C = 1<br>tratamento 012","A = 1<br>B = 0<br>C = 1<br>tratamento 212","A = 0<br>B = 1<br>C = 1<br>tratamento 122"],"hoverinfo":["text","text","text","text","text","text","text","text","text","text","text","text"],"marker":{"color":"#c46a00","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(44,160,44,1)"},"error_x":{"color":"rgba(44,160,44,1)"},"line":{"color":"rgba(44,160,44,1)"},"frame":null},{"x":[0,0,-1,1,0,0],"y":[0,-1,0,0,1,0],"z":[-1,0,0,0,0,1],"type":"scatter3d","mode":"markers","name":"Centro das faces","hovertext":["A = 0<br>B = 0<br>C = -1<br>tratamento 110","A = 0<br>B = -1<br>C = 0<br>tratamento 101","A = -1<br>B = 0<br>C = 0<br>tratamento 011","A = 1<br>B = 0<br>C = 0<br>tratamento 211","A = 0<br>B = 1<br>C = 0<br>tratamento 121","A = 0<br>B = 0<br>C = 1<br>tratamento 112"],"hoverinfo":["text","text","text","text","text","text"],"marker":{"color":"#2e8b57","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(214,39,40,1)"},"error_x":{"color":"rgba(214,39,40,1)"},"line":{"color":"rgba(214,39,40,1)"},"frame":null},{"x":[0],"y":[0],"z":[0],"type":"scatter3d","mode":"markers","name":"Centro","hovertext":"A = 0<br>B = 0<br>C = 0<br>tratamento 111","hoverinfo":"text","marker":{"color":"#b03030","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(148,103,189,1)"},"error_x":{"color":"rgba(148,103,189,1)"},"line":{"color":"rgba(148,103,189,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c6-tres3-3d)O fatorial 3³ completo no espaço: os 8 vértices formam o 2³, e os outros 19 pontos estão nas arestas, nas faces e no centro.</p>
</div>

Gire e passe o mouse: os 8 vértices são o $2^3$; os outros 19 pontos (arestas, faces, centro) são o que o terceiro nível acrescenta — e o que permite estimar curvatura.

#### Componentes linear e quadrático: polinômios ortogonais

Com três níveis igualmente espaçados, os 2 gl de um efeito principal se dividem em dois contrastes ortogonais de 1 gl:

$$\text{Linear: } \mathbf{c}_L = (-1,\ 0,\ +1) \qquad\qquad \text{Quadrático: } \mathbf{c}_Q = (+1,\ -2,\ +1)$$

- $\mathbf{c}_L$ compara os extremos (tendência); $\mathbf{c}_Q$ compara o meio com a média dos extremos (curvatura). $\mathbf{c}_L'\mathbf{c}_Q = -1+0+1 = 0$ e $\mathbf{1}'\mathbf{c}_L=\mathbf{1}'\mathbf{c}_Q=0$: contrastes ortogonais.
- Com totais de nível $T_0, T_1, T_2$, cada um somando $n$ observações: $$\text{SQ}_L = \frac{(T_2 - T_0)^2}{2n}, \qquad \text{SQ}_Q = \frac{(T_0 - 2T_1 + T_2)^2}{6n}, \qquad \text{SQ}_L + \text{SQ}_Q = \text{SQ}_A .$$
- Em notação matricial, a coluna de $A$ no modelo é substituída por duas colunas, $\mathbf{x}_{A_L}$ e $\mathbf{x}_{A_Q}$, ortogonais entre si e ao intercepto; num desenho balanceado, $\mathbf{X}'\mathbf{X}$ fica diagonal e cada componente tem sua própria linha na ANOVA (análise de variância).
- Interações também se decompõem: $A{\times}B$ (4 gl) $= A_LB_L + A_LB_Q + A_QB_L + A_QB_Q$, com colunas formadas pelo **produto** das colunas de contraste.

`contr.poly(3)` do R devolve os mesmos vetores, normalizados.

#### Exemplo condutor: energia de corte, um $3^2$ com 4 repetições

**Pergunta causal:** quanto mudaria a energia de corte se a mesma peça fosse usinada com outra **velocidade** (m/s) ou outro **ângulo de saída** (°)? 9 combinações × 4 repetições = 36 corridas.


``` r
energia <- read_csv("data/energia.csv", show_col_types = FALSE) %>%
  mutate(i = match(Velocidad, sort(unique(Velocidad))) - 1,   # nível da velocidade: 0, 1, 2
         j = match(angulo,    sort(unique(angulo)))    - 1,   # nível do ângulo:     0, 1, 2
         rep = rep(1:4, each = 9))
```

<table class="table table-condensed" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Trat. (ij) </th>
   <th style="text-align:center;"> Velocidade (m/s) </th>
   <th style="text-align:center;"> Ângulo (°) </th>
   <th style="text-align:center;"> Rep. 1 </th>
   <th style="text-align:center;"> Rep. 2 </th>
   <th style="text-align:center;"> Rep. 3 </th>
   <th style="text-align:center;"> Rep. 4 </th>
   <th style="text-align:center;"> Média </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 00 </td>
   <td style="text-align:center;"> 2,3 </td>
   <td style="text-align:center;"> 20 </td>
   <td style="text-align:center;"> 0,048 </td>
   <td style="text-align:center;"> 0,067 </td>
   <td style="text-align:center;"> 0,103 </td>
   <td style="text-align:center;"> 0,097 </td>
   <td style="text-align:center;"> 0,079 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 01 </td>
   <td style="text-align:center;"> 2,3 </td>
   <td style="text-align:center;"> 40 </td>
   <td style="text-align:center;"> 0,030 </td>
   <td style="text-align:center;"> 0,041 </td>
   <td style="text-align:center;"> 0,037 </td>
   <td style="text-align:center;"> 0,036 </td>
   <td style="text-align:center;"> 0,036 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 02 </td>
   <td style="text-align:center;"> 2,3 </td>
   <td style="text-align:center;"> 60 </td>
   <td style="text-align:center;"> 0,045 </td>
   <td style="text-align:center;"> 0,042 </td>
   <td style="text-align:center;"> 0,028 </td>
   <td style="text-align:center;"> 0,022 </td>
   <td style="text-align:center;"> 0,034 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 10 </td>
   <td style="text-align:center;"> 3,4 </td>
   <td style="text-align:center;"> 20 </td>
   <td style="text-align:center;"> 0,088 </td>
   <td style="text-align:center;"> 0,097 </td>
   <td style="text-align:center;"> 0,108 </td>
   <td style="text-align:center;"> 0,077 </td>
   <td style="text-align:center;"> 0,092 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 11 </td>
   <td style="text-align:center;"> 3,4 </td>
   <td style="text-align:center;"> 40 </td>
   <td style="text-align:center;"> 0,054 </td>
   <td style="text-align:center;"> 0,047 </td>
   <td style="text-align:center;"> 0,052 </td>
   <td style="text-align:center;"> 0,034 </td>
   <td style="text-align:center;"> 0,047 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 12 </td>
   <td style="text-align:center;"> 3,4 </td>
   <td style="text-align:center;"> 60 </td>
   <td style="text-align:center;"> 0,035 </td>
   <td style="text-align:center;"> 0,035 </td>
   <td style="text-align:center;"> 0,022 </td>
   <td style="text-align:center;"> 0,043 </td>
   <td style="text-align:center;"> 0,034 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 20 </td>
   <td style="text-align:center;"> 4,5 </td>
   <td style="text-align:center;"> 20 </td>
   <td style="text-align:center;"> 0,086 </td>
   <td style="text-align:center;"> 0,110 </td>
   <td style="text-align:center;"> 0,078 </td>
   <td style="text-align:center;"> 0,067 </td>
   <td style="text-align:center;"> 0,085 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 21 </td>
   <td style="text-align:center;"> 4,5 </td>
   <td style="text-align:center;"> 40 </td>
   <td style="text-align:center;"> 0,041 </td>
   <td style="text-align:center;"> 0,039 </td>
   <td style="text-align:center;"> 0,043 </td>
   <td style="text-align:center;"> 0,055 </td>
   <td style="text-align:center;"> 0,044 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 22 </td>
   <td style="text-align:center;"> 4,5 </td>
   <td style="text-align:center;"> 60 </td>
   <td style="text-align:center;"> 0,023 </td>
   <td style="text-align:center;"> 0,034 </td>
   <td style="text-align:center;"> 0,024 </td>
   <td style="text-align:center;"> 0,028 </td>
   <td style="text-align:center;"> 0,027 </td>
  </tr>
</tbody>
</table>

#### Olhando os dados antes de qualquer modelo

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-energia-explo-1.png" alt="Energia de corte por ângulo e por velocidade: à esquerda, a energia média cai com o ângulo, com curvatura; à direita, a relação com a velocidade em cada ângulo." width="100%" />
<p class="caption">(\#fig:c6-energia-explo)Energia de corte por ângulo e por velocidade: à esquerda, a energia média cai com o ângulo, com curvatura; à direita, a relação com a velocidade em cada ângulo.</p>
</div>

- **Esquerda:** a energia **cai** com o ângulo, e cai mais de 20° para 40° do que de 40° para 60° — a queda desacelera: curvatura no ângulo.
- **Direita:** as três velocidades quase se sobrepõem em cada ângulo; o efeito da velocidade, se existe, é pequeno perto da dispersão das repetições.
- As linhas são quase paralelas: pouca interação. A próxima ANOVA confirma (ou não) cada uma dessas leituras.

#### ANOVA do $3^2$ decomposta em 8 contrastes de 1 gl


``` r
cL <- c(-1, 0, 1); cQ <- c(1, -2, 1)              # polinômios ortogonais para 3 níveis
energia <- energia %>% mutate(VL = cL[i + 1], VQ = cQ[i + 1], AL = cL[j + 1], AQ = cQ[j + 1])
modelo_LQ <- lm(energia ~ VL + VQ + AL + AQ + VL:AL + VL:AQ + VQ:AL + VQ:AQ, data = energia)
anova(modelo_LQ)
```

```
## Analysis of Variance Table
## 
## Response: energia
##           Df    Sum Sq   Mean Sq  F value    Pr(>F)    
## VL         1 0.0000427 0.0000427   0.2477  0.622718    
## VQ         1 0.0003556 0.0003556   2.0643  0.162272    
## AL         1 0.0173344 0.0173344 100.6404 1.326e-10 ***
## AQ         1 0.0021017 0.0021017  12.2020  0.001663 ** 
## VL:AL      1 0.0001823 0.0001823   1.0581  0.312774    
## VL:AQ      1 0.0001021 0.0001021   0.5927  0.448069    
## VQ:AL      1 0.0000750 0.0000750   0.4354  0.514923    
## VQ:AQ      1 0.0000001 0.0000001   0.0006  0.979924    
## Residuals 27 0.0046505 0.0001722                       
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```



Como o desenho é balanceado e as colunas são ortogonais, a ordem dos termos não muda nada: cada linha é a SQ (soma de quadrados) de um contraste. Os 8 gl de tratamento estão todos aqui; o resíduo (27 gl) é o erro puro das repetições.

#### Lendo a decomposição, número por número

- **Ângulo linear** ($A_L$): SQ $=$ 173,34 $\times 10^{-4}$, $p$ < 0,001, sozinho 86% da SQ de tratamentos. A tendência de queda é o efeito dominante.
- **Ângulo quadrático** ($A_Q$): $p$ = 0,002. A queda **desacelera** — exatamente o que um $2^2$ com 20° e 60° jamais veria.
- **Velocidade** ($V_L$, $V_Q$): $p$ = 0,623 e $p$ = 0,162. Nada detectável.
- **Os quatro componentes da interação** somam 3,59 $\times 10^{-4}$ = SQ da interação $V{\times}A$ da ANOVA usual (3,59 $\times 10^{-4}$, 4 gl), e nenhum tem $p<0{,}05$.

Guarde dois fatos para os exemplos adiante: (1) o modelo de **segunda ordem** da superfície de resposta usa exatamente $V_L, V_Q, A_L, A_Q$ e $V_LA_L$; (2) os outros três componentes ($V_LA_Q$, $V_QA_L$, $V_QA_Q$, 3 gl) serão a **falta de ajuste** daquele modelo.

#### A interação $A{\times}B$ do $3^2$ de outro jeito: aritmética módulo 3

Com os níveis $i$ (de $A$) e $j$ (de $B$) em $\{0,1,2\}$, defina duas "somas que dão a volta":

$$L_{AB} = (i + j) \bmod 3 \qquad\qquad L_{AB^2} = (i + 2j) \bmod 3$$

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-quadrados-latinos-1.png" alt="As duas partições da interação A × B de um 3² pela aritmética módulo 3: os componentes AB (i + j mod 3) e AB² (i + 2j mod 3), cada uma um quadrado latino de 3 grupos." width="85%" />
<p class="caption">(\#fig:c6-quadrados-latinos)As duas partições da interação A × B de um 3² pela aritmética módulo 3: os componentes AB (i + j mod 3) e AB² (i + 2j mod 3), cada uma um quadrado latino de 3 grupos.</p>
</div>

Cada partição divide as 9 células em 3 grupos de 3 — **um quadrado latino** (cada grupo aparece uma vez em cada linha e coluna). Por isso cada componente tem $3-1 = 2$ gl e é ortogonal a $A$ e a $B$. E os dois quadrados são **ortogonais entre si** (cada par de cores aparece uma única vez): $AB$ e $AB^2$ repartem os $2\times2 = 4$ gl de $A{\times}B$ em $2+2$.

#### Por que $AB^2$ e não $A^2B$? E por que não há $AB^3$?

- **Expoentes vivem módulo 3:** $B^3 = I$, como $B^2 = I$ no $2^k$. Logo só existem expoentes 1 e 2.
- **$A^2B$ é o mesmo componente que $AB^2$:** multiplicar a soma por 2 só **renomeia** os grupos, $2(2i + j) = 4i + 2j \equiv i + 2j \pmod 3$. A convenção é deixar o **primeiro expoente igual a 1** (dividir mentalmente por ele).
- **Contagem:** no $3^2$ há $(3^2-1)/2 = 4$ componentes de 2 gl: $A$, $B$, $AB$, $AB^2$. No $3^3$, $(27-1)/2 = 13$: $A, B, C$; $AB, AB^2, AC, AC^2, BC, BC^2$; e a interação tripla (8 gl) em **quatro** componentes, $ABC$, $ABC^2$, $AB^2C$, $AB^2C^2$.
- **Leitura:** $AB$ e $AB^2$ não têm interpretação física separada (diferente de $V_LA_L$, que é "a inclinação do ângulo muda com a velocidade"). Servem para **construir** blocos e frações, como as palavras do $2^k$. Duas decomposições ortogonais dos mesmos 4 gl, com usos diferentes:

<table class="table table-condensed" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Decomposição </th>
   <th style="text-align:left;"> gl </th>
   <th style="text-align:left;"> SQ (×10⁻⁴) </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> Polinomial (V_L A_L + V_L A_Q + V_Q A_L + V_Q A_Q) </td>
   <td style="text-align:left;"> 1+1+1+1 </td>
   <td style="text-align:left;"> 3,594 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Módulo 3 (AB + AB²) </td>
   <td style="text-align:left;"> 2+2 </td>
   <td style="text-align:left;"> 3,594 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Interação V×A da ANOVA usual </td>
   <td style="text-align:left;"> 4 </td>
   <td style="text-align:left;"> 3,594 </td>
  </tr>
</tbody>
</table>

#### As SQ de $AB$ e $AB^2$ na energia de corte, à mão

Cada grupo $L = 0, 1, 2$ reúne 3 células × 4 repetições = 12 observações. Com $T_L$ o total do grupo e $T$ o total geral ($N = 36$):

$$\text{SQ}_{AB} = \sum_{L=0}^{2}\frac{T_L^2}{12} - \frac{T^2}{36}, \qquad \text{idem para } AB^2 \text{ com } L = (i+2j) \bmod 3 .$$


``` r
energia %>%
  mutate(L_AB = (i + j) %% 3, L_AB2 = (i + 2 * j) %% 3) %>%
  pivot_longer(c(L_AB, L_AB2), names_to = "componente", values_to = "L") %>%
  group_by(componente, L) %>% summarise(T_L = sum(energia), n = n(), .groups = "drop") %>%
  pivot_wider(names_from = L, values_from = T_L, names_prefix = "T_")
```

```
## # A tibble: 2 × 5
##   componente     n   T_0   T_1   T_2
##   <chr>      <int> <dbl> <dbl> <dbl>
## 1 L_AB          12 0.628 0.623 0.665
## 2 L_AB2         12 0.611 0.685 0.62
```

``` r
c(SQ_AB = sq_AB, SQ_AB2 = sq_AB2, soma = sq_AB + sq_AB2, SQ_interacao = sq_int)
```

```
##        SQ_AB       SQ_AB2         soma SQ_interacao 
## 8.772222e-05 2.717222e-04 3.594444e-04 3.594444e-04
```

$\text{SQ}_{AB} + \text{SQ}_{AB^2}$ = 3,594 $\times10^{-4}$, idêntica à SQ da interação. Nenhum componente é grande (QM de 0,439 e 1,359 $\times10^{-4}$ contra QM do erro de 1,722 $\times10^{-4}$): sacrificar um deles num bloco custaria pouco aqui.

#### Diagrama de Hasse do $3^2$ com $AB$ e $AB^2$ como nós próprios

<div class="figure" style="text-align: center">
<img src="figuras/hasse/c6-14-tres2-ab-ab2.svg" alt="Diagrama de Hasse do 3² da energia de corte com 4 repetições (N = 36), com os componentes AB e AB² da interação como nós próprios, de 2 graus de liberdade cada." width="100%" />
<p class="caption">(\#fig:c6-hasse-3-2)Diagrama de Hasse do 3² da energia de corte com 4 repetições (N = 36), com os componentes AB e AB² da interação como nós próprios, de 2 graus de liberdade cada.</p>
</div>
**Classes → gl.** Cada nó intermediário é uma **partição** das 9 células em 3 classes; abaixo da Média, cada um fica com $3 - 1 = 2$ gl.

O Erro tem 36 classes (as corridas) e herda tudo o que está acima: $36 - (1 + 2+2+2+2) = 27$ gl, os mesmos 27 do resíduo da ANOVA.

Os quatro nós do meio são **irmãos** (nenhum está contido no outro): é a ortogonalidade dos quatro componentes desenhada. A interação $A{\times}B$ de 4 gl aparece aqui partida em dois nós roxos de 2 gl.

### Confusão do $3^k$ em 3 blocos {#blocos-3k}

#### $3^2$ em 3 blocos de 3: confundindo $AB^2$

Se só cabem 3 corridas por dia (lote de material, turno), o bloco gasta $3-1 = 2$ gl. Escolhe-se **um componente de 2 gl** para dividir com ele. Com $AB^2$: bloco $= L = (i + 2j) \bmod 3$.

<table class="table table-condensed" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Bloco </th>
   <th style="text-align:center;"> Trat. </th>
   <th style="text-align:center;"> A </th>
   <th style="text-align:center;"> B </th>
   <th style="text-align:center;"> L </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;vertical-align: middle !important;" rowspan="3"> Bloco 1 </td>
   <td style="text-align:center;"> 00 </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 0 </td>
  </tr>
  <tr>
   
   <td style="text-align:center;"> 11 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 0 </td>
  </tr>
  <tr>
   
   <td style="text-align:center;"> 22 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 0 </td>
  </tr>
  <tr>
   <td style="text-align:center;vertical-align: middle !important;" rowspan="3"> Bloco 2 </td>
   <td style="text-align:center;"> 02 </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 1 </td>
  </tr>
  <tr>
   
   <td style="text-align:center;"> 10 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 1 </td>
  </tr>
  <tr>
   
   <td style="text-align:center;"> 21 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 1 </td>
  </tr>
  <tr>
   <td style="text-align:center;vertical-align: middle !important;" rowspan="3"> Bloco 3 </td>
   <td style="text-align:center;"> 01 </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 2 </td>
  </tr>
  <tr>
   
   <td style="text-align:center;"> 12 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 2 </td>
  </tr>
  <tr>
   
   <td style="text-align:center;"> 20 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 2 </td>
  </tr>
</tbody>
</table>
- Cada bloco tem **um** tratamento com cada nível de $A$ e **um** com cada nível de $B$ (quadrado latino): $A$ e $B$ ficam **ortogonais** ao bloco.
- $AB$ também fica livre (o quadrado de $AB$ é ortogonal ao de $AB^2$).
- **Perde-se** só $AB^2$: o contraste "bloco" e o contraste "$AB^2$" são a mesma coluna.
- Com repetições, use $AB$ numa repetição e $AB^2$ na outra: **confusão parcial**, cada componente recuperado onde não foi sacrificado.

#### $3^3$ em 3 blocos de 9: confundindo o componente $ABC$

Com $i, j, k \in \{0,1,2\}$ os níveis de $A$, $B$, $C$: bloco $= L = (i + j + k) \bmod 3$.

<table class="table table-condensed" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Bloco </th>
   <th style="text-align:left;"> Tratamentos </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> L = 0 </td>
   <td style="text-align:left;"> 000  012  021  102  111  120  201  210  222 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> L = 1 </td>
   <td style="text-align:left;"> 001  010  022  100  112  121  202  211  220 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> L = 2 </td>
   <td style="text-align:left;"> 002  011  020  101  110  122  200  212  221 </td>
  </tr>
</tbody>
</table>

- **Construção:** o bloco principal ($L = 0$) contém `000`; os demais saem somando, módulo 3, um tratamento fora dele a todos os do principal (ex.: `000`+`001` → bloco $L=1$).
- **Leitura geométrica** (figura seguinte): $i + j + k = $ constante define **planos paralelos** do cubo; "módulo 3" junta planos que diferem por 3 — por isso cada bloco é uma união de cortes diagonais do cubo.
- Qualquer componente de **3 letras** serve ($ABC$, $ABC^2$, $AB^2C$ ou $AB^2C^2$); escolher um de 2 letras (ex.: $AB$) sacrificaria parte de uma interação dupla — pior pela hierarquia dos efeitos.

#### Os 3 blocos do $3^3$ confundido: gire o cubo

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-d7de6b84bea6ee2aa8da" style="width:80%;height:400px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-d7de6b84bea6ee2aa8da">{"x":{"visdat":{"1be1b65e099cd":["function () ","plotlyVisDat"]},"cur_data":"1be1b65e099cd","attrs":{"1be1b65e099cd":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b65e099cd.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,0,1,0,-1,0,-1,1],"y":[-1,0,1,-1,0,1,-1,0,1],"z":[-1,-1,-1,0,0,0,1,1,1],"type":"scatter3d","mode":"markers","name":"Bloco L = 0","hovertext":["A = -1<br>B = -1<br>C = -1<br>tratamento 000 (i+j+k = 0)","A = 1<br>B = 0<br>C = -1<br>tratamento 210 (i+j+k = 3)","A = 0<br>B = 1<br>C = -1<br>tratamento 120 (i+j+k = 3)","A = 1<br>B = -1<br>C = 0<br>tratamento 201 (i+j+k = 3)","A = 0<br>B = 0<br>C = 0<br>tratamento 111 (i+j+k = 3)","A = -1<br>B = 1<br>C = 0<br>tratamento 021 (i+j+k = 3)","A = 0<br>B = -1<br>C = 1<br>tratamento 102 (i+j+k = 3)","A = -1<br>B = 0<br>C = 1<br>tratamento 012 (i+j+k = 3)","A = 1<br>B = 1<br>C = 1<br>tratamento 222 (i+j+k = 6)"],"hoverinfo":"text","marker":{"size":9,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true},"1be1b65e099cd.2":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[0,-1,1,-1,1,0,1,0,-1],"y":[-1,0,1,-1,0,1,-1,0,1],"z":[-1,-1,-1,0,0,0,1,1,1],"type":"scatter3d","mode":"markers","name":"Bloco L = 1","hovertext":["A = 0<br>B = -1<br>C = -1<br>tratamento 100 (i+j+k = 1)","A = -1<br>B = 0<br>C = -1<br>tratamento 010 (i+j+k = 1)","A = 1<br>B = 1<br>C = -1<br>tratamento 220 (i+j+k = 4)","A = -1<br>B = -1<br>C = 0<br>tratamento 001 (i+j+k = 1)","A = 1<br>B = 0<br>C = 0<br>tratamento 211 (i+j+k = 4)","A = 0<br>B = 1<br>C = 0<br>tratamento 121 (i+j+k = 4)","A = 1<br>B = -1<br>C = 1<br>tratamento 202 (i+j+k = 4)","A = 0<br>B = 0<br>C = 1<br>tratamento 112 (i+j+k = 4)","A = -1<br>B = 1<br>C = 1<br>tratamento 022 (i+j+k = 4)"],"hoverinfo":"text","marker":{"size":9,"color":"#c46a00","line":{"color":"white","width":1}},"inherit":true},"1be1b65e099cd.3":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[1,0,-1,0,-1,1,-1,1,0],"y":[-1,0,1,-1,0,1,-1,0,1],"z":[-1,-1,-1,0,0,0,1,1,1],"type":"scatter3d","mode":"markers","name":"Bloco L = 2","hovertext":["A = 1<br>B = -1<br>C = -1<br>tratamento 200 (i+j+k = 2)","A = 0<br>B = 0<br>C = -1<br>tratamento 110 (i+j+k = 2)","A = -1<br>B = 1<br>C = -1<br>tratamento 020 (i+j+k = 2)","A = 0<br>B = -1<br>C = 0<br>tratamento 101 (i+j+k = 2)","A = -1<br>B = 0<br>C = 0<br>tratamento 011 (i+j+k = 2)","A = 1<br>B = 1<br>C = 0<br>tratamento 221 (i+j+k = 5)","A = -1<br>B = -1<br>C = 1<br>tratamento 002 (i+j+k = 2)","A = 1<br>B = 0<br>C = 1<br>tratamento 212 (i+j+k = 5)","A = 0<br>B = 1<br>C = 1<br>tratamento 122 (i+j+k = 5)"],"hoverinfo":"text","marker":{"size":9,"color":"#2e8b57","line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":400,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"A","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"B","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"C","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"legend":{"orientation":"h","y":-0.02},"hovermode":"closest","showlegend":true},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false,"modeBarButtonsToRemove":["toImage"]},"data":[{"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[-1,1,0,1,0,-1,0,-1,1],"y":[-1,0,1,-1,0,1,-1,0,1],"z":[-1,-1,-1,0,0,0,1,1,1],"type":"scatter3d","mode":"markers","name":"Bloco L = 0","hovertext":["A = -1<br>B = -1<br>C = -1<br>tratamento 000 (i+j+k = 0)","A = 1<br>B = 0<br>C = -1<br>tratamento 210 (i+j+k = 3)","A = 0<br>B = 1<br>C = -1<br>tratamento 120 (i+j+k = 3)","A = 1<br>B = -1<br>C = 0<br>tratamento 201 (i+j+k = 3)","A = 0<br>B = 0<br>C = 0<br>tratamento 111 (i+j+k = 3)","A = -1<br>B = 1<br>C = 0<br>tratamento 021 (i+j+k = 3)","A = 0<br>B = -1<br>C = 1<br>tratamento 102 (i+j+k = 3)","A = -1<br>B = 0<br>C = 1<br>tratamento 012 (i+j+k = 3)","A = 1<br>B = 1<br>C = 1<br>tratamento 222 (i+j+k = 6)"],"hoverinfo":["text","text","text","text","text","text","text","text","text"],"marker":{"color":"#1f6fb2","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null},{"x":[0,-1,1,-1,1,0,1,0,-1],"y":[-1,0,1,-1,0,1,-1,0,1],"z":[-1,-1,-1,0,0,0,1,1,1],"type":"scatter3d","mode":"markers","name":"Bloco L = 1","hovertext":["A = 0<br>B = -1<br>C = -1<br>tratamento 100 (i+j+k = 1)","A = -1<br>B = 0<br>C = -1<br>tratamento 010 (i+j+k = 1)","A = 1<br>B = 1<br>C = -1<br>tratamento 220 (i+j+k = 4)","A = -1<br>B = -1<br>C = 0<br>tratamento 001 (i+j+k = 1)","A = 1<br>B = 0<br>C = 0<br>tratamento 211 (i+j+k = 4)","A = 0<br>B = 1<br>C = 0<br>tratamento 121 (i+j+k = 4)","A = 1<br>B = -1<br>C = 1<br>tratamento 202 (i+j+k = 4)","A = 0<br>B = 0<br>C = 1<br>tratamento 112 (i+j+k = 4)","A = -1<br>B = 1<br>C = 1<br>tratamento 022 (i+j+k = 4)"],"hoverinfo":["text","text","text","text","text","text","text","text","text"],"marker":{"color":"#c46a00","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(44,160,44,1)"},"error_x":{"color":"rgba(44,160,44,1)"},"line":{"color":"rgba(44,160,44,1)"},"frame":null},{"x":[1,0,-1,0,-1,1,-1,1,0],"y":[-1,0,1,-1,0,1,-1,0,1],"z":[-1,-1,-1,0,0,0,1,1,1],"type":"scatter3d","mode":"markers","name":"Bloco L = 2","hovertext":["A = 1<br>B = -1<br>C = -1<br>tratamento 200 (i+j+k = 2)","A = 0<br>B = 0<br>C = -1<br>tratamento 110 (i+j+k = 2)","A = -1<br>B = 1<br>C = -1<br>tratamento 020 (i+j+k = 2)","A = 0<br>B = -1<br>C = 0<br>tratamento 101 (i+j+k = 2)","A = -1<br>B = 0<br>C = 0<br>tratamento 011 (i+j+k = 2)","A = 1<br>B = 1<br>C = 0<br>tratamento 221 (i+j+k = 5)","A = -1<br>B = -1<br>C = 1<br>tratamento 002 (i+j+k = 2)","A = 1<br>B = 0<br>C = 1<br>tratamento 212 (i+j+k = 5)","A = 0<br>B = 1<br>C = 1<br>tratamento 122 (i+j+k = 5)"],"hoverinfo":["text","text","text","text","text","text","text","text","text"],"marker":{"color":"#2e8b57","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(214,39,40,1)"},"error_x":{"color":"rgba(214,39,40,1)"},"line":{"color":"rgba(214,39,40,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c6-tres3-blocos-3d)Os 3 blocos do 3³ com o componente ABC confundido: cada bloco é um conjunto de 9 pontos com i + j + k constante (mod 3), em planos paralelos.</p>
</div>

Gire até olhar **ao longo da diagonal** (de `000` para `222`): cada cor forma cortes **paralelos** ao plano $A+B+C=$ constante. Clique na legenda para esconder blocos e confira que cada um toca as 3 faces de cada fator igualmente.

#### Por que os efeitos principais e as duplas sobrevivem


``` r
t33 <- crossing(i = 0:2, j = 0:2, k = 0:2) %>% mutate(bloco = (i + j + k) %% 3)
# quantas vezes cada nível de A aparece em cada bloco, e cada par (i, j) de A e B
table(bloco = t33$bloco, nivel_A = t33$i)
```

```
##      nivel_A
## bloco 0 1 2
##     0 3 3 3
##     1 3 3 3
##     2 3 3 3
```

``` r
t33 %>% count(bloco, i, j) %>% pull(n) %>% table()   # todo par (i, j) aparece exatamente 1 vez por bloco
```

```
## .
##  1 
## 27
```

- Cada bloco tem **3** tratamentos com cada nível de cada fator: efeitos principais ortogonais ao bloco.
- Cada **par** de níveis de dois fatores aparece **uma** vez por bloco: as interações duplas (4 gl cada) também ficam ortogonais ao bloco.
- Só o componente $ABC$ (2 dos 8 gl da tripla) é sacrificado; $ABC^2$, $AB^2C$, $AB^2C^2$ (6 gl) continuam estimáveis.

#### Hasse esquemático do $3^3$ em 3 blocos (réplica única, $N = 27$)

<div class="figure" style="text-align: center">
<img src="figuras/hasse/c6-14-tres3-blocos.svg" alt="Diagrama de Hasse esquemático do 3³ em 3 blocos com réplica única (N = 27): o bloco absorve 2 dos 8 graus de liberdade da interação tripla." width="100%" />
<p class="caption">(\#fig:c6-hasse-3-3-blocos)Diagrama de Hasse esquemático do 3³ em 3 blocos com réplica única (N = 27): o bloco absorve 2 dos 8 graus de liberdade da interação tripla.</p>
</div>
Diagrama **esquemático**: cada nó agrega vários termos, e o gl é informado por nó.

- $1 + 6 + 12 + 2 + 6 = 27 = N$: o desenho é saturado.
- O bloco **não ganha gl novo**: ocupa o **mesmo nó** que $ABC$ (dois rótulos, um lugar). É a convenção do curso para fatores confundidos.
- Sem repetição, os 6 gl de $ABC^2, AB^2C, AB^2C^2$ (supostos desprezíveis) fazem o papel de erro — a mesma aposta da esparsidade de efeitos no $2^k$ não replicado.

## Fatoriais fracionados de dois níveis: a ideia geral {#fracionados}

Quando $k$ é grande (a partir de aproximadamente $k=5$ ou $6$), mesmo um $2^k$ completo pode ter
mais corridas do que o orçamento do experimento permite — e, pelo princípio da esparsidade dos
efeitos, grande parte dessas corridas está sendo "gasta" para estimar interações de ordem alta que
provavelmente são desprezíveis. Um **fatorial fracionado** $2^{k-p}$ roda apenas uma fração
$1/2^p$ do fatorial completo, escolhida deliberadamente por meio de $p$ **relações geradoras** — a
ideia, introduzida por Finney [-@finney1945fractional] para desenhos agrícolas com muitos fatores,
tornou-se décadas depois o pilar das aplicações industriais de controle de qualidade associadas aos
**arranjos ortogonais de Taguchi** [@taguchi1986], que nada mais são, em essência, do que fatoriais
fracionados (ou fatoriais $3^{k-p}$ e desenhos mistos) escolhidos para robustez do processo a
fontes de ruído não controláveis.

A ideia central é a mesma da confusão: ao usar só uma fração das corridas, alguns efeitos deixam
de ser estimáveis separadamente — ficam **aliasados** (confundidos) uns com os outros. A diferença
é que, na confusão, sacrificamos a distinção entre um efeito e o *bloco*; no fracionamento,
sacrificamos a distinção entre **dois efeitos de tratamento**. A **relação definidora**
($I = $ produto de letras) determina exatamente quais efeitos ficam aliasados a quais — por
exemplo, com geradora $D = ABC$ (equivalente a $I = ABCD$) em um $2^{4-1}$ de 8 corridas, o efeito
principal $A$ fica aliasado com a interação tripla $BCD$: o que estimamos como "$A$" é, na
verdade, a soma $A + BCD$, indistinguível a partir dos dados.

A **resolução** de um fracionado resume a "qualidade" desse aliasamento:

- **Resolução III**: efeitos principais aliasados com interações duplas.
- **Resolução IV**: efeitos principais limpos de interações duplas (aliasados só com triplas ou
  mais); mas interações duplas aliasadas entre si.
- **Resolução V**: efeitos principais e interações duplas todos limpos entre si; aliasamento só
  aparece em interações de ordem 3 ou mais.

Quanto maior a resolução, mais informação útil o fracionado preserva — ao custo de exigir mais
corridas (isto é, uma fração *maior*: $1/2$ exige mais corridas que $1/4$, que exige mais que
$1/8$) para o mesmo $k$. Na prática, escolher a fração certa é uma decisão de
compromisso entre orçamento experimental e quais interações o pesquisador está disposto a assumir,
a priori, como desprezíveis — a mesma lógica de custo-benefício da confusão, aplicada aos próprios
efeitos de tratamento em vez de ao bloco. O leitor interessado em construir geradores para $k$
maiores e tabelas de resolução encontra o tratamento completo em @montgomery2017design (Cap. 8) e
@boxhunterhunter2005 (Cap. 6).

### Mais de um gerador: a interação generalizada {#interacao-generalizada}

Com $p \geq 2$ geradores, a relação definidora **não** tem $p$ palavras, e sim $2^p - 1$: além dos
próprios geradores, entram todos os seus produtos, chamados **interações generalizadas**. Como
cada letra satisfaz $A^2 = I$ (a coluna de sinais $\pm1$ multiplicada por ela mesma é a coluna de
uns), o produto de duas palavras é obtido cancelando as letras repetidas. No $2^{5-2}$ de 8
corridas com geradores $D = AB$ e $E = AC$, isto é, $I = ABD$ e $I = ACE$,

$$(ABD)(ACE) = A^2BCDE = BCDE \qquad\Longrightarrow\qquad I = ABD = ACE = BCDE.$$

A resolução é o comprimento da **menor** palavra de toda a relação definidora, não só dos
geradores. Aqui ela é 3 (resolução III), e esquecer a interação generalizada leva o
experimentador a acreditar que tem um desenho melhor do que tem: se as duas palavras escritas
tivessem comprimento 4, uma interação generalizada de comprimento 3 ainda rebaixaria o desenho
para resolução III. Em geral, cada efeito fica aliasado com $2^p - 1$ outros, e os $2^k$ efeitos
se repartem em $2^{k-p}$ grupos, um por grau de liberdade das corridas.


``` r
base_frac <- expand_grid(A = c(-1, 1), B = c(-1, 1), C = c(-1, 1)) %>%
  mutate(D = A * B, E = A * C)                       # os dois geradores

letras <- c("A", "B", "C", "D", "E")
efeitos <- list(I = rep(1, nrow(base_frac)))
for (m in 1:5) for (cb in combn(letras, m, simplify = FALSE))
  efeitos[[paste(cb, collapse = "")]] <- Reduce(`*`, base_frac[cb])
# dois efeitos são aliases quando têm a mesma coluna de sinais (a menos do sinal global)
chave  <- map_chr(efeitos, ~ paste(.x[1] * .x, collapse = ""))
grupos <- split(names(efeitos), chave)

tibble(`Efeitos com a mesma coluna de sinais` =
         map_chr(grupos, ~ paste(sort(.x), collapse = " = "))) %>%
  kable(caption = "Estrutura de aliases do fatorial fracionado 2^(5-2) com D = AB e E = AC") %>%
  kable_styling(full_width = FALSE)
```

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
<caption>(\#tab:alias-2-5-2)Estrutura de aliases do fatorial fracionado 2^(5-2) com D = AB e E = AC</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> Efeitos com a mesma coluna de sinais </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> ABC = ADE = BE = CD </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ABE = ACD = BC = DE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ABDE = AC = BCD = E </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ABCD = AE = BDE = C </td>
  </tr>
  <tr>
   <td style="text-align:left;"> AB = ACDE = BCE = D </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ABCE = AD = B = CDE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> A = ABCDE = BD = CE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ABD = ACE = BCDE = I </td>
  </tr>
</tbody>
</table>

Os $2^5 = 32$ efeitos (contando $I$) caem em 8 grupos de 4, um para cada uma das
8 corridas. Lida linha a linha, a tabela confirma a conta feita à mão: o grupo de $I$ contém
exatamente $ABD$, $ACE$ e $BCDE$, e o efeito principal $A$ está aliasado com as interações duplas
$BD$ e $CE$. Fracionar não cria informação: só decide de antemão como ela será repartida.

### A menor fração, a projeção e a álgebra das palavras {#fracionados-palavras}

#### Por que fracionar: o número de corridas explode

<table class="table table-condensed" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> k </th>
   <th style="text-align:center;"> Corridas do 2^k </th>
   <th style="text-align:center;"> Efeitos principais + duplas </th>
   <th style="text-align:center;"> Interações de ordem ≥ 3 </th>
   <th style="text-align:center;"> % das corridas "gastas" em ordem ≥ 3 </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 8 </td>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 14 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 32 </td>
   <td style="text-align:center;"> 15 </td>
   <td style="text-align:center;"> 16 </td>
   <td style="text-align:center;"> 52 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 7 </td>
   <td style="text-align:center;"> 128 </td>
   <td style="text-align:center;"> 28 </td>
   <td style="text-align:center;"> 99 </td>
   <td style="text-align:center;"> 78 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> 10 </td>
   <td style="text-align:center;"> 1024 </td>
   <td style="text-align:center;"> 55 </td>
   <td style="text-align:center;"> 968 </td>
   <td style="text-align:center;"> 95 </td>
  </tr>
</tbody>
</table>

Três princípios empíricos justificam rodar só uma fração:

- **Esparsidade dos efeitos:** poucos efeitos são grandes.
- **Hierarquia:** efeitos principais tendem a ser maiores que duplas, e duplas maiores que triplas.
- **Projeção:** se só alguns fatores importam, a fração "colapsa" num fatorial completo nesses fatores (veremos em 3D).

Ideia de Finney (1945), para ensaios agrícolas com muitos fatores; os arranjos ortogonais de Taguchi são, essencialmente, frações deste tipo.

#### A menor fração: $2^{3-1}$, construída a partir do $2^3$

<table class="table table-condensed" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Fração </th>
   <th style="text-align:center;"> Trat. </th>
   <th style="text-align:center;"> A </th>
   <th style="text-align:center;"> B </th>
   <th style="text-align:center;"> C </th>
   <th style="text-align:center;"> AB </th>
   <th style="text-align:center;"> AC </th>
   <th style="text-align:center;"> BC </th>
   <th style="text-align:center;"> ABC </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;vertical-align: middle !important;" rowspan="4"> principal (I = +ABC) </td>
   <td style="text-align:center;"> a </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;font-weight: bold;background-color: rgba(255, 243, 196, 1) !important;"> + </td>
  </tr>
  <tr>
   
   <td style="text-align:center;"> b </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;font-weight: bold;background-color: rgba(255, 243, 196, 1) !important;"> + </td>
  </tr>
  <tr>
   
   <td style="text-align:center;"> c </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;font-weight: bold;background-color: rgba(255, 243, 196, 1) !important;"> + </td>
  </tr>
  <tr>
   
   <td style="text-align:center;"> abc </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;font-weight: bold;background-color: rgba(255, 243, 196, 1) !important;"> + </td>
  </tr>
  <tr>
   <td style="text-align:center;vertical-align: middle !important;" rowspan="4"> alternativa (I = −ABC) </td>
   <td style="text-align:center;"> (1) </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;font-weight: bold;background-color: rgba(255, 243, 196, 1) !important;"> − </td>
  </tr>
  <tr>
   
   <td style="text-align:center;"> ab </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;font-weight: bold;background-color: rgba(255, 243, 196, 1) !important;"> − </td>
  </tr>
  <tr>
   
   <td style="text-align:center;"> ac </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;font-weight: bold;background-color: rgba(255, 243, 196, 1) !important;"> − </td>
  </tr>
  <tr>
   
   <td style="text-align:center;"> bc </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;font-weight: bold;background-color: rgba(255, 243, 196, 1) !important;"> − </td>
  </tr>
</tbody>
</table>

- **Gerador:** $C = AB$ (a coluna de $C$ é o produto das de $A$ e $B$). Multiplicando por $C$: $C^2 = ABC$, isto é, $I = ABC$ — a **relação definidora**.
- Nas 4 corridas da fração principal, a coluna $A$ é **igual** à coluna $BC$, $B = AC$ e $C = AB$: com 4 corridas há só 3 contrastes, e cada um carrega dois rótulos.

#### Fração principal × alternativa: gire o cubo

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-43b6d6a1fe763248637d" style="width:80%;height:420px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-43b6d6a1fe763248637d">{"x":{"visdat":{"1be1b15e12e4b":["function () ","plotlyVisDat"]},"cur_data":"1be1b15e12e4b","attrs":{"1be1b15e12e4b":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b15e12e4b.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[1,-1],"y":[-1,1],"z":[-1,-1],"type":"scatter3d","mode":"lines","hoverinfo":"skip","showlegend":false,"line":{"color":"#c46a00","width":4,"dash":"dash"},"inherit":true},"1be1b15e12e4b.2":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[1,-1],"y":[-1,-1],"z":[-1,1],"type":"scatter3d","mode":"lines","hoverinfo":"skip","showlegend":false,"line":{"color":"#c46a00","width":4,"dash":"dash"},"inherit":true},"1be1b15e12e4b.3":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[1,1],"y":[-1,1],"z":[-1,1],"type":"scatter3d","mode":"lines","hoverinfo":"skip","showlegend":false,"line":{"color":"#c46a00","width":4,"dash":"dash"},"inherit":true},"1be1b15e12e4b.4":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,-1],"y":[1,-1],"z":[-1,1],"type":"scatter3d","mode":"lines","hoverinfo":"skip","showlegend":false,"line":{"color":"#c46a00","width":4,"dash":"dash"},"inherit":true},"1be1b15e12e4b.5":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1],"y":[1,1],"z":[-1,1],"type":"scatter3d","mode":"lines","hoverinfo":"skip","showlegend":false,"line":{"color":"#c46a00","width":4,"dash":"dash"},"inherit":true},"1be1b15e12e4b.6":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1],"y":[-1,1],"z":[1,1],"type":"scatter3d","mode":"lines","hoverinfo":"skip","showlegend":false,"line":{"color":"#c46a00","width":4,"dash":"dash"},"inherit":true},"1be1b15e12e4b.7":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[1,-1,-1,1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"Fração principal (I = +ABC)","text":["a","b","c","abc"],"textposition":"top center","textfont":{"size":13},"hovertext":["A = 1<br>B = -1<br>C = -1<br><b>a<\/b>","A = -1<br>B = 1<br>C = -1<br><b>b<\/b>","A = -1<br>B = -1<br>C = 1<br><b>c<\/b>","A = 1<br>B = 1<br>C = 1<br><b>abc<\/b>"],"hoverinfo":"text","marker":{"size":11,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true},"1be1b15e12e4b.8":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,1,-1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"Fração alternativa (I = −ABC)","text":["(1)","ab","ac","bc"],"textposition":"top center","textfont":{"size":13},"hovertext":["A = -1<br>B = -1<br>C = -1<br><b>(1)<\/b>","A = 1<br>B = 1<br>C = -1<br><b>ab<\/b>","A = 1<br>B = -1<br>C = 1<br><b>ac<\/b>","A = -1<br>B = 1<br>C = 1<br><b>bc<\/b>"],"hoverinfo":"text","marker":{"size":11,"color":"#c46a00","line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":420,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"A","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"B","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"C","range":[-1.1499999999999999,1.1499999999999999],"zeroline":false,"tickvals":[-1,0,1],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"legend":{"orientation":"h","y":-0.02},"hovermode":"closest","showlegend":true},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false,"modeBarButtonsToRemove":["toImage"]},"data":[{"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[1,-1],"y":[-1,1],"z":[-1,-1],"type":"scatter3d","mode":"lines","hoverinfo":["skip","skip"],"showlegend":false,"line":{"color":"#c46a00","width":4,"dash":"dash"},"marker":{"color":"rgba(255,127,14,1)","line":{"color":"rgba(255,127,14,1)"}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"frame":null},{"x":[1,-1],"y":[-1,-1],"z":[-1,1],"type":"scatter3d","mode":"lines","hoverinfo":["skip","skip"],"showlegend":false,"line":{"color":"#c46a00","width":4,"dash":"dash"},"marker":{"color":"rgba(44,160,44,1)","line":{"color":"rgba(44,160,44,1)"}},"error_y":{"color":"rgba(44,160,44,1)"},"error_x":{"color":"rgba(44,160,44,1)"},"frame":null},{"x":[1,1],"y":[-1,1],"z":[-1,1],"type":"scatter3d","mode":"lines","hoverinfo":["skip","skip"],"showlegend":false,"line":{"color":"#c46a00","width":4,"dash":"dash"},"marker":{"color":"rgba(214,39,40,1)","line":{"color":"rgba(214,39,40,1)"}},"error_y":{"color":"rgba(214,39,40,1)"},"error_x":{"color":"rgba(214,39,40,1)"},"frame":null},{"x":[-1,-1],"y":[1,-1],"z":[-1,1],"type":"scatter3d","mode":"lines","hoverinfo":["skip","skip"],"showlegend":false,"line":{"color":"#c46a00","width":4,"dash":"dash"},"marker":{"color":"rgba(148,103,189,1)","line":{"color":"rgba(148,103,189,1)"}},"error_y":{"color":"rgba(148,103,189,1)"},"error_x":{"color":"rgba(148,103,189,1)"},"frame":null},{"x":[-1,1],"y":[1,1],"z":[-1,1],"type":"scatter3d","mode":"lines","hoverinfo":["skip","skip"],"showlegend":false,"line":{"color":"#c46a00","width":4,"dash":"dash"},"marker":{"color":"rgba(140,86,75,1)","line":{"color":"rgba(140,86,75,1)"}},"error_y":{"color":"rgba(140,86,75,1)"},"error_x":{"color":"rgba(140,86,75,1)"},"frame":null},{"x":[-1,1],"y":[-1,1],"z":[1,1],"type":"scatter3d","mode":"lines","hoverinfo":["skip","skip"],"showlegend":false,"line":{"color":"#c46a00","width":4,"dash":"dash"},"marker":{"color":"rgba(227,119,194,1)","line":{"color":"rgba(227,119,194,1)"}},"error_y":{"color":"rgba(227,119,194,1)"},"error_x":{"color":"rgba(227,119,194,1)"},"frame":null},{"x":[1,-1,-1,1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"Fração principal (I = +ABC)","text":["a","b","c","abc"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["A = 1<br>B = -1<br>C = -1<br><b>a<\/b>","A = -1<br>B = 1<br>C = -1<br><b>b<\/b>","A = -1<br>B = -1<br>C = 1<br><b>c<\/b>","A = 1<br>B = 1<br>C = 1<br><b>abc<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#1f6fb2","size":11,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(127,127,127,1)"},"error_x":{"color":"rgba(127,127,127,1)"},"line":{"color":"rgba(127,127,127,1)"},"frame":null},{"x":[-1,1,1,-1],"y":[-1,1,-1,1],"z":[-1,-1,1,1],"type":"scatter3d","mode":"markers+text","name":"Fração alternativa (I = −ABC)","text":["(1)","ab","ac","bc"],"textposition":["top center","top center","top center","top center"],"textfont":{"size":13},"hovertext":["A = -1<br>B = -1<br>C = -1<br><b>(1)<\/b>","A = 1<br>B = 1<br>C = -1<br><b>ab<\/b>","A = 1<br>B = -1<br>C = 1<br><b>ac<\/b>","A = -1<br>B = 1<br>C = 1<br><b>bc<\/b>"],"hoverinfo":["text","text","text","text"],"marker":{"color":"#c46a00","size":11,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(188,189,34,1)"},"error_x":{"color":"rgba(188,189,34,1)"},"line":{"color":"rgba(188,189,34,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c6-meia-23-3d)As duas meias frações do 2³ no cubo: a fração principal (I = ABC) e a alternativa (I = −ABC), cada uma com 4 vértices não adjacentes formando um tetraedro.</p>
</div>

Cada fração ocupa **vértices não adjacentes** do cubo — um **tetraedro** (tracejado: a principal). Gire até olhar de frente para uma face: os 4 pontos de cada fração **projetam** nos 4 cantos do quadrado.

#### A projeção: toda face recebe um $2^2$ completo

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-projecoes-1.png" alt="As projeções da meia fração 2³⁻¹ em cada face do cubo: em todas, as 4 corridas formam um fatorial 2² completo nos dois fatores restantes." width="100%" />
<p class="caption">(\#fig:c6-projecoes)As projeções da meia fração 2³⁻¹ em cada face do cubo: em todas, as 4 corridas formam um fatorial 2² completo nos dois fatores restantes.</p>
</div>

Se um dos três fatores **não tem efeito**, as 4 corridas da fração formam um fatorial $2^2$ **completo** nos outros dois — nenhuma informação perdida sobre eles. Regra geral: uma fração de resolução $R$ projeta num fatorial completo em quaisquer $R - 1$ fatores. Aqui, $R = 3$ → completo em quaisquer 2.

#### A álgebra das palavras: multiplicar é cancelar letras repetidas

Regras: $A^2 = B^2 = \dots = I$ (coluna $\pm1$ vezes ela mesma é a coluna de uns) e $I \cdot X = X$. O alias de um efeito é ele **multiplicado pela relação definidora**:

<table class="table table-condensed" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Efeito </th>
   <th style="text-align:center;"> Conta (I = ABC) </th>
   <th style="text-align:center;"> O contraste da fração principal estima </th>
   <th style="text-align:center;"> O da fração alternativa (I = −ABC) estima </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> A </td>
   <td style="text-align:center;"> A · ABC = A²BC = BC </td>
   <td style="text-align:center;"> A + BC </td>
   <td style="text-align:center;"> A − BC </td>
  </tr>
  <tr>
   <td style="text-align:center;"> B </td>
   <td style="text-align:center;"> B · ABC = AB²C = AC </td>
   <td style="text-align:center;"> B + AC </td>
   <td style="text-align:center;"> B − AC </td>
  </tr>
  <tr>
   <td style="text-align:center;"> C </td>
   <td style="text-align:center;"> C · ABC = ABC² = AB </td>
   <td style="text-align:center;"> C + AB </td>
   <td style="text-align:center;"> C − AB </td>
  </tr>
</tbody>
</table>

Por quê? Na fração principal, $x_A x_{BC} = x_{ABC} = +1$ em toda corrida, logo $x_A = x_{BC}$: o contraste $\ell_A = \frac{1}{2}\sum x_A y$ tem esperança $A + BC$. Na alternativa, $x_{ABC} = -1$, logo $x_A = -x_{BC}$ e $\mathrm{E}(\ell_A') = A - BC$. **Juntando as duas** (que é rodar o $2^3$ inteiro), $\frac{1}{2}(\ell_A + \ell_A')$ estima $A$ e $\frac{1}{2}(\ell_A - \ell_A')$ estima $BC$: é a ideia da **dobra**.

### Fracionados $2^{k-p}$: aliases, resolução e a dobra {#resolucao}

#### Fracionados $2^{k-p}$: a ideia geral

Quando $k$ é grande, roda-se só uma fração $1/2^p$, escolhida por $p$ **relações geradoras**.
Alguns efeitos ficam **aliasados** — indistinguíveis entre si.

Exemplo: gerador $D=ABC$ ($I=ABCD$) em um $2^{4-1}$ de 8 corridas. Multiplicando por $A$
(usando $A^2=I$): $A\cdot I = A\cdot ABCD = A^2BCD = BCD$, logo **$A$ e $BCD$ são aliasados**.

**Definição (resolução).** A resolução de um fracionado é o **comprimento da menor palavra** da relação definidora. Não é uma convenção: é o que determina quem fica confundido com quem.

- **III** — principais aliasados com duplas.
- **IV** — principais limpos de duplas; duplas aliasadas entre si.
- **V** — principais e duplas todos limpos.
No exemplo, $I=ABCD$ tem uma palavra de comprimento **4** — logo o $2^{4-1}$ com $D=ABC$ é de **resolução IV**, e é por isso que $A$ apareceu aliasado com uma **tripla** ($BCD$), não com uma dupla.

#### O $2^{4-1}$ com $I = ABCD$: todos os aliases, multiplicados

<table class="table table-condensed" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Efeito </th>
   <th style="text-align:center;"> Multiplicação por I = ABCD </th>
   <th style="text-align:center;"> Alias </th>
   <th style="text-align:center;"> Grupo (o que o contraste estima) </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> A </td>
   <td style="text-align:center;"> A · ABCD = A²BCD = BCD </td>
   <td style="text-align:center;"> BCD </td>
   <td style="text-align:center;"> A + BCD </td>
  </tr>
  <tr>
   <td style="text-align:center;"> B </td>
   <td style="text-align:center;"> B · ABCD = AB²CD = ACD </td>
   <td style="text-align:center;"> ACD </td>
   <td style="text-align:center;"> B + ACD </td>
  </tr>
  <tr>
   <td style="text-align:center;"> C </td>
   <td style="text-align:center;"> C · ABCD = ABC²D = ABD </td>
   <td style="text-align:center;"> ABD </td>
   <td style="text-align:center;"> C + ABD </td>
  </tr>
  <tr>
   <td style="text-align:center;"> D </td>
   <td style="text-align:center;"> D · ABCD = ABCD² = ABC </td>
   <td style="text-align:center;"> ABC </td>
   <td style="text-align:center;"> D + ABC </td>
  </tr>
  <tr>
   <td style="text-align:center;"> AB </td>
   <td style="text-align:center;"> AB · ABCD = A²B²CD = CD </td>
   <td style="text-align:center;"> CD </td>
   <td style="text-align:center;"> AB + CD </td>
  </tr>
  <tr>
   <td style="text-align:center;"> AC </td>
   <td style="text-align:center;"> AC · ABCD = A²BC²D = BD </td>
   <td style="text-align:center;"> BD </td>
   <td style="text-align:center;"> AC + BD </td>
  </tr>
  <tr>
   <td style="text-align:center;"> AD </td>
   <td style="text-align:center;"> AD · ABCD = A²BCD² = BC </td>
   <td style="text-align:center;"> BC </td>
   <td style="text-align:center;"> AD + BC </td>
  </tr>
</tbody>
</table>

$2^4 = 16$ efeitos (contando $I$) em $2^{4-1} = 8$ grupos de 2: $I = ABCD$, 4 grupos "principal + tripla" e 3 grupos "dupla + dupla". **Resolução IV**: os efeitos principais saem limpos de duplas (desde que as triplas sejam desprezíveis), mas $AB$ não se separa de $CD$, nem $AC$ de $BD$, nem $AD$ de $BC$.

#### Resolução: o que cada uma permite (e o que não permite)

| Resolução | Menor palavra | Efeito principal aliasado com | Dupla aliasada com | Permite estimar, supondo desprezíveis as interações de ordem mais alta |
|:--:|:--:|:--:|:--:|:--|
| **III** | 3 letras | dupla | principal | só efeitos principais, **se** as duplas forem nulas (triagem) |
| **IV** | 4 letras | tripla | outra dupla | efeitos principais limpos; duplas só em grupos |
| **V** | 5 letras | quádrupla | tripla | todos os principais e todas as duplas |

- **Projeção:** resolução $R$ → fatorial completo em quaisquer $R-1$ fatores (III: 2 fatores; IV: 3; V: 4).
- **Custo:** para o mesmo $k$, resolução maior exige fração maior. Com $k = 5$: o $2^{5-2}$ (8 corridas) é III; o $2^{5-1}$ (16 corridas, $I = ABCDE$) é V.
- **Uso típico:** III para **triagem** de muitos fatores no início; IV quando se quer os principais limpos; V quando as duplas importam (antes de uma superfície de resposta, por exemplo).

#### Desenhos usuais: a resolução calculada, não decorada


``` r
desenhos <- list("2^(4-1)" = "ABCD",            "2^(5-1)" = "ABCDE",
                 "2^(5-2)" = c("ABD", "ACE"),   "2^(6-2)" = c("ABCE", "BCDF"),
                 "2^(6-3)" = c("ABD", "ACE", "BCF"),
                 "2^(7-4)" = c("ABD", "ACE", "BCF", "ABCG"),
                 "2^(7-3)" = c("ABCE", "BCDF", "ACDG"))
tibble(Desenho = names(desenhos),
       Geradores = map_chr(desenhos, ~ paste(.x, collapse = ", ")),
       `Relação definidora (I = ...)` = map_chr(desenhos, ~ paste(relacao_definidora(.x), collapse = " = ")),
       Resolucao = as.character(as.roman(map_int(desenhos, resolucao)))) %>%
  tab14(fs = 12)
```

<table class="table table-condensed" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Desenho </th>
   <th style="text-align:left;"> Geradores </th>
   <th style="text-align:left;"> Relação definidora (I = ...) </th>
   <th style="text-align:left;"> Resolucao </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> 2^(4-1) </td>
   <td style="text-align:left;"> ABCD </td>
   <td style="text-align:left;"> ABCD </td>
   <td style="text-align:left;"> IV </td>
  </tr>
  <tr>
   <td style="text-align:left;"> 2^(5-1) </td>
   <td style="text-align:left;"> ABCDE </td>
   <td style="text-align:left;"> ABCDE </td>
   <td style="text-align:left;"> V </td>
  </tr>
  <tr>
   <td style="text-align:left;"> 2^(5-2) </td>
   <td style="text-align:left;"> ABD, ACE </td>
   <td style="text-align:left;"> ABD = ACE = BCDE </td>
   <td style="text-align:left;"> III </td>
  </tr>
  <tr>
   <td style="text-align:left;"> 2^(6-2) </td>
   <td style="text-align:left;"> ABCE, BCDF </td>
   <td style="text-align:left;"> ABCE = BCDF = ADEF </td>
   <td style="text-align:left;"> IV </td>
  </tr>
  <tr>
   <td style="text-align:left;"> 2^(6-3) </td>
   <td style="text-align:left;"> ABD, ACE, BCF </td>
   <td style="text-align:left;"> ABD = ACE = BCF = BCDE = ACDF = ABEF = DEF </td>
   <td style="text-align:left;"> III </td>
  </tr>
  <tr>
   <td style="text-align:left;"> 2^(7-4) </td>
   <td style="text-align:left;"> ABD, ACE, BCF, ABCG </td>
   <td style="text-align:left;"> ABD = ACE = BCF = ABCG = BCDE = ACDF = CDG = ABEF = BEG = AFG = DEF = ADEG = BDFG = CEFG = ABCDEFG </td>
   <td style="text-align:left;"> III </td>
  </tr>
  <tr>
   <td style="text-align:left;"> 2^(7-3) </td>
   <td style="text-align:left;"> ABCE, BCDF, ACDG </td>
   <td style="text-align:left;"> ABCE = BCDF = ACDG = ADEF = BDEG = ABFG = CEFG </td>
   <td style="text-align:left;"> IV </td>
  </tr>
</tbody>
</table>

As funções `relacao_definidora()` e `resolucao()` (Seção \@ref(fatoriais-avancado-no-r)) multiplicam todos os subconjuntos de geradores. O $2^{7-4}$ estuda **7 fatores em 8 corridas** — saturado, resolução III: ótimo para triagem, inútil para interações.

#### Com $p \geq 2$: a interação generalizada

Com $p$ geradores, a relação definidora **não** tem $p$ palavras: tem $2^p-1$. As que faltam são as **interações generalizadas** — produtos dos geradores.

Exemplo: $2^{5-2}$ em 8 corridas, geradores $D=AB$ e $E=AC$, isto é $I=ABD$ e $I=ACE$. O produto dá a terceira palavra:

$$(ABD)(ACE)=A^2BCDE=BCDE \qquad\Longrightarrow\qquad I=ABD=ACE=BCDE$$

Menor palavra: comprimento **3** → **resolução III**. Esquecer a interação generalizada faz o experimentador acreditar que tem resolução IV quando tem III.

Conferindo com a função: `relacao_definidora(c("ABD", "ACE"))` devolve ABD, ACE, BCDE, e a resolução é III.

#### A estrutura de alias, calculada


``` r
base <- expand_grid(A = c(-1,1), B = c(-1,1), C = c(-1,1)) %>%
  mutate(D = A * B, E = A * C)                      # os dois geradores

cols  <- c("A","B","C","D","E"); todos <- list(I = rep(1, nrow(base)))
for (m in 1:5) for (cb in combn(cols, m, simplify = FALSE))
  todos[[paste(cb, collapse = "")]] <- Reduce(`*`, base[cb])
chave  <- map_chr(todos, ~ paste(.x[1] * .x, collapse = ""))  # mesma coluna de sinais
grupos <- split(names(todos), chave)

tibble(grupo = map_chr(grupos, ~ paste(sort(.x), collapse = " = "))) %>%
  kable() %>% kable_styling(full_width = FALSE)
```

<table class="table" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> grupo </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> ABC = ADE = BE = CD </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ABE = ACD = BC = DE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ABDE = AC = BCD = E </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ABCD = AE = BDE = C </td>
  </tr>
  <tr>
   <td style="text-align:left;"> AB = ACDE = BCE = D </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ABCE = AD = B = CDE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> A = ABCDE = BD = CE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ABD = ACE = BCDE = I </td>
  </tr>
</tbody>
</table>

Oito grupos para oito corridas, 1 gl cada. **Fracionar não cria informação: redistribui.**

#### O que "aliasado" significa para o número que você vê

A tabela anterior mostrou $A=BD=CE$ (mesma coluna de sinais). Isso não é só uma curiosidade
algébrica — é uma afirmação sobre **o que o coeficiente rotulado "A" está de fato estimando**.


``` r
set.seed(2026)
base <- expand_grid(A = c(-1,1), B = c(-1,1), C = c(-1,1)) %>%
  mutate(D = A * B, E = A * C)             # mesmos geradores de antes: I = ABD = ACE = BCDE

efeito_A_real <- 5; efeito_BD_real <- 3    # dois efeitos VERDADEIROS, diferentes, sobrepostos por design
base$y <- 20 + (efeito_A_real/2)*base$A + (efeito_BD_real/2)*(base$B*base$D) + rnorm(8, 0, 0.3)

contraste_rotulado_A <- 2 * mean(base$y * base$A)
c(estimado = round(contraste_rotulado_A, 2), soma_dos_dois_efeitos = efeito_A_real + efeito_BD_real)
```

```
##              estimado soma_dos_dois_efeitos 
##                  7.67                  8.00
```

O contraste rotulado "$A$" recupera a **soma** $A+BD$ (8),
não o efeito de $A$ isolado ($5$): o experimento, por construção, não guarda informação para
separá-los. Rodar este fracionado e reportar "$A$ tem efeito 5" seria simplesmente **falso** aqui
— o número certo a reportar é "a soma de $A$ com $BD$ é 8", exatamente o que a coluna de alias já
avisava antes de qualquer dado existir.

#### A dobra (*foldover*): rodar a fração espelhada

Se a primeira fração deixou uma ambiguidade importante, roda-se uma **segunda fração** escolhida para desfazê-la.

- **Dobra completa:** trocar o sinal de **todos** os fatores. Palavras de comprimento **ímpar** mudam de sinal, as de comprimento **par** não. Juntando as duas frações, só sobrevivem as palavras pares na relação definidora: uma resolução III vira **IV** — os efeitos principais ficam livres de todas as duplas.
- **Dobra de um fator:** trocar o sinal só de um fator (ex.: $D$). Libera $D$ e todas as duplas que contêm $D$.
- Em termos de contrastes: com $\ell$ da fração original e $\ell'$ da dobrada, $\frac{1}{2}(\ell + \ell')$ e $\frac{1}{2}(\ell - \ell')$ separam o que estava somado.
- É também a resposta prática a "e agora?" depois de uma triagem: a dobra custa outras $2^{k-p}$ corridas, mas só é rodada **se** a ambiguidade importar — experimentação sequencial.

Convém rodar a segunda fração como um **bloco** separado (outro dia, outro lote): a diferença entre as duas metades fica confundida com uma palavra da relação definidora, não com um efeito de interesse.

#### A dobra calculada: o $2^{5-2}$ e seu espelho


``` r
fr_orig  <- expand_grid(A = c(-1, 1), B = c(-1, 1), C = c(-1, 1)) %>% mutate(D = A * B, E = A * C)
fr_dobra <- -fr_orig                              # dobra completa: troca o sinal de tudo
combinado <- bind_rows(fr_orig, fr_dobra)         # 16 corridas
g <- map_chr(grupos_alias(combinado), ~ paste(.x, collapse = " = "))
tibble(`Grupos 1–8` = g[1:8], `Grupos 9–16` = g[9:16]) %>% tab14(fs = 12)
```

<table class="table table-condensed" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;"> Grupos 1–8 </th>
   <th style="text-align:left;"> Grupos 9–16 </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> E = BCD </td>
   <td style="text-align:left;"> AC = ABDE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> C = BDE </td>
   <td style="text-align:left;"> AE = ABCD </td>
  </tr>
  <tr>
   <td style="text-align:left;"> D = BCE </td>
   <td style="text-align:left;"> AB = ACDE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> B = CDE </td>
   <td style="text-align:left;"> AD = ABCE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> A = ABCDE </td>
   <td style="text-align:left;"> BD = CE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> I = BCDE </td>
   <td style="text-align:left;"> ABC = ADE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> BE = CD </td>
   <td style="text-align:left;"> ABE = ACD </td>
  </tr>
  <tr>
   <td style="text-align:left;"> BC = DE </td>
   <td style="text-align:left;"> ABD = ACE </td>
  </tr>
</tbody>
</table>

Antes da dobra, $A = BD = CE$ (resolução III). Depois, a relação definidora do desenho combinado é só a palavra **par** $I = BCDE$ (as ímpares $ABD$ e $ACE$ trocaram de sinal entre as metades e se cancelaram): $A$ fica aliasado só com $ABCDE$, e $B, C, D, E$ com triplas ($B = CDE$, …). Nenhum efeito principal divide coluna com uma dupla: 16 corridas, resolução IV.

### Exemplo: e se o biodiesel tivesse sido uma meia fração? {#biodiesel-meia-fracao}

**Contexto (dados reais, Cap. 6 do livro):** rendimento de biodiesel (%) num $2^4$ com duas repetições (32 corridas): $A$ = razão molar álcool:óleo, $B$ = catalisador, $C$ = temperatura, $D$ = agente de purificação. Sabemos, pelo experimento completo, o que é verdade.

**Pergunta:** se a equipe tivesse rodado só a **meia fração** $I = ABCD$ (8 tratamentos × 2 repetições = 16 corridas), o que teria concluído? Quais conclusões estariam certas, e quais seriam artefatos do alias?


``` r
bio <- read_csv("data/biodiesel.csv", show_col_types = FALSE) %>%
  rename(A = Relacion, B = Catalizador, C = Temperatura, D = Agente, y = Rendimiento)
bio_frac <- bio %>% filter(A * B * C * D == 1)   # fração principal: 8 tratamentos, 2 repetições
nrow(bio_frac)
```

```
## [1] 16
```

A fração **é planejada**: os 8 tratamentos são escolhidos pela relação definidora antes de qualquer dado, e a ordem das 16 corridas é sorteada. Os aliases são conhecidos de antemão — é a diferença entre confusão planejada e acidental.

#### Os dados da fração, antes do modelo

<table class="table table-condensed" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Trat. </th>
   <th style="text-align:center;"> A </th>
   <th style="text-align:center;"> B </th>
   <th style="text-align:center;"> C </th>
   <th style="text-align:center;"> D </th>
   <th style="text-align:center;"> ABC </th>
   <th style="text-align:center;"> Rep. 1 </th>
   <th style="text-align:center;"> Rep. 2 </th>
   <th style="text-align:center;"> Média </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> (1) </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;background-color: rgba(255, 243, 196, 1) !important;"> − </td>
   <td style="text-align:center;background-color: rgba(255, 243, 196, 1) !important;"> − </td>
   <td style="text-align:center;"> 69.5 </td>
   <td style="text-align:center;"> 77.5 </td>
   <td style="text-align:center;"> 73.50 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> ab </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;background-color: rgba(255, 243, 196, 1) !important;"> − </td>
   <td style="text-align:center;background-color: rgba(255, 243, 196, 1) !important;"> − </td>
   <td style="text-align:center;"> 70.4 </td>
   <td style="text-align:center;"> 63.0 </td>
   <td style="text-align:center;"> 66.70 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> ac </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;background-color: rgba(255, 243, 196, 1) !important;"> − </td>
   <td style="text-align:center;background-color: rgba(255, 243, 196, 1) !important;"> − </td>
   <td style="text-align:center;"> 73.4 </td>
   <td style="text-align:center;"> 82.2 </td>
   <td style="text-align:center;"> 77.80 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> bc </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;background-color: rgba(255, 243, 196, 1) !important;"> − </td>
   <td style="text-align:center;background-color: rgba(255, 243, 196, 1) !important;"> − </td>
   <td style="text-align:center;"> 79.6 </td>
   <td style="text-align:center;"> 86.9 </td>
   <td style="text-align:center;"> 83.25 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> ad </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;background-color: rgba(255, 243, 196, 1) !important;"> + </td>
   <td style="text-align:center;background-color: rgba(255, 243, 196, 1) !important;"> + </td>
   <td style="text-align:center;"> 80.9 </td>
   <td style="text-align:center;"> 78.5 </td>
   <td style="text-align:center;"> 79.70 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> bd </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;background-color: rgba(255, 243, 196, 1) !important;"> + </td>
   <td style="text-align:center;background-color: rgba(255, 243, 196, 1) !important;"> + </td>
   <td style="text-align:center;"> 83.1 </td>
   <td style="text-align:center;"> 73.8 </td>
   <td style="text-align:center;"> 78.45 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> cd </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> − </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;background-color: rgba(255, 243, 196, 1) !important;"> + </td>
   <td style="text-align:center;background-color: rgba(255, 243, 196, 1) !important;"> + </td>
   <td style="text-align:center;"> 81.2 </td>
   <td style="text-align:center;"> 81.6 </td>
   <td style="text-align:center;"> 81.40 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> abcd </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;"> + </td>
   <td style="text-align:center;background-color: rgba(255, 243, 196, 1) !important;"> + </td>
   <td style="text-align:center;background-color: rgba(255, 243, 196, 1) !important;"> + </td>
   <td style="text-align:center;"> 87.6 </td>
   <td style="text-align:center;"> 89.8 </td>
   <td style="text-align:center;"> 88.70 </td>
  </tr>
</tbody>
</table>

As colunas destacadas são **idênticas**: na fração, a coluna de $D$ é a coluna de $ABC$ (é o gerador $D = ABC$). Qualquer coisa que o dado diga sobre "$D$" diz, na mesma medida, sobre "$ABC$".

#### Hasse esquemático da meia fração replicada

<div class="figure" style="text-align: center">
<img src="figuras/hasse/c6-14-frac-2-4-1.svg" alt="Diagrama de Hasse esquemático da meia fração 2⁴⁻¹ com I = ABCD e 2 repetições (N = 16): cada nó carrega dois rótulos, o efeito e o seu alias." width="100%" />
<p class="caption">(\#fig:c6-hasse-frac)Diagrama de Hasse esquemático da meia fração 2⁴⁻¹ com I = ABCD e 2 repetições (N = 16): cada nó carrega dois rótulos, o efeito e o seu alias.</p>
</div>
- **$1 + 4 + 3 + 8 = 16 = N$.** Os 8 tratamentos dão 8 gl (média + 7 contrastes); as repetições, 8 gl de erro puro.
- Cada nó carrega **dois rótulos** por contraste: a fração não tem gl para separá-los. Até a média vem "somada" a $ABCD$.
- Compare com o $2^4$ completo replicado: 16 gl de tratamento, cada efeito com seu próprio nó. **Metade das corridas, metade dos lugares** no diagrama.

#### O ajuste na fração: saída completa


``` r
m_frac <- lm(y ~ A + B + C + D + A:B + A:C + A:D, data = bio_frac)   # 7 contrastes estimáveis
summary(m_frac)
```

```
## 
## Call:
## lm(formula = y ~ A + B + C + D + A:B + A:C + A:D, data = bio_frac)
## 
## Residuals:
##    Min     1Q Median     3Q    Max 
## -4.650 -3.663  0.000  3.663  4.650 
## 
## Coefficients:
##             Estimate Std. Error t value Pr(>|t|)    
## (Intercept)  78.6875     1.1638  67.612 2.55e-12 ***
## A            -0.4625     1.1638  -0.397  0.70146    
## B             0.5875     1.1638   0.505  0.62730    
## C             4.1000     1.1638   3.523  0.00781 ** 
## D             3.3750     1.1638   2.900  0.01989 *  
## A:B          -1.1125     1.1638  -0.956  0.36711    
## A:C           0.9250     1.1638   0.795  0.44966    
## A:D           2.6000     1.1638   2.234  0.05594 .  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Residual standard error: 4.655 on 8 degrees of freedom
## Multiple R-squared:  0.7763,	Adjusted R-squared:  0.5807 
## F-statistic: 3.967 on 7 and 8 DF,  p-value: 0.03599
```

O R não sabe dos aliases: chama de "`D`" o coeficiente que, na fração, é o da coluna $D = ABC$. Rótulos de saída **não** são interpretação.

#### Lendo a saída da fração... e conferindo com o experimento completo

<table class="table table-condensed" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Rótulo do R </th>
   <th style="text-align:center;"> Alias </th>
   <th style="text-align:center;"> Efeito na fração </th>
   <th style="text-align:center;"> p (fração) </th>
   <th style="text-align:center;"> Efeito (completo) </th>
   <th style="text-align:center;"> Alias (completo) </th>
   <th style="text-align:center;"> Soma no completo </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> A </td>
   <td style="text-align:center;"> BCD </td>
   <td style="text-align:center;"> -0,92 </td>
   <td style="text-align:center;"> 0,701 </td>
   <td style="text-align:center;"> -1,99 </td>
   <td style="text-align:center;"> 1,07 </td>
   <td style="text-align:center;"> -0,92 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> B </td>
   <td style="text-align:center;"> ACD </td>
   <td style="text-align:center;"> 1,18 </td>
   <td style="text-align:center;"> 0,627 </td>
   <td style="text-align:center;"> -0,03 </td>
   <td style="text-align:center;"> 1,21 </td>
   <td style="text-align:center;"> 1,18 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> C </td>
   <td style="text-align:center;"> ABD </td>
   <td style="text-align:center;"> 8,20 </td>
   <td style="text-align:center;"> 0,008 </td>
   <td style="text-align:center;"> 5,21 </td>
   <td style="text-align:center;"> 2,99 </td>
   <td style="text-align:center;"> 8,20 </td>
  </tr>
  <tr>
   <td style="text-align:center;background-color: rgba(253, 230, 200, 1) !important;"> D </td>
   <td style="text-align:center;background-color: rgba(253, 230, 200, 1) !important;"> ABC </td>
   <td style="text-align:center;background-color: rgba(253, 230, 200, 1) !important;"> 6,75 </td>
   <td style="text-align:center;background-color: rgba(253, 230, 200, 1) !important;"> 0,020 </td>
   <td style="text-align:center;background-color: rgba(253, 230, 200, 1) !important;"> 0,28 </td>
   <td style="text-align:center;background-color: rgba(253, 230, 200, 1) !important;"> 6,47 </td>
   <td style="text-align:center;background-color: rgba(253, 230, 200, 1) !important;"> 6,75 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> AB </td>
   <td style="text-align:center;"> CD </td>
   <td style="text-align:center;"> -2,23 </td>
   <td style="text-align:center;"> 0,367 </td>
   <td style="text-align:center;"> -2,82 </td>
   <td style="text-align:center;"> 0,59 </td>
   <td style="text-align:center;"> -2,23 </td>
  </tr>
  <tr>
   <td style="text-align:center;background-color: rgba(253, 230, 200, 1) !important;"> AC </td>
   <td style="text-align:center;background-color: rgba(253, 230, 200, 1) !important;"> BD </td>
   <td style="text-align:center;background-color: rgba(253, 230, 200, 1) !important;"> 1,85 </td>
   <td style="text-align:center;background-color: rgba(253, 230, 200, 1) !important;"> 0,450 </td>
   <td style="text-align:center;background-color: rgba(253, 230, 200, 1) !important;"> 5,29 </td>
   <td style="text-align:center;background-color: rgba(253, 230, 200, 1) !important;"> -3,44 </td>
   <td style="text-align:center;background-color: rgba(253, 230, 200, 1) !important;"> 1,85 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> AD </td>
   <td style="text-align:center;"> BC </td>
   <td style="text-align:center;"> 5,20 </td>
   <td style="text-align:center;"> 0,056 </td>
   <td style="text-align:center;"> 4,14 </td>
   <td style="text-align:center;"> 1,06 </td>
   <td style="text-align:center;"> 5,20 </td>
  </tr>
</tbody>
</table>

Efeito $= 2\hat\beta$. A coluna "Efeito na fração" é **idêntica** à "Soma no completo": não é aproximação, é álgebra ($\ell_A = A + BCD$ exatamente, porque as 16 corridas da fração estão dentro das 32 do completo).

- **"$D$"** sai com efeito 6,75 e $p$ = 0,020: a fração diria "o agente de purificação importa muito". O completo mostra que $D$ sozinho vale 0,28; quase tudo é a **tripla $ABC$** (6,47).
- **"$AC$"** sai 1,85 ($p$ NA): parece nada, mas é $AC$ (5,29) **mais** $BD$ (-3,44) — dois efeitos reais que se **cancelam**.

#### O que a meia fração permite e não permite afirmar

- **Certo:** "$C$" (temperatura) sai com efeito 8,20, e no completo $C$ = 5,21 com $ABD$ = 2,99: a direção está certa, o tamanho está **inflado** pela tripla.
- **Errado por alias:** atribuir ao agente de purificação ($D$) o que é uma interação tripla. A resolução IV protege os principais **das duplas**, não das **triplas** — e aqui a tripla $ABC$ é o maior efeito do processo, violando a hierarquia dos efeitos.
- **Errado por cancelamento:** concluir "razão × temperatura não interagem". Ausência de efeito no contraste $AC + BD$ não é ausência de $AC$.
- **Causal, mas sobre somas:** a aleatorização garante que cada contraste estima **sem viés** a soma do seu grupo de alias (efeito causal médio da combinação de colunas). O que falta não é aleatorização — é **identificação** dos termos individuais.

**Lição:** um fracionado é uma aposta explícita ("as triplas são desprezíveis"). Quando a aposta parece duvidosa (um "efeito principal" enorme e sem explicação física), a resposta é a **dobra**.

#### A dobra na prática: rodar a outra metade


``` r
bio_alt <- bio %>% filter(A * B * C * D == -1)            # fração alternativa: I = -ABCD
m_alt <- lm(y ~ A + B + C + D + A:B + A:C + A:D, data = bio_alt)
l  <- 2 * coef(m_frac)[c("D", "A:C")]; l2 <- 2 * coef(m_alt)[c("D", "A:C")]
rbind(`fração principal (soma)`    = l,  `fração alternativa (diferença)` = l2,
      `(l + l')/2 -> D e AC`         = (l + l2) / 2, `(l - l')/2 -> ABC e BD` = (l - l2) / 2)
```

```
##                                       D      A:C
## fração principal (soma)         6.75000  1.85000
## fração alternativa (diferença) -6.18750  8.73750
## (l + l')/2 -> D e AC            0.28125  5.29375
## (l - l')/2 -> ABC e BD          6.46875 -3.44375
```

Com as duas metades: $(\ell_D + \ell_D')/2 =$ 0,28 é o efeito de $D$ e $(\ell_D - \ell_D')/2 =$ 6,47 o de $ABC$, os mesmos valores do $2^4$ completo. Juntar as duas metades **é** o fatorial completo; rodá-las em dois blocos confunde só $ABCD$ com o bloco — a confusão da Seção \@ref(confusao-2k).

## Rumo à otimização: superfície de resposta {#rumo-superficie-resposta}

Tudo até aqui respondeu "quais fatores importam, e há interação?". O Capítulo 7 muda a
pergunta para "qual combinação de níveis **otimiza** a resposta?" — a metodologia de
superfície de resposta, que estende os fatoriais $2^k$ deste capítulo com um modelo
polinomial de segunda ordem capaz de representar curvatura e localizar um ótimo.

### Da pergunta "o que importa" à pergunta "qual é o ótimo" {#msr-introducao}

#### Superfície de resposta: da pergunta "o que importa" para "qual é o ótimo"

$$y = \beta_0 + \sum_i \beta_i x_i + \sum_i \beta_{ii} x_i^2 + \sum_{i<j}\beta_{ij}x_ix_j + \varepsilon$$

Os termos $\beta_{ii}$ (quadráticos) são o que um $2^k$ nunca estima — um desenho de 2 níveis é
algebricamente **cego a curvatura** (Seção \@ref(energia-corte-3k)).

A metodologia de superfície de resposta (MSR; Box & Wilson, 1951) é **sequencial**:

1. **Longe do ótimo**, a superfície é quase um plano: um $2^k$ (ou fração) com pontos centrais ajusta um modelo de **primeira ordem**, cujo gradiente aponta para onde subir.
2. Sobe-se pelo **caminho de máxima subida** com corridas novas, até a resposta parar de melhorar.
3. **Perto do ótimo**, a curvatura domina: um desenho de **segunda ordem** (o delineamento composto central) ajusta o modelo acima, e a **análise canônica** localiza e classifica o ótimo.

Cada fase decide a próxima com base nos dados — e o **teste de curvatura** com pontos centrais diz quando trocar de fase (Box, Hunter & Hunter, 2005).

#### Variáveis codificadas: por que trabalhar em $-1, 0, +1$

Cada fator natural $\xi_i$ (temperatura em °C, tempo em h) vira $$x_i = \frac{\xi_i - c_i}{s_i}, \qquad c_i = \text{centro da região}, \quad s_i = \text{meia-amplitude}.$$

- **Escala comum:** "um passo de 1" significa a mesma fração da região em todos os fatores. Sem isso, "direção de máxima subida" e "raio" dependem das unidades (°C contra horas) e não têm sentido.
- **Ortogonalidade:** com $x_i = \pm1$ no fatorial, as colunas de $\mathbf{X}$ são ortogonais e $\mathbf{X}'\mathbf{X}$ é diagonal (primeira ordem).
- **Leitura direta:** o intercepto é a resposta prevista **no centro**; $\beta_i$ é a mudança por meia-amplitude de $\xi_i$.
- Volta-se às unidades naturais no fim: $\xi_i = c_i + s_i x_i$.

#### Modelo de primeira ordem e o caminho de máxima subida

**Modelo:** $y = \beta_0 + \sum_{i=1}^k \beta_i x_i + \varepsilon$, ou $\mathbf{y} = \mathbf{X}\boldsymbol\beta + \boldsymbol\varepsilon$ com $\mathbf{X} = [\mathbf{1}\ \ \mathbf{x}_1 \cdots \mathbf{x}_k]$; $\hat{\boldsymbol\beta} = (\mathbf{X}'\mathbf{X})^{-1}\mathbf{X}'\mathbf{y}$ e o gradiente estimado é $\mathbf{b} = (\hat\beta_1, \dots, \hat\beta_k)'$.

**Por que a direção é $\mathbf{b}$ (prova curta).** Entre todos os pontos a distância $r$ do centro, qual maximiza $\hat y = \hat\beta_0 + \mathbf{b}'\mathbf{x}$? Com multiplicador de Lagrange, $\nabla_{\mathbf{x}}\left[\mathbf{b}'\mathbf{x} - \mu(\mathbf{x}'\mathbf{x} - r^2)\right] = \mathbf{b} - 2\mu\mathbf{x} = \mathbf{0}$, logo $\mathbf{x} = \mathbf{b}/(2\mu)$: **proporcional a** $\mathbf{b}$, para todo $r$. O caminho é a semirreta $\mathbf{x}(t) = t\,\mathbf{b}/\lVert\mathbf{b}\rVert$, $t \geq 0$ (para minimizar, $-\mathbf{b}$).

**Passo a passo, na prática:**
1. Escolha o fator de referência (em geral o de maior $|\hat\beta_j|$) e o passo dele, $\Delta x_j$ (ex.: 1 unidade codificada).
2. Os demais andam $\Delta x_i = (\hat\beta_i / \hat\beta_j)\,\Delta x_j$.
3. Converta para unidades naturais: $\Delta\xi_i = s_i\,\Delta x_i$.
4. Rode **uma corrida nova** em cada passo, até a resposta parar de subir; centre ali o próximo desenho.

#### Teste de curvatura com pontos centrais

Num $2^k$ com $n_F$ pontos fatoriais e $n_C$ repetições no centro, se o verdadeiro modelo tem termos quadráticos:

$$\mathrm{E}(\bar y_F) = \beta_0 + \sum_i \beta_{ii} \quad(\text{pois } x_i^2 = 1 \text{ em todo ponto fatorial}), \qquad \mathrm{E}(\bar y_C) = \beta_0 .$$

Logo $\bar y_F - \bar y_C$ estima a **curvatura pura** $\sum_i \beta_{ii}$, com

$$\text{SQ}_{\text{curv}} = \frac{n_F\, n_C\,(\bar y_F - \bar y_C)^2}{n_F + n_C} \ \ (1 \text{ gl}), \qquad t = \frac{\bar y_F - \bar y_C}{s_C\sqrt{1/n_F + 1/n_C}}, \ \ n_C - 1 \text{ gl},$$

onde $s_C$ é o desvio-padrão das repetições do centro (**erro puro**, que não depende do modelo).

- Pontos centrais **não mudam** as estimativas de $\beta_i$ (têm $x_i = 0$) e dão gl de erro sem repetir o fatorial inteiro.
- Limitação: estima a **soma** $\sum \beta_{ii}$; curvaturas de sinais opostos podem se cancelar. Não diz **qual** fator curva — para isso, pontos axiais.
- Curvatura não significativa → o plano basta, siga subindo. Significativa → hora da segunda ordem.

#### Modelo de segunda ordem: escalar e matricial

**Escalar:** $y = \beta_0 + \sum_i \beta_i x_i + \sum_i \beta_{ii}x_i^2 + \sum_{i<j}\beta_{ij}x_ix_j + \varepsilon$, com $p = (k+1)(k+2)/2$ parâmetros (6 para $k=2$, 10 para $k=3$).

**Forma quadrática:** $\hat y(\mathbf{x}) = \hat\beta_0 + \mathbf{x}'\mathbf{b} + \mathbf{x}'\mathbf{B}\mathbf{x}$, com $$\mathbf{b} = \begin{pmatrix}\hat\beta_1\\ \vdots \\ \hat\beta_k\end{pmatrix}, \qquad \mathbf{B} = \begin{pmatrix}\hat\beta_{11} & \hat\beta_{12}/2 & \cdots \\ \hat\beta_{12}/2 & \hat\beta_{22} & \cdots \\ \vdots & & \ddots\end{pmatrix} \ (\text{simétrica}).$$

**Regressão:** $\mathbf{y} = \mathbf{X}\boldsymbol\beta + \boldsymbol\varepsilon$, em que cada linha de $\mathbf{X}$ é $(1,\ x_1,\ x_2,\ x_1^2,\ x_2^2,\ x_1x_2)$ para $k=2$. É um **modelo linear** nos parâmetros: `lm()` com `I(x1^2)` resolve, sem pacote especial.

**Exigência do desenho:** $\mathbf{X}$ precisa ter posto $p$. Com 2 níveis, a coluna $x_1^2$ é a coluna de uns (posto deficiente); com 3 níveis ou com pontos axiais, não. É daí que vem o desenho composto central.

#### Delineamento composto central (CCD)

O CCD (*central composite design*; Box & Wilson, 1951) **aumenta** um fatorial já rodado, em vez de começar do zero:

| Tipo de ponto | Quantos | Coordenadas | Para que serve |
|:--|:--:|:--:|:--|
| **Fatorial** | $2^k$ (ou $2^{k-p}$, res. V) | $(\pm1, \dots, \pm1)$ | efeitos lineares e interações $\beta_{ij}$ |
| **Axial** ("estrela") | $2k$ | $(\pm\alpha, 0, \dots, 0)$, … | separar os $\beta_{ii}$ entre si |
| **Central** | $n_C$ (3 a 6) | $(0, \dots, 0)$ | erro puro, teste de curvatura, precisão no centro |

- $N = 2^k + 2k + n_C$: com $k = 2$, $n_C = 5$: 13 corridas para 6 parâmetros; com $k=3$, $n_C = 6$: 20 corridas para 10.
- **Rotacionalidade:** $\alpha = (n_F)^{1/4}$ ($\sqrt2 \approx$ 1,414 para $k=2$; 1,682 para $k=3$) faz a variância da predição depender **só da distância ao centro**, não da direção — desejável quando não se sabe onde está o ótimo.
- **Face centrada** ($\alpha = 1$): só 3 níveis por fator (útil quando $\pm\alpha$ é inviável), e é um **subconjunto do $3^k$**.

#### O CCD em 3 fatores: gire o cubo

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-6ab3c191cd813ab8904a" style="width:80%;height:380px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-6ab3c191cd813ab8904a">{"x":{"visdat":{"1be1b540dfbd2":["function () ","plotlyVisDat"]},"cur_data":"1be1b540dfbd2","attrs":{"1be1b540dfbd2":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1,null],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":"skip","showlegend":false,"inherit":true},"1be1b540dfbd2.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1.681792830507429,1.681792830507429],"y":[0,0],"z":[0,0],"type":"scatter3d","mode":"lines","hoverinfo":"skip","showlegend":false,"line":{"color":"#c46a00","width":4,"dash":"dash"},"inherit":true},"1be1b540dfbd2.2":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[0,0],"y":[-1.681792830507429,1.681792830507429],"z":[0,0],"type":"scatter3d","mode":"lines","hoverinfo":"skip","showlegend":false,"line":{"color":"#c46a00","width":4,"dash":"dash"},"inherit":true},"1be1b540dfbd2.3":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[0,0],"y":[0,0],"z":[-1.681792830507429,1.681792830507429],"type":"scatter3d","mode":"lines","hoverinfo":"skip","showlegend":false,"line":{"color":"#c46a00","width":4,"dash":"dash"},"inherit":true},"1be1b540dfbd2.4":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,-1,1,-1,1,-1,1],"y":[-1,-1,1,1,-1,-1,1,1],"z":[-1,-1,-1,-1,1,1,1,1],"type":"scatter3d","mode":"markers","name":"Fatorial (2³ = 8)","hovertext":["x1 = -1<br>x2 = -1<br>x3 = -1<br>","x1 = 1<br>x2 = -1<br>x3 = -1<br>","x1 = -1<br>x2 = 1<br>x3 = -1<br>","x1 = 1<br>x2 = 1<br>x3 = -1<br>","x1 = -1<br>x2 = -1<br>x3 = 1<br>","x1 = 1<br>x2 = -1<br>x3 = 1<br>","x1 = -1<br>x2 = 1<br>x3 = 1<br>","x1 = 1<br>x2 = 1<br>x3 = 1<br>"],"hoverinfo":"text","marker":{"size":9,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true},"1be1b540dfbd2.5":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1.681792830507429,1.681792830507429,0,0,0,0],"y":[0,0,-1.681792830507429,1.681792830507429,0,0],"z":[0,0,0,0,-1.681792830507429,1.681792830507429],"type":"scatter3d","mode":"markers","name":"Axial (2k = 6, α = 1,682)","hovertext":["x1 = -1.68<br>x2 = 0<br>x3 = 0<br>","x1 = 1.68<br>x2 = 0<br>x3 = 0<br>","x1 = 0<br>x2 = -1.68<br>x3 = 0<br>","x1 = 0<br>x2 = 1.68<br>x3 = 0<br>","x1 = 0<br>x2 = 0<br>x3 = -1.68<br>","x1 = 0<br>x2 = 0<br>x3 = 1.68<br>"],"hoverinfo":"text","marker":{"size":9,"color":"#c46a00","line":{"color":"white","width":1}},"inherit":true},"1be1b540dfbd2.6":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":0,"y":0,"z":0,"type":"scatter3d","mode":"markers","name":"Central (n_C repetições)","hovertext":"x1 = 0<br>x2 = 0<br>x3 = 0<br>rodado 6 vezes","hoverinfo":"text","marker":{"size":9,"color":"#2e8b57","line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":380,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"x1","range":[-1.9340617550835433,1.9340617550835433],"zeroline":false,"tickvals":[],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"yaxis":{"title":"x2","range":[-1.9340617550835433,1.9340617550835433],"zeroline":false,"tickvals":[],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"zaxis":{"title":"x3","range":[-1.9340617550835433,1.9340617550835433],"zeroline":false,"tickvals":[],"backgroundcolor":"#fafbfc","showbackground":true,"gridcolor":"#e3e6ea"},"aspectmode":"cube","camera":{"eye":{"x":1.75,"y":-1.2,"z":0.84999999999999998}}},"legend":{"orientation":"h","y":-0.02},"hovermode":"closest","showlegend":true},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false,"modeBarButtonsToRemove":["toImage"]},"data":[{"x":[-1,1,null,-1,-1,null,-1,-1,null,1,1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1,null,-1,-1,null,1,1,null,-1,1],"y":[-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,1,1,null,1,1,null,1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1],"z":[-1,-1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,-1,null,-1,1,null,-1,1,null,1,1,null,1,1,null,1,1,null,1,1],"type":"scatter3d","mode":"lines","line":{"color":"#9aa3ad","width":3},"hoverinfo":["skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip",null,"skip","skip"],"showlegend":false,"marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"frame":null},{"x":[-1.681792830507429,1.681792830507429],"y":[0,0],"z":[0,0],"type":"scatter3d","mode":"lines","hoverinfo":["skip","skip"],"showlegend":false,"line":{"color":"#c46a00","width":4,"dash":"dash"},"marker":{"color":"rgba(255,127,14,1)","line":{"color":"rgba(255,127,14,1)"}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"frame":null},{"x":[0,0],"y":[-1.681792830507429,1.681792830507429],"z":[0,0],"type":"scatter3d","mode":"lines","hoverinfo":["skip","skip"],"showlegend":false,"line":{"color":"#c46a00","width":4,"dash":"dash"},"marker":{"color":"rgba(44,160,44,1)","line":{"color":"rgba(44,160,44,1)"}},"error_y":{"color":"rgba(44,160,44,1)"},"error_x":{"color":"rgba(44,160,44,1)"},"frame":null},{"x":[0,0],"y":[0,0],"z":[-1.681792830507429,1.681792830507429],"type":"scatter3d","mode":"lines","hoverinfo":["skip","skip"],"showlegend":false,"line":{"color":"#c46a00","width":4,"dash":"dash"},"marker":{"color":"rgba(214,39,40,1)","line":{"color":"rgba(214,39,40,1)"}},"error_y":{"color":"rgba(214,39,40,1)"},"error_x":{"color":"rgba(214,39,40,1)"},"frame":null},{"x":[-1,1,-1,1,-1,1,-1,1],"y":[-1,-1,1,1,-1,-1,1,1],"z":[-1,-1,-1,-1,1,1,1,1],"type":"scatter3d","mode":"markers","name":"Fatorial (2³ = 8)","hovertext":["x1 = -1<br>x2 = -1<br>x3 = -1<br>","x1 = 1<br>x2 = -1<br>x3 = -1<br>","x1 = -1<br>x2 = 1<br>x3 = -1<br>","x1 = 1<br>x2 = 1<br>x3 = -1<br>","x1 = -1<br>x2 = -1<br>x3 = 1<br>","x1 = 1<br>x2 = -1<br>x3 = 1<br>","x1 = -1<br>x2 = 1<br>x3 = 1<br>","x1 = 1<br>x2 = 1<br>x3 = 1<br>"],"hoverinfo":["text","text","text","text","text","text","text","text"],"marker":{"color":"#1f6fb2","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(148,103,189,1)"},"error_x":{"color":"rgba(148,103,189,1)"},"line":{"color":"rgba(148,103,189,1)"},"frame":null},{"x":[-1.681792830507429,1.681792830507429,0,0,0,0],"y":[0,0,-1.681792830507429,1.681792830507429,0,0],"z":[0,0,0,0,-1.681792830507429,1.681792830507429],"type":"scatter3d","mode":"markers","name":"Axial (2k = 6, α = 1,682)","hovertext":["x1 = -1.68<br>x2 = 0<br>x3 = 0<br>","x1 = 1.68<br>x2 = 0<br>x3 = 0<br>","x1 = 0<br>x2 = -1.68<br>x3 = 0<br>","x1 = 0<br>x2 = 1.68<br>x3 = 0<br>","x1 = 0<br>x2 = 0<br>x3 = -1.68<br>","x1 = 0<br>x2 = 0<br>x3 = 1.68<br>"],"hoverinfo":["text","text","text","text","text","text"],"marker":{"color":"#c46a00","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(140,86,75,1)"},"error_x":{"color":"rgba(140,86,75,1)"},"line":{"color":"rgba(140,86,75,1)"},"frame":null},{"x":[0],"y":[0],"z":[0],"type":"scatter3d","mode":"markers","name":"Central (n_C repetições)","hovertext":"x1 = 0<br>x2 = 0<br>x3 = 0<br>rodado 6 vezes","hoverinfo":"text","marker":{"color":"#2e8b57","size":9,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(227,119,194,1)"},"error_x":{"color":"rgba(227,119,194,1)"},"line":{"color":"rgba(227,119,194,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c6-ccd-3d)O delineamento composto central (CCD) em 3 fatores: o cubo fatorial, os 6 pontos axiais fora do cubo (ligados aos pares) e o ponto central repetido.</p>
</div>

Gire: o **cubo** (fatorial) com uma **estrela** atravessando o centro (os tracejados ligam os pares axiais). Os axiais ficam **fora** do cubo, a distância $\alpha =$ 1,682 do centro, um pouco menos que os vértices ($\sqrt3 \approx$ 1,732): o critério é a rotacionalidade, não pôr todos os pontos na mesma esfera. Cada eixo é visitado em 5 níveis: $-\alpha, -1, 0, 1, \alpha$.

#### Rotacionalidade, vista: a variância da predição

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-rotac-1.png" alt="Variância da predição escalada, N·Var(ŷ)/σ², em dois CCD de 2 fatores: o rotacionável (α = √2), com contornos circulares, e o de face centrada (α = 1)." width="95%" />
<p class="caption">(\#fig:c6-rotac)Variância da predição escalada, N·Var(ŷ)/σ², em dois CCD de 2 fatores: o rotacionável (α = √2), com contornos circulares, e o de face centrada (α = 1).</p>
</div>

$N\,\mathrm{Var}(\hat y(\mathbf{x}))/\sigma^2 = N\,\mathbf{x}'(\mathbf{X}'\mathbf{X})^{-1}\mathbf{x}$, com $\mathbf{x}$ a linha de regressores. **Esquerda:** contornos **circulares** — a precisão só depende da distância ao centro. **Direita:** contornos "quadrados", pior nas diagonais; é o preço de ficar em 3 níveis.

#### Ponto estacionário e análise canônica

**Ponto estacionário.** $\nabla\hat y = \mathbf{b} + 2\mathbf{B}\mathbf{x} = \mathbf{0}$ dá $$\mathbf{x}_s = -\tfrac{1}{2}\mathbf{B}^{-1}\mathbf{b}, \qquad \hat y_s = \hat\beta_0 + \tfrac{1}{2}\mathbf{x}_s'\mathbf{b}$$ (pois $\mathbf{B}\mathbf{x}_s = -\mathbf{b}/2$ implica $\mathbf{x}_s'\mathbf{B}\mathbf{x}_s = -\tfrac12\mathbf{x}_s'\mathbf{b}$).

**Forma canônica.** Com $\mathbf{B} = \mathbf{V}\boldsymbol\Lambda\mathbf{V}'$ ($\mathbf{V}$ ortogonal, autovetores nas colunas) e a rotação $\mathbf{w} = \mathbf{V}'(\mathbf{x} - \mathbf{x}_s)$: $$\hat y = \hat y_s + \sum_{i=1}^k \lambda_i w_i^2 .$$ O termo cruzado some: nos eixos $w_i$ a superfície é uma soma de parábolas independentes.

**Natureza** (a Hessiana é $2\mathbf{B}$; mesmos sinais de autovalores):

- todos $\lambda_i < 0$ → **máximo**; todos $\lambda_i > 0$ → **mínimo**; sinais opostos → **sela**;
- algum $\lambda_i \approx 0$ → **crista** (*ridge*): uma faixa de combinações quase equivalentes ao longo de $w_i$;
- $|\lambda_i|$ grande = a resposta muda depressa nessa direção; e se $\mathbf{x}_s$ cair **fora** da região experimental, não se confia nele (extrapolação).

### Exemplo simulado: secagem de fruta, do primeiro fatorial ao ótimo {#secagem}

**Contexto:** uma planta de desidratação quer a temperatura (°C) e o tempo (h) que **maximizam a retenção de vitamina C** (%). Opera hoje em torno de 45 °C e 3,5 h, e suspeita que está longe do ótimo.

**Pergunta causal:** se as mesmas fatias fossem secas em outra combinação $(\xi_1, \xi_2)$, quanto mudaria a retenção? A superfície $\eta(\xi_1,\xi_2) = \mathrm{E}[Y(\xi_1,\xi_2)]$ é a **média dos resultados potenciais** em cada condição; corridas em ordem sorteada a estimam sem viés.



**Primeiro experimento:** $2^2$ em $\xi_1 \in \{40, 50\}$ °C e $\xi_2 \in \{3, 4\}$ h, com **5 pontos centrais** (45 °C; 3,5 h), em ordem aleatória. Codificação: $x_1 = (\xi_1 - 45)/5$, $x_2 = (\xi_2 - 3{,}5)/0{,}5$.

Como os dados são simulados, conhecemos a verdade — o ótimo verdadeiro está em 67,0 °C e 6,20 h — e poderemos conferir aonde o método nos leva.

#### Fase 1: os dados do $2^2$ com pontos centrais


``` r
set.seed(1414); sigma <- 0.8
fase1 <- bind_rows(
  expand_grid(x2 = c(-1, 1), x1 = c(-1, 1)) %>%
    mutate(tipo = "Fatorial"),
  tibble(x1 = 0, x2 = 0, tipo = rep("Central", 5))) %>%
  mutate(Temp = 45 + 5 * x1, h = 3.5 + 0.5 * x2,
         y = eta_vitc(Temp, h) + rnorm(n(), 0, sigma))
```
<table class="table table-condensed" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Tipo </th>
   <th style="text-align:center;"> x1 </th>
   <th style="text-align:center;"> x2 </th>
   <th style="text-align:center;"> Temp. (°C) </th>
   <th style="text-align:center;"> Tempo (h) </th>
   <th style="text-align:center;"> Retenção (%) </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> Fatorial </td>
   <td style="text-align:center;"> -1 </td>
   <td style="text-align:center;"> -1 </td>
   <td style="text-align:center;"> 40 </td>
   <td style="text-align:center;"> 3,0 </td>
   <td style="text-align:center;"> 40,10 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> Fatorial </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> -1 </td>
   <td style="text-align:center;"> 50 </td>
   <td style="text-align:center;"> 3,0 </td>
   <td style="text-align:center;"> 43,22 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> Fatorial </td>
   <td style="text-align:center;"> -1 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 40 </td>
   <td style="text-align:center;"> 4,0 </td>
   <td style="text-align:center;"> 45,59 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> Fatorial </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 50 </td>
   <td style="text-align:center;"> 4,0 </td>
   <td style="text-align:center;"> 51,62 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> Central </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 45 </td>
   <td style="text-align:center;"> 3,5 </td>
   <td style="text-align:center;"> 44,64 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> Central </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 45 </td>
   <td style="text-align:center;"> 3,5 </td>
   <td style="text-align:center;"> 45,65 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> Central </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 45 </td>
   <td style="text-align:center;"> 3,5 </td>
   <td style="text-align:center;"> 45,20 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> Central </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 45 </td>
   <td style="text-align:center;"> 3,5 </td>
   <td style="text-align:center;"> 44,43 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> Central </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 45 </td>
   <td style="text-align:center;"> 3,5 </td>
   <td style="text-align:center;"> 44,62 </td>
  </tr>
</tbody>
</table>

Os quatro cantos variam de 40,1% a 51,6%; os cinco centrais, entre 44,4% e 45,7% — essa dispersão no centro é o **erro puro**.

#### Fase 1: ajuste de primeira ordem


``` r
m1 <- lm(y ~ x1 + x2, data = fase1)
summary(m1)
```

```
## 
## Call:
## lm(formula = y ~ x1 + x2, data = fase1)
## 
## Residuals:
##     Min      1Q  Median      3Q     Max 
## -0.6034 -0.5811 -0.3643  0.6451  0.8520 
## 
## Coefficients:
##             Estimate Std. Error t value Pr(>|t|)    
## (Intercept)  45.0082     0.2456 183.275 1.78e-12 ***
## x1            2.2876     0.3684   6.210 0.000804 ***
## x2            3.4695     0.3684   9.419 8.14e-05 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Residual standard error: 0.7367 on 6 degrees of freedom
## Multiple R-squared:  0.955,	Adjusted R-squared:   0.94 
## F-statistic: 63.64 on 2 and 6 DF,  p-value: 9.124e-05
```



- $\hat\beta_1 =$ 2,29 e $\hat\beta_2 =$ 3,47: por meia-amplitude, o **tempo** (0,5 h) rende mais que a temperatura (5 °C). Ambos com $p$ < 0,001 ou menor.
- O intercepto 45,01 é a retenção prevista no centro atual. O modelo explica $R^2 =$ 0,955 da variação.
- Gradiente estimado $\mathbf{b} = ($ 2,29 ; 3,47 $)'$: a direção de subida em unidades codificadas.

#### Fase 1: o plano basta? Teste de curvatura


``` r
yF <- mean(fase1$y[fase1$tipo == "Fatorial"]); yC <- mean(fase1$y[fase1$tipo == "Central"])
sC <- sd(fase1$y[fase1$tipo == "Central"]); nF <- 4; nC <- 5
SQ_curv <- nF * nC * (yF - yC)^2 / (nF + nC)
t_curv  <- (yF - yC) / (sC * sqrt(1 / nF + 1 / nC))
c(yF = yF, yC = yC, diferenca = yF - yC, SQ_curv = SQ_curv, t = t_curv,
  p = 2 * pt(-abs(t_curv), df = nC - 1))
```

```
##         yF         yC  diferenca    SQ_curv          t          p 
## 45.1324543 44.9087724  0.2236819  0.1111857  0.6579914  0.5464857
```

- $\bar y_F - \bar y_C =$ 0,224, estimativa de $\beta_{11} + \beta_{22}$; erro puro $s_C =$ 0,507 com 4 gl.
- $t =$ 0,66, $p$ = 0,546: **nenhuma evidência de curvatura**. Nesta região pequena e longe do topo, o plano descreve bem a superfície: é hora de **subir**, não de modelar curvatura.
- (Não provar curvatura não prova que ela não existe; prova que, **nesta escala**, ela é pequena perto do gradiente — que é o que importa para escolher a direção.)

#### Fase 2: o caminho de máxima subida, passo a passo


``` r
passo_x2 <- 1                                     # referência: o fator de maior |beta| anda 1 unidade
delta <- c(x1 = unname(b1["x1"] / b1["x2"]) * passo_x2, x2 = passo_x2)
caminho <- tibble(passo = 0:9) %>%
  mutate(x1 = passo * delta["x1"], x2 = passo * delta["x2"],
         Temp = 45 + 5 * x1, h = 3.5 + 0.5 * x2,
         y = eta_vitc(Temp, h) + rnorm(n(), 0, sigma))   # cada passo é uma CORRIDA NOVA
k_max <- caminho$passo[which.max(caminho$y)]
```

<table class="table table-condensed" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Passo </th>
   <th style="text-align:center;"> 0 </th>
   <th style="text-align:center;"> 1 </th>
   <th style="text-align:center;"> 2 </th>
   <th style="text-align:center;"> 3 </th>
   <th style="text-align:center;"> 4 </th>
   <th style="text-align:center;"> 5 </th>
   <th style="text-align:center;"> 6 </th>
   <th style="text-align:center;"> 7 </th>
   <th style="text-align:center;"> 8 </th>
   <th style="text-align:center;"> 9 </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> x1 </td>
   <td style="text-align:center;"> 0,00 </td>
   <td style="text-align:center;"> 0,66 </td>
   <td style="text-align:center;"> 1,32 </td>
   <td style="text-align:center;"> 1,98 </td>
   <td style="text-align:center;"> 2,64 </td>
   <td style="text-align:center;"> 3,30 </td>
   <td style="text-align:center;"> 3,96 </td>
   <td style="text-align:center;"> 4,62 </td>
   <td style="text-align:center;"> 5,27 </td>
   <td style="text-align:center;"> 5,93 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> x2 </td>
   <td style="text-align:center;"> 0 </td>
   <td style="text-align:center;"> 1 </td>
   <td style="text-align:center;"> 2 </td>
   <td style="text-align:center;"> 3 </td>
   <td style="text-align:center;"> 4 </td>
   <td style="text-align:center;"> 5 </td>
   <td style="text-align:center;"> 6 </td>
   <td style="text-align:center;"> 7 </td>
   <td style="text-align:center;"> 8 </td>
   <td style="text-align:center;"> 9 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> Temp. (°C) </td>
   <td style="text-align:center;"> 45,0 </td>
   <td style="text-align:center;"> 48,3 </td>
   <td style="text-align:center;"> 51,6 </td>
   <td style="text-align:center;"> 54,9 </td>
   <td style="text-align:center;"> 58,2 </td>
   <td style="text-align:center;"> 61,5 </td>
   <td style="text-align:center;"> 64,8 </td>
   <td style="text-align:center;"> 68,1 </td>
   <td style="text-align:center;"> 71,4 </td>
   <td style="text-align:center;"> 74,7 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> Tempo (h) </td>
   <td style="text-align:center;"> 3,5 </td>
   <td style="text-align:center;"> 4,0 </td>
   <td style="text-align:center;"> 4,5 </td>
   <td style="text-align:center;"> 5,0 </td>
   <td style="text-align:center;"> 5,5 </td>
   <td style="text-align:center;"> 6,0 </td>
   <td style="text-align:center;"> 6,5 </td>
   <td style="text-align:center;"> 7,0 </td>
   <td style="text-align:center;"> 7,5 </td>
   <td style="text-align:center;"> 8,0 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> Retenção (%) </td>
   <td style="text-align:center;"> 45,3 </td>
   <td style="text-align:center;"> 50,8 </td>
   <td style="text-align:center;"> 60,0 </td>
   <td style="text-align:center;"> 68,4 </td>
   <td style="text-align:center;"> 78,1 </td>
   <td style="text-align:center;"> 84,6 </td>
   <td style="text-align:center;"> 86,8 </td>
   <td style="text-align:center;"> 81,4 </td>
   <td style="text-align:center;"> 74,7 </td>
   <td style="text-align:center;"> 64,9 </td>
  </tr>
</tbody>
</table>

Cada passo: $\Delta x_2 = 1$ (0,5 h) e $\Delta x_1 = \hat\beta_1/\hat\beta_2 =$ 0,659 (3,30 °C). A retenção sobe até o passo **6** (86,8%) e depois cai: passamos perto do topo.

#### O caminho, visto

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-vitc-caminho-graf-1.png" alt="O caminho de máxima subida na secagem de fruta: à esquerda, as curvas de nível da superfície verdadeira com o fatorial inicial e os passos do caminho; à direita, a retenção observada em cada passo, com a parada marcada." width="100%" />
<p class="caption">(\#fig:c6-vitc-caminho-graf)O caminho de máxima subida na secagem de fruta: à esquerda, as curvas de nível da superfície verdadeira com o fatorial inicial e os passos do caminho; à direita, a retenção observada em cada passo, com a parada marcada.</p>
</div>

**Esquerda:** o fatorial inicial (laranja) num canto onde as curvas de nível são quase retas paralelas — por isso o plano bastou. O caminho atravessa as curvas de nível quase perpendicularmente e passa perto do X. **Direita:** a resposta por passo; a queda depois do passo 6 é o sinal para parar. Note que a direção, estimada **longe** do topo, não aponta exatamente para ele: a próxima fase corrige isso.

#### Fase 3: um CCD centrado onde o caminho parou


``` r
T0 <- round(caminho$Temp[k_max + 1]); h0 <- caminho$h[k_max + 1]   # novo centro
alfa <- sqrt(2)                                                     # rotacionável para k = 2
ccd <- bind_rows(
  expand_grid(u2 = c(-1, 1), u1 = c(-1, 1)) %>% mutate(tipo = "Fatorial"),
  tibble(u1 = c(-alfa, alfa, 0, 0), u2 = c(0, 0, -alfa, alfa), tipo = "Axial"),
  tibble(u1 = 0, u2 = 0, tipo = rep("Central", 5))) %>%
  mutate(Temp = T0 + 5 * u1, h = h0 + 0.5 * u2,
         y = eta_vitc(Temp, h) + rnorm(n(), 0, sigma))
```

<table class="table table-condensed" style="width: auto !important; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:center;"> Corrida </th>
   <th style="text-align:center;"> 1 </th>
   <th style="text-align:center;"> 2 </th>
   <th style="text-align:center;"> 3 </th>
   <th style="text-align:center;"> 4 </th>
   <th style="text-align:center;"> 5 </th>
   <th style="text-align:center;"> 6 </th>
   <th style="text-align:center;"> 7 </th>
   <th style="text-align:center;"> 8 </th>
   <th style="text-align:center;"> 9 </th>
   <th style="text-align:center;"> 10 </th>
   <th style="text-align:center;"> 11 </th>
   <th style="text-align:center;"> 12 </th>
   <th style="text-align:center;"> 13 </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:center;"> Tipo </td>
   <td style="text-align:center;"> Fatorial </td>
   <td style="text-align:center;"> Fatorial </td>
   <td style="text-align:center;"> Fatorial </td>
   <td style="text-align:center;"> Fatorial </td>
   <td style="text-align:center;"> Axial </td>
   <td style="text-align:center;"> Axial </td>
   <td style="text-align:center;"> Axial </td>
   <td style="text-align:center;"> Axial </td>
   <td style="text-align:center;"> Central </td>
   <td style="text-align:center;"> Central </td>
   <td style="text-align:center;"> Central </td>
   <td style="text-align:center;"> Central </td>
   <td style="text-align:center;"> Central </td>
  </tr>
  <tr>
   <td style="text-align:center;"> u1 </td>
   <td style="text-align:center;"> -1,000 </td>
   <td style="text-align:center;"> 1,000 </td>
   <td style="text-align:center;"> -1,000 </td>
   <td style="text-align:center;"> 1,000 </td>
   <td style="text-align:center;"> -1,414 </td>
   <td style="text-align:center;"> 1,414 </td>
   <td style="text-align:center;"> 0,000 </td>
   <td style="text-align:center;"> 0,000 </td>
   <td style="text-align:center;"> 0,000 </td>
   <td style="text-align:center;"> 0,000 </td>
   <td style="text-align:center;"> 0,000 </td>
   <td style="text-align:center;"> 0,000 </td>
   <td style="text-align:center;"> 0,000 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> u2 </td>
   <td style="text-align:center;"> -1,000 </td>
   <td style="text-align:center;"> -1,000 </td>
   <td style="text-align:center;"> 1,000 </td>
   <td style="text-align:center;"> 1,000 </td>
   <td style="text-align:center;"> 0,000 </td>
   <td style="text-align:center;"> 0,000 </td>
   <td style="text-align:center;"> -1,414 </td>
   <td style="text-align:center;"> 1,414 </td>
   <td style="text-align:center;"> 0,000 </td>
   <td style="text-align:center;"> 0,000 </td>
   <td style="text-align:center;"> 0,000 </td>
   <td style="text-align:center;"> 0,000 </td>
   <td style="text-align:center;"> 0,000 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> Temp. (°C) </td>
   <td style="text-align:center;"> 60,0 </td>
   <td style="text-align:center;"> 70,0 </td>
   <td style="text-align:center;"> 60,0 </td>
   <td style="text-align:center;"> 70,0 </td>
   <td style="text-align:center;"> 57,9 </td>
   <td style="text-align:center;"> 72,1 </td>
   <td style="text-align:center;"> 65,0 </td>
   <td style="text-align:center;"> 65,0 </td>
   <td style="text-align:center;"> 65,0 </td>
   <td style="text-align:center;"> 65,0 </td>
   <td style="text-align:center;"> 65,0 </td>
   <td style="text-align:center;"> 65,0 </td>
   <td style="text-align:center;"> 65,0 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> Tempo (h) </td>
   <td style="text-align:center;"> 6,00 </td>
   <td style="text-align:center;"> 6,00 </td>
   <td style="text-align:center;"> 7,00 </td>
   <td style="text-align:center;"> 7,00 </td>
   <td style="text-align:center;"> 6,50 </td>
   <td style="text-align:center;"> 6,50 </td>
   <td style="text-align:center;"> 5,79 </td>
   <td style="text-align:center;"> 7,21 </td>
   <td style="text-align:center;"> 6,50 </td>
   <td style="text-align:center;"> 6,50 </td>
   <td style="text-align:center;"> 6,50 </td>
   <td style="text-align:center;"> 6,50 </td>
   <td style="text-align:center;"> 6,50 </td>
  </tr>
  <tr>
   <td style="text-align:center;"> Retenção (%) </td>
   <td style="text-align:center;"> 83,7 </td>
   <td style="text-align:center;"> 88,2 </td>
   <td style="text-align:center;"> 77,4 </td>
   <td style="text-align:center;"> 83,8 </td>
   <td style="text-align:center;"> 79,1 </td>
   <td style="text-align:center;"> 83,6 </td>
   <td style="text-align:center;"> 87,7 </td>
   <td style="text-align:center;"> 77,7 </td>
   <td style="text-align:center;"> 84,3 </td>
   <td style="text-align:center;"> 86,2 </td>
   <td style="text-align:center;"> 87,9 </td>
   <td style="text-align:center;"> 86,4 </td>
   <td style="text-align:center;"> 87,9 </td>
  </tr>
</tbody>
</table>

Centro novo: 65 °C e 6,5 h; codificação $u_1 = (\xi_1 - 65)/5$, $u_2 = (\xi_2 - 6{,}5)/0{,}5$. São 13 corridas: 4 fatoriais, 4 axiais a $\alpha = \sqrt2$ e 5 centrais.

#### Fase 3: ajuste de segunda ordem com `lm`


``` r
m2 <- lm(y ~ u1 + u2 + I(u1^2) + I(u2^2) + u1:u2, data = ccd)
summary(m2)
```

```
## 
## Call:
## lm(formula = y ~ u1 + u2 + I(u1^2) + I(u2^2) + u1:u2, data = ccd)
## 
## Residuals:
##      Min       1Q   Median       3Q      Max 
## -2.23008 -0.38869 -0.02278  0.78273  1.62404 
## 
## Coefficients:
##             Estimate Std. Error t value Pr(>|t|)    
## (Intercept)  86.5377     0.6764 127.947  4.7e-13 ***
## u1            2.1462     0.5347   4.014 0.005100 ** 
## u2           -3.1145     0.5347  -5.825 0.000647 ***
## I(u1^2)      -2.2865     0.5734  -3.988 0.005272 ** 
## I(u2^2)      -1.5928     0.5734  -2.778 0.027385 *  
## u1:u2         0.4579     0.7562   0.606 0.563933    
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Residual standard error: 1.512 on 7 degrees of freedom
## Multiple R-squared:  0.9108,	Adjusted R-squared:  0.8471 
## F-statistic:  14.3 on 5 and 7 DF,  p-value: 0.001476
```



Os dois termos quadráticos são **negativos** (-2,29 e -1,59, $p$ = 0,005 e $p$ = 0,027): a superfície **curva para baixo** nas duas direções — candidato a máximo. A interação ($p$ = 0,564) é pequena.

#### Fase 3: falta de ajuste com o erro puro dos pontos centrais


``` r
m_cel <- lm(y ~ factor(paste(round(u1, 3), round(u2, 3))), data = ccd)  # uma média por ponto distinto
anova(m2, m_cel)
```

```
## Analysis of Variance Table
## 
## Model 1: y ~ u1 + u2 + I(u1^2) + I(u2^2) + u1:u2
## Model 2: y ~ factor(paste(round(u1, 3), round(u2, 3)))
##   Res.Df     RSS Df Sum of Sq      F Pr(>F)
## 1      7 16.0109                           
## 2      4  8.7987  3    7.2123 1.0929 0.4485
```

- O modelo de "médias por ponto" tem um parâmetro por ponto distinto do desenho (9); seu resíduo é só o **erro puro** dos 5 centrais (4 gl).
- A diferença (3 gl) é a **falta de ajuste** do modelo quadrático: $p$ = 0,448. Não há evidência de que a quadrática seja inadequada nesta região — mesmo a superfície verdadeira não sendo um polinômio, localmente a aproximação basta.
- Esse é o papel dos pontos centrais: sem repetições, não haveria como separar "erro" de "modelo errado".

#### Fase 3: análise canônica — onde está o topo?


``` r
b_v <- c2[c("u1", "u2")]
B_v <- matrix(c(c2["I(u1^2)"], c2["u1:u2"] / 2, c2["u1:u2"] / 2, c2["I(u2^2)"]), 2)
xs_v <- -0.5 * solve(B_v, b_v)                       # ponto estacionário (codificado)
ys_v <- c2[1] + 0.5 * sum(xs_v * b_v)                # resposta prevista nele
eig_v <- eigen(B_v)
list(x_s = xs_v, natural = c(Temp = T0 + 5 * xs_v[1], h = h0 + 0.5 * xs_v[2]),
     y_s = unname(ys_v), lambda = eig_v$values)
```

```
## $x_s
## [1]  0.3768394 -0.9235178
## 
## $natural
##      Temp         h 
## 66.884197  6.038241 
## 
## $y_s
## [1] 88.38027
## 
## $lambda
## [1] -1.524058 -2.355279
```

- Autovalores -1,524 e -2,355: **ambos negativos → máximo**.
- Ponto estacionário: 66,9 °C e 6,04 h, com retenção prevista 88,4%. Está **dentro** da região do CCD ($\lVert\mathbf{x}_s\rVert =$ 1,00 $< \alpha$): pode-se confiar.
- O verdadeiro (só sabemos porque simulamos): 67,0 °C e 6,20 h. Três experimentos pequenos, 31 corridas no total, levaram de 45% para perto do topo.

#### A superfície ajustada do CCD: gire

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-6843272087700194d5f5" style="width:80%;height:430px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-6843272087700194d5f5">{"x":{"visdat":{"1be1b70032563":["function () ","plotlyVisDat"]},"cur_data":"1be1b70032563","attrs":{"1be1b70032563":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"z":[[80.291989596437006,80.918378292427064,81.517707427419211,82.089977001413416,82.635187014409681,83.15333746640799,83.644428357408401,84.108459687410843,84.545431456415344,84.955343664421932,85.338196311430579,85.693989397441285,86.022722922454051,86.324396886468861,86.599011289485745,86.846566131504716,87.067061412525717,87.260497132548807,87.426873291573955,87.566189889601162,87.678446926630414,87.76364440266174,87.821782317695124,87.852860671730596,87.856879464768127,87.833838696807689,87.783738367849338,87.706578477893032,87.6023590269388,87.471080014986626,87.31274144203654,87.127343308088484,86.914885613142516,86.675368357198579,86.408791540256729,86.115155162316924,85.794459223379192,85.446703723443548,85.071888662509934,84.670014040578408],[80.357722193699345,80.98682034186632,81.588858929035382,82.163837955206489,82.711757420379669,83.232617324554894,83.726417667732207,84.19315844991155,84.632839671092981,85.045461331276456,85.431023430462034,85.789525968649627,86.120968945839309,86.425352362031035,86.702676217224848,86.952940511420707,87.176145244618638,87.372290416818629,87.541376028020679,87.683402078224788,87.79836856743097,87.886275495639197,87.947122862849511,87.980910669061885,87.987638914276317,87.967307598492795,87.919916721711346,87.845466283931955,87.743956285154638,87.615386725379381,87.459757604606196,87.277068922835056,87.06732068006599,86.830512876298968,86.566645511534034,86.275718585771145,85.957732099010329,85.612686051251586,85.240580442494874,84.84141527274025],[80.404605029885758,81.036412630229648,81.641160669575612,82.218849147923635,82.769478065273717,83.293047421625857,83.789557216980086,84.259007451336345,84.701398124694677,85.116729237055068,85.505000788417547,85.866212778782057,86.200365208148639,86.507458076517281,86.787491383887996,87.040465130260785,87.266379315635618,87.465233940012524,87.637029003391476,87.7817645057725,87.899440447155584,87.990056827540727,88.053613646927943,88.090110905317232,88.099548602708566,88.081926739101974,88.037245314497426,87.965504328894951,87.866703782294536,87.740843674696194,87.587924006099911,87.407944776505687,87.200905985913522,86.966807634323416,86.705649721735398,86.417432248149424,86.10215521356551,85.759818617983683,85.390422461403887,84.993966743826164],[80.432638104996229,81.067155157517021,81.674612649039901,82.255010579564839,82.808348949091837,83.334627757620879,83.833847005152009,84.306006691685184,84.751106817220432,85.169147381757725,85.560128385297119,85.924049827838545,86.260911709382043,86.570714029927586,86.853456789475217,87.109139988024907,87.337763625576642,87.539327702130464,87.713832217686331,87.861277172244272,87.981662565804257,88.074988398366315,88.141254669930447,88.180461380496652,88.192608530064888,88.177696118635197,88.135724146207565,88.066692612781992,87.970601518358492,87.847450862937066,87.697240646517699,87.519970869100376,87.315641530685127,87.084252631271937,86.82580417086082,86.540296149451748,86.22772856704475,85.888101423639839,85.521414719236958,85.127668453836137],[80.441821419030774,81.079047923728481,81.689214867428262,82.272322250130117,82.828370071834016,83.357358332539974,83.85928703224802,84.334156170958096,84.781965748670245,85.202715765384468,85.596406221100764,85.963037115819091,86.302608449539505,86.615120222261964,86.900572433986511,87.158965084713103,87.390298174441753,87.594571703172491,87.77178567090526,87.921940077640102,88.045034923377017,88.141070208115977,88.21004593185701,88.251962094600131,88.266818696345283,88.254615737092493,88.215353216841777,88.14903113559312,88.055649493346522,87.935208290102011,87.787707525859545,87.613147200619153,87.411527314380805,87.182847867144517,86.927108858910316,86.64431028967816,86.334452159448063,85.997534468220067,85.633557215994088,85.242520402770182],[80.432154971989377,81.072090928864,81.684967324740697,82.270784159619453,82.829541433500268,83.361239146383141,83.865877298268089,84.343455889155081,84.793974919044146,85.21743438793527,85.613834295828482,85.983174642723725,86.325455428621041,86.640676653520416,86.928838317421864,87.189940420325371,87.423982962230937,87.630965943138577,87.810889363048261,87.963753221960019,88.089557519873836,88.188302256789711,88.259987432707661,88.304613047627683,88.32217910154975,88.312685594473876,88.276132526400062,88.21251989732832,88.121847707258638,88.004115956191029,87.859324644125479,87.687473771061988,87.488563337000556,87.262593341941184,87.009563785883884,86.729474668828644,86.422325990775462,86.088117751724369,85.726849951675305,85.338522590628315],[80.403638763872038,81.046284172923578,81.66187002097719,82.250396308032848,82.811863034090578,83.346270199150354,83.853617803212217,84.333905846276124,84.787134328342091,85.213303249410131,85.612412609480245,85.984462408552403,86.329452646626635,86.647383323702911,86.938254439781275,87.202065994861684,87.438817988944166,87.648510422028721,87.831143294115307,87.986716605203981,88.115230355294699,88.216684544387491,88.291079172482341,88.338414239579279,88.358689745678262,88.35190569077929,88.318062074882391,88.257158897987551,88.169196160094785,88.054173861204092,87.912092001315443,87.742950580428868,87.546749598544338,87.323489055661881,87.073168951781497,86.795789286903158,86.491350061026893,86.1598512741527,85.801292926280553,85.415675017410479],[80.356272794678787,81.001627655907228,81.619922956137756,82.211158695370329,82.775334873604962,83.312451490841653,83.822508547080432,84.305506042321241,84.761443976564124,85.190322349809065,85.592141162056095,85.966900413305169,86.314600103556302,86.635240232809494,86.928820801064759,87.195341808322098,87.434803254581482,87.647205139842939,87.83254746410644,87.990830227372015,88.122053429639664,88.226217070909357,88.303321151181123,88.353365670454963,88.376350628730847,88.372276026008805,88.341141862288808,88.282948137570884,88.197694851855019,88.085382005141241,87.946009597429509,87.779577628719835,87.586086099012221,87.365535008306665,87.117924356603197,86.843254143901774,86.54152437020241,86.212735035505133,85.856886139809902,85.473977683116729],[80.290057064409581,80.938121377814937,81.559126130222367,82.153071321631856,82.71995695204339,83.259783021456997,83.772549529872677,84.258256477290402,84.716903863710201,85.148491689132058,85.553019953555989,85.930488656981964,86.280897799410013,86.604247380840121,86.900537401272302,87.169767860706543,87.411938759142842,87.6270500965812,87.815101873021618,87.976094088464109,88.110026742908659,88.216899836355267,88.29671336880395,88.349467340254691,88.375161750707491,88.373796600162351,88.345371888619269,88.289887616078261,88.207343782539311,88.097740388002435,87.961077432467604,87.797354915934847,87.606572838404148,87.388731199875508,87.143830000348942,86.871869239824434,86.572848918301972,86.246769035781611,85.893629592263281,85.513430587747024],[80.204991573064447,80.855765338646705,81.479479543231051,82.076134186817441,82.645729269405905,83.188264790996413,83.70374075158901,84.192157151183636,84.65351398978035,85.087811267379109,85.49504898397997,85.875227139582847,86.228345734187812,86.554404767794821,86.853404240403904,87.12534415201506,87.370224502628261,87.58804529224355,87.778806520860869,87.942508188480275,88.079150295101726,88.188732840725251,88.271255825350835,88.326719248978506,88.355123111608208,88.356467413239983,88.330752153873803,88.277977333509696,88.198142952147663,88.091249009787688,87.957295506429787,87.796282442073931,87.608209816720148,87.39307763036841,87.150885883018759,86.881634574671153,86.585323705325621,86.261953274982162,85.911523283640747,85.534033731301392],[80.101076320643386,80.75455953840256,81.380983195163807,81.980347290927114,82.552651825692479,83.097896799459903,83.616082212229401,84.107208064000943,84.571274354774559,85.008281084550248,85.41822825332801,85.801115861107803,86.156943907889669,86.485712393673595,86.787421318459593,87.062070682247651,87.309660485037767,87.530190726829957,87.723661407624192,87.8900725274205,88.029424086218881,88.141716084019308,88.226948520821807,88.28512139662638,88.316234711432998,88.320288465241674,88.29728265805241,88.247217289865219,88.170092360680087,88.065907870497028,87.934663819316029,87.776360207137103,87.590997033960221,87.378574299785399,87.13909200461265,86.87255014844196,86.578948731273329,86.258287753106785,85.910567213942272,85.535787113779833],[79.978311307146384,80.63450397708246,81.263637086020623,81.865710633960845,82.440724620903111,82.988679046847452,83.509573911793865,84.003409215742323,84.47018495869284,84.909901140645431,85.322557761600109,85.708154821556803,86.066692320515585,86.398170258476426,86.702588635439341,86.9799474514043,87.230246706371332,87.453486400340438,87.649666533311574,87.818787105284798,87.960848116260081,88.075849566237423,88.163791455216824,88.224673783198313,88.258496550181846,88.265259756167424,88.244963401155076,88.1976074851448,88.123192008136584,88.021716970130427,87.893182371126343,87.737588211124319,87.554934490124339,87.345221208126432,87.108448365130599,86.844615961136824,86.553723996145095,86.235772470155467,85.89076138316787,85.518690735182332],[79.836696532573441,80.495598654686432,81.127441215801497,81.732224215918635,82.309947655037817,82.860611533159059,83.384215850282388,83.880760606407748,84.350245801535181,84.792671435664687,85.208037508796266,85.596344020929877,85.957590972065574,86.291778362203317,86.598906191343133,86.878974459485022,87.131983166628956,87.357932312774963,87.556821897923029,87.728651922073155,87.873422385225339,87.991133287379583,88.081784628535914,88.145376408694304,88.181908627854739,88.191381286017247,88.1737943831818,88.129147919348426,88.057441894517126,87.958676308687885,87.832851161860702,87.679966454035593,87.500022185212529,87.293018355391524,87.058954964572607,86.797832012755734,86.50964949994092,86.194407426128208,85.852105791317513,85.48274459550889],[79.676231996924557,80.337843571214464,80.972395584506444,81.579888036800483,82.160320928096581,82.713694258394739,83.240008027694969,83.739262235997245,84.211456883301594,84.656591969608002,85.074667494916497,85.465683459227023,85.829639862539622,86.166536704854281,86.476373986171012,86.759151706489803,87.014869865810653,87.243528464133576,87.445127501458543,87.619666977785585,87.767146893114671,87.88756724744583,87.980928040779062,88.047229273114368,88.086470944451719,88.098653054791129,88.083775604132597,88.04183859247614,87.972842019821741,87.876785886169415,87.753670191519149,87.603494935870941,87.426260119224793,87.221965741580703,86.990611802938687,86.73219830329873,86.446725242660833,86.134192621025022,85.794600438391242,85.427948694759536],[79.496917700199745,80.161238726666568,80.79850019213545,81.408702096606405,81.991844440079419,82.547927222554478,83.076950444031624,83.578914104510801,84.053818203992066,84.501662742475375,84.922447719960786,85.316173136448228,85.682838991937729,86.022445286429303,86.334992019922936,86.620479192418642,86.878906803916394,87.110274854416232,87.314583343918116,87.491832272422059,87.642021639928075,87.765151446436136,87.861221691946284,87.930232376458505,87.972183499972758,87.987075062489083,87.974907064007454,87.935679504527911,87.869392384050414,87.776045702575004,87.655639460101654,87.508173656630348,87.333648292161115,87.132063366693927,86.903418880228827,86.647714832765772,86.364951224304789,86.055128054845895,85.718245324389017,85.354303032934226],[79.298753642399006,79.965784121042731,80.605755038688542,81.218666395336399,81.804518190986315,82.363310425638289,82.895043099292337,83.399716211948444,83.87732976360661,84.327883754266836,84.751378183929148,85.147813052593492,85.517188360259922,85.859504106928398,86.174760292598947,86.462956917271555,86.724093980946222,86.958171483622976,87.165189425301762,87.34514780598262,87.498046625665538,87.623885884350514,87.722665582037564,87.794385718726701,87.839046294417869,87.856647309111096,87.847188762806383,87.810670655503742,87.747092987203175,87.656455757904666,87.538758967608217,87.394002616313827,87.222186704021496,87.023311230731238,86.797376196443039,86.5443816011569,86.264327444872819,85.957213727590826,85.623040449310878,85.261807610032989],[79.081739823522327,79.751479754342967,80.39416012416568,81.009780932990438,81.598342180817269,82.15984386764616,82.694285993477123,83.201668558310132,83.681991562145214,84.135255004982341,84.561458886821569,84.960603207662828,85.33268796750616,85.677713166351552,85.995678804199002,86.286584881048526,86.550431396900109,86.787218351753765,86.996945745609466,87.17961357846724,87.335221850327059,87.463770561188952,87.565259711052917,87.639689299918956,87.68705932778704,87.707369794657183,87.70062070052937,87.666812045403645,87.60594382927998,87.518016052158387,87.403028714038854,87.260981814921365,87.09187535480595,86.895709333692594,86.672483751581311,86.422198608472087,86.144853904364922,85.84044963925983,85.508985813156784,85.15046242605581],[78.84587624356972,79.518325626567261,80.16371544856689,80.782045709568564,81.373316409572311,81.937527548578103,82.474679126585983,82.984771143595893,83.467803599607876,83.923776494621933,84.352689828638063,84.754543601656238,85.129337813676472,85.477072464698779,85.797747554723145,86.091363083749584,86.357919051778069,86.597415458808626,86.809852304841243,86.995229589875919,87.153547313912668,87.284805476951462,87.389004078992343,87.466143120035284,87.516222600080269,87.539242519127328,87.535202877176431,87.504103674227622,87.445944910280858,87.360726585336181,87.248448699393549,87.10911125245299,86.942714244514477,86.749257675578022,86.528741545643655,86.281165854711332,86.006530602781083,85.704835789852908,85.376081415926777,85.020267481002705],[78.591162902541171,79.266321737715629,79.914421011892159,80.535460725070749,81.129440877251398,81.696361468434105,82.236222498618886,82.749023967805712,83.234765875994611,83.69344822318557,84.125071009378615,84.529634234573692,84.907137898770856,85.257582001970064,85.580966544171346,85.877291525374687,86.146556945580087,86.388762804787561,86.603909102997079,86.791995840208671,86.953023016422321,87.086990631638031,87.193898685855814,87.27374717907567,87.326536111297571,87.352265482521531,87.35093529274755,87.322545541975643,87.267096230205809,87.184587357438033,87.075018923672317,86.93839092890866,86.774703373147062,86.583956256387523,86.366149578630058,86.121283339874651,85.849357540121304,85.550372179370044,85.224327257620814,84.871222774873658],[78.317599800436696,78.995468087788055,79.646276814141501,80.270025979497007,80.866715583854557,81.43634562721418,81.978916109575877,82.494427030939605,82.98287839130542,83.444270190673294,83.878602429043241,84.285875106415233,84.666088222789298,85.019241778165423,85.345335772543606,85.644370205923863,85.916345078306179,86.161260389690554,86.379116140076988,86.569912329465495,86.733648957856047,86.870326025248673,86.979943531643372,87.062501477040129,87.117999861438946,87.146438684839822,87.147817947242743,87.122137648647751,87.069397789054818,86.989598368463959,86.882739386875144,86.748820844288403,86.587842740703721,86.399805076121083,86.184707850540534,85.942551063962043,85.673334716385597,85.377058807811252,85.053723338238939,84.703328307668684],[78.025186937256265,78.705764676784554,79.359282855314902,79.985741472847309,80.585140529381789,81.157480024918314,81.702759959456912,82.22098033299757,82.712141145540286,83.176242397085062,83.613284087631939,84.023266217180833,84.4061887857318,84.762051793284826,85.090855239839939,85.392599125397098,85.667283449956315,85.91490821351762,86.135473416080956,86.328979057646364,86.495425138213847,86.634811657783374,86.747138616354974,86.832406013928662,86.89061385050438,86.921762126082157,86.925850840662008,86.902879994243918,86.852849586827887,86.775759618413929,86.671610089002044,86.540400998592204,86.382132347184424,86.196804134778716,85.984416361375068,85.744969026973479,85.478462131573963,85.18489567517652,84.864269657781108,84.516584079387783],[77.713924312999907,78.397211504705098,79.053439135412361,79.682607205121684,80.284715713833066,80.859764661546507,81.407754048262021,81.92868387397958,82.422554138699212,82.889364842420903,83.329115985144682,83.741807566870492,84.12743958759836,84.486012047328302,84.817524946060317,85.121978283794391,85.399372060530524,85.649706276268731,85.872980931008982,86.069196024751307,86.23835155749569,86.380447529242133,86.495483939990649,86.583460789741238,86.644378078493872,86.678235806248566,86.685033973005318,86.664772578764143,86.617451623525014,86.543071107287972,86.441631030052989,86.313131391820065,86.1575721925892,85.974953432360394,85.765275111133661,85.528537228908988,85.264739785686373,84.973882781465846,84.65596621624735,84.310990090030927],[77.383811927667622,78.069808571549729,78.728745654433894,79.360623176320132,79.965441137208416,80.543199537098772,81.093898375991188,81.617537653885663,82.114117370782211,82.583637526680803,83.026098121581498,83.441499155484209,83.829840628389007,84.191122540295851,84.525344891204782,84.832507681115757,85.112610910028806,85.365654577943928,85.591638684861081,85.790563230780322,85.962428215701607,86.107233639624965,86.224979502550383,86.315665804477888,86.379292545407438,86.415859725339033,86.425367344272701,86.407815402208428,86.363203899146228,86.291532835086088,86.19280221002802,86.067012023971998,85.914162276918049,85.734252968866159,85.527284099816328,85.29325566976857,85.032167678722857,84.744020126679246,84.428813013637651,84.086546339598144],[77.034849781259396,77.723555877318404,78.385202412379485,79.019789386442639,79.627316799507838,80.207784651575096,80.761192942644428,81.287541672715804,81.786830841789254,82.259060449864776,82.704230496942372,83.122340983021999,83.513391908103699,83.877383272187458,84.214315075273305,84.524187317361196,84.806999998451147,85.062753118543171,85.291446677637239,85.493080675733381,85.667655112831596,85.815169988931856,85.93562530403419,86.029021058138596,86.095357251245048,86.134633883353558,86.146850954464142,86.132008464576785,86.090106413691487,86.021144801808262,85.925123628927096,85.802042895048004,85.651902600170956,85.474702744295968,85.270443327423052,85.039124349552196,84.780745810683399,84.495307710816704,84.182810049952025,83.843252828089419],[76.667037873775243,77.358453422011166,78.022809409249149,78.660105835489205,79.270342700731319,79.853520004975493,80.409637748221741,80.938695930470018,81.440694551720384,81.915633611972808,82.36351311122732,82.784333049483863,83.178093426742464,83.544794243003139,83.884435498265887,84.197017192530694,84.482539325797561,84.741001898066486,84.97240490933747,85.176748359610528,85.354032248885645,85.50425657716282,85.62742134444207,85.723526550723378,85.792572196006745,85.834558280292171,85.849484803579657,85.837351765869215,85.798159167160819,85.73190700745451,85.63859528675026,85.518224005048069,85.370793162347937,85.19630275864985,84.99475279395385,84.76614326825991,84.510474181568028,84.227745533878235,83.917957325190457,83.581109555504767],[76.280376205215148,76.974501205627973,77.641566645042886,78.281572523459843,78.89451884087886,79.480405597299949,80.039232792723098,80.571000427148306,81.075708500575573,81.553357013004913,82.003945964436326,82.42747535486977,82.823945184305302,83.193355452742878,83.535706160182542,83.850997306624251,84.139228892068033,84.400400916513874,84.63451337996176,84.841566282411733,85.021559623863752,85.174493404317843,85.300367623773994,85.399182282232218,85.470937379692501,85.515632916154829,85.53326889161923,85.52384530608569,85.487362159554223,85.423819452024816,85.333217183497467,85.215555353972192,85.070833963448962,84.899053011927805,84.700212499408707,84.474312425891682,84.221352791376702,83.94133359586381,83.634254839352963,83.300116521844174],[75.874864775579127,76.571699228168868,77.241474119760682,77.884189450354555,78.499845219950487,79.088441428548478,79.649978076148543,80.184455162750652,80.691872688354835,81.172230652961076,81.625529056569405,82.051767899179765,82.450947180792198,82.82306690140669,83.168127061023256,83.48612765964188,83.777068697262564,84.040950173885321,84.277772089510123,84.487534444136998,84.670237237765946,84.825880470396939,84.954464142030005,85.055988252665145,85.130452802302329,85.177857790941573,85.198203218582876,85.191489085226252,85.157715390871687,85.096882135519195,85.008989319168762,84.894036941820389,84.752025003474074,84.582953504129819,84.386822443787636,84.163631822447513,83.913381640109449,83.636071896773473,83.331702592439527,83.000273727107654],[75.45050358486715,76.150047489633806,76.822531833402536,77.467956616173311,78.086321837946159,78.677627498721066,79.241873598498032,79.779060137277057,80.289187115058155,80.772254531841298,81.228262387626543,81.657210682413819,82.059099416203154,82.433928588994561,82.781698200788043,83.102408251583569,83.396058741381168,83.662649670180841,83.902181037982544,84.114652844786335,84.300065090592184,84.458417775400093,84.589710899210061,84.693944462022117,84.771118463836217,84.821232904652362,84.844287784470581,84.840283103290872,84.809218861113209,84.751095057937633,84.665911693764116,84.553668768592644,84.414366282423245,84.248004235255905,84.054582627090625,83.834101457927417,83.586560727766269,83.311960436607194,83.010300584450164,82.681581171295207],[75.00729263307926,75.709545990022832,76.384739785968463,77.032874020916154,77.653948694865903,78.247963807817726,78.814919359771608,79.354815350727534,79.867651780685549,80.353428649645608,80.812145957607754,81.243803704571945,81.648401890538196,82.025940515506505,82.376419579476888,82.699839082449344,82.996199024423845,83.265499405400419,83.507740225379052,83.722921484359745,83.911043182342496,84.072105319327306,84.206107895314204,84.313050910303161,84.392934364294163,84.445758257287238,84.471522589282358,84.470227360279551,84.441872570278804,84.386458219280144,84.303984307283528,84.194450834288972,84.057857800296489,83.894205205306051,83.703493049317686,83.485721332331394,83.240890054347147,82.968999215364988,82.67004881538486,82.344038854406818],[74.545231920215429,75.250194729335902,75.928097977458449,76.578941664583056,77.202725790709721,77.799450355838445,78.369115359969243,78.911720803102085,79.427266685237001,79.915753006373961,80.377179766513024,80.811546965654117,81.218854603797283,81.599102680942508,81.952291197089806,82.278420152239164,82.577489546390581,82.849499379544071,83.094449651699605,83.312340362857213,83.503171513016866,83.666943102178593,83.803655130342392,83.913307597508265,83.995900503676182,84.051433848846159,84.079907633018195,84.081321856192304,84.055676518368472,84.002971619546713,83.923207159727014,83.816383138909359,83.682499557093777,83.521556414280255,83.333553710468806,83.118491445659416,82.876369619852085,82.607188233046841,82.310947285243628,81.987646776442489],[74.064321446275656,74.771993707573046,75.452606407872494,76.106159547174016,76.732653125477583,77.332087142783223,77.904461599090922,78.44977649440068,78.968031828712498,79.459227602026388,79.923363814342352,80.360440465660361,80.770457555980428,81.153415085302569,81.509313053626784,81.838151460953043,82.139930307281375,82.414649592611767,82.662309316944217,82.882909480278727,83.07645008261531,83.242931123953937,83.382352604294653,83.494714523637427,83.58001688198226,83.638259679329138,83.66944291567809,83.673566591029115,83.650630705382184,83.600635258737341,83.523580251094543,83.419465682453819,83.288291552815139,83.130057862178532,82.944764610543984,82.73241179791151,82.492999424281081,82.226527489652753,81.932995994026442,81.612404937402218],[73.564561211259957,74.274942924734248,74.958265077210612,75.614527668689036,76.243730699169532,76.845874168652074,77.420958077136689,77.968982424623348,78.489947211112082,78.983852436602874,79.450698101095767,79.890484204590678,80.303210747087661,80.688877728586704,81.047485149087819,81.379033008590994,81.683521307096228,81.96095004460355,82.211319221112902,82.434628836624327,82.630878891137812,82.800069384653355,82.942200317170972,83.057271688690676,83.145283499212411,83.206235748736205,83.240128437262058,83.246961564789984,83.22673513131997,83.179449136852028,83.10510358138616,83.003698464922337,82.875233787460573,82.719709549000868,82.537125749543236,82.327482389087663,82.090779467634164,81.827016985182738,81.536194941733342,81.21831333728602],[73.045951215168316,73.759042380819523,74.445073985472789,75.104046029128128,75.735958511785526,76.340811433444983,76.9186047941065,77.469338593770075,77.993012832435724,78.489627510103432,78.959182626773227,79.401678182445039,79.817114177118938,80.205490610794897,80.566807483472928,80.901064795153005,81.208262545835154,81.488400735519377,81.741479364205645,81.967498431893986,82.166457938584372,82.338357884276832,82.483198268971364,82.60097909266797,82.691700355366621,82.755362057067316,82.791964197770085,82.801506777474927,82.783989796181828,82.739413253890788,82.667777150601822,82.569081486314914,82.443326261030066,82.290511474747277,82.110637127466546,81.903703219187889,81.669709749911291,81.408656719636781,81.120544128364287,80.80537197609388],[72.508491458000748,73.224292075828856,73.913033132659038,74.574714628491293,75.209336563325593,75.816898937161966,76.397401750000398,76.950845001840875,77.47722869268344,77.976552822528049,78.44881739137476,78.894022399223488,79.312167846074288,79.703253731927163,80.067280056782096,80.404246820639102,80.714154023498153,80.997001665359278,81.252789746222462,81.481518266087704,81.68318722495502,81.857796622824381,82.005346459695829,82.125836735569337,82.219267450444889,82.285638604322514,82.324950197202185,82.337202229083942,82.322394699967745,82.280527609853621,82.21160095874157,82.115614746631564,81.992568973523632,81.842463639417744,81.66529874431393,81.461074288212188,81.229790271112492,80.971446693014897,80.686043553919319,80.373580853825814],[71.952181939757253,72.670692009762277,73.362142518769375,74.026533466778531,74.663864853789747,75.274136679803021,75.857348944818369,76.413501648835762,76.942594791855228,77.444628373876753,77.919602394900366,78.367516854926009,78.788371753953726,79.182167091983501,79.54890286901535,79.888579085049258,80.201195740085225,80.486752834123266,80.745250367163351,80.976688339205509,81.181066750249727,81.358385600296003,81.508644889344353,81.631844617394776,81.727984784447244,81.797065390501771,81.839086435558357,81.854047919617017,81.841949842677735,81.802792204740527,81.736575005805378,81.643298245872288,81.522961924941256,81.375566043012284,81.201110600085386,80.999595596160546,80.771021031237765,80.515386905317072,80.23269321839841,79.922939970481821],[71.377022660437788,72.098242182619728,72.792402143803741,73.4595025439898,74.099543383177931,74.712524661368121,75.298446378560371,75.857308534754679,76.389111129951061,76.893854164149488,77.371537637350016,77.822161549552575,78.245725900757193,78.642230690963885,79.011675920172635,79.354061588383459,79.669387695596342,79.957654241811284,80.218861227028285,80.453008651247359,80.660096514468478,80.84012481669167,80.993093557916936,81.11900273814426,81.217852357373644,81.289642415605087,81.334372912838575,81.35204384907415,81.342655224311784,81.306207038551477,81.242699291793244,81.152131984037055,81.03450511528294,80.889818685530884,80.718072694780886,80.519267143032963,80.293402030287098,80.040477356543306,79.760493121801559,79.453449326061886],[70.783013620042411,71.506942594401266,72.203812007762181,72.873621860125155,73.516372151490188,74.132062881857294,74.720694051226459,75.28226565959767,75.816777706970953,76.32423019334631,76.80462311872374,77.2579564831032,77.684230286484734,78.083444528868341,78.455599210254007,78.800694330641733,79.118729890031531,79.409705888423389,79.673622325817291,79.910479202213267,80.120276517611316,80.30301427201141,80.458692465413577,80.587311097817818,80.688870169224117,80.763369679632461,80.810809629042865,80.831190017455356,80.824510844869891,80.7907721112865,80.729973816705169,80.64211596112591,80.527198544548696,80.385221566973541,80.21618502840046,80.020088928829452,79.796933268260489,79.546718046693613,79.269443264128768,78.96510892056601],[70.170154818571106,70.896793245106863,71.596372110644694,72.268891415184584,72.914351158726532,73.53275134127054,74.124091962816607,74.688373023364733,75.225594522914932,75.73575646146719,76.218858839021536,76.674901655577912,77.103884911136362,77.50580860569687,77.880672739259452,78.228477311824079,78.549222323390779,78.842907773959553,79.109533663530371,79.349099992103262,79.561606759678213,79.747053966255223,79.905441611834306,80.036769696415462,80.141038219998663,80.218247182583909,80.268396584171228,80.29148642476062,80.287516704352072,80.256487422945597,80.198398580541181,80.113250177138823,80.001042212738525,79.861774687340287,79.695447600944107,79.50206095355,79.281614745157952,79.034108975767992,78.759543645380063,78.457918753994207],[69.53844625602386,70.267794134736519,70.970082452451265,71.645311209168071,72.293480404886921,72.914590039607845,73.508640113330827,74.075630626055869,74.615561577782969,75.128432968512143,75.614244798243391,76.072997066976683,76.504689774712034,76.909322921449458,77.286896507188942,77.637410531930499,77.9608649956741,78.25725989841979,78.526595240167509,78.768871020917317,78.984087240669169,79.172243899423094,79.333340997179079,79.467378533937151,79.574356509697253,79.654274924459429,79.70713377822365,79.732933070989958,79.731672802758311,79.703352973528752,79.647973583301237,79.565534632075796,79.456036119852399,79.319478046631076,79.155860412411812,78.965183217194621,78.747446460979475,78.502650143766431,78.230794265555417,77.931878826346463],[68.887887932400687,69.619945263290248,70.324943033181896,71.002881242075603,71.653759889971369,72.277578976869208,72.87433850276912,73.444038467671064,73.986678871575066,74.502259714481156,74.990780996389304,75.452242717299512,75.886644877211779,76.293987476126119,76.674270514042504,77.027493990960977,77.35365790688148,77.652762261804071,77.924807055728721,78.16979228865543,78.387717960584212,78.578584071515039,78.742390621447925,78.879137610382898,78.988825038319931,79.071452905258994,79.127021211200145,79.155529956143369,79.156979140088637,79.131368763035965,79.078698824985381,78.998969325936827,78.89218026589036,78.758331644845924,78.597423462803576,78.409455719763301,78.194428415725071,77.952341550688928,77.683195124654816,77.386989137622791]],"type":"surface","x":[-1.5,-1.4230769230769231,-1.3461538461538463,-1.2692307692307692,-1.1923076923076923,-1.1153846153846154,-1.0384615384615383,-0.96153846153846145,-0.88461538461538458,-0.80769230769230771,-0.73076923076923073,-0.65384615384615374,-0.57692307692307687,-0.5,-0.42307692307692291,-0.34615384615384603,-0.26923076923076916,-0.19230769230769229,-0.11538461538461542,-0.038461538461538325,0.038461538461538547,0.11538461538461542,0.19230769230769251,0.26923076923076938,0.34615384615384626,0.42307692307692313,0.5,0.57692307692307709,0.65384615384615419,0.73076923076923084,0.80769230769230793,0.88461538461538458,0.96153846153846168,1.0384615384615388,1.1153846153846154,1.1923076923076925,1.2692307692307692,1.3461538461538463,1.4230769230769234,1.5],"y":[-1.5,-1.4230769230769231,-1.3461538461538463,-1.2692307692307692,-1.1923076923076923,-1.1153846153846154,-1.0384615384615383,-0.96153846153846145,-0.88461538461538458,-0.80769230769230771,-0.73076923076923073,-0.65384615384615374,-0.57692307692307687,-0.5,-0.42307692307692291,-0.34615384615384603,-0.26923076923076916,-0.19230769230769229,-0.11538461538461542,-0.038461538461538325,0.038461538461538547,0.11538461538461542,0.19230769230769251,0.26923076923076938,0.34615384615384626,0.42307692307692313,0.5,0.57692307692307709,0.65384615384615419,0.73076923076923084,0.80769230769230793,0.88461538461538458,0.96153846153846168,1.0384615384615388,1.1153846153846154,1.1923076923076925,1.2692307692307692,1.3461538461538463,1.4230769230769234,1.5],"colorscale":"Viridis","opacity":0.90000000000000002,"contours":{"z":{"show":true,"usecolormap":true,"project":{"z":true}}},"colorbar":{"title":"Retenção prevista","len":0.59999999999999998},"hovertemplate":"u1 (temperatura) = %{x:.2f}<br>u2 (tempo) = %{y:.2f}<br>Retenção prevista = %{z:.2f}<extra><\/extra>","inherit":true},"1be1b70032563.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1,1,-1,1],"y":[-1,-1,1,1],"z":[83.695928943433898,88.243935040021626,77.392405004291902,83.772000772471088],"type":"scatter3d","mode":"markers","name":"Corridas: Fatorial","marker":{"size":5,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true},"1be1b70032563.2":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[-1.4142135623730951,1.4142135623730951,0,0],"y":[0,0,-1.4142135623730951,1.4142135623730951],"z":[79.140144552598741,83.553833663723481,87.73394145508145,77.734949134877553],"type":"scatter3d","mode":"markers","name":"Corridas: Axial","marker":{"size":5,"color":"#c46a00","line":{"color":"white","width":1}},"inherit":true},"1be1b70032563.3":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[0,0,0,0,0],"y":[0,0,0,0,0],"z":[84.307653652167716,86.229932609897872,87.863771556213038,86.356867468731409,87.930424893263279],"type":"scatter3d","mode":"markers","name":"Corridas: Central","marker":{"size":5,"color":"#2e8b57","line":{"color":"white","width":1}},"inherit":true},"1be1b70032563.4":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":0.37683935561878357,"y":-0.9235178430010248,"z":88.380271915301648,"type":"scatter3d","mode":"markers","name":"Ponto estacionário (máximo)","marker":{"size":5,"color":"#b03030","line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":430,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"u1 (temperatura)"},"yaxis":{"title":"u2 (tempo)"},"zaxis":{"title":"Retenção prevista"},"camera":{"eye":{"x":1.6000000000000001,"y":-1.6000000000000001,"z":1}}},"legend":{"orientation":"h","y":-0.02,"yanchor":"top"},"hovermode":"closest","showlegend":true},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false},"data":[{"colorbar":{"title":"Retenção prevista","ticklen":2,"len":0.59999999999999998,"lenmode":"fraction","y":1,"yanchor":"top"},"colorscale":"Viridis","showscale":true,"z":[[80.291989596437006,80.918378292427064,81.517707427419211,82.089977001413416,82.635187014409681,83.15333746640799,83.644428357408401,84.108459687410843,84.545431456415344,84.955343664421932,85.338196311430579,85.693989397441285,86.022722922454051,86.324396886468861,86.599011289485745,86.846566131504716,87.067061412525717,87.260497132548807,87.426873291573955,87.566189889601162,87.678446926630414,87.76364440266174,87.821782317695124,87.852860671730596,87.856879464768127,87.833838696807689,87.783738367849338,87.706578477893032,87.6023590269388,87.471080014986626,87.31274144203654,87.127343308088484,86.914885613142516,86.675368357198579,86.408791540256729,86.115155162316924,85.794459223379192,85.446703723443548,85.071888662509934,84.670014040578408],[80.357722193699345,80.98682034186632,81.588858929035382,82.163837955206489,82.711757420379669,83.232617324554894,83.726417667732207,84.19315844991155,84.632839671092981,85.045461331276456,85.431023430462034,85.789525968649627,86.120968945839309,86.425352362031035,86.702676217224848,86.952940511420707,87.176145244618638,87.372290416818629,87.541376028020679,87.683402078224788,87.79836856743097,87.886275495639197,87.947122862849511,87.980910669061885,87.987638914276317,87.967307598492795,87.919916721711346,87.845466283931955,87.743956285154638,87.615386725379381,87.459757604606196,87.277068922835056,87.06732068006599,86.830512876298968,86.566645511534034,86.275718585771145,85.957732099010329,85.612686051251586,85.240580442494874,84.84141527274025],[80.404605029885758,81.036412630229648,81.641160669575612,82.218849147923635,82.769478065273717,83.293047421625857,83.789557216980086,84.259007451336345,84.701398124694677,85.116729237055068,85.505000788417547,85.866212778782057,86.200365208148639,86.507458076517281,86.787491383887996,87.040465130260785,87.266379315635618,87.465233940012524,87.637029003391476,87.7817645057725,87.899440447155584,87.990056827540727,88.053613646927943,88.090110905317232,88.099548602708566,88.081926739101974,88.037245314497426,87.965504328894951,87.866703782294536,87.740843674696194,87.587924006099911,87.407944776505687,87.200905985913522,86.966807634323416,86.705649721735398,86.417432248149424,86.10215521356551,85.759818617983683,85.390422461403887,84.993966743826164],[80.432638104996229,81.067155157517021,81.674612649039901,82.255010579564839,82.808348949091837,83.334627757620879,83.833847005152009,84.306006691685184,84.751106817220432,85.169147381757725,85.560128385297119,85.924049827838545,86.260911709382043,86.570714029927586,86.853456789475217,87.109139988024907,87.337763625576642,87.539327702130464,87.713832217686331,87.861277172244272,87.981662565804257,88.074988398366315,88.141254669930447,88.180461380496652,88.192608530064888,88.177696118635197,88.135724146207565,88.066692612781992,87.970601518358492,87.847450862937066,87.697240646517699,87.519970869100376,87.315641530685127,87.084252631271937,86.82580417086082,86.540296149451748,86.22772856704475,85.888101423639839,85.521414719236958,85.127668453836137],[80.441821419030774,81.079047923728481,81.689214867428262,82.272322250130117,82.828370071834016,83.357358332539974,83.85928703224802,84.334156170958096,84.781965748670245,85.202715765384468,85.596406221100764,85.963037115819091,86.302608449539505,86.615120222261964,86.900572433986511,87.158965084713103,87.390298174441753,87.594571703172491,87.77178567090526,87.921940077640102,88.045034923377017,88.141070208115977,88.21004593185701,88.251962094600131,88.266818696345283,88.254615737092493,88.215353216841777,88.14903113559312,88.055649493346522,87.935208290102011,87.787707525859545,87.613147200619153,87.411527314380805,87.182847867144517,86.927108858910316,86.64431028967816,86.334452159448063,85.997534468220067,85.633557215994088,85.242520402770182],[80.432154971989377,81.072090928864,81.684967324740697,82.270784159619453,82.829541433500268,83.361239146383141,83.865877298268089,84.343455889155081,84.793974919044146,85.21743438793527,85.613834295828482,85.983174642723725,86.325455428621041,86.640676653520416,86.928838317421864,87.189940420325371,87.423982962230937,87.630965943138577,87.810889363048261,87.963753221960019,88.089557519873836,88.188302256789711,88.259987432707661,88.304613047627683,88.32217910154975,88.312685594473876,88.276132526400062,88.21251989732832,88.121847707258638,88.004115956191029,87.859324644125479,87.687473771061988,87.488563337000556,87.262593341941184,87.009563785883884,86.729474668828644,86.422325990775462,86.088117751724369,85.726849951675305,85.338522590628315],[80.403638763872038,81.046284172923578,81.66187002097719,82.250396308032848,82.811863034090578,83.346270199150354,83.853617803212217,84.333905846276124,84.787134328342091,85.213303249410131,85.612412609480245,85.984462408552403,86.329452646626635,86.647383323702911,86.938254439781275,87.202065994861684,87.438817988944166,87.648510422028721,87.831143294115307,87.986716605203981,88.115230355294699,88.216684544387491,88.291079172482341,88.338414239579279,88.358689745678262,88.35190569077929,88.318062074882391,88.257158897987551,88.169196160094785,88.054173861204092,87.912092001315443,87.742950580428868,87.546749598544338,87.323489055661881,87.073168951781497,86.795789286903158,86.491350061026893,86.1598512741527,85.801292926280553,85.415675017410479],[80.356272794678787,81.001627655907228,81.619922956137756,82.211158695370329,82.775334873604962,83.312451490841653,83.822508547080432,84.305506042321241,84.761443976564124,85.190322349809065,85.592141162056095,85.966900413305169,86.314600103556302,86.635240232809494,86.928820801064759,87.195341808322098,87.434803254581482,87.647205139842939,87.83254746410644,87.990830227372015,88.122053429639664,88.226217070909357,88.303321151181123,88.353365670454963,88.376350628730847,88.372276026008805,88.341141862288808,88.282948137570884,88.197694851855019,88.085382005141241,87.946009597429509,87.779577628719835,87.586086099012221,87.365535008306665,87.117924356603197,86.843254143901774,86.54152437020241,86.212735035505133,85.856886139809902,85.473977683116729],[80.290057064409581,80.938121377814937,81.559126130222367,82.153071321631856,82.71995695204339,83.259783021456997,83.772549529872677,84.258256477290402,84.716903863710201,85.148491689132058,85.553019953555989,85.930488656981964,86.280897799410013,86.604247380840121,86.900537401272302,87.169767860706543,87.411938759142842,87.6270500965812,87.815101873021618,87.976094088464109,88.110026742908659,88.216899836355267,88.29671336880395,88.349467340254691,88.375161750707491,88.373796600162351,88.345371888619269,88.289887616078261,88.207343782539311,88.097740388002435,87.961077432467604,87.797354915934847,87.606572838404148,87.388731199875508,87.143830000348942,86.871869239824434,86.572848918301972,86.246769035781611,85.893629592263281,85.513430587747024],[80.204991573064447,80.855765338646705,81.479479543231051,82.076134186817441,82.645729269405905,83.188264790996413,83.70374075158901,84.192157151183636,84.65351398978035,85.087811267379109,85.49504898397997,85.875227139582847,86.228345734187812,86.554404767794821,86.853404240403904,87.12534415201506,87.370224502628261,87.58804529224355,87.778806520860869,87.942508188480275,88.079150295101726,88.188732840725251,88.271255825350835,88.326719248978506,88.355123111608208,88.356467413239983,88.330752153873803,88.277977333509696,88.198142952147663,88.091249009787688,87.957295506429787,87.796282442073931,87.608209816720148,87.39307763036841,87.150885883018759,86.881634574671153,86.585323705325621,86.261953274982162,85.911523283640747,85.534033731301392],[80.101076320643386,80.75455953840256,81.380983195163807,81.980347290927114,82.552651825692479,83.097896799459903,83.616082212229401,84.107208064000943,84.571274354774559,85.008281084550248,85.41822825332801,85.801115861107803,86.156943907889669,86.485712393673595,86.787421318459593,87.062070682247651,87.309660485037767,87.530190726829957,87.723661407624192,87.8900725274205,88.029424086218881,88.141716084019308,88.226948520821807,88.28512139662638,88.316234711432998,88.320288465241674,88.29728265805241,88.247217289865219,88.170092360680087,88.065907870497028,87.934663819316029,87.776360207137103,87.590997033960221,87.378574299785399,87.13909200461265,86.87255014844196,86.578948731273329,86.258287753106785,85.910567213942272,85.535787113779833],[79.978311307146384,80.63450397708246,81.263637086020623,81.865710633960845,82.440724620903111,82.988679046847452,83.509573911793865,84.003409215742323,84.47018495869284,84.909901140645431,85.322557761600109,85.708154821556803,86.066692320515585,86.398170258476426,86.702588635439341,86.9799474514043,87.230246706371332,87.453486400340438,87.649666533311574,87.818787105284798,87.960848116260081,88.075849566237423,88.163791455216824,88.224673783198313,88.258496550181846,88.265259756167424,88.244963401155076,88.1976074851448,88.123192008136584,88.021716970130427,87.893182371126343,87.737588211124319,87.554934490124339,87.345221208126432,87.108448365130599,86.844615961136824,86.553723996145095,86.235772470155467,85.89076138316787,85.518690735182332],[79.836696532573441,80.495598654686432,81.127441215801497,81.732224215918635,82.309947655037817,82.860611533159059,83.384215850282388,83.880760606407748,84.350245801535181,84.792671435664687,85.208037508796266,85.596344020929877,85.957590972065574,86.291778362203317,86.598906191343133,86.878974459485022,87.131983166628956,87.357932312774963,87.556821897923029,87.728651922073155,87.873422385225339,87.991133287379583,88.081784628535914,88.145376408694304,88.181908627854739,88.191381286017247,88.1737943831818,88.129147919348426,88.057441894517126,87.958676308687885,87.832851161860702,87.679966454035593,87.500022185212529,87.293018355391524,87.058954964572607,86.797832012755734,86.50964949994092,86.194407426128208,85.852105791317513,85.48274459550889],[79.676231996924557,80.337843571214464,80.972395584506444,81.579888036800483,82.160320928096581,82.713694258394739,83.240008027694969,83.739262235997245,84.211456883301594,84.656591969608002,85.074667494916497,85.465683459227023,85.829639862539622,86.166536704854281,86.476373986171012,86.759151706489803,87.014869865810653,87.243528464133576,87.445127501458543,87.619666977785585,87.767146893114671,87.88756724744583,87.980928040779062,88.047229273114368,88.086470944451719,88.098653054791129,88.083775604132597,88.04183859247614,87.972842019821741,87.876785886169415,87.753670191519149,87.603494935870941,87.426260119224793,87.221965741580703,86.990611802938687,86.73219830329873,86.446725242660833,86.134192621025022,85.794600438391242,85.427948694759536],[79.496917700199745,80.161238726666568,80.79850019213545,81.408702096606405,81.991844440079419,82.547927222554478,83.076950444031624,83.578914104510801,84.053818203992066,84.501662742475375,84.922447719960786,85.316173136448228,85.682838991937729,86.022445286429303,86.334992019922936,86.620479192418642,86.878906803916394,87.110274854416232,87.314583343918116,87.491832272422059,87.642021639928075,87.765151446436136,87.861221691946284,87.930232376458505,87.972183499972758,87.987075062489083,87.974907064007454,87.935679504527911,87.869392384050414,87.776045702575004,87.655639460101654,87.508173656630348,87.333648292161115,87.132063366693927,86.903418880228827,86.647714832765772,86.364951224304789,86.055128054845895,85.718245324389017,85.354303032934226],[79.298753642399006,79.965784121042731,80.605755038688542,81.218666395336399,81.804518190986315,82.363310425638289,82.895043099292337,83.399716211948444,83.87732976360661,84.327883754266836,84.751378183929148,85.147813052593492,85.517188360259922,85.859504106928398,86.174760292598947,86.462956917271555,86.724093980946222,86.958171483622976,87.165189425301762,87.34514780598262,87.498046625665538,87.623885884350514,87.722665582037564,87.794385718726701,87.839046294417869,87.856647309111096,87.847188762806383,87.810670655503742,87.747092987203175,87.656455757904666,87.538758967608217,87.394002616313827,87.222186704021496,87.023311230731238,86.797376196443039,86.5443816011569,86.264327444872819,85.957213727590826,85.623040449310878,85.261807610032989],[79.081739823522327,79.751479754342967,80.39416012416568,81.009780932990438,81.598342180817269,82.15984386764616,82.694285993477123,83.201668558310132,83.681991562145214,84.135255004982341,84.561458886821569,84.960603207662828,85.33268796750616,85.677713166351552,85.995678804199002,86.286584881048526,86.550431396900109,86.787218351753765,86.996945745609466,87.17961357846724,87.335221850327059,87.463770561188952,87.565259711052917,87.639689299918956,87.68705932778704,87.707369794657183,87.70062070052937,87.666812045403645,87.60594382927998,87.518016052158387,87.403028714038854,87.260981814921365,87.09187535480595,86.895709333692594,86.672483751581311,86.422198608472087,86.144853904364922,85.84044963925983,85.508985813156784,85.15046242605581],[78.84587624356972,79.518325626567261,80.16371544856689,80.782045709568564,81.373316409572311,81.937527548578103,82.474679126585983,82.984771143595893,83.467803599607876,83.923776494621933,84.352689828638063,84.754543601656238,85.129337813676472,85.477072464698779,85.797747554723145,86.091363083749584,86.357919051778069,86.597415458808626,86.809852304841243,86.995229589875919,87.153547313912668,87.284805476951462,87.389004078992343,87.466143120035284,87.516222600080269,87.539242519127328,87.535202877176431,87.504103674227622,87.445944910280858,87.360726585336181,87.248448699393549,87.10911125245299,86.942714244514477,86.749257675578022,86.528741545643655,86.281165854711332,86.006530602781083,85.704835789852908,85.376081415926777,85.020267481002705],[78.591162902541171,79.266321737715629,79.914421011892159,80.535460725070749,81.129440877251398,81.696361468434105,82.236222498618886,82.749023967805712,83.234765875994611,83.69344822318557,84.125071009378615,84.529634234573692,84.907137898770856,85.257582001970064,85.580966544171346,85.877291525374687,86.146556945580087,86.388762804787561,86.603909102997079,86.791995840208671,86.953023016422321,87.086990631638031,87.193898685855814,87.27374717907567,87.326536111297571,87.352265482521531,87.35093529274755,87.322545541975643,87.267096230205809,87.184587357438033,87.075018923672317,86.93839092890866,86.774703373147062,86.583956256387523,86.366149578630058,86.121283339874651,85.849357540121304,85.550372179370044,85.224327257620814,84.871222774873658],[78.317599800436696,78.995468087788055,79.646276814141501,80.270025979497007,80.866715583854557,81.43634562721418,81.978916109575877,82.494427030939605,82.98287839130542,83.444270190673294,83.878602429043241,84.285875106415233,84.666088222789298,85.019241778165423,85.345335772543606,85.644370205923863,85.916345078306179,86.161260389690554,86.379116140076988,86.569912329465495,86.733648957856047,86.870326025248673,86.979943531643372,87.062501477040129,87.117999861438946,87.146438684839822,87.147817947242743,87.122137648647751,87.069397789054818,86.989598368463959,86.882739386875144,86.748820844288403,86.587842740703721,86.399805076121083,86.184707850540534,85.942551063962043,85.673334716385597,85.377058807811252,85.053723338238939,84.703328307668684],[78.025186937256265,78.705764676784554,79.359282855314902,79.985741472847309,80.585140529381789,81.157480024918314,81.702759959456912,82.22098033299757,82.712141145540286,83.176242397085062,83.613284087631939,84.023266217180833,84.4061887857318,84.762051793284826,85.090855239839939,85.392599125397098,85.667283449956315,85.91490821351762,86.135473416080956,86.328979057646364,86.495425138213847,86.634811657783374,86.747138616354974,86.832406013928662,86.89061385050438,86.921762126082157,86.925850840662008,86.902879994243918,86.852849586827887,86.775759618413929,86.671610089002044,86.540400998592204,86.382132347184424,86.196804134778716,85.984416361375068,85.744969026973479,85.478462131573963,85.18489567517652,84.864269657781108,84.516584079387783],[77.713924312999907,78.397211504705098,79.053439135412361,79.682607205121684,80.284715713833066,80.859764661546507,81.407754048262021,81.92868387397958,82.422554138699212,82.889364842420903,83.329115985144682,83.741807566870492,84.12743958759836,84.486012047328302,84.817524946060317,85.121978283794391,85.399372060530524,85.649706276268731,85.872980931008982,86.069196024751307,86.23835155749569,86.380447529242133,86.495483939990649,86.583460789741238,86.644378078493872,86.678235806248566,86.685033973005318,86.664772578764143,86.617451623525014,86.543071107287972,86.441631030052989,86.313131391820065,86.1575721925892,85.974953432360394,85.765275111133661,85.528537228908988,85.264739785686373,84.973882781465846,84.65596621624735,84.310990090030927],[77.383811927667622,78.069808571549729,78.728745654433894,79.360623176320132,79.965441137208416,80.543199537098772,81.093898375991188,81.617537653885663,82.114117370782211,82.583637526680803,83.026098121581498,83.441499155484209,83.829840628389007,84.191122540295851,84.525344891204782,84.832507681115757,85.112610910028806,85.365654577943928,85.591638684861081,85.790563230780322,85.962428215701607,86.107233639624965,86.224979502550383,86.315665804477888,86.379292545407438,86.415859725339033,86.425367344272701,86.407815402208428,86.363203899146228,86.291532835086088,86.19280221002802,86.067012023971998,85.914162276918049,85.734252968866159,85.527284099816328,85.29325566976857,85.032167678722857,84.744020126679246,84.428813013637651,84.086546339598144],[77.034849781259396,77.723555877318404,78.385202412379485,79.019789386442639,79.627316799507838,80.207784651575096,80.761192942644428,81.287541672715804,81.786830841789254,82.259060449864776,82.704230496942372,83.122340983021999,83.513391908103699,83.877383272187458,84.214315075273305,84.524187317361196,84.806999998451147,85.062753118543171,85.291446677637239,85.493080675733381,85.667655112831596,85.815169988931856,85.93562530403419,86.029021058138596,86.095357251245048,86.134633883353558,86.146850954464142,86.132008464576785,86.090106413691487,86.021144801808262,85.925123628927096,85.802042895048004,85.651902600170956,85.474702744295968,85.270443327423052,85.039124349552196,84.780745810683399,84.495307710816704,84.182810049952025,83.843252828089419],[76.667037873775243,77.358453422011166,78.022809409249149,78.660105835489205,79.270342700731319,79.853520004975493,80.409637748221741,80.938695930470018,81.440694551720384,81.915633611972808,82.36351311122732,82.784333049483863,83.178093426742464,83.544794243003139,83.884435498265887,84.197017192530694,84.482539325797561,84.741001898066486,84.97240490933747,85.176748359610528,85.354032248885645,85.50425657716282,85.62742134444207,85.723526550723378,85.792572196006745,85.834558280292171,85.849484803579657,85.837351765869215,85.798159167160819,85.73190700745451,85.63859528675026,85.518224005048069,85.370793162347937,85.19630275864985,84.99475279395385,84.76614326825991,84.510474181568028,84.227745533878235,83.917957325190457,83.581109555504767],[76.280376205215148,76.974501205627973,77.641566645042886,78.281572523459843,78.89451884087886,79.480405597299949,80.039232792723098,80.571000427148306,81.075708500575573,81.553357013004913,82.003945964436326,82.42747535486977,82.823945184305302,83.193355452742878,83.535706160182542,83.850997306624251,84.139228892068033,84.400400916513874,84.63451337996176,84.841566282411733,85.021559623863752,85.174493404317843,85.300367623773994,85.399182282232218,85.470937379692501,85.515632916154829,85.53326889161923,85.52384530608569,85.487362159554223,85.423819452024816,85.333217183497467,85.215555353972192,85.070833963448962,84.899053011927805,84.700212499408707,84.474312425891682,84.221352791376702,83.94133359586381,83.634254839352963,83.300116521844174],[75.874864775579127,76.571699228168868,77.241474119760682,77.884189450354555,78.499845219950487,79.088441428548478,79.649978076148543,80.184455162750652,80.691872688354835,81.172230652961076,81.625529056569405,82.051767899179765,82.450947180792198,82.82306690140669,83.168127061023256,83.48612765964188,83.777068697262564,84.040950173885321,84.277772089510123,84.487534444136998,84.670237237765946,84.825880470396939,84.954464142030005,85.055988252665145,85.130452802302329,85.177857790941573,85.198203218582876,85.191489085226252,85.157715390871687,85.096882135519195,85.008989319168762,84.894036941820389,84.752025003474074,84.582953504129819,84.386822443787636,84.163631822447513,83.913381640109449,83.636071896773473,83.331702592439527,83.000273727107654],[75.45050358486715,76.150047489633806,76.822531833402536,77.467956616173311,78.086321837946159,78.677627498721066,79.241873598498032,79.779060137277057,80.289187115058155,80.772254531841298,81.228262387626543,81.657210682413819,82.059099416203154,82.433928588994561,82.781698200788043,83.102408251583569,83.396058741381168,83.662649670180841,83.902181037982544,84.114652844786335,84.300065090592184,84.458417775400093,84.589710899210061,84.693944462022117,84.771118463836217,84.821232904652362,84.844287784470581,84.840283103290872,84.809218861113209,84.751095057937633,84.665911693764116,84.553668768592644,84.414366282423245,84.248004235255905,84.054582627090625,83.834101457927417,83.586560727766269,83.311960436607194,83.010300584450164,82.681581171295207],[75.00729263307926,75.709545990022832,76.384739785968463,77.032874020916154,77.653948694865903,78.247963807817726,78.814919359771608,79.354815350727534,79.867651780685549,80.353428649645608,80.812145957607754,81.243803704571945,81.648401890538196,82.025940515506505,82.376419579476888,82.699839082449344,82.996199024423845,83.265499405400419,83.507740225379052,83.722921484359745,83.911043182342496,84.072105319327306,84.206107895314204,84.313050910303161,84.392934364294163,84.445758257287238,84.471522589282358,84.470227360279551,84.441872570278804,84.386458219280144,84.303984307283528,84.194450834288972,84.057857800296489,83.894205205306051,83.703493049317686,83.485721332331394,83.240890054347147,82.968999215364988,82.67004881538486,82.344038854406818],[74.545231920215429,75.250194729335902,75.928097977458449,76.578941664583056,77.202725790709721,77.799450355838445,78.369115359969243,78.911720803102085,79.427266685237001,79.915753006373961,80.377179766513024,80.811546965654117,81.218854603797283,81.599102680942508,81.952291197089806,82.278420152239164,82.577489546390581,82.849499379544071,83.094449651699605,83.312340362857213,83.503171513016866,83.666943102178593,83.803655130342392,83.913307597508265,83.995900503676182,84.051433848846159,84.079907633018195,84.081321856192304,84.055676518368472,84.002971619546713,83.923207159727014,83.816383138909359,83.682499557093777,83.521556414280255,83.333553710468806,83.118491445659416,82.876369619852085,82.607188233046841,82.310947285243628,81.987646776442489],[74.064321446275656,74.771993707573046,75.452606407872494,76.106159547174016,76.732653125477583,77.332087142783223,77.904461599090922,78.44977649440068,78.968031828712498,79.459227602026388,79.923363814342352,80.360440465660361,80.770457555980428,81.153415085302569,81.509313053626784,81.838151460953043,82.139930307281375,82.414649592611767,82.662309316944217,82.882909480278727,83.07645008261531,83.242931123953937,83.382352604294653,83.494714523637427,83.58001688198226,83.638259679329138,83.66944291567809,83.673566591029115,83.650630705382184,83.600635258737341,83.523580251094543,83.419465682453819,83.288291552815139,83.130057862178532,82.944764610543984,82.73241179791151,82.492999424281081,82.226527489652753,81.932995994026442,81.612404937402218],[73.564561211259957,74.274942924734248,74.958265077210612,75.614527668689036,76.243730699169532,76.845874168652074,77.420958077136689,77.968982424623348,78.489947211112082,78.983852436602874,79.450698101095767,79.890484204590678,80.303210747087661,80.688877728586704,81.047485149087819,81.379033008590994,81.683521307096228,81.96095004460355,82.211319221112902,82.434628836624327,82.630878891137812,82.800069384653355,82.942200317170972,83.057271688690676,83.145283499212411,83.206235748736205,83.240128437262058,83.246961564789984,83.22673513131997,83.179449136852028,83.10510358138616,83.003698464922337,82.875233787460573,82.719709549000868,82.537125749543236,82.327482389087663,82.090779467634164,81.827016985182738,81.536194941733342,81.21831333728602],[73.045951215168316,73.759042380819523,74.445073985472789,75.104046029128128,75.735958511785526,76.340811433444983,76.9186047941065,77.469338593770075,77.993012832435724,78.489627510103432,78.959182626773227,79.401678182445039,79.817114177118938,80.205490610794897,80.566807483472928,80.901064795153005,81.208262545835154,81.488400735519377,81.741479364205645,81.967498431893986,82.166457938584372,82.338357884276832,82.483198268971364,82.60097909266797,82.691700355366621,82.755362057067316,82.791964197770085,82.801506777474927,82.783989796181828,82.739413253890788,82.667777150601822,82.569081486314914,82.443326261030066,82.290511474747277,82.110637127466546,81.903703219187889,81.669709749911291,81.408656719636781,81.120544128364287,80.80537197609388],[72.508491458000748,73.224292075828856,73.913033132659038,74.574714628491293,75.209336563325593,75.816898937161966,76.397401750000398,76.950845001840875,77.47722869268344,77.976552822528049,78.44881739137476,78.894022399223488,79.312167846074288,79.703253731927163,80.067280056782096,80.404246820639102,80.714154023498153,80.997001665359278,81.252789746222462,81.481518266087704,81.68318722495502,81.857796622824381,82.005346459695829,82.125836735569337,82.219267450444889,82.285638604322514,82.324950197202185,82.337202229083942,82.322394699967745,82.280527609853621,82.21160095874157,82.115614746631564,81.992568973523632,81.842463639417744,81.66529874431393,81.461074288212188,81.229790271112492,80.971446693014897,80.686043553919319,80.373580853825814],[71.952181939757253,72.670692009762277,73.362142518769375,74.026533466778531,74.663864853789747,75.274136679803021,75.857348944818369,76.413501648835762,76.942594791855228,77.444628373876753,77.919602394900366,78.367516854926009,78.788371753953726,79.182167091983501,79.54890286901535,79.888579085049258,80.201195740085225,80.486752834123266,80.745250367163351,80.976688339205509,81.181066750249727,81.358385600296003,81.508644889344353,81.631844617394776,81.727984784447244,81.797065390501771,81.839086435558357,81.854047919617017,81.841949842677735,81.802792204740527,81.736575005805378,81.643298245872288,81.522961924941256,81.375566043012284,81.201110600085386,80.999595596160546,80.771021031237765,80.515386905317072,80.23269321839841,79.922939970481821],[71.377022660437788,72.098242182619728,72.792402143803741,73.4595025439898,74.099543383177931,74.712524661368121,75.298446378560371,75.857308534754679,76.389111129951061,76.893854164149488,77.371537637350016,77.822161549552575,78.245725900757193,78.642230690963885,79.011675920172635,79.354061588383459,79.669387695596342,79.957654241811284,80.218861227028285,80.453008651247359,80.660096514468478,80.84012481669167,80.993093557916936,81.11900273814426,81.217852357373644,81.289642415605087,81.334372912838575,81.35204384907415,81.342655224311784,81.306207038551477,81.242699291793244,81.152131984037055,81.03450511528294,80.889818685530884,80.718072694780886,80.519267143032963,80.293402030287098,80.040477356543306,79.760493121801559,79.453449326061886],[70.783013620042411,71.506942594401266,72.203812007762181,72.873621860125155,73.516372151490188,74.132062881857294,74.720694051226459,75.28226565959767,75.816777706970953,76.32423019334631,76.80462311872374,77.2579564831032,77.684230286484734,78.083444528868341,78.455599210254007,78.800694330641733,79.118729890031531,79.409705888423389,79.673622325817291,79.910479202213267,80.120276517611316,80.30301427201141,80.458692465413577,80.587311097817818,80.688870169224117,80.763369679632461,80.810809629042865,80.831190017455356,80.824510844869891,80.7907721112865,80.729973816705169,80.64211596112591,80.527198544548696,80.385221566973541,80.21618502840046,80.020088928829452,79.796933268260489,79.546718046693613,79.269443264128768,78.96510892056601],[70.170154818571106,70.896793245106863,71.596372110644694,72.268891415184584,72.914351158726532,73.53275134127054,74.124091962816607,74.688373023364733,75.225594522914932,75.73575646146719,76.218858839021536,76.674901655577912,77.103884911136362,77.50580860569687,77.880672739259452,78.228477311824079,78.549222323390779,78.842907773959553,79.109533663530371,79.349099992103262,79.561606759678213,79.747053966255223,79.905441611834306,80.036769696415462,80.141038219998663,80.218247182583909,80.268396584171228,80.29148642476062,80.287516704352072,80.256487422945597,80.198398580541181,80.113250177138823,80.001042212738525,79.861774687340287,79.695447600944107,79.50206095355,79.281614745157952,79.034108975767992,78.759543645380063,78.457918753994207],[69.53844625602386,70.267794134736519,70.970082452451265,71.645311209168071,72.293480404886921,72.914590039607845,73.508640113330827,74.075630626055869,74.615561577782969,75.128432968512143,75.614244798243391,76.072997066976683,76.504689774712034,76.909322921449458,77.286896507188942,77.637410531930499,77.9608649956741,78.25725989841979,78.526595240167509,78.768871020917317,78.984087240669169,79.172243899423094,79.333340997179079,79.467378533937151,79.574356509697253,79.654274924459429,79.70713377822365,79.732933070989958,79.731672802758311,79.703352973528752,79.647973583301237,79.565534632075796,79.456036119852399,79.319478046631076,79.155860412411812,78.965183217194621,78.747446460979475,78.502650143766431,78.230794265555417,77.931878826346463],[68.887887932400687,69.619945263290248,70.324943033181896,71.002881242075603,71.653759889971369,72.277578976869208,72.87433850276912,73.444038467671064,73.986678871575066,74.502259714481156,74.990780996389304,75.452242717299512,75.886644877211779,76.293987476126119,76.674270514042504,77.027493990960977,77.35365790688148,77.652762261804071,77.924807055728721,78.16979228865543,78.387717960584212,78.578584071515039,78.742390621447925,78.879137610382898,78.988825038319931,79.071452905258994,79.127021211200145,79.155529956143369,79.156979140088637,79.131368763035965,79.078698824985381,78.998969325936827,78.89218026589036,78.758331644845924,78.597423462803576,78.409455719763301,78.194428415725071,77.952341550688928,77.683195124654816,77.386989137622791]],"type":"surface","x":[-1.5,-1.4230769230769231,-1.3461538461538463,-1.2692307692307692,-1.1923076923076923,-1.1153846153846154,-1.0384615384615383,-0.96153846153846145,-0.88461538461538458,-0.80769230769230771,-0.73076923076923073,-0.65384615384615374,-0.57692307692307687,-0.5,-0.42307692307692291,-0.34615384615384603,-0.26923076923076916,-0.19230769230769229,-0.11538461538461542,-0.038461538461538325,0.038461538461538547,0.11538461538461542,0.19230769230769251,0.26923076923076938,0.34615384615384626,0.42307692307692313,0.5,0.57692307692307709,0.65384615384615419,0.73076923076923084,0.80769230769230793,0.88461538461538458,0.96153846153846168,1.0384615384615388,1.1153846153846154,1.1923076923076925,1.2692307692307692,1.3461538461538463,1.4230769230769234,1.5],"y":[-1.5,-1.4230769230769231,-1.3461538461538463,-1.2692307692307692,-1.1923076923076923,-1.1153846153846154,-1.0384615384615383,-0.96153846153846145,-0.88461538461538458,-0.80769230769230771,-0.73076923076923073,-0.65384615384615374,-0.57692307692307687,-0.5,-0.42307692307692291,-0.34615384615384603,-0.26923076923076916,-0.19230769230769229,-0.11538461538461542,-0.038461538461538325,0.038461538461538547,0.11538461538461542,0.19230769230769251,0.26923076923076938,0.34615384615384626,0.42307692307692313,0.5,0.57692307692307709,0.65384615384615419,0.73076923076923084,0.80769230769230793,0.88461538461538458,0.96153846153846168,1.0384615384615388,1.1153846153846154,1.1923076923076925,1.2692307692307692,1.3461538461538463,1.4230769230769234,1.5],"opacity":0.90000000000000002,"contours":{"z":{"show":true,"usecolormap":true,"project":{"z":true}}},"hovertemplate":"u1 (temperatura) = %{x:.2f}<br>u2 (tempo) = %{y:.2f}<br>Retenção prevista = %{z:.2f}<extra><\/extra>","frame":null},{"x":[-1,1,-1,1],"y":[-1,-1,1,1],"z":[83.695928943433898,88.243935040021626,77.392405004291902,83.772000772471088],"type":"scatter3d","mode":"markers","name":"Corridas: Fatorial","marker":{"color":"#1f6fb2","size":5,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null},{"x":[-1.4142135623730951,1.4142135623730951,0,0],"y":[0,0,-1.4142135623730951,1.4142135623730951],"z":[79.140144552598741,83.553833663723481,87.73394145508145,77.734949134877553],"type":"scatter3d","mode":"markers","name":"Corridas: Axial","marker":{"color":"#c46a00","size":5,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(44,160,44,1)"},"error_x":{"color":"rgba(44,160,44,1)"},"line":{"color":"rgba(44,160,44,1)"},"frame":null},{"x":[0,0,0,0,0],"y":[0,0,0,0,0],"z":[84.307653652167716,86.229932609897872,87.863771556213038,86.356867468731409,87.930424893263279],"type":"scatter3d","mode":"markers","name":"Corridas: Central","marker":{"color":"#2e8b57","size":5,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(214,39,40,1)"},"error_x":{"color":"rgba(214,39,40,1)"},"line":{"color":"rgba(214,39,40,1)"},"frame":null},{"x":[0.37683935561878357],"y":[-0.9235178430010248],"z":[88.380271915301648],"type":"scatter3d","mode":"markers","name":"Ponto estacionário (máximo)","marker":{"color":"#b03030","size":5,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(148,103,189,1)"},"error_x":{"color":"rgba(148,103,189,1)"},"line":{"color":"rgba(148,103,189,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c6-vitc-3d)A superfície de segunda ordem ajustada no CCD da secagem de fruta, com as corridas e o ponto estacionário (máximo).</p>
</div>

Gire para ver de lado: uma **cúpula** — cai em toda direção a partir do ponto estacionário (λ's negativos). Compare, adiante, com a **sela** da energia de corte.

### Exemplo: energia de corte, um ponto de sela {#energia-corte-msr}

**O pesquisador:** três velocidades × três ângulos, cada combinação 4 vezes. As duas variáveis variam **independentemente**, e por isso a curvatura em cada direção pode ser estimada.

**A versão não controlada:** registros da oficina, em que o operador usa ângulo maior quando aumenta a velocidade (para não queimar a ferramenta). Os pontos cairiam sobre uma faixa estreita, velocidade e ângulo estariam fortemente correlacionados e o ponto de sela, que o desenho revela, ficaria invisível.

**Objetivo agora:** a energia é **custo** — queremos a combinação que a **minimiza**. Já vimos (Seção \@ref(energia-corte-3k)) os dados, o gráfico exploratório e a ANOVA decomposta: ângulo linear e quadrático importam, velocidade quase nada. Agora o modelo de **segunda ordem** contínuo, que permite interpolar entre os níveis e localizar o ótimo.

#### Codificação e a matriz do modelo


``` r
c_v <- mean(range(energia$Velocidad)); s_v <- diff(range(energia$Velocidad)) / 2   # 3,4 e 1,1
c_a <- mean(range(energia$angulo));    s_a <- diff(range(energia$angulo)) / 2      # 40 e 20
energia <- energia %>% mutate(z1 = (Velocidad - c_v) / s_v, z2 = (angulo - c_a) / s_a)
modelo_rsm_cod <- lm(energia ~ z1 + z2 + I(z1^2) + I(z2^2) + z1:z2, data = energia)
X <- model.matrix(modelo_rsm_cod)
unique(X)                                       # as 9 linhas distintas de X (o desenho 3^2)
```

```
##   (Intercept) z1 z2 I(z1^2) I(z2^2) z1:z2
## 1           1  1  1       1       1     1
## 2           1  0  1       0       1     0
## 3           1 -1  1       1       1    -1
## 4           1  1  0       1       0     0
## 5           1  0  0       0       0     0
## 6           1 -1  0       1       0     0
## 7           1  1 -1       1       1    -1
## 8           1  0 -1       0       1     0
## 9           1 -1 -1       1       1     1
```

$\mathbf{X}$ tem 36 linhas (cada linha distinta acima aparece 4 vezes) e $p = 6$ colunas: $(1, z_1, z_2, z_1^2, z_2^2, z_1z_2)$. As colunas $z_1^2$ e $z_2^2$ **não** são constantes porque há o nível 0 — é o terceiro nível que dá posto 6 à matriz.

#### Primeira ordem, segunda ordem, modelo de médias: qual basta?


``` r
m_1a  <- lm(energia ~ z1 + z2, data = energia)
m_cel_e <- lm(energia ~ factor(i) * factor(j), data = energia)    # 9 médias: só erro puro sobra
anova(m_1a, modelo_rsm_cod, m_cel_e)
```

```
## Analysis of Variance Table
## 
## Model 1: energia ~ z1 + z2
## Model 2: energia ~ z1 + z2 + I(z1^2) + I(z2^2) + z1:z2
## Model 3: energia ~ factor(i) * factor(j)
##   Res.Df       RSS Df  Sum of Sq      F   Pr(>F)   
## 1     33 0.0074672                                 
## 2     30 0.0048277  3 0.00263949 5.1081 0.006275 **
## 3     27 0.0046505  3 0.00017719 0.3429 0.794477   
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```



- **1ª → 2ª ordem:** $F =$ 5,11, $p$ = 0,006. Os termos quadráticos e de interação melhoram o ajuste: o plano **não** basta.
- **2ª ordem → médias** (falta de ajuste, 3 gl): $p$ = 0,794. A quadrática não deixa estrutura sistemática para trás. Esses 3 gl são exatamente $V_LA_Q + V_QA_L + V_QA_Q$ da decomposição da Seção \@ref(energia-corte-3k): SQ 1,772 contra 1,772 $\times 10^{-4}$ lá.

#### O modelo de segunda ordem: saída completa


``` r
summary(modelo_rsm_cod)
```

```
## 
## Call:
## lm(formula = energia ~ z1 + z2 + I(z1^2) + I(z2^2) + z1:z2, data = energia)
## 
## Residuals:
##       Min        1Q    Median        3Q       Max 
## -0.030569 -0.005580 -0.001194  0.006868  0.024431 
## 
## Coefficients:
##              Estimate Std. Error t value Pr(>|t|)    
## (Intercept)  0.046861   0.004728   9.912 5.62e-11 ***
## z1           0.001333   0.002589   0.515  0.61039    
## z2          -0.026875   0.002589 -10.379 1.91e-11 ***
## I(z1^2)     -0.006667   0.004485  -1.486  0.14760    
## I(z2^2)      0.016208   0.004485   3.614  0.00109 ** 
## z1:z2       -0.003375   0.003171  -1.064  0.29573    
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Residual standard error: 0.01269 on 30 degrees of freedom
## Multiple R-squared:  0.8057,	Adjusted R-squared:  0.7733 
## F-statistic: 24.88 on 5 and 30 DF,  p-value: 7.749e-10
```



#### Lendo cada coeficiente (unidades codificadas)

- **Intercepto** 0,0469: energia prevista no centro (3,4 m/s; 40°).
- **$z_2$ (ângulo)** -0,0269, $p$ < 0,001: subir o ângulo de 40° para 60° (uma meia-amplitude) **reduz** a energia em cerca de 0,0269 — o efeito dominante.
- **$z_2^2$** 0,0162, $p$ = 0,001: curvatura **positiva** no ângulo — a queda desacelera e a curva tende a um mínimo.
- **$z_1$ e $z_1^2$ (velocidade)**: 0,0013 ($p$ = 0,610) e -0,0067 ($p$ = 0,148): pequenos; a curvatura na velocidade, se existir, é **negativa**.
- **$z_1z_2$** -0,0034 ($p$ = 0,296): pouca interação.
- $R^2 =$ 0,806 e $R^2$ ajustado 0,773; desvio-padrão residual 0,0127.

Curvatura de sinais **opostos** nas duas direções ($z_1^2 < 0$, $z_2^2 > 0$) já anuncia o que a análise canônica vai confirmar: uma **sela**.

#### Diagnóstico dos resíduos

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-energia-resid-1.png" alt="Diagnóstico dos resíduos do modelo de segunda ordem da energia de corte: resíduos padronizados contra ajustados (cor = ângulo) e gráfico quantil-quantil normal." width="100%" />
<p class="caption">(\#fig:c6-energia-resid)Diagnóstico dos resíduos do modelo de segunda ordem da energia de corte: resíduos padronizados contra ajustados (cor = ângulo) e gráfico quantil-quantil normal.</p>
</div>



- **Esquerda:** a dispersão cresce com o valor ajustado — os resíduos do ângulo 20° (energias maiores) variam mais: variância 3,26 contra 0,65 $\times10^{-4}$ em 60°. Heterocedasticidade moderada: os testes $t$ ficam aproximados; um log da energia seria a correção natural (Cap. 3).
- **Direita:** caudas próximas da normal. Nada que mude a forma da superfície, mas os $p$-valores devem ser lidos com essa ressalva.

#### Análise canônica da energia de corte


``` r
b_e <- cf[c("z1", "z2")]
B_e <- matrix(c(cf["I(z1^2)"], cf["z1:z2"] / 2, cf["z1:z2"] / 2, cf["I(z2^2)"]), 2)
xs_e <- -0.5 * solve(B_e, b_e)
ys_e <- cf[1] + 0.5 * sum(xs_e * b_e)
eig_e <- eigen(B_e)
list(x_s = xs_e, natural = c(V = c_v + s_v * xs_e[1], angulo = c_a + s_a * xs_e[2]),
     y_s = unname(ys_e), lambda = eig_e$values, V = eig_e$vectors)
```

```
## $x_s
## [1] -0.1070323  0.8179054
## 
## $natural
##         V    angulo 
##  3.282264 56.358108 
## 
## $y_s
## [1] 0.03579915
## 
## $lambda
## [1]  0.016332151 -0.006790484
## 
## $V
##             [,1]        [,2]
## [1,] -0.07317662 -0.99731900
## [2,]  0.99731900 -0.07317662
```

- $\lambda_1 =$ 0,0163 $> 0$ e $\lambda_2 =$ -0,0068 $< 0$: **sela**. O ponto estacionário ($V \approx$ 3,28 m/s, ângulo $\approx$ 56,4°) não é mínimo nem máximo.
- O 1º autovetor é quase o eixo do **ângulo** (energia **sobe** ao se afastar de $\mathbf{x}_s$ nessa direção); o 2º, quase o da **velocidade** (energia **desce**). $|\lambda_1/\lambda_2| \approx$ 2,4: a curvatura no ângulo domina.

#### Curvas de nível, ponto estacionário e direção de descida

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/c6-contorno-otimo-1.png" alt="Curvas de nível da energia de corte prevista pelo modelo de segunda ordem, com o ponto estacionário (sela, X vermelho), o mínimo dentro da região (círculo azul) e a direção de máxima descida (seta)." width="84%" />
<p class="caption">(\#fig:c6-contorno-otimo)Curvas de nível da energia de corte prevista pelo modelo de segunda ordem, com o ponto estacionário (sela, X vermelho), o mínimo dentro da região (círculo azul) e a direção de máxima descida (seta).</p>
</div>

A seta parte do centro na direção $-\mathbf{b}$ (codificada): quase só **aumentar o ângulo**. As curvas de nível se abrem em "X" em torno do ponto vermelho — a assinatura da sela.

#### A superfície da energia de corte: gire

<div class="figure" style="text-align: center">

```{=html}
<div id="htmlwidget-bc7670045edab65e3bc4" style="width:80%;height:400px;" class="plotly html-widget"></div>
<script type="application/json" data-for="htmlwidget-bc7670045edab65e3bc4">{"x":{"visdat":{"1be1b47b29c98":["function () ","plotlyVisDat"]},"cur_data":"1be1b47b29c98","attrs":{"1be1b47b29c98":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"z":[[0.078569444444444428,0.079477125794433487,0.080349742493973253,0.081187294543063768,0.081989781941705017,0.082757204689896974,0.083489562787639707,0.084186856234933133,0.084849085031777335,0.085476249178172245,0.086068348674117889,0.086625383519614269,0.087147353714661382,0.087634259259259245,0.088086100153407842,0.088502876397107147,0.0888845879903572,0.089231234933157974,0.089542817225509524,0.089819334867411796,0.090060787858864774,0.090267176199868501,0.090438499890422949,0.090574758930528132,0.090675953320184077,0.090742083059390743,0.090773148148148144,0.090769148586456266,0.090730084374315123,0.090655955511724742,0.090546761998685055,0.090402503835196144,0.090223181021257939,0.09000879355687047,0.089759341442033735,0.08947482467674775,0.089155243261012498,0.088800597194827968,0.088410886478194173,0.087986111111111112],[0.075744548542625467,0.076643354152969537,0.077507095112864341,0.07833577142230988,0.079129383081306154,0.079887930089853162,0.080611412447950906,0.08129983015559937,0.081953183212798597,0.082571471619548531,0.083154695375849214,0.083702854481700631,0.084215948937102769,0.084693978742055656,0.085136943896559278,0.08554484440061362,0.085917680254218712,0.086255451457374524,0.086558158010081085,0.086825799912338381,0.087058377164146383,0.087255889765505135,0.087418337716414621,0.087545721016874842,0.087638039666885797,0.087695293666447502,0.087717483015559927,0.087704607714223073,0.087656667762436982,0.087573663160201612,0.087455593907516962,0.087302460004383076,0.087114261450799896,0.086890998246767465,0.086632670392285768,0.086339277887354807,0.08601082073197458,0.085647298926145074,0.085248712469866317,0.084815061363138294],[0.07300490357221126,0.073894833442910368,0.074749698663160183,0.075569499232960746,0.076354235152312072,0.077103906421214105,0.077818513039666887,0.078498055007670375,0.079142532325224613,0.079751944992329599,0.080326293008985306,0.080865576375191747,0.081369795090948924,0.081838949156256835,0.082273038571115467,0.082672063335524862,0.083036023449484977,0.083364918912995828,0.083658749726057413,0.083917515888669719,0.084141217400832774,0.084329854262546564,0.084483426473811074,0.084601934034626333,0.084685376944992313,0.084733755204909028,0.084747068814376506,0.084725317773394676,0.084668502081963623,0.084576621740083277,0.084449676747753652,0.084287667104974789,0.084090592811746648,0.083858453868069241,0.083591250273942583,0.083288982029366646,0.082951649134341443,0.082579251588866961,0.082171789392943242,0.081729262546570258],[0.070350509533201835,0.071231563664255967,0.07207755314486082,0.072888477975016422,0.073664338154722758,0.074405133683979829,0.075110864562787621,0.075781530791146148,0.076417132369055438,0.077017669296515434,0.077583141573526165,0.078113549200087645,0.078608892176199846,0.079069170501862795,0.079494384177076466,0.079884533201840871,0.080239617576156025,0.0805596373000219,0.080844592373438509,0.081094482796405867,0.081309308568923946,0.08148906969099276,0.081633766162612295,0.081743397983782579,0.081817965154503597,0.081857467674775364,0.081861905544597838,0.081831278763971046,0.081765587332895018,0.08166483125136971,0.081529010519395109,0.081358125136971285,0.081152175104098168,0.080911160420775799,0.080635081087004151,0.080323937102783252,0.079977728468113088,0.079596455182993645,0.079180117247424936,0.078728714661406976],[0.067781366425597192,0.068653544817006362,0.069490658557966239,0.070292707648476865,0.07105969208853824,0.071791611878150322,0.072488467017313166,0.073150257506026717,0.073776983344291031,0.074368644532106065,0.074925241069471835,0.075446772956388325,0.075933240192855564,0.076384642778873538,0.076800980714442232,0.077182253999561676,0.077528462634231854,0.077839606618452753,0.078115685952224415,0.078356700635546783,0.078562650668419887,0.078733536050843739,0.078869356782818298,0.078970112864343606,0.079035804295419676,0.079066431076046453,0.079061993206223979,0.079022490685952212,0.078947923515231194,0.078838291694060925,0.078693595222441362,0.078513834100372548,0.078299008327854483,0.078049117904887139,0.077764162831470515,0.077444143107604654,0.077089058733289501,0.076698909708525081,0.076273696033311425,0.075813417707648476],[0.065297474249397316,0.066160776901161511,0.06698901490247644,0.067782188253342104,0.068540296953758476,0.069263341003725609,0.069951320403243478,0.070604235152312067,0.071222085250931405,0.071804870699101464,0.072352591496822258,0.072865247644093786,0.07334283914091605,0.073785365987289062,0.074192828183212794,0.074565225728687262,0.074902558623712451,0.075204826868288388,0.075472030462415074,0.075704169406092495,0.075901243699320622,0.076063253342099499,0.076190198334429082,0.076282078676309428,0.076338894367740509,0.076360645408722339,0.076347331799254875,0.076298953539338146,0.076215510628972152,0.076097003068156921,0.075943430856892383,0.075754793995178621,0.075531092483015552,0.075272326320403246,0.074978495507341647,0.074649600043830824,0.074285639929870709,0.073886615165461328,0.073452525750602668,0.072983371685294771],[0.062898833004602236,0.063753259916721455,0.064572622178391409,0.065356919789612083,0.066106152750383493,0.066820321060705665,0.067499424720578571,0.068143463730002185,0.068752438088976547,0.069326347797501631,0.069865192855577463,0.070368973263204015,0.070837689020381317,0.071271340127109353,0.071669926583388111,0.072033448389217603,0.072361905544597843,0.072655298049528805,0.072913625904010529,0.07313688910804296,0.073325087661626112,0.073478221564760013,0.073596290817444648,0.073679295419680019,0.073727235371466138,0.073740110672802978,0.073717921323690552,0.073660667324128848,0.073568348674117906,0.073440965373657685,0.073278517422748185,0.073081004821389434,0.072848427569581403,0.072580785667324121,0.072278079114617574,0.071940307911461776,0.071567472057856685,0.071159571553802314,0.070716606399298693,0.070238576594345833],[0.060585442691211917,0.06143099386368616,0.062241480385711145,0.063016902257286858,0.063757259478413306,0.064462552049090502,0.065132779969318433,0.065767943239097071,0.066368041858426458,0.066933075827306593,0.067463045145737435,0.067957949813719026,0.068417789831251366,0.068842565198334427,0.069232275914968208,0.069586921981152738,0.069906503396888003,0.070191020162173989,0.070440472277010738,0.070654859741398193,0.070834182555336397,0.070978440718825336,0.071087634231864982,0.071161763094455377,0.071200827306596534,0.071204826868288398,0.071173761779531011,0.071107632040324331,0.071006437650668414,0.070870178610563231,0.070698854920008755,0.070492466579005042,0.07025101358755205,0.069974495945649792,0.069662913653298256,0.069316266710497496,0.068934555117247429,0.068517778873548096,0.068065937979399513,0.067579032434801678],[0.058357303309226387,0.059193978742055654,0.059995589524435677,0.060762135656366421,0.061493617137847893,0.062190033968880107,0.062851386149463062,0.063477673679596738,0.064068896559281163,0.064625054788516323,0.06514614836730219,0.065632177295638819,0.066083141573526183,0.066499041200964254,0.066879876177953088,0.067225646504492642,0.067536352180582945,0.067811993206223969,0.068052569581415728,0.068258081306158222,0.06842852838045145,0.0685639108042954,0.068664228577690098,0.068729481700635531,0.068759670173131685,0.068754793995178601,0.068714853166776238,0.068639847687924596,0.068529777558623703,0.068384642778873544,0.068204443348674107,0.067989179268025418,0.067738850536927464,0.067453457155380217,0.067132999123383733,0.066777476440937969,0.066386889108042954,0.065961237124698674,0.065500520490905101,0.06500473920666229],[0.056214414858645624,0.05704221455182993,0.057834949594564984,0.058592619986850746,0.059315225728687256,0.0600027668200745,0.060655243261012494,0.061272655051501194,0.061855002191540644,0.062402284681130835,0.06291450252027174,0.063391655708963393,0.063833744247205781,0.064240768134998891,0.064612727372342749,0.064949621959237341,0.065251451895682669,0.065518217181678717,0.065749917817225501,0.065946553802323032,0.066108125136971285,0.066234631821170273,0.066326073854920009,0.066382451238220466,0.066403763971071658,0.066390012053473585,0.06634119548542626,0.066257314266929643,0.066138368397983774,0.06598435787858864,0.06579528270874424,0.065571142888450576,0.065311938417707646,0.065017669296515451,0.064688335524873977,0.064323937102783266,0.063924474030243261,0.063489946307253992,0.063020353933815471,0.062515696909927684],[0.054156777339469643,0.054975701293008973,0.055759560596099052,0.056508355248739858,0.057222085250931393,0.057900750602673669,0.05854435130396668,0.059152887354810418,0.059726358755204906,0.060264765505150114,0.060768107604646043,0.061236385053692735,0.061669597852290148,0.062067746000438288,0.062430829498137191,0.062758848345386795,0.06305180254218716,0.063309692088538233,0.063532516984440041,0.063720277229892611,0.063872972824895888,0.063990603769449914,0.064073170063554674,0.064120671707210156,0.064133108700416386,0.064110481043173351,0.06405278873548105,0.063960031777339457,0.063832210168748627,0.063669323909708517,0.063471373000219142,0.063238357440280515,0.06297027722989261,0.062667132369055439,0.06232892285776901,0.061955648696033309,0.06154730988384835,0.061103906421214119,0.060625438308130615,0.060111905544597867],[0.052184390751698444,0.052994438965592805,0.053769422529037908,0.054509341442033739,0.055214195704580311,0.055883985316677612,0.056518710278325661,0.057118370589524431,0.057682966250273936,0.058212497260574182,0.058706963620425143,0.059166365329826859,0.059590702388779303,0.059979974797282475,0.060334182555336388,0.060653325662941036,0.060937404120096426,0.06118641792680253,0.061400367083059383,0.061579251588866964,0.061723071444225279,0.061831826649134329,0.061905517203594121,0.061944143107604634,0.061947704361165888,0.061916200964277884,0.061849632916940608,0.06174800021915406,0.061611302870918247,0.061439540872233175,0.061232714223098832,0.06099082292351523,0.060713866973482356,0.060401846373000216,0.060054761122068812,0.059672611220688149,0.059255396668858214,0.058803117466579007,0.058315773613850541,0.057793365110672811],[0.050297255095332005,0.051098427569581405,0.051864535393381539,0.052595578566732401,0.053291557089633998,0.05395247096208633,0.05457832018408941,0.055169104755643204,0.05572482467674774,0.056245479947403018,0.05673107056760901,0.05718159653736575,0.057597057856673232,0.057977454525531429,0.058322786543940373,0.058633053911900053,0.058908256629410467,0.059148394696471603,0.059353468113083487,0.059523476879246098,0.059658420994959438,0.059758300460223519,0.059823115275038342,0.059852865439403886,0.059847550953320165,0.059807171816787193,0.059731728029804948,0.059621219592373424,0.059475646504492649,0.059295008766162602,0.059079306377383289,0.058828539338154719,0.058542707648476876,0.058221811308349761,0.057865850317773387,0.057474824676747756,0.057048734385272845,0.056587579443348676,0.056091359850975235,0.055560075608152529],[0.048495370370370369,0.049287667104974793,0.050044899189129952,0.050767066622835845,0.051454169406092473,0.052106207538899836,0.052723181021257948,0.053305089853166773,0.053851934034626341,0.054363713565636643,0.054840428446197666,0.055282078676309437,0.055688664255971944,0.056060185185185171,0.056396641463949147,0.056698033092263851,0.056964360070129297,0.057195622397545463,0.057391820074512372,0.057552953101030015,0.057679021477098393,0.057770025202717505,0.057825964277887353,0.057846838702607928,0.057832648476879238,0.05778339360070129,0.057699074074074076,0.057579689896997584,0.057425241069471833,0.057235727591496817,0.057011149463072536,0.056751506684198989,0.056456799254876178,0.056127027175104094,0.055762190444882752,0.055362289064212152,0.054927323033092272,0.054457292351523127,0.053952197019504718,0.05341203703703705],[0.046778736576813487,0.047562157571772949,0.048310513916283132,0.049023805610344057,0.049702032653955723,0.050345195047118103,0.050953292789831246,0.051526325882095103,0.052064294323909695,0.052567198115275035,0.053035037256191089,0.053467811746657878,0.053865521586675423,0.054228166776243682,0.054555747315362682,0.054848263204032424,0.055105714442252894,0.055328101030024085,0.055515422967346031,0.055667680254218699,0.055784872890642101,0.055867000876616252,0.055914064212141124,0.055926062897216723,0.055902996931843071,0.055844866316020148,0.055751671049747972,0.055623411133026511,0.055460086565855785,0.0552616973482358,0.05502824348016655,0.054759724961648028,0.054456141792680254,0.054117493973263202,0.053743781503396877,0.053335004383081308,0.052891162612316453,0.05241225619110234,0.051898285119438968,0.051349249397326324],[0.045147353714661401,0.045921898969975887,0.046661379574841108,0.047365795529257057,0.048035146833223748,0.048669433486741166,0.049268655489809333,0.049832812842428222,0.050361905544597844,0.050855933596318209,0.051314896997589288,0.051738795748411122,0.052127629848783691,0.052481399298706974,0.052800104098181012,0.053083744247205772,0.05333231974578128,0.053545830593907509,0.053724276791584473,0.053867658338812179,0.053975975235590605,0.05404922748191978,0.054087415077799683,0.054090538023230321,0.054058596318211694,0.053991589962743801,0.05388951895682665,0.053752383300460213,0.053580182993644525,0.053372918036379571,0.053130588428665346,0.052853194170501862,0.052540735261889106,0.052193211702827084,0.051810623493315798,0.051392970633355253,0.050940253122945436,0.050452470962086347,0.049929624150778,0.049371712689020394],[0.043601221783914089,0.0443668912995836,0.045097496164803845,0.045793036379574832,0.046453511943896547,0.047078922857768997,0.047669269121192195,0.048224550734166108,0.048744767696690769,0.049229920008766158,0.049680007670392268,0.050095030681569133,0.050474989042296727,0.050819882752575041,0.051129711812404111,0.051404476221783901,0.051644175980714434,0.051848811089195694,0.052018381547227689,0.052152887354810419,0.052252328511943884,0.052316705018628083,0.052346016874863018,0.052340264080648687,0.052299446635985083,0.052223564540872222,0.052112617795310102,0.051966606399298697,0.051785530352838033,0.051569389655928111,0.051318184308568916,0.051031914310760457,0.050710579662502739,0.050354180363795742,0.049962716414639487,0.049536187815033973,0.049074594564979181,0.04857793666447513,0.048046214113521807,0.047479426912119226],[0.042140340784571538,0.042897134560596087,0.04361886368617137,0.044305528161297375,0.044957127985974121,0.045573663160201602,0.046155133683979832,0.046701539557308776,0.047212880780188461,0.047689157352618881,0.048130369274600023,0.048536516546131912,0.048907599167214537,0.049243617137847882,0.049544570458031977,0.049810459127766805,0.050041283147052369,0.050237042515888654,0.05039773723427568,0.050523367302213441,0.05061393271970193,0.050669433486741161,0.050689869603331127,0.05067524106947182,0.050625547885163248,0.050540790050405425,0.05042096756519833,0.050266080429541955,0.050076128643436323,0.049851112206881425,0.049591031119877262,0.049295885382423833,0.04896567499452114,0.048600399956169174,0.04820006026736795,0.047764655928117468,0.047294186938417707,0.04678865329826868,0.046248055007670388,0.045672392066622831],[0.04076471071663379,0.041512628753013363,0.042225482138943671,0.042903270874424713,0.043545994959456491,0.044153654394038996,0.04472624917817225,0.045263779311856225,0.045766244795090942,0.046233645627876394,0.046665981810212566,0.047063253342099487,0.047425460223537143,0.047752602454525513,0.048044680035064638,0.048301692965154491,0.048523641244795086,0.048710524873986402,0.04886234385272846,0.048979098181021252,0.049060787858864766,0.049107412886259028,0.049118973263204024,0.049095468989699749,0.049036900065746208,0.04894326649134341,0.048814568266491346,0.048650805391189995,0.048451977865439394,0.048218085689239527,0.047949128862590396,0.047645107385491998,0.047306021257944336,0.046931870479947402,0.046522655051501202,0.046078374972605744,0.045599030243261014,0.045084620863467019,0.044535146833223759,0.04395060815253124],[0.039474331580100795,0.040213373876835407,0.040917351523120753,0.041586264518956813,0.042220112864343622,0.042818896559281158,0.043382615603769444,0.04391126999780845,0.044404859741398191,0.044863384834538673,0.045286845277229877,0.045675241069471822,0.04602857221126451,0.046346838702607911,0.046630040543502067,0.046878177733946952,0.047091250273942571,0.047269258163488918,0.047412201402586007,0.047520079991233824,0.047592893929432376,0.047630643217181662,0.04763332785448169,0.047600947841332446,0.04753350317773393,0.047430993863686162,0.047293419899189129,0.04712078128424281,0.04691307801884724,0.046670310103002398,0.046392477536708297,0.046079580319964931,0.045731618452772294,0.04534859193513039,0.044930500767039222,0.044477344948498795,0.043989124479509097,0.043465839360070126,0.042907489590181896,0.042314075169844402],[0.038269203374972603,0.038999369932062232,0.039694471838702595,0.040354509094893701,0.040979481700635534,0.041569389655928102,0.042124232960771418,0.042644011615165449,0.043128725619110228,0.043578374972605735,0.043992959675651963,0.044372479728248947,0.044716935130396658,0.045026325882095097,0.045300651983344278,0.045539913434144187,0.045744110234494845,0.045913242384396216,0.046047309883848329,0.046146312732851184,0.04621025093140476,0.046239124479509085,0.046232933377164137,0.046191677624369917,0.046115357221126439,0.046003972167433696,0.045857522463291688,0.045676008108700407,0.045459429103659861,0.045207785448170057,0.044921077142230981,0.044599304185842639,0.044242466579005039,0.043850564321718161,0.043423597413982024,0.042961565855796628,0.042464469647161954,0.041932308788078021,0.041365083278544816,0.040762793118562353],[0.037149326101249172,0.037870616918693832,0.038556843085689227,0.039208004602235356,0.039824101468332221,0.040405133683979827,0.040951101249178168,0.04146200416392723,0.041937842428227033,0.042378616042077571,0.042784325005478831,0.043154969318430839,0.043490548980933581,0.043791063992987052,0.044056514354591264,0.044286900065746204,0.044482221126451886,0.044642477536708289,0.044767669296515433,0.044857796405873313,0.044912858864781927,0.044932856673241275,0.044917789831251359,0.044867658338812171,0.044782462195923717,0.044662201402586005,0.044506875958799028,0.044316485864562778,0.044091031119877264,0.043830511724742484,0.043534927679158439,0.043204278983125129,0.042838565636642553,0.042437787639710706,0.042001944992329593,0.041531037694499236,0.041025065746219593,0.040484029147490684,0.03990792789831251,0.039296761998685079],[0.036114699758930509,0.036827114836730207,0.03750446526408064,0.038146751040981794,0.03875397216743369,0.03932612864343632,0.039863220468989685,0.040365247644093778,0.040832210168748613,0.041264108042954183,0.041660941266710473,0.042022709840017512,0.042349413762875286,0.042641053035283781,0.042897627657243025,0.043119137628752989,0.043305582949813702,0.043456963620425136,0.043573279640587312,0.043654531010300222,0.043700717729563861,0.043711839798378241,0.043687897216743356,0.043628889984659198,0.043534818102125776,0.043405681569143088,0.043241480385711142,0.043042214551829917,0.042807884067499434,0.042538488932719686,0.042234029147490672,0.041894504711812393,0.041519915625684849,0.041110261889108032,0.040665543502081944,0.040185760464606611,0.039670912776681999,0.039121000438308122,0.03853602344948498,0.037915981810212572],[0.035165324348016648,0.035868863686171371,0.036537338373876828,0.037170748411133013,0.03776909379793994,0.038332374534297602,0.038860590620205998,0.039353742055665122,0.039811828840674982,0.040234850975235582,0.040622808459346904,0.040975701293008968,0.041293529476221773,0.041576293008985299,0.041823991891299567,0.042036626123164569,0.042214195704580314,0.042356700635546772,0.042464140916063979,0.042536516546131921,0.042573827525750584,0.042576073854919995,0.042543255533640141,0.042475372561911008,0.042372424939732617,0.042234412667104967,0.042061335744028046,0.041853194170501852,0.0416099879465264,0.041331717072101676,0.041018381547227693,0.040669981371904446,0.040286516546131926,0.039867987069910141,0.039414392943239084,0.038925734166118782,0.038402010738549201,0.037843222660530348,0.037249369932062237,0.036620452553144868],[0.034301199868507548,0.034995863467017295,0.035655462415077777,0.036279996712689,0.036869466359850951,0.037423871356563644,0.037943211702827072,0.03842748739864122,0.038876698444006118,0.039290844838921743,0.039669926583388096,0.040013943677405191,0.04032289612097302,0.040596783914091578,0.040835607056760877,0.041039365548980911,0.041208059390751679,0.041341688582073169,0.041440253122945407,0.041503753013368373,0.041532188253342074,0.04152555884286651,0.041483864781941687,0.041407106070567586,0.041295282708744219,0.0411483946964716,0.04096644203374971,0.040749424720578548,0.04049734275695812,0.040210196142888427,0.039887984878369476,0.039530708963401252,0.039138368397983771,0.03871096318211701,0.038248493315800984,0.037750958799035714,0.037218359631821157,0.036650695814157343,0.036047967346044256,0.035410174227481911],[0.033522326320403237,0.034208114179268015,0.034858837387683528,0.035474495945649775,0.036055089853166758,0.036600619110234482,0.037111083716852941,0.037586483673022121,0.038026818978742043,0.038432089634012699,0.038802295638834076,0.039137436993206209,0.03943751369712907,0.039702525750602652,0.039932473153626982,0.04012735590620204,0.04028717400832784,0.040411927460004368,0.040501616261231631,0.040556240412009628,0.040575799912338353,0.04056029476221782,0.040509724961648022,0.040424090510628959,0.040303391409160623,0.040147627657243029,0.03995679925487617,0.039730906202060032,0.039469948498794635,0.039173926145079981,0.038842839140916054,0.038476687486302862,0.038075471181240404,0.037639190225728675,0.03716784461976768,0.036661434363357441,0.036119959456497916,0.035543419899189126,0.03493181569143107,0.034285146833223756],[0.032828703703703686,0.033505615822923503,0.034147463291694047,0.034754246110015326,0.03532596427788734,0.035862617795310088,0.036364206662283578,0.036830730878807783,0.037262190444882735,0.037658585360508423,0.038019915625684832,0.038346181240411989,0.038637382204689881,0.038893518518518494,0.039114590181897856,0.039300597194827952,0.039451539557308769,0.039567417269340321,0.039648230330922622,0.039693978742055644,0.039704662502739393,0.039680281612973899,0.039620836072759125,0.039526325882095086,0.039396751040981795,0.039232111549419225,0.039032407407407405,0.038797638614946291,0.038527805172035925,0.038222907078676295,0.037882944334867399,0.037507916940609239,0.037097824895901813,0.036652668200745121,0.036172446855139144,0.035657160859083936,0.035106810212579435,0.034521394915625669,0.033900914968222652,0.03324537037037037],[0.032220332018408925,0.032888368397983765,0.033521340127109348,0.034119247205785644,0.034682089634012689,0.035209867411790469,0.035702580539118983,0.036160229015998226,0.03658281284242821,0.036970332018408922,0.037322786543940362,0.03764017641902255,0.037922501643655467,0.038169762217839111,0.038381958141573504,0.038559089414858617,0.03870115603769448,0.038808158010081063,0.038880095332018381,0.038916968003506441,0.038918776024545229,0.038885519395134759,0.038817198115275016,0.038713812184966008,0.038575361604207735,0.038401846373000197,0.0381932664913434,0.037949621959237324,0.037670912776681983,0.037357138943677384,0.03700830046022352,0.036624397326320383,0.036205429541967989,0.035751397107166322,0.035262300021915383,0.034738138286215199,0.034178911900065737,0.033584620863467002,0.032955265176419009,0.032290844838921758],[0.031697211264518937,0.032356371904448809,0.032980467893929416,0.033569499232960757,0.034123465921542827,0.034642367959675638,0.035126205347359184,0.03557497808459345,0.035988686171378466,0.036367329607714209,0.03671090839360068,0.037019422529037893,0.037292872014025848,0.037531256848564516,0.03773457703265394,0.037902832566294085,0.038036023449484972,0.038134149682226587,0.038197211264518936,0.038225208196362027,0.03821814047775584,0.0381760081087004,0.038098811089195689,0.037986549419241712,0.037839223098838463,0.037656832127985956,0.037439376506684191,0.03718685623493314,0.036899271312732837,0.036576621740083262,0.036218907516984429,0.035826128643436324,0.03539828511943896,0.034935376944992318,0.03443740412009641,0.033904366644751258,0.033336264518956819,0.032733097742713123,0.032094866316020154,0.031421570238877927],[0.031259341442033732,0.031909626342318635,0.032524846592154266,0.033105002191540625,0.033650093140477733,0.034160119438965575,0.034635081087004152,0.03507497808459345,0.035479810431733483,0.035849578128424264,0.036184281174665767,0.036483919570458004,0.03674849331580099,0.036978002410694689,0.037172446855139131,0.037331826649134321,0.037456141792680232,0.037545392285776871,0.037599578128424259,0.037618699320622367,0.037602755862371218,0.03755174775367081,0.037465674994521123,0.03734453758492217,0.03718833552487396,0.036997068814376484,0.03677073745342975,0.03650934144203373,0.036212880780188444,0.035881355467893908,0.035514765505150106,0.035113110891957025,0.034676391628314693,0.034204607714223081,0.033697759149682205,0.033155845934692084,0.03257886806925267,0.031966825553363998,0.031319718387026067,0.030637546570238868],[0.030906722550953301,0.031548131711593236,0.032154476221783898,0.032725756081525295,0.033261971290817427,0.033763121849660301,0.034229207758053902,0.034660229015998224,0.035056185623493295,0.035417077580539094,0.035742904887135635,0.036033667543282903,0.036289365548980913,0.036509998904229651,0.036695567609029124,0.036846071663379332,0.036961511067280281,0.037041885820731951,0.037087195923734363,0.03709744137628751,0.037072622178391385,0.037012738330046001,0.036917789831251352,0.036787776682007431,0.036622698882314245,0.0364225564321718,0.03618734933158009,0.035917077580539102,0.035611741179048854,0.035271340127109342,0.034895874424720565,0.034485344071882522,0.034039749068595214,0.033559089414858627,0.033043365110672789,0.032492576156037685,0.031906722550953309,0.031285804295419668,0.030629821389436766,0.029938773833004591],[0.030639354591277652,0.031271888012272611,0.031869356782818305,0.032431760902914733,0.032959100372561889,0.033451375191759794,0.03390858536050842,0.03433073087880778,0.034717811746657883,0.03506982796405872,0.035386779531010278,0.035668666447512577,0.035915488713565619,0.036127246329169381,0.036303939294323885,0.036445567609029131,0.036552131273285104,0.036623630287091799,0.036660064650449242,0.03666143436335742,0.036627739425816319,0.036558979837825967,0.036455155599386349,0.036316266710497452,0.036142313171159304,0.035933294981371884,0.035689212141135206,0.035410064650449241,0.035095852509314025,0.034746575717729551,0.034362234275695798,0.03394282818321278,0.033488357440280503,0.032998822046898954,0.03247422200306814,0.031914557308788068,0.031319827964058723,0.03069003396888011,0.030025175323252235,0.029325252027175099],[0.030457237563006771,0.031080895244356765,0.031669488275257486,0.032223016655708946,0.032741480385711133,0.033224879465264062,0.033673213894367719,0.034086483673022118,0.034464688801227238,0.034807829278983106,0.035115905106289695,0.035388916283147026,0.035626862809555099,0.035829744685513885,0.035997561911023428,0.036130314486083691,0.036228002410694696,0.036290625684856428,0.036318184308568903,0.036310678281832105,0.036268107604646042,0.036190472277010714,0.036077772298926128,0.035930007670392256,0.035747178391409139,0.03552928446197675,0.035276325882095096,0.034988302651764169,0.034665214770983985,0.034307062239754528,0.033913845058075813,0.033485563225947826,0.033022216743370573,0.032523805610344049,0.031990329826868266,0.031421789392943225,0.030818184308568915,0.030179514573745327,0.029505780188472486,0.028796981152750374],[0.030360371466140675,0.030975153407845693,0.031554870699101449,0.032099523339907933,0.032609111330265152,0.033083634670173112,0.033523093359631807,0.033927487398641223,0.034296816787201381,0.034631081525312274,0.034930281612973894,0.035194417050186257,0.035423487836949354,0.035617493973263178,0.035776435459127745,0.035900312294543039,0.035989124479509069,0.036042872014025833,0.036061554898093338,0.036045173131711572,0.035993726714880533,0.035907215647600237,0.035785639929870681,0.03562899956169184,0.035437294543063748,0.03521052487398639,0.034948690554459767,0.034651791584483872,0.034319827964058712,0.033952799693184287,0.033550706771860596,0.033113549200087647,0.032641326977865426,0.032134040105193933,0.031591688582073174,0.031014272408503161,0.030401791584483882,0.029754246110015328,0.029071635985097512,0.028353961209730428],[0.030348756300679357,0.030954662502739407,0.031525504054350194,0.032061280955511702,0.032561993206223952,0.033027640806486944,0.03345822375630067,0.033853742055665111,0.0342141957045803,0.034539584703046224,0.034829909051062875,0.035085168748630262,0.03530536379574839,0.035490494192417246,0.035640559938636837,0.03575556103440717,0.03583549747972823,0.035880369274600026,0.035890176419022549,0.03586491891299582,0.035804596756519813,0.035709209949594534,0.03557875849222001,0.0354132423843962,0.035212661626123139,0.034977016217400805,0.034706306158229214,0.034400531448608343,0.034059692088538214,0.033683788078018827,0.03327281941705016,0.032826786105632236,0.032345688143765046,0.031829525531448591,0.031278298268682864,0.030692006355467882,0.030070649791803624,0.029414228577690108,0.028722742713127317,0.027996192198115267],[0.030422392066622818,0.031019422529037891,0.031581388341003706,0.032108289502520246,0.032600126013587534,0.03305689787420555,0.033478605084374294,0.033865247644093772,0.034216825553363993,0.034533338812184948,0.034814787420556624,0.035061171378479049,0.035272490685952201,0.035448745342976089,0.035589935349550704,0.035696060705676068,0.03576712141135216,0.035803117466578979,0.035804048871356534,0.03576991562568483,0.035700717729563854,0.035596455182993619,0.035457127985974113,0.035282736138505341,0.035073279640587311,0.034828758492220009,0.034549172693403442,0.034234522244137602,0.033884807144422512,0.033500027394258149,0.033080182993644507,0.032625273942581613,0.032135300241069455,0.031610261889108024,0.031050158886697331,0.030454991233837374,0.029824758930528154,0.029159461976769652,0.028459100372561896,0.027723674117904877],[0.03058127876397105,0.031169433486741154,0.031722523559062001,0.032240548980933571,0.032723509752355877,0.033171405873328931,0.033584237343852706,0.033962004163927216,0.034304706333552461,0.034612343852728447,0.034884916721455154,0.035122424939732604,0.035324868507560787,0.035492247424939706,0.035624561691869353,0.035721811308349748,0.035783996274380864,0.035811116589962715,0.0358031722550953,0.035760163269778628,0.035682089634012676,0.035568951347797473,0.035420748411132998,0.035237480824019257,0.035019148586456252,0.034765751698443981,0.034477290159982445,0.034153763971071636,0.033795173131711563,0.033401517641902238,0.032972797501643628,0.032509012710935765,0.032010163269778631,0.031476249178172232,0.030907270436116571,0.030303227043611644,0.029664119000657446,0.028989946307253982,0.028280708963401253,0.027536406969099265],[0.030825416392724059,0.031404695375849202,0.03194890970852507,0.032458059390751672,0.032932144422529008,0.033371164803857087,0.033775120534735893,0.034144011615165434,0.034477838045145703,0.034776599824676721,0.03504029695375846,0.03526892943239094,0.035462497260574155,0.035621000438308098,0.035744438965592783,0.035832812842428195,0.03588612206881435,0.035904366644751232,0.035887546570238849,0.0358356618452772,0.035748712469866287,0.035626698444006108,0.035469619767696664,0.035277476440937941,0.035050268463729974,0.034787995836072734,0.034490658557966222,0.034158256629410452,0.03379079005040541,0.033388258820951103,0.03295066294104753,0.032478002410694699,0.031970277229892596,0.031427487398641214,0.030849632916940584,0.030236713784790686,0.029588730002191525,0.028905681569143082,0.028187568485645392,0.027434390751698425],[0.031154804952881855,0.031725208196362022,0.032260546789392927,0.032760820731974553,0.033226030024106928,0.033656174665790031,0.034051254657023869,0.034411269997808434,0.034736220688143742,0.035026106728029784,0.035280928117466553,0.035500684856454065,0.035685376944992304,0.035835004383081279,0.035949567170720988,0.036029065307911438,0.036073498794652617,0.036082867630944523,0.036057171816787172,0.035996411352180555,0.035900586237124665,0.035769696471619518,0.035603742055665105,0.03540272298926142,0.035166639272408477,0.034895490905106262,0.034589277887354788,0.034248000219154036,0.033871657900504032,0.033460250931404756,0.033013779311856208,0.032532243041858401,0.032015642121411329,0.031463976550514985,0.030877246329169387,0.030255451457374519,0.029598591935130387,0.028906667762436975,0.028179678939294305,0.027417625465702377],[0.031569444444444421,0.032130971948279616,0.032657434801665546,0.03314883300460221,0.033605166557089609,0.034026435459127743,0.034412639710716605,0.034763779311856209,0.035079854262546548,0.035360864562787614,0.035606810212579415,0.035817691211921951,0.035993507560815229,0.036134259259259227,0.036239946307253974,0.036310568704799449,0.036346126451895652,0.03634661954854259,0.036312047994740276,0.036242411790488684,0.036137710935787819,0.035997945430637709,0.035823115275038321,0.035613220468989668,0.035368261012491749,0.035088236905544572,0.034773148148148122,0.034422994740302408,0.034037776682007428,0.033617493973263177,0.033162146614069667,0.032671734604426891,0.032146257944334851,0.031585716633793531,0.030990110672802957,0.030359440061363117,0.029693704799474016,0.028992904887135632,0.028257040324348,0.027486111111111093]],"type":"surface","x":[-1,-0.94871794871794868,-0.89743589743589747,-0.84615384615384615,-0.79487179487179493,-0.74358974358974361,-0.69230769230769229,-0.64102564102564097,-0.58974358974358976,-0.53846153846153855,-0.48717948717948723,-0.4358974358974359,-0.38461538461538458,-0.33333333333333337,-0.28205128205128205,-0.23076923076923084,-0.17948717948717952,-0.12820512820512819,-0.076923076923076983,-0.025641025641025661,0.02564102564102555,0.076923076923076872,0.12820512820512819,0.17948717948717952,0.23076923076923084,0.28205128205128194,0.33333333333333326,0.38461538461538458,0.4358974358974359,0.48717948717948723,0.53846153846153832,0.58974358974358965,0.64102564102564097,0.69230769230769229,0.74358974358974361,0.79487179487179471,0.84615384615384603,0.89743589743589736,0.94871794871794868,1],"y":[-1,-0.94871794871794868,-0.89743589743589747,-0.84615384615384615,-0.79487179487179493,-0.74358974358974361,-0.69230769230769229,-0.64102564102564097,-0.58974358974358976,-0.53846153846153855,-0.48717948717948723,-0.4358974358974359,-0.38461538461538458,-0.33333333333333337,-0.28205128205128205,-0.23076923076923084,-0.17948717948717952,-0.12820512820512819,-0.076923076923076983,-0.025641025641025661,0.02564102564102555,0.076923076923076872,0.12820512820512819,0.17948717948717952,0.23076923076923084,0.28205128205128194,0.33333333333333326,0.38461538461538458,0.4358974358974359,0.48717948717948723,0.53846153846153832,0.58974358974358965,0.64102564102564097,0.69230769230769229,0.74358974358974361,0.79487179487179471,0.84615384615384603,0.89743589743589736,0.94871794871794868,1],"colorscale":"Viridis","opacity":0.90000000000000002,"contours":{"z":{"show":true,"usecolormap":true,"project":{"z":true}}},"colorbar":{"title":"Energia prevista","len":0.59999999999999998},"hovertemplate":"z1 (velocidade) = %{x:.2f}<br>z2 (ângulo) = %{y:.2f}<br>Energia prevista = %{z:.2f}<extra><\/extra>","inherit":true},"1be1b47b29c98.1":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":[1,0,-1,1,0,-1,1,0,-1,1,0,-1,1,0,-1,1,0,-1,1,0,-1,1,0,-1,1,0,-1,1,0,-1,1,0,-1,1,0,-1],"y":[1,1,1,0,0,0,-1,-1,-1,1,1,1,0,0,0,-1,-1,-1,1,1,1,0,0,0,-1,-1,-1,1,1,1,0,0,0,-1,-1,-1],"z":[0.023,0.035000000000000003,0.044999999999999998,0.041000000000000002,0.053999999999999999,0.029999999999999999,0.085999999999999993,0.087999999999999995,0.048000000000000001,0.034000000000000002,0.035000000000000003,0.042000000000000003,0.039,0.047,0.041000000000000002,0.11,0.097000000000000003,0.067000000000000004,0.024,0.021999999999999999,0.028000000000000001,0.042999999999999997,0.051999999999999998,0.036999999999999998,0.078,0.108,0.10299999999999999,0.028000000000000001,0.042999999999999997,0.021999999999999999,0.055,0.034000000000000002,0.035999999999999997,0.067000000000000004,0.076999999999999999,0.097000000000000003],"type":"scatter3d","mode":"markers","name":"Corridas (4 por célula)","marker":{"size":5,"color":"#1f6fb2","line":{"color":"white","width":1}},"inherit":true},"1be1b47b29c98.2":{"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"x":-0.10703229871517422,"y":0.81790537764019455,"z":0.035799152733260863,"type":"scatter3d","mode":"markers","name":"Ponto estacionário (sela)","marker":{"size":5,"color":"#c46a00","line":{"color":"white","width":1}},"inherit":true}},"layout":{"height":400,"margin":{"b":0,"l":0,"t":0,"r":0},"scene":{"xaxis":{"title":"z1 (velocidade)"},"yaxis":{"title":"z2 (ângulo)"},"zaxis":{"title":"Energia prevista"},"camera":{"eye":{"x":1.6000000000000001,"y":-1.6000000000000001,"z":1}}},"legend":{"orientation":"h","y":-0.02,"yanchor":"top"},"hovermode":"closest","showlegend":true},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false,"displaylogo":false},"data":[{"colorbar":{"title":"Energia prevista","ticklen":2,"len":0.59999999999999998,"lenmode":"fraction","y":1,"yanchor":"top"},"colorscale":"Viridis","showscale":true,"z":[[0.078569444444444428,0.079477125794433487,0.080349742493973253,0.081187294543063768,0.081989781941705017,0.082757204689896974,0.083489562787639707,0.084186856234933133,0.084849085031777335,0.085476249178172245,0.086068348674117889,0.086625383519614269,0.087147353714661382,0.087634259259259245,0.088086100153407842,0.088502876397107147,0.0888845879903572,0.089231234933157974,0.089542817225509524,0.089819334867411796,0.090060787858864774,0.090267176199868501,0.090438499890422949,0.090574758930528132,0.090675953320184077,0.090742083059390743,0.090773148148148144,0.090769148586456266,0.090730084374315123,0.090655955511724742,0.090546761998685055,0.090402503835196144,0.090223181021257939,0.09000879355687047,0.089759341442033735,0.08947482467674775,0.089155243261012498,0.088800597194827968,0.088410886478194173,0.087986111111111112],[0.075744548542625467,0.076643354152969537,0.077507095112864341,0.07833577142230988,0.079129383081306154,0.079887930089853162,0.080611412447950906,0.08129983015559937,0.081953183212798597,0.082571471619548531,0.083154695375849214,0.083702854481700631,0.084215948937102769,0.084693978742055656,0.085136943896559278,0.08554484440061362,0.085917680254218712,0.086255451457374524,0.086558158010081085,0.086825799912338381,0.087058377164146383,0.087255889765505135,0.087418337716414621,0.087545721016874842,0.087638039666885797,0.087695293666447502,0.087717483015559927,0.087704607714223073,0.087656667762436982,0.087573663160201612,0.087455593907516962,0.087302460004383076,0.087114261450799896,0.086890998246767465,0.086632670392285768,0.086339277887354807,0.08601082073197458,0.085647298926145074,0.085248712469866317,0.084815061363138294],[0.07300490357221126,0.073894833442910368,0.074749698663160183,0.075569499232960746,0.076354235152312072,0.077103906421214105,0.077818513039666887,0.078498055007670375,0.079142532325224613,0.079751944992329599,0.080326293008985306,0.080865576375191747,0.081369795090948924,0.081838949156256835,0.082273038571115467,0.082672063335524862,0.083036023449484977,0.083364918912995828,0.083658749726057413,0.083917515888669719,0.084141217400832774,0.084329854262546564,0.084483426473811074,0.084601934034626333,0.084685376944992313,0.084733755204909028,0.084747068814376506,0.084725317773394676,0.084668502081963623,0.084576621740083277,0.084449676747753652,0.084287667104974789,0.084090592811746648,0.083858453868069241,0.083591250273942583,0.083288982029366646,0.082951649134341443,0.082579251588866961,0.082171789392943242,0.081729262546570258],[0.070350509533201835,0.071231563664255967,0.07207755314486082,0.072888477975016422,0.073664338154722758,0.074405133683979829,0.075110864562787621,0.075781530791146148,0.076417132369055438,0.077017669296515434,0.077583141573526165,0.078113549200087645,0.078608892176199846,0.079069170501862795,0.079494384177076466,0.079884533201840871,0.080239617576156025,0.0805596373000219,0.080844592373438509,0.081094482796405867,0.081309308568923946,0.08148906969099276,0.081633766162612295,0.081743397983782579,0.081817965154503597,0.081857467674775364,0.081861905544597838,0.081831278763971046,0.081765587332895018,0.08166483125136971,0.081529010519395109,0.081358125136971285,0.081152175104098168,0.080911160420775799,0.080635081087004151,0.080323937102783252,0.079977728468113088,0.079596455182993645,0.079180117247424936,0.078728714661406976],[0.067781366425597192,0.068653544817006362,0.069490658557966239,0.070292707648476865,0.07105969208853824,0.071791611878150322,0.072488467017313166,0.073150257506026717,0.073776983344291031,0.074368644532106065,0.074925241069471835,0.075446772956388325,0.075933240192855564,0.076384642778873538,0.076800980714442232,0.077182253999561676,0.077528462634231854,0.077839606618452753,0.078115685952224415,0.078356700635546783,0.078562650668419887,0.078733536050843739,0.078869356782818298,0.078970112864343606,0.079035804295419676,0.079066431076046453,0.079061993206223979,0.079022490685952212,0.078947923515231194,0.078838291694060925,0.078693595222441362,0.078513834100372548,0.078299008327854483,0.078049117904887139,0.077764162831470515,0.077444143107604654,0.077089058733289501,0.076698909708525081,0.076273696033311425,0.075813417707648476],[0.065297474249397316,0.066160776901161511,0.06698901490247644,0.067782188253342104,0.068540296953758476,0.069263341003725609,0.069951320403243478,0.070604235152312067,0.071222085250931405,0.071804870699101464,0.072352591496822258,0.072865247644093786,0.07334283914091605,0.073785365987289062,0.074192828183212794,0.074565225728687262,0.074902558623712451,0.075204826868288388,0.075472030462415074,0.075704169406092495,0.075901243699320622,0.076063253342099499,0.076190198334429082,0.076282078676309428,0.076338894367740509,0.076360645408722339,0.076347331799254875,0.076298953539338146,0.076215510628972152,0.076097003068156921,0.075943430856892383,0.075754793995178621,0.075531092483015552,0.075272326320403246,0.074978495507341647,0.074649600043830824,0.074285639929870709,0.073886615165461328,0.073452525750602668,0.072983371685294771],[0.062898833004602236,0.063753259916721455,0.064572622178391409,0.065356919789612083,0.066106152750383493,0.066820321060705665,0.067499424720578571,0.068143463730002185,0.068752438088976547,0.069326347797501631,0.069865192855577463,0.070368973263204015,0.070837689020381317,0.071271340127109353,0.071669926583388111,0.072033448389217603,0.072361905544597843,0.072655298049528805,0.072913625904010529,0.07313688910804296,0.073325087661626112,0.073478221564760013,0.073596290817444648,0.073679295419680019,0.073727235371466138,0.073740110672802978,0.073717921323690552,0.073660667324128848,0.073568348674117906,0.073440965373657685,0.073278517422748185,0.073081004821389434,0.072848427569581403,0.072580785667324121,0.072278079114617574,0.071940307911461776,0.071567472057856685,0.071159571553802314,0.070716606399298693,0.070238576594345833],[0.060585442691211917,0.06143099386368616,0.062241480385711145,0.063016902257286858,0.063757259478413306,0.064462552049090502,0.065132779969318433,0.065767943239097071,0.066368041858426458,0.066933075827306593,0.067463045145737435,0.067957949813719026,0.068417789831251366,0.068842565198334427,0.069232275914968208,0.069586921981152738,0.069906503396888003,0.070191020162173989,0.070440472277010738,0.070654859741398193,0.070834182555336397,0.070978440718825336,0.071087634231864982,0.071161763094455377,0.071200827306596534,0.071204826868288398,0.071173761779531011,0.071107632040324331,0.071006437650668414,0.070870178610563231,0.070698854920008755,0.070492466579005042,0.07025101358755205,0.069974495945649792,0.069662913653298256,0.069316266710497496,0.068934555117247429,0.068517778873548096,0.068065937979399513,0.067579032434801678],[0.058357303309226387,0.059193978742055654,0.059995589524435677,0.060762135656366421,0.061493617137847893,0.062190033968880107,0.062851386149463062,0.063477673679596738,0.064068896559281163,0.064625054788516323,0.06514614836730219,0.065632177295638819,0.066083141573526183,0.066499041200964254,0.066879876177953088,0.067225646504492642,0.067536352180582945,0.067811993206223969,0.068052569581415728,0.068258081306158222,0.06842852838045145,0.0685639108042954,0.068664228577690098,0.068729481700635531,0.068759670173131685,0.068754793995178601,0.068714853166776238,0.068639847687924596,0.068529777558623703,0.068384642778873544,0.068204443348674107,0.067989179268025418,0.067738850536927464,0.067453457155380217,0.067132999123383733,0.066777476440937969,0.066386889108042954,0.065961237124698674,0.065500520490905101,0.06500473920666229],[0.056214414858645624,0.05704221455182993,0.057834949594564984,0.058592619986850746,0.059315225728687256,0.0600027668200745,0.060655243261012494,0.061272655051501194,0.061855002191540644,0.062402284681130835,0.06291450252027174,0.063391655708963393,0.063833744247205781,0.064240768134998891,0.064612727372342749,0.064949621959237341,0.065251451895682669,0.065518217181678717,0.065749917817225501,0.065946553802323032,0.066108125136971285,0.066234631821170273,0.066326073854920009,0.066382451238220466,0.066403763971071658,0.066390012053473585,0.06634119548542626,0.066257314266929643,0.066138368397983774,0.06598435787858864,0.06579528270874424,0.065571142888450576,0.065311938417707646,0.065017669296515451,0.064688335524873977,0.064323937102783266,0.063924474030243261,0.063489946307253992,0.063020353933815471,0.062515696909927684],[0.054156777339469643,0.054975701293008973,0.055759560596099052,0.056508355248739858,0.057222085250931393,0.057900750602673669,0.05854435130396668,0.059152887354810418,0.059726358755204906,0.060264765505150114,0.060768107604646043,0.061236385053692735,0.061669597852290148,0.062067746000438288,0.062430829498137191,0.062758848345386795,0.06305180254218716,0.063309692088538233,0.063532516984440041,0.063720277229892611,0.063872972824895888,0.063990603769449914,0.064073170063554674,0.064120671707210156,0.064133108700416386,0.064110481043173351,0.06405278873548105,0.063960031777339457,0.063832210168748627,0.063669323909708517,0.063471373000219142,0.063238357440280515,0.06297027722989261,0.062667132369055439,0.06232892285776901,0.061955648696033309,0.06154730988384835,0.061103906421214119,0.060625438308130615,0.060111905544597867],[0.052184390751698444,0.052994438965592805,0.053769422529037908,0.054509341442033739,0.055214195704580311,0.055883985316677612,0.056518710278325661,0.057118370589524431,0.057682966250273936,0.058212497260574182,0.058706963620425143,0.059166365329826859,0.059590702388779303,0.059979974797282475,0.060334182555336388,0.060653325662941036,0.060937404120096426,0.06118641792680253,0.061400367083059383,0.061579251588866964,0.061723071444225279,0.061831826649134329,0.061905517203594121,0.061944143107604634,0.061947704361165888,0.061916200964277884,0.061849632916940608,0.06174800021915406,0.061611302870918247,0.061439540872233175,0.061232714223098832,0.06099082292351523,0.060713866973482356,0.060401846373000216,0.060054761122068812,0.059672611220688149,0.059255396668858214,0.058803117466579007,0.058315773613850541,0.057793365110672811],[0.050297255095332005,0.051098427569581405,0.051864535393381539,0.052595578566732401,0.053291557089633998,0.05395247096208633,0.05457832018408941,0.055169104755643204,0.05572482467674774,0.056245479947403018,0.05673107056760901,0.05718159653736575,0.057597057856673232,0.057977454525531429,0.058322786543940373,0.058633053911900053,0.058908256629410467,0.059148394696471603,0.059353468113083487,0.059523476879246098,0.059658420994959438,0.059758300460223519,0.059823115275038342,0.059852865439403886,0.059847550953320165,0.059807171816787193,0.059731728029804948,0.059621219592373424,0.059475646504492649,0.059295008766162602,0.059079306377383289,0.058828539338154719,0.058542707648476876,0.058221811308349761,0.057865850317773387,0.057474824676747756,0.057048734385272845,0.056587579443348676,0.056091359850975235,0.055560075608152529],[0.048495370370370369,0.049287667104974793,0.050044899189129952,0.050767066622835845,0.051454169406092473,0.052106207538899836,0.052723181021257948,0.053305089853166773,0.053851934034626341,0.054363713565636643,0.054840428446197666,0.055282078676309437,0.055688664255971944,0.056060185185185171,0.056396641463949147,0.056698033092263851,0.056964360070129297,0.057195622397545463,0.057391820074512372,0.057552953101030015,0.057679021477098393,0.057770025202717505,0.057825964277887353,0.057846838702607928,0.057832648476879238,0.05778339360070129,0.057699074074074076,0.057579689896997584,0.057425241069471833,0.057235727591496817,0.057011149463072536,0.056751506684198989,0.056456799254876178,0.056127027175104094,0.055762190444882752,0.055362289064212152,0.054927323033092272,0.054457292351523127,0.053952197019504718,0.05341203703703705],[0.046778736576813487,0.047562157571772949,0.048310513916283132,0.049023805610344057,0.049702032653955723,0.050345195047118103,0.050953292789831246,0.051526325882095103,0.052064294323909695,0.052567198115275035,0.053035037256191089,0.053467811746657878,0.053865521586675423,0.054228166776243682,0.054555747315362682,0.054848263204032424,0.055105714442252894,0.055328101030024085,0.055515422967346031,0.055667680254218699,0.055784872890642101,0.055867000876616252,0.055914064212141124,0.055926062897216723,0.055902996931843071,0.055844866316020148,0.055751671049747972,0.055623411133026511,0.055460086565855785,0.0552616973482358,0.05502824348016655,0.054759724961648028,0.054456141792680254,0.054117493973263202,0.053743781503396877,0.053335004383081308,0.052891162612316453,0.05241225619110234,0.051898285119438968,0.051349249397326324],[0.045147353714661401,0.045921898969975887,0.046661379574841108,0.047365795529257057,0.048035146833223748,0.048669433486741166,0.049268655489809333,0.049832812842428222,0.050361905544597844,0.050855933596318209,0.051314896997589288,0.051738795748411122,0.052127629848783691,0.052481399298706974,0.052800104098181012,0.053083744247205772,0.05333231974578128,0.053545830593907509,0.053724276791584473,0.053867658338812179,0.053975975235590605,0.05404922748191978,0.054087415077799683,0.054090538023230321,0.054058596318211694,0.053991589962743801,0.05388951895682665,0.053752383300460213,0.053580182993644525,0.053372918036379571,0.053130588428665346,0.052853194170501862,0.052540735261889106,0.052193211702827084,0.051810623493315798,0.051392970633355253,0.050940253122945436,0.050452470962086347,0.049929624150778,0.049371712689020394],[0.043601221783914089,0.0443668912995836,0.045097496164803845,0.045793036379574832,0.046453511943896547,0.047078922857768997,0.047669269121192195,0.048224550734166108,0.048744767696690769,0.049229920008766158,0.049680007670392268,0.050095030681569133,0.050474989042296727,0.050819882752575041,0.051129711812404111,0.051404476221783901,0.051644175980714434,0.051848811089195694,0.052018381547227689,0.052152887354810419,0.052252328511943884,0.052316705018628083,0.052346016874863018,0.052340264080648687,0.052299446635985083,0.052223564540872222,0.052112617795310102,0.051966606399298697,0.051785530352838033,0.051569389655928111,0.051318184308568916,0.051031914310760457,0.050710579662502739,0.050354180363795742,0.049962716414639487,0.049536187815033973,0.049074594564979181,0.04857793666447513,0.048046214113521807,0.047479426912119226],[0.042140340784571538,0.042897134560596087,0.04361886368617137,0.044305528161297375,0.044957127985974121,0.045573663160201602,0.046155133683979832,0.046701539557308776,0.047212880780188461,0.047689157352618881,0.048130369274600023,0.048536516546131912,0.048907599167214537,0.049243617137847882,0.049544570458031977,0.049810459127766805,0.050041283147052369,0.050237042515888654,0.05039773723427568,0.050523367302213441,0.05061393271970193,0.050669433486741161,0.050689869603331127,0.05067524106947182,0.050625547885163248,0.050540790050405425,0.05042096756519833,0.050266080429541955,0.050076128643436323,0.049851112206881425,0.049591031119877262,0.049295885382423833,0.04896567499452114,0.048600399956169174,0.04820006026736795,0.047764655928117468,0.047294186938417707,0.04678865329826868,0.046248055007670388,0.045672392066622831],[0.04076471071663379,0.041512628753013363,0.042225482138943671,0.042903270874424713,0.043545994959456491,0.044153654394038996,0.04472624917817225,0.045263779311856225,0.045766244795090942,0.046233645627876394,0.046665981810212566,0.047063253342099487,0.047425460223537143,0.047752602454525513,0.048044680035064638,0.048301692965154491,0.048523641244795086,0.048710524873986402,0.04886234385272846,0.048979098181021252,0.049060787858864766,0.049107412886259028,0.049118973263204024,0.049095468989699749,0.049036900065746208,0.04894326649134341,0.048814568266491346,0.048650805391189995,0.048451977865439394,0.048218085689239527,0.047949128862590396,0.047645107385491998,0.047306021257944336,0.046931870479947402,0.046522655051501202,0.046078374972605744,0.045599030243261014,0.045084620863467019,0.044535146833223759,0.04395060815253124],[0.039474331580100795,0.040213373876835407,0.040917351523120753,0.041586264518956813,0.042220112864343622,0.042818896559281158,0.043382615603769444,0.04391126999780845,0.044404859741398191,0.044863384834538673,0.045286845277229877,0.045675241069471822,0.04602857221126451,0.046346838702607911,0.046630040543502067,0.046878177733946952,0.047091250273942571,0.047269258163488918,0.047412201402586007,0.047520079991233824,0.047592893929432376,0.047630643217181662,0.04763332785448169,0.047600947841332446,0.04753350317773393,0.047430993863686162,0.047293419899189129,0.04712078128424281,0.04691307801884724,0.046670310103002398,0.046392477536708297,0.046079580319964931,0.045731618452772294,0.04534859193513039,0.044930500767039222,0.044477344948498795,0.043989124479509097,0.043465839360070126,0.042907489590181896,0.042314075169844402],[0.038269203374972603,0.038999369932062232,0.039694471838702595,0.040354509094893701,0.040979481700635534,0.041569389655928102,0.042124232960771418,0.042644011615165449,0.043128725619110228,0.043578374972605735,0.043992959675651963,0.044372479728248947,0.044716935130396658,0.045026325882095097,0.045300651983344278,0.045539913434144187,0.045744110234494845,0.045913242384396216,0.046047309883848329,0.046146312732851184,0.04621025093140476,0.046239124479509085,0.046232933377164137,0.046191677624369917,0.046115357221126439,0.046003972167433696,0.045857522463291688,0.045676008108700407,0.045459429103659861,0.045207785448170057,0.044921077142230981,0.044599304185842639,0.044242466579005039,0.043850564321718161,0.043423597413982024,0.042961565855796628,0.042464469647161954,0.041932308788078021,0.041365083278544816,0.040762793118562353],[0.037149326101249172,0.037870616918693832,0.038556843085689227,0.039208004602235356,0.039824101468332221,0.040405133683979827,0.040951101249178168,0.04146200416392723,0.041937842428227033,0.042378616042077571,0.042784325005478831,0.043154969318430839,0.043490548980933581,0.043791063992987052,0.044056514354591264,0.044286900065746204,0.044482221126451886,0.044642477536708289,0.044767669296515433,0.044857796405873313,0.044912858864781927,0.044932856673241275,0.044917789831251359,0.044867658338812171,0.044782462195923717,0.044662201402586005,0.044506875958799028,0.044316485864562778,0.044091031119877264,0.043830511724742484,0.043534927679158439,0.043204278983125129,0.042838565636642553,0.042437787639710706,0.042001944992329593,0.041531037694499236,0.041025065746219593,0.040484029147490684,0.03990792789831251,0.039296761998685079],[0.036114699758930509,0.036827114836730207,0.03750446526408064,0.038146751040981794,0.03875397216743369,0.03932612864343632,0.039863220468989685,0.040365247644093778,0.040832210168748613,0.041264108042954183,0.041660941266710473,0.042022709840017512,0.042349413762875286,0.042641053035283781,0.042897627657243025,0.043119137628752989,0.043305582949813702,0.043456963620425136,0.043573279640587312,0.043654531010300222,0.043700717729563861,0.043711839798378241,0.043687897216743356,0.043628889984659198,0.043534818102125776,0.043405681569143088,0.043241480385711142,0.043042214551829917,0.042807884067499434,0.042538488932719686,0.042234029147490672,0.041894504711812393,0.041519915625684849,0.041110261889108032,0.040665543502081944,0.040185760464606611,0.039670912776681999,0.039121000438308122,0.03853602344948498,0.037915981810212572],[0.035165324348016648,0.035868863686171371,0.036537338373876828,0.037170748411133013,0.03776909379793994,0.038332374534297602,0.038860590620205998,0.039353742055665122,0.039811828840674982,0.040234850975235582,0.040622808459346904,0.040975701293008968,0.041293529476221773,0.041576293008985299,0.041823991891299567,0.042036626123164569,0.042214195704580314,0.042356700635546772,0.042464140916063979,0.042536516546131921,0.042573827525750584,0.042576073854919995,0.042543255533640141,0.042475372561911008,0.042372424939732617,0.042234412667104967,0.042061335744028046,0.041853194170501852,0.0416099879465264,0.041331717072101676,0.041018381547227693,0.040669981371904446,0.040286516546131926,0.039867987069910141,0.039414392943239084,0.038925734166118782,0.038402010738549201,0.037843222660530348,0.037249369932062237,0.036620452553144868],[0.034301199868507548,0.034995863467017295,0.035655462415077777,0.036279996712689,0.036869466359850951,0.037423871356563644,0.037943211702827072,0.03842748739864122,0.038876698444006118,0.039290844838921743,0.039669926583388096,0.040013943677405191,0.04032289612097302,0.040596783914091578,0.040835607056760877,0.041039365548980911,0.041208059390751679,0.041341688582073169,0.041440253122945407,0.041503753013368373,0.041532188253342074,0.04152555884286651,0.041483864781941687,0.041407106070567586,0.041295282708744219,0.0411483946964716,0.04096644203374971,0.040749424720578548,0.04049734275695812,0.040210196142888427,0.039887984878369476,0.039530708963401252,0.039138368397983771,0.03871096318211701,0.038248493315800984,0.037750958799035714,0.037218359631821157,0.036650695814157343,0.036047967346044256,0.035410174227481911],[0.033522326320403237,0.034208114179268015,0.034858837387683528,0.035474495945649775,0.036055089853166758,0.036600619110234482,0.037111083716852941,0.037586483673022121,0.038026818978742043,0.038432089634012699,0.038802295638834076,0.039137436993206209,0.03943751369712907,0.039702525750602652,0.039932473153626982,0.04012735590620204,0.04028717400832784,0.040411927460004368,0.040501616261231631,0.040556240412009628,0.040575799912338353,0.04056029476221782,0.040509724961648022,0.040424090510628959,0.040303391409160623,0.040147627657243029,0.03995679925487617,0.039730906202060032,0.039469948498794635,0.039173926145079981,0.038842839140916054,0.038476687486302862,0.038075471181240404,0.037639190225728675,0.03716784461976768,0.036661434363357441,0.036119959456497916,0.035543419899189126,0.03493181569143107,0.034285146833223756],[0.032828703703703686,0.033505615822923503,0.034147463291694047,0.034754246110015326,0.03532596427788734,0.035862617795310088,0.036364206662283578,0.036830730878807783,0.037262190444882735,0.037658585360508423,0.038019915625684832,0.038346181240411989,0.038637382204689881,0.038893518518518494,0.039114590181897856,0.039300597194827952,0.039451539557308769,0.039567417269340321,0.039648230330922622,0.039693978742055644,0.039704662502739393,0.039680281612973899,0.039620836072759125,0.039526325882095086,0.039396751040981795,0.039232111549419225,0.039032407407407405,0.038797638614946291,0.038527805172035925,0.038222907078676295,0.037882944334867399,0.037507916940609239,0.037097824895901813,0.036652668200745121,0.036172446855139144,0.035657160859083936,0.035106810212579435,0.034521394915625669,0.033900914968222652,0.03324537037037037],[0.032220332018408925,0.032888368397983765,0.033521340127109348,0.034119247205785644,0.034682089634012689,0.035209867411790469,0.035702580539118983,0.036160229015998226,0.03658281284242821,0.036970332018408922,0.037322786543940362,0.03764017641902255,0.037922501643655467,0.038169762217839111,0.038381958141573504,0.038559089414858617,0.03870115603769448,0.038808158010081063,0.038880095332018381,0.038916968003506441,0.038918776024545229,0.038885519395134759,0.038817198115275016,0.038713812184966008,0.038575361604207735,0.038401846373000197,0.0381932664913434,0.037949621959237324,0.037670912776681983,0.037357138943677384,0.03700830046022352,0.036624397326320383,0.036205429541967989,0.035751397107166322,0.035262300021915383,0.034738138286215199,0.034178911900065737,0.033584620863467002,0.032955265176419009,0.032290844838921758],[0.031697211264518937,0.032356371904448809,0.032980467893929416,0.033569499232960757,0.034123465921542827,0.034642367959675638,0.035126205347359184,0.03557497808459345,0.035988686171378466,0.036367329607714209,0.03671090839360068,0.037019422529037893,0.037292872014025848,0.037531256848564516,0.03773457703265394,0.037902832566294085,0.038036023449484972,0.038134149682226587,0.038197211264518936,0.038225208196362027,0.03821814047775584,0.0381760081087004,0.038098811089195689,0.037986549419241712,0.037839223098838463,0.037656832127985956,0.037439376506684191,0.03718685623493314,0.036899271312732837,0.036576621740083262,0.036218907516984429,0.035826128643436324,0.03539828511943896,0.034935376944992318,0.03443740412009641,0.033904366644751258,0.033336264518956819,0.032733097742713123,0.032094866316020154,0.031421570238877927],[0.031259341442033732,0.031909626342318635,0.032524846592154266,0.033105002191540625,0.033650093140477733,0.034160119438965575,0.034635081087004152,0.03507497808459345,0.035479810431733483,0.035849578128424264,0.036184281174665767,0.036483919570458004,0.03674849331580099,0.036978002410694689,0.037172446855139131,0.037331826649134321,0.037456141792680232,0.037545392285776871,0.037599578128424259,0.037618699320622367,0.037602755862371218,0.03755174775367081,0.037465674994521123,0.03734453758492217,0.03718833552487396,0.036997068814376484,0.03677073745342975,0.03650934144203373,0.036212880780188444,0.035881355467893908,0.035514765505150106,0.035113110891957025,0.034676391628314693,0.034204607714223081,0.033697759149682205,0.033155845934692084,0.03257886806925267,0.031966825553363998,0.031319718387026067,0.030637546570238868],[0.030906722550953301,0.031548131711593236,0.032154476221783898,0.032725756081525295,0.033261971290817427,0.033763121849660301,0.034229207758053902,0.034660229015998224,0.035056185623493295,0.035417077580539094,0.035742904887135635,0.036033667543282903,0.036289365548980913,0.036509998904229651,0.036695567609029124,0.036846071663379332,0.036961511067280281,0.037041885820731951,0.037087195923734363,0.03709744137628751,0.037072622178391385,0.037012738330046001,0.036917789831251352,0.036787776682007431,0.036622698882314245,0.0364225564321718,0.03618734933158009,0.035917077580539102,0.035611741179048854,0.035271340127109342,0.034895874424720565,0.034485344071882522,0.034039749068595214,0.033559089414858627,0.033043365110672789,0.032492576156037685,0.031906722550953309,0.031285804295419668,0.030629821389436766,0.029938773833004591],[0.030639354591277652,0.031271888012272611,0.031869356782818305,0.032431760902914733,0.032959100372561889,0.033451375191759794,0.03390858536050842,0.03433073087880778,0.034717811746657883,0.03506982796405872,0.035386779531010278,0.035668666447512577,0.035915488713565619,0.036127246329169381,0.036303939294323885,0.036445567609029131,0.036552131273285104,0.036623630287091799,0.036660064650449242,0.03666143436335742,0.036627739425816319,0.036558979837825967,0.036455155599386349,0.036316266710497452,0.036142313171159304,0.035933294981371884,0.035689212141135206,0.035410064650449241,0.035095852509314025,0.034746575717729551,0.034362234275695798,0.03394282818321278,0.033488357440280503,0.032998822046898954,0.03247422200306814,0.031914557308788068,0.031319827964058723,0.03069003396888011,0.030025175323252235,0.029325252027175099],[0.030457237563006771,0.031080895244356765,0.031669488275257486,0.032223016655708946,0.032741480385711133,0.033224879465264062,0.033673213894367719,0.034086483673022118,0.034464688801227238,0.034807829278983106,0.035115905106289695,0.035388916283147026,0.035626862809555099,0.035829744685513885,0.035997561911023428,0.036130314486083691,0.036228002410694696,0.036290625684856428,0.036318184308568903,0.036310678281832105,0.036268107604646042,0.036190472277010714,0.036077772298926128,0.035930007670392256,0.035747178391409139,0.03552928446197675,0.035276325882095096,0.034988302651764169,0.034665214770983985,0.034307062239754528,0.033913845058075813,0.033485563225947826,0.033022216743370573,0.032523805610344049,0.031990329826868266,0.031421789392943225,0.030818184308568915,0.030179514573745327,0.029505780188472486,0.028796981152750374],[0.030360371466140675,0.030975153407845693,0.031554870699101449,0.032099523339907933,0.032609111330265152,0.033083634670173112,0.033523093359631807,0.033927487398641223,0.034296816787201381,0.034631081525312274,0.034930281612973894,0.035194417050186257,0.035423487836949354,0.035617493973263178,0.035776435459127745,0.035900312294543039,0.035989124479509069,0.036042872014025833,0.036061554898093338,0.036045173131711572,0.035993726714880533,0.035907215647600237,0.035785639929870681,0.03562899956169184,0.035437294543063748,0.03521052487398639,0.034948690554459767,0.034651791584483872,0.034319827964058712,0.033952799693184287,0.033550706771860596,0.033113549200087647,0.032641326977865426,0.032134040105193933,0.031591688582073174,0.031014272408503161,0.030401791584483882,0.029754246110015328,0.029071635985097512,0.028353961209730428],[0.030348756300679357,0.030954662502739407,0.031525504054350194,0.032061280955511702,0.032561993206223952,0.033027640806486944,0.03345822375630067,0.033853742055665111,0.0342141957045803,0.034539584703046224,0.034829909051062875,0.035085168748630262,0.03530536379574839,0.035490494192417246,0.035640559938636837,0.03575556103440717,0.03583549747972823,0.035880369274600026,0.035890176419022549,0.03586491891299582,0.035804596756519813,0.035709209949594534,0.03557875849222001,0.0354132423843962,0.035212661626123139,0.034977016217400805,0.034706306158229214,0.034400531448608343,0.034059692088538214,0.033683788078018827,0.03327281941705016,0.032826786105632236,0.032345688143765046,0.031829525531448591,0.031278298268682864,0.030692006355467882,0.030070649791803624,0.029414228577690108,0.028722742713127317,0.027996192198115267],[0.030422392066622818,0.031019422529037891,0.031581388341003706,0.032108289502520246,0.032600126013587534,0.03305689787420555,0.033478605084374294,0.033865247644093772,0.034216825553363993,0.034533338812184948,0.034814787420556624,0.035061171378479049,0.035272490685952201,0.035448745342976089,0.035589935349550704,0.035696060705676068,0.03576712141135216,0.035803117466578979,0.035804048871356534,0.03576991562568483,0.035700717729563854,0.035596455182993619,0.035457127985974113,0.035282736138505341,0.035073279640587311,0.034828758492220009,0.034549172693403442,0.034234522244137602,0.033884807144422512,0.033500027394258149,0.033080182993644507,0.032625273942581613,0.032135300241069455,0.031610261889108024,0.031050158886697331,0.030454991233837374,0.029824758930528154,0.029159461976769652,0.028459100372561896,0.027723674117904877],[0.03058127876397105,0.031169433486741154,0.031722523559062001,0.032240548980933571,0.032723509752355877,0.033171405873328931,0.033584237343852706,0.033962004163927216,0.034304706333552461,0.034612343852728447,0.034884916721455154,0.035122424939732604,0.035324868507560787,0.035492247424939706,0.035624561691869353,0.035721811308349748,0.035783996274380864,0.035811116589962715,0.0358031722550953,0.035760163269778628,0.035682089634012676,0.035568951347797473,0.035420748411132998,0.035237480824019257,0.035019148586456252,0.034765751698443981,0.034477290159982445,0.034153763971071636,0.033795173131711563,0.033401517641902238,0.032972797501643628,0.032509012710935765,0.032010163269778631,0.031476249178172232,0.030907270436116571,0.030303227043611644,0.029664119000657446,0.028989946307253982,0.028280708963401253,0.027536406969099265],[0.030825416392724059,0.031404695375849202,0.03194890970852507,0.032458059390751672,0.032932144422529008,0.033371164803857087,0.033775120534735893,0.034144011615165434,0.034477838045145703,0.034776599824676721,0.03504029695375846,0.03526892943239094,0.035462497260574155,0.035621000438308098,0.035744438965592783,0.035832812842428195,0.03588612206881435,0.035904366644751232,0.035887546570238849,0.0358356618452772,0.035748712469866287,0.035626698444006108,0.035469619767696664,0.035277476440937941,0.035050268463729974,0.034787995836072734,0.034490658557966222,0.034158256629410452,0.03379079005040541,0.033388258820951103,0.03295066294104753,0.032478002410694699,0.031970277229892596,0.031427487398641214,0.030849632916940584,0.030236713784790686,0.029588730002191525,0.028905681569143082,0.028187568485645392,0.027434390751698425],[0.031154804952881855,0.031725208196362022,0.032260546789392927,0.032760820731974553,0.033226030024106928,0.033656174665790031,0.034051254657023869,0.034411269997808434,0.034736220688143742,0.035026106728029784,0.035280928117466553,0.035500684856454065,0.035685376944992304,0.035835004383081279,0.035949567170720988,0.036029065307911438,0.036073498794652617,0.036082867630944523,0.036057171816787172,0.035996411352180555,0.035900586237124665,0.035769696471619518,0.035603742055665105,0.03540272298926142,0.035166639272408477,0.034895490905106262,0.034589277887354788,0.034248000219154036,0.033871657900504032,0.033460250931404756,0.033013779311856208,0.032532243041858401,0.032015642121411329,0.031463976550514985,0.030877246329169387,0.030255451457374519,0.029598591935130387,0.028906667762436975,0.028179678939294305,0.027417625465702377],[0.031569444444444421,0.032130971948279616,0.032657434801665546,0.03314883300460221,0.033605166557089609,0.034026435459127743,0.034412639710716605,0.034763779311856209,0.035079854262546548,0.035360864562787614,0.035606810212579415,0.035817691211921951,0.035993507560815229,0.036134259259259227,0.036239946307253974,0.036310568704799449,0.036346126451895652,0.03634661954854259,0.036312047994740276,0.036242411790488684,0.036137710935787819,0.035997945430637709,0.035823115275038321,0.035613220468989668,0.035368261012491749,0.035088236905544572,0.034773148148148122,0.034422994740302408,0.034037776682007428,0.033617493973263177,0.033162146614069667,0.032671734604426891,0.032146257944334851,0.031585716633793531,0.030990110672802957,0.030359440061363117,0.029693704799474016,0.028992904887135632,0.028257040324348,0.027486111111111093]],"type":"surface","x":[-1,-0.94871794871794868,-0.89743589743589747,-0.84615384615384615,-0.79487179487179493,-0.74358974358974361,-0.69230769230769229,-0.64102564102564097,-0.58974358974358976,-0.53846153846153855,-0.48717948717948723,-0.4358974358974359,-0.38461538461538458,-0.33333333333333337,-0.28205128205128205,-0.23076923076923084,-0.17948717948717952,-0.12820512820512819,-0.076923076923076983,-0.025641025641025661,0.02564102564102555,0.076923076923076872,0.12820512820512819,0.17948717948717952,0.23076923076923084,0.28205128205128194,0.33333333333333326,0.38461538461538458,0.4358974358974359,0.48717948717948723,0.53846153846153832,0.58974358974358965,0.64102564102564097,0.69230769230769229,0.74358974358974361,0.79487179487179471,0.84615384615384603,0.89743589743589736,0.94871794871794868,1],"y":[-1,-0.94871794871794868,-0.89743589743589747,-0.84615384615384615,-0.79487179487179493,-0.74358974358974361,-0.69230769230769229,-0.64102564102564097,-0.58974358974358976,-0.53846153846153855,-0.48717948717948723,-0.4358974358974359,-0.38461538461538458,-0.33333333333333337,-0.28205128205128205,-0.23076923076923084,-0.17948717948717952,-0.12820512820512819,-0.076923076923076983,-0.025641025641025661,0.02564102564102555,0.076923076923076872,0.12820512820512819,0.17948717948717952,0.23076923076923084,0.28205128205128194,0.33333333333333326,0.38461538461538458,0.4358974358974359,0.48717948717948723,0.53846153846153832,0.58974358974358965,0.64102564102564097,0.69230769230769229,0.74358974358974361,0.79487179487179471,0.84615384615384603,0.89743589743589736,0.94871794871794868,1],"opacity":0.90000000000000002,"contours":{"z":{"show":true,"usecolormap":true,"project":{"z":true}}},"hovertemplate":"z1 (velocidade) = %{x:.2f}<br>z2 (ângulo) = %{y:.2f}<br>Energia prevista = %{z:.2f}<extra><\/extra>","frame":null},{"x":[1,0,-1,1,0,-1,1,0,-1,1,0,-1,1,0,-1,1,0,-1,1,0,-1,1,0,-1,1,0,-1,1,0,-1,1,0,-1,1,0,-1],"y":[1,1,1,0,0,0,-1,-1,-1,1,1,1,0,0,0,-1,-1,-1,1,1,1,0,0,0,-1,-1,-1,1,1,1,0,0,0,-1,-1,-1],"z":[0.023,0.035000000000000003,0.044999999999999998,0.041000000000000002,0.053999999999999999,0.029999999999999999,0.085999999999999993,0.087999999999999995,0.048000000000000001,0.034000000000000002,0.035000000000000003,0.042000000000000003,0.039,0.047,0.041000000000000002,0.11,0.097000000000000003,0.067000000000000004,0.024,0.021999999999999999,0.028000000000000001,0.042999999999999997,0.051999999999999998,0.036999999999999998,0.078,0.108,0.10299999999999999,0.028000000000000001,0.042999999999999997,0.021999999999999999,0.055,0.034000000000000002,0.035999999999999997,0.067000000000000004,0.076999999999999999,0.097000000000000003],"type":"scatter3d","mode":"markers","name":"Corridas (4 por célula)","marker":{"color":"#1f6fb2","size":5,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(255,127,14,1)"},"error_x":{"color":"rgba(255,127,14,1)"},"line":{"color":"rgba(255,127,14,1)"},"frame":null},{"x":[-0.10703229871517422],"y":[0.81790537764019455],"z":[0.035799152733260863],"type":"scatter3d","mode":"markers","name":"Ponto estacionário (sela)","marker":{"color":"#c46a00","size":5,"line":{"color":"white","width":1}},"error_y":{"color":"rgba(44,160,44,1)"},"error_x":{"color":"rgba(44,160,44,1)"},"line":{"color":"rgba(44,160,44,1)"},"frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}</script>
```

<p class="caption">(\#fig:c6-energia-3d)A superfície de segunda ordem da energia de corte com as corridas e o ponto estacionário: um vale numa direção e um morro na outra, isto é, um ponto de sela.</p>
</div>

Gire olhando ao longo de $z_2$ (ângulo): a superfície é um **vale** (sobe dos dois lados, λ₁ > 0). Olhando ao longo de $z_1$ (velocidade): um **morro** suave (λ₂ < 0). O ponto laranja está no "selim". As repetições espalhadas em torno da superfície mostram o erro.

#### Interpretando: um ponto de sela, não um mínimo


``` r
eigen(B_e)$values   # sinais opostos => ponto de sela
```

```
## [1]  0.016332151 -0.006790484
```

``` r
minimo_grade %>% dplyr::select(Velocidad, angulo, pred)
```

```
## # A tibble: 1 × 3
##   Velocidad angulo   pred
##       <dbl>  <dbl>  <dbl>
## 1       4.5   58.6 0.0274
```

O ponto estacionário ($V\approx$ 3,28, ângulo $\approx$ 56,4°) é uma **sela**: a superfície sobe
em uma direção e desce em outra. O mínimo de energia **na região estudada** fica na borda
($V=$ 4,5, ângulo $\approx$ 58,6°, energia $\approx$ 0,027) — a busca pelo ótimo prático deve
seguir para a **fronteira** da região experimental, não parar no ponto estacionário interior.

**Próximo experimento sugerido:** um novo desenho centrado em ângulo maior (a seta), aceitando que fora de 20°–60° o modelo atual é extrapolação — a mesma lógica sequencial da secagem de fruta.

## Controlado × não controlado: confusão planejada e confusão acidental {#cnc-cap6}

Este capítulo fez algo que, à primeira vista, contradiz o resto do livro: **confundiu efeitos de
propósito**, ao colocar a interação $ABCD$ junto com os blocos ou ao rodar só metade de um $2^4$. A
diferença entre essa confusão e a dos estudos observacionais não é de grau, é de natureza: na
confusão planejada, o pesquisador **escolhe** quais efeitos ficam misturados (os que ele está
disposto a supor desprezíveis) e **sabe exatamente** como se misturam. Na confusão acidental, quem
escolhe é o acaso dos registros, e a mistura é um emaranhado.

**A matriz de aliases.** Ajusta-se o modelo de efeitos principais
$\mathbf Y = \mathbf X_1\boldsymbol\beta_1 + \boldsymbol\varepsilon$, mas a verdade inclui
interações: $E[\mathbf Y] = \mathbf X_1\boldsymbol\beta_1 + \mathbf X_2\boldsymbol\beta_2$. Pelo
mesmo argumento da variável omitida (Seção \@ref(cnc-cap2) do Capítulo 2),
$$
E[\hat{\boldsymbol\beta}_1] = \boldsymbol\beta_1 + \mathbf A\boldsymbol\beta_2,
\qquad \mathbf A = (\mathbf X_1'\mathbf X_1)^{-1}\mathbf X_1'\mathbf X_2 .
$$
A linha de $\mathbf A$ correspondente ao efeito $A$ diz de quais interações a estimativa de $A$
"herda" um pedaço, e com que peso. Na meia fração com relação definidora $I = ABCD$, a linha de $A$
tem um único 1, na coluna $BCD$: é a afirmação "$A$ está confundido com $BCD$" escrita em álgebra.

```{=html}
<div class="caixa-aplicacao">
<strong>Aplicação — Engenharia: quatro fatores, oito corridas</strong><br>
<strong>Planejado:</strong> a meia fração 2<sup>4−1</sup> com <em>I = ABCD</em>.
<strong>Não controlado:</strong> oito corridas tiradas do histórico do mesmo processo, que cobrem
combinações da grade 2<sup>4</sup> mas foram escolhidas pelo hábito dos operadores, que costumam
mover A e B juntos. As duas matrizes de oito linhas permitem estimar os cinco parâmetros do modelo
de efeitos principais (intercepto, A, B, C, D). A pergunta é o que cada estimativa carrega das onze
interações que ficaram de fora.
</div>
```


``` r
cnc6 <- cnc_cap6()
cnc6$hist                       # as 8 corridas históricas (níveis codificados)
```

```
##     A  B  C  D
## 8   1  1  1 -1
## 1  -1 -1 -1 -1
## 5  -1 -1  1 -1
## 16  1  1  1  1
## 9  -1 -1 -1  1
## 13 -1 -1  1  1
## 12  1  1 -1  1
## 10  1 -1 -1  1
```

``` r
round(cnc6$A_hist, 2)           # matriz de aliases do histórico
```

```
##   AB    AC    AD    BC    BD    CD ABC ABD   ACD   BCD  ABCD
## I  1  0.25  0.25  0.25  0.25 -0.25   0   0 -0.25 -0.25 -0.25
## A -1 -0.50  0.50  0.50 -0.50 -0.50   1  -1 -0.50  0.50  0.50
## B  1  0.75 -0.25 -0.25  0.75  0.25  -1   1  0.25 -0.75 -0.75
## C  0 -0.25 -0.25 -0.25 -0.25  0.25   1   0  0.25  0.25  0.25
## D  0 -0.25 -0.25 -0.25 -0.25  0.25   0   1  0.25  0.25  0.25
```

<div class="figure" style="text-align: center">
<img src="06-fatoriais-avancado_files/figure-html/cnc-cap6-graf-1.png" alt="Matriz de aliases A = (X1'X1)^{-1}X1'X2 do modelo de efeitos principais, em duas escolhas de oito corridas do mesmo processo. Cada linha é um efeito estimado; cada coluna, uma interação deixada fora do modelo; a célula é o peso com que essa interação contamina a estimativa. Em cima, a meia fração planejada com I = ABCD: cada efeito herda exatamente uma interação, de ordem três (A com BCD, B com ACD...), e nenhuma interação dupla. Embaixo, as oito corridas históricas: o efeito A herda, com peso ±1, a interação AB e duas triplas, e com peso ±0,5 todas as demais." width="80%" />
<p class="caption">(\#fig:cnc-cap6-graf)Matriz de aliases A = (X1'X1)^{-1}X1'X2 do modelo de efeitos principais, em duas escolhas de oito corridas do mesmo processo. Cada linha é um efeito estimado; cada coluna, uma interação deixada fora do modelo; a célula é o peso com que essa interação contamina a estimativa. Em cima, a meia fração planejada com I = ABCD: cada efeito herda exatamente uma interação, de ordem três (A com BCD, B com ACD...), e nenhuma interação dupla. Embaixo, as oito corridas históricas: o efeito A herda, com peso ±1, a interação AB e duas triplas, e com peso ±0,5 todas as demais.</p>
</div>

Na prática, a diferença é a seguinte. Suponha que a interação $AB$ valha 3 unidades e todas as
outras sejam nulas. Na fração planejada, a estimativa de $A$ não é afetada (a coluna $AB$ da linha
$A$ é zero), e o próprio $AB$ fica confundido com $CD$, uma interação dupla que pode ser estimada se
o modelo a incluir. No histórico, a estimativa de $A$ sai deslocada em
$-3$ e a de $B$ em $+3$
unidades, sem que nada na saída do `lm()` avise. A fração planejada também tem confusão, mas
confusão **com um mapa**: a relação definidora diz de antemão o que está misturado com o quê, e a
resolução do desenho (Seção \@ref(fracionados)) garante que os efeitos principais só se misturam
com interações de ordem alta, as que o princípio da esparsidade dos efeitos sugere serem pequenas.

```{=html}
<div class="caixa-discussao">
<strong>Para discutir — controlado × não controlado</strong>
<ol>
<li>Por que a matriz de aliases da fração planejada tem só zeros e uns, enquanto a do histórico tem
frações como 0,25 e 0,75? Relacione com a ortogonalidade das colunas de $\mathbf X$.</li>
<li>Ao designar um $2^k$ a blocos, o pesquisador confunde uma interação de ordem alta com os blocos.
Por que essa confusão é preferível a deixar que a diferença entre blocos se misture, de forma
desconhecida, com todos os efeitos?</li>
</ol>
</div>
```

### A matriz de aliases e o biodiesel sem controle {#cnc-cap6-biodiesel}

**Confusão planejada × acidental**

Confundir de propósito ($I=ABCD$, blocos) é diferente de confusão acidental: no planejado, **você escolhe** o que fica misturado e **sabe** como.
Matriz de aliases $\mathbf A=(\mathbf X_1'\mathbf X_1)^{-1}\mathbf X_1'\mathbf X_2$, com $E[\hat{\boldsymbol\beta}_1]=\boldsymbol\beta_1+\mathbf A\boldsymbol\beta_2$:


#### Lendo a matriz de aliases

- **Meia fração planejada** (8 corridas): cada efeito principal herda **uma** interação tripla ($A$ com $BCD$...), e nenhuma dupla.
- **8 corridas históricas** do mesmo processo (operadores movem $A$ e $B$ juntos): $A$ herda $AB$ com peso $-1$ e todas as outras interações com peso $\pm 0{,}5$.
- Se $AB=3$: na fração planejada, $\hat A$ não muda; no histórico, $\hat A$ sai deslocado em -3, sem nenhum aviso do `lm()`.

A fração planejada também tem confusão, mas **com mapa**: a relação definidora e a resolução dizem de antemão o que está misturado com o quê.

#### O biodiesel sem controle: o que teria dado errado

**A versão não controlada:** usar 32 lotes do histórico da usina. Os operadores mudam razão e temperatura **juntas** (quando aumentam uma, aumentam a outra), quase nunca usam o catalisador novo com o agente antigo, e várias das 16 combinações nem aparecem.

- Razão e temperatura **colineares**: $\mathbf X'\mathbf X$ deixa de ser diagonal; o "efeito da temperatura" absorve parte do da razão — exatamente o caso "dia ≡ Temperatura" da Seção \@ref(biodiesel-confusao), só que parcial e sem aviso.
- Combinações ausentes: a interação $ABC$, que é **o** efeito dominante aqui, não seria estimável — e o analista nem saberia que ela existe.
- Sem sorteio, um operador mais cuidadoso que prefere certas condições confunde **habilidade** com **condição de processo**.

O $2^4$ planejado custa 32 corridas e entrega **16 colunas ortogonais**. O histórico pode ter 1000 lotes e ainda assim não separar razão de temperatura.

#### O que a análise permite e não permite afirmar

**Permite** (graças ao sorteio e à ortogonalidade):
- Efeitos causais dos 4 fatores e suas interações, **nos níveis estudados**.
- Que o efeito da razão molar depende **conjuntamente** do catalisador e da temperatura ($ABC$).

**Não permite**:
- Extrapolar para fora da região (ex.: temperatura maior que o nível $+$).
- Falar de curvatura: com dois níveis, um efeito "zero" pode ser um máximo no meio (pontos centrais respondem).
- Garantir independência temporal: a ordem de execução não está no arquivo.
- Escolher um "vencedor" entre os primeiros colocados sem confirmação: as diferenças previstas são menores que o EP.

Uma tripla dominante é **rara** e pede **explicação física** (o químico precisa achar um mecanismo) antes de virar recomendação de processo.

#### Três conclusões, e seus limites

| Exemplo | O que se pode afirmar | O que **não** se pode |
|:--|:--|:--|
| **Biodiesel, meia fração** | a soma "$D + ABC$" tem efeito causal grande | que o agente de purificação ($D$) sozinho importa |
| **Secagem (CCD)** | há um máximo perto de 67 °C e 6,0 h, dentro da região | que a superfície tem a forma quadrática longe dali |
| **Energia de corte** | o ângulo reduz a energia com curvatura; o ponto estacionário é sela | que ângulo de 70° reduziria ainda mais (extrapolação) |

Em todos, a aleatorização garante que o que foi estimado é causal **para as condições rodadas**. O delineamento decide **o que** é estimável; a extrapolação e os aliases são escolhas ou limites do desenho, não da análise.

## Fatoriais $2^k$, $3^k$ e fracionados no R {#fatoriais-avancado-no-r}

#### Tabela de sinais e $\mathbf X$ para qualquer $k$


``` r
sinais_2k <- function(k, letras = LETTERS[1:k]) {
  g <- expand.grid(rep(list(c(-1, 1)), k)); names(g) <- letras     # ordem padrão
  X <- model.matrix(as.formula(paste("~", paste(letras, collapse = "*"))), data = g)
  colnames(X) <- gsub(":", "", colnames(X)); colnames(X)[1] <- "I"
  rownames(X) <- apply(g, 1, function(z) { s <- paste0(tolower(letras)[z > 0], collapse = "")
                                             if (s == "") "(1)" else s })
  X[, c("I", toupper(rownames(X))[-1])]    # colunas na ordem padrão dos efeitos
}
X4 <- sinais_2k(4)
dim(X4); X4[1:5, 1:8]
```

```
## [1] 16 16
```

```
##     I  A  B AB  C AC BC ABC
## (1) 1 -1 -1  1 -1  1  1  -1
## a   1  1 -1 -1 -1 -1  1   1
## b   1 -1  1 -1 -1  1 -1   1
## ab  1  1  1  1 -1 -1 -1  -1
## c   1 -1 -1  1  1 -1 -1   1
```

``` r
all(crossprod(X4) == 16 * diag(16))
```

```
## [1] TRUE
```

#### O algoritmo de Yates como função


``` r
yates_efeitos <- function(y) {          # y: médias (ou totais) na ordem padrão
  n <- length(y); k <- log2(n)
  for (p in seq_len(k)) y <- c(y[seq(1, n, 2)] + y[seq(2, n, 2)], y[seq(2, n, 2)] - y[seq(1, n, 2)])
  c(media = y[1] / n, y[-1] / (n / 2))  # contraste / 2^(k-1) = efeito
}
ey <- yates_efeitos(bio_cel$media)
names(ey) <- c("média", colnames(X4)[-1])
round(ey, 3)
```

```
##  média      A      B     AB      C     AC     BC    ABC      D     AD     BD 
## 79.909 -1.994 -0.031 -2.819  5.206  5.294  1.056  6.469  0.281  4.144 -3.444 
##    ABD     CD    ACD    BCD   ABCD 
##  2.994  0.594  1.206  1.069 -2.444
```

Conferência: `ey` coincide com `2 * coef(lm(...))` (seção "Da ortogonalidade ao contraste, nos dados", no exemplo do biodiesel) e com `t(X4) %*% bio_cel$media / 8`.

#### Lenth e o meio-normal como funções


``` r
lenth <- function(ef, alfa = 0.05) {
  m <- length(ef); s0 <- 1.5 * median(abs(ef))
  pse <- 1.5 * median(abs(ef)[abs(ef) < 2.5 * s0]); d <- m / 3
  c(s0 = s0, PSE = pse, ME = qt(1 - alfa / 2, d) * pse,
    SME = qt((1 + (1 - alfa)^(1 / m)) / 2, d) * pse)
}
round(lenth(ef), 3)
```

```
##     s0    PSE     ME    SME 
##  2.644  2.588  6.651 13.503
```


``` r
meio_normal <- function(ef) {
  tibble(termo = names(ef), a = abs(ef)) %>% arrange(a) %>%
    mutate(q = qnorm(0.5 + 0.5 * (row_number() - 0.5) / n())) %>%
    ggplot(aes(q, a, label = termo)) + geom_point() + ggrepel::geom_text_repel() +
    geom_abline(slope = lenth(ef)[["PSE"]], intercept = 0, linetype = "dashed")
}
meio_normal(ef)
```

#### Blocos pelo contraste definidor


``` r
blocos_2k <- function(X, geradores) {     # geradores: nomes de colunas de X, p.ex. c("ABC", "AD")
  s <- X[, geradores, drop = FALSE]
  apply(s > 0, 1, function(z) paste0(as.integer(z), collapse = ""))   # um rótulo por bloco
}
b4 <- blocos_2k(X4, c("ABD", "BCD"))     # 2^4 em 4 blocos de 4
split(names(b4), b4)
```

```
## $`00`
## [1] "(1)" "abc" "bd"  "acd"
## 
## $`01`
## [1] "ab"  "c"   "ad"  "bcd"
## 
## $`10`
## [1] "a"   "bc"  "abd" "cd" 
## 
## $`11`
## [1] "b"    "ac"   "d"    "abcd"
```

``` r
# interação generalizada também confundida: ABD x BCD = A B^2 C D^2 = AC
all(X4[, "ABD"] * X4[, "BCD"] == X4[, "AC"])
```

```
## [1] TRUE
```

Com $ABD$ e $BCD$, perde-se também $AC$ — uma interação dupla. Escolha melhor para 4 blocos de 4 num $2^4$: $ABC$ e $BCD$ (interação generalizada $AD$, ainda dupla — inevitável com 4 blocos de 4, ver Montgomery, 2017, tabela de esquemas de confusão).

#### Os gráficos 3D deste capítulo


``` r
source("planos3d_helpers.R")

# (1) cubo com a média em cada vértice (fatores -1/+1 ou de 2 níveis)
cubo_fatorial(bio24, fatores = c("Relacion", "Catalizador", "Temperatura"),
              resposta = "Rendimiento", letras = c("a", "b", "c"))

# (2) vértices coloridos pelo sinal de um contraste (aqui, a interação AB)
pts <- grade_fatorial() %>%
  mutate(rotulo = yates_rotulo(x1, x2, x3), grupo = ifelse(x1 * x2 > 0, "AB = +", "AB = −"))
plano3d(pts, nomes = c("A", "B", "C"))

# (3) blocos confundidos com ABC: os dois tetraedros
plano3d(grade_fatorial(grupo = function(a, b, c)
          ifelse(a * b * c > 0, "Bloco 2 (ABC = +)", "Bloco 1 (ABC = −)")))
```

No R/RStudio, o gráfico abre no painel *Viewer* e gira com o mouse; num documento R Markdown HTML, vai junto, interativo.

#### Álgebra das palavras: relação definidora, resolução, aliases


``` r
# Álgebra das palavras de um fracionado 2^(k-p): cada letra satisfaz A^2 = I, então o
# produto de duas palavras é a DIFERENÇA SIMÉTRICA dos conjuntos de letras.
letras_de <- function(p) setdiff(strsplit(p, "")[[1]], "I")
mult_palavra <- function(p, q) {
  a <- letras_de(p); b <- letras_de(q)
  r <- sort(c(setdiff(a, b), setdiff(b, a)))
  if (length(r) == 0) "I" else paste(r, collapse = "")
}
# Relação definidora: os p geradores e TODOS os seus produtos (2^p - 1 palavras)
relacao_definidora <- function(geradores) {
  pal <- character(0)
  for (m in seq_along(geradores))
    for (cb in combn(geradores, m, simplify = FALSE)) pal <- c(pal, Reduce(mult_palavra, cb))
  unique(pal)
}
resolucao <- function(geradores) min(nchar(relacao_definidora(geradores)))
# Aliases de um efeito: o efeito multiplicado por cada palavra da relação definidora
aliases_de <- function(efeito, geradores)
  vapply(relacao_definidora(geradores), mult_palavra, character(1), p = efeito)

# Grupos de alias a partir da MATRIZ do desenho (colunas +-1): dois efeitos são aliases
# quando têm a mesma coluna de sinais (a menos do sinal global)
grupos_alias <- function(base, letras = names(base)) {
  todos <- list(I = rep(1, nrow(base)))
  for (m in seq_along(letras)) for (cb in combn(letras, m, simplify = FALSE))
    todos[[paste(cb, collapse = "")]] <- Reduce(`*`, base[cb])
  chave <- map_chr(todos, ~ paste(.x[1] * .x, collapse = ""))
  g <- split(names(todos), chave)
  g[order(map_int(g, ~ min(nchar(.x))))]
}
# Tabela "transposta" (variáveis nas linhas), útil para caminhos e desenhos com muitas corridas
transpor <- function(d, prefixo = "") {
  m <- t(as.matrix(d)); colnames(m) <- paste0(prefixo, seq_len(ncol(m)))
  as_tibble(m) %>% mutate(` ` = rownames(m), .before = 1)
}
```

#### Usando as funções


``` r
mult_palavra("A", "ABCD")                  # A · ABCD = BCD
```

```
## [1] "BCD"
```

``` r
relacao_definidora(c("ABD", "ACE"))        # inclui a interação generalizada BCDE
```

```
## [1] "ABD"  "ACE"  "BCDE"
```

``` r
resolucao(c("ABCE", "BCDF"))               # 2^(6-2): resolução IV
```

```
## [1] 4
```

``` r
aliases_de("AB", c("ABD", "ACE"))          # AB · I = D, BCE, ACDE
```

```
##    ABD    ACE   BCDE 
##    "D"  "BCE" "ACDE"
```

- `mult_palavra()` é a **diferença simétrica** dos conjuntos de letras — a tradução direta de $A^2 = I$.
- `grupos_alias()` faz o mesmo a partir da **matriz do desenho** (colunas $\pm1$): agrupa efeitos com a mesma coluna de sinais. Serve para qualquer conjunto de corridas, inclusive a dobra ou um histórico irregular — onde não há relação definidora.

#### Construir uma fração, sua alternativa e a dobra


``` r
# 2^(4-1) com gerador D = ABC: escreve-se o 2^3 completo em A, B, C e define-se D
fr <- expand_grid(A = c(-1, 1), B = c(-1, 1), C = c(-1, 1)) %>% mutate(D = A * B * C)
fr_alt   <- fr %>% mutate(D = -D)             # fração alternativa (I = -ABCD)
fr_dobra <- -fr                               # dobra completa (todos os sinais)
set.seed(14); fr[sample(nrow(fr)), ]          # ordem de execução SORTEADA
```

```
## # A tibble: 8 × 4
##       A     B     C     D
##   <dbl> <dbl> <dbl> <dbl>
## 1    -1    -1    -1    -1
## 2     1     1     1     1
## 3    -1     1    -1     1
## 4    -1     1     1    -1
## 5     1    -1     1    -1
## 6    -1    -1     1     1
## 7     1    -1    -1     1
## 8     1     1    -1    -1
```

O sorteio da ordem é o que garante que deriva do equipamento não se confunda com nenhuma coluna. Para escolher **outra** fração do biodiesel: `bio %>% filter(A * B * C * D == -1)`.

#### Blocos de um $3^k$ e os gráficos 3D


``` r
# 3^3 em 3 blocos confundindo ABC: L = (i + j + k) mod 3, níveis i, j, k em {0, 1, 2}
t33 <- crossing(i = 0:2, j = 0:2, k = 0:2) %>% mutate(bloco = (i + j + k) %% 3)
# confundindo AB^2C em vez disso:            mutate(bloco = (i + 2*j + k) %% 3)

# Gráficos 3D interativos (Livro/planos3d_helpers.R), em unidades codificadas -1, 0, +1
source("planos3d_helpers.R")
plano3d(grade_fatorial(c(-1, 0, 1),
                       grupo = function(a, b, c) paste("Bloco", ((a+1) + (b+1) + (c+1)) %% 3)))
plano3d(grade_fatorial(c(-1, 1), grupo = function(a, b, c) ifelse(a*b*c > 0, "I = +ABC", "I = -ABC")))
```

- `grade_fatorial()` gera todas as combinações de 3 fatores; `grupo` pinta blocos ou frações.
- `plano3d()` aceita `conectar = list(c(i, j))` para ligar pontos (os braços do CCD) e colunas `rotulo` e `info` (texto no mouse).
- `superficie3d(f, pontos = ...)` desenha uma superfície ajustada `f(x1, x2)` com os pontos observados.

#### Um CCD e a análise canônica, sem pacote


``` r
ccd_codificado <- function(k, nc = 5, alfa = (2^k)^(1/4)) {
  fat <- as_tibble(expand.grid(rep(list(c(-1, 1)), k))) %>% setNames(paste0("x", 1:k))
  ax  <- map_dfr(1:k, function(j) { m <- matrix(0, 2, k); m[, j] <- c(-alfa, alfa)
                                      as_tibble(m, .name_repair = ~ paste0("x", 1:k)) })
  cen <- as_tibble(matrix(0, nc, k, dimnames = list(NULL, paste0("x", 1:k))))
  bind_rows(fat %>% mutate(tipo = "fatorial"), ax %>% mutate(tipo = "axial"), cen %>% mutate(tipo = "central"))
}
canonica <- function(fit, vars) {                 # fit: lm com I(x^2) e x1:x2
  cf <- coef(fit); k <- length(vars); b <- cf[vars]; B <- diag(cf[paste0("I(", vars, "^2)")], k)
  for (i1 in 1:(k - 1)) for (i2 in (i1 + 1):k)
    B[i1, i2] <- B[i2, i1] <- cf[paste0(vars[i1], ":", vars[i2])] / 2
  xs <- -0.5 * solve(B, b); e <- eigen(B)
  list(x_s = xs, y_s = unname(cf[1] + 0.5 * sum(xs * b)), lambda = e$values,
       natureza = if (all(e$values < 0)) "máximo" else if (all(e$values > 0)) "mínimo" else "sela")
}
nrow(ccd_codificado(3, nc = 6)); canonica(m2, c("u1", "u2"))$natureza
```

```
## [1] 20
```

```
## [1] "máximo"
```

#### Do gradiente ao ponto estacionário, na mão (unidades naturais)


``` r
modelo_rsm <- lm(energia ~ Velocidad + angulo + I(Velocidad^2) + I(angulo^2) +
                    Velocidad:angulo, data = energia)
b <- coef(modelo_rsm)
A_hess <- matrix(c(2*b["I(Velocidad^2)"], b["Velocidad:angulo"],
                    b["Velocidad:angulo"], 2*b["I(angulo^2)"]), 2, 2)   # Hessiana = 2B
rhs     <- c(-b["Velocidad"], -b["angulo"])
solve(A_hess, rhs)          # ponto estacionário (V, ângulo): o mesmo das unidades codificadas
```

```
## [1]  3.282264 56.358108
```

``` r
canonica(modelo_rsm_cod, c("z1", "z2"))$natureza
```

```
## [1] "sela"
```

O ponto estacionário **não depende** da codificação (a mesma sela em unidades naturais); os coeficientes sim. A codificação importa para o **caminho de máxima subida** e para o raio: em unidades naturais, "um passo" em m/s e em graus não são comparáveis.

#### Varrendo a grade para achar o mínimo prático


``` r
grade_fina <- expand_grid(
  Velocidad = seq(2.3, 4.5, length.out = 100),
  angulo    = seq(20, 60, length.out = 100)
)
grade_fina$pred <- predict(modelo_rsm, newdata = grade_fina)
grade_fina %>% slice_min(pred, n = 1)
```

```
## # A tibble: 1 × 3
##   Velocidad angulo   pred
##       <dbl>  <dbl>  <dbl>
## 1       4.5   58.8 0.0274
```

Varrer uma grade fina **dentro** da região e tomar o mínimo é a forma mais honesta de otimizar quando o ponto estacionário é sela ou cai fora da região. A análise de *ridge* (Cap. 7 do livro) refina isso: o melhor ponto em cada raio a partir do centro.

## Resumo do capítulo

- Fatoriais $2^k$ estimam todos os efeitos com o menor número de corridas possível; cada efeito
  tem 1 grau de liberdade, e sua magnitude é o dobro do coeficiente de regressão correspondente.
- Sem repetição, o princípio da esparsidade dos efeitos permite separar sinal de ruído por meios
  gráficos (half-normal, Pareto) e formais (margem de erro de Lenth), ainda que com menos poder do
  que uma análise replicada.
- Confusão sacrifica deliberadamente um efeito de interação (idealmente de ordem alta) para
  viabilizar blocos menores; confusão parcial, usando geradores diferentes por repetição, evita
  perder qualquer efeito por completo.
- $3^k$ generaliza a lógica de $2^k$ para fatores de três níveis, com confusão via contrastes de
  grau único como $AB^2$; fracionados $2^{k-p}$ generalizam a lógica de confusão para os próprios
  efeitos de tratamento, classificados por resolução (III, IV, V) segundo a "qualidade" do
  aliasamento resultante. Com $p \geq 2$ geradores, a relação definidora inclui as interações
  generalizadas (os produtos dos geradores), e a resolução é a menor palavra de todas elas.
- O Capítulo 7 retoma esses mesmos fatoriais para responder a uma pergunta diferente: não "o que
  importa?", mas "qual é o ótimo?".
- **Controlado × não controlado:** a confusão planejada tem mapa (a relação definidora e a
  resolução dizem o que está misturado com o quê); a confusão de registros históricos espalha cada
  interação por todos os efeitos, como mostra a matriz de aliases.

