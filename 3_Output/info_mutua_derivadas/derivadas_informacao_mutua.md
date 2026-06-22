# Derivadas do Índice de Informação Mútua $M$ em relação a $P(x)$

> Documento didático, passo a passo.
> Derivações obtidas por **6 agentes matemáticos** (triplo-check independente para cada derivada)
> e consolidadas por **2 agentes revisores**. Verificação numérica com erro $\sim 10^{-11}$.

---

## 1. O objeto de estudo

O **Índice de Informação Mútua** (em teoria da informação, a informação mútua $I(X;Y)$;
em estudos de segregação, o *Mutual Information Index* $M$) pode ser escrito como uma
**média ponderada** pelas marginais $P(x)$ de termos locais $L_x$:

$$
\boxed{\,L_x = \sum_{y} P(y\mid x)\,\ln\frac{P(y\mid x)}{P(y)}\,}
\qquad\qquad
\boxed{\,M = \sum_{x} P(x)\,L_x\,}
$$

Cada $L_x$ é exatamente a **divergência de Kullback–Leibler** entre a composição interna do
grupo $x$, $P(\cdot\mid x)$, e a marginal global $P(\cdot)$:

$$
L_x = D_{\mathrm{KL}}\!\big(P(\cdot\mid x)\,\Vert\,P(\cdot)\big)\;\ge\;0 .
$$

> **Nota sobre a fórmula de $M$.** Você escreveu "$M=\sum_x L_x$", mas o texto correto da sua
> própria descrição é a **soma ponderada por $P(x)$**, isto é $M=\sum_x P(x)\,L_x$. É esta a
> definição usada aqui (e a única que reproduz $I(X;Y)=\sum_{x,y}P(x,y)\ln\frac{P(x,y)}{P(x)P(y)}$).

Usamos o **logaritmo natural** ($\ln$) em todas as contas — isto deixa as fórmulas mais limpas.
No fim há uma nota sobre como converter para *bits* (base 2).

---

## 2. A hipótese-chave (o que é "função de $P(x)$")

Para derivar, é preciso dizer **o que varia e o que fica fixo**. A modelagem natural — e a única
que torna $M$ uma função bem-definida das marginais — é:

| Quantidade | Papel |
|---|---|
| $P(y\mid x)$ — composição interna de cada grupo | **FIXA** (constante) |
| $P(x)$ — peso/tamanho de cada grupo | **VARIÁVEL** |
| $P(y)=\sum_{x'}P(x')\,P(y\mid x')$ — marginal global | **DEPENDE de $P(x)$** |

É por aqui que $L_x$ e $M$ passam a depender de $P(x)$: o termo $P(y)$ que aparece **no
denominador** dentro do logaritmo é uma média das composições, e portanto muda quando o peso
$P(x)$ muda. O fato fundamental que usaremos o tempo todo é:

$$
P(y)=\sum_{x'}P(x')\,P(y\mid x')
\;\;\Longrightarrow\;\;
\boxed{\;\frac{\partial P(y)}{\partial P(x)} = P(y\mid x)\;}
$$

(ao derivar a soma em $x'$, só sobrevive o termo $x'=x$, cujo coeficiente é $P(y\mid x)$).

> Tratamos os $P(x)$ como variáveis **livres** (derivada parcial irrestrita). A restrição
> $\sum_x P(x)=1$ é discutida à parte na Seção 6 — ela **não** altera as fórmulas, apenas
> a leitura do sinal.

---

## 3. Derivada de $L_x$ — passo a passo

**Objetivo:** $\dfrac{\partial L_x}{\partial P(x)}$.

**Passo 1 — separar a parte constante.** Como $P(y\mid x)$ é fixa:

$$
L_x = \underbrace{\sum_y P(y\mid x)\ln P(y\mid x)}_{\text{constante (não depende de }P(x))}
\;-\; \sum_y P(y\mid x)\,\ln P(y).
$$

**Passo 2 — regra da cadeia.** Só o segundo somatório depende de $P(x)$, e apenas via $P(y)$:

$$
\frac{\partial L_x}{\partial P(x)}
= -\sum_y P(y\mid x)\cdot\frac{1}{P(y)}\cdot\frac{\partial P(y)}{\partial P(x)} .
$$

**Passo 3 — usar $\partial P(y)/\partial P(x)=P(y\mid x)$:**

$$
\frac{\partial L_x}{\partial P(x)}
= -\sum_y P(y\mid x)\cdot\frac{1}{P(y)}\cdot P(y\mid x)
= -\sum_y \frac{P(y\mid x)^2}{P(y)} .
$$

### Resultado 1

$$
\boxed{\;\dfrac{\partial L_x}{\partial P(x)} \;=\; -\sum_{y}\dfrac{P(y\mid x)^2}{P(y)}
\;=\; -\bigl(1+\chi^2_x\bigr)\;}
$$

onde $\chi^2_x=\displaystyle\sum_y\frac{\big(P(y\mid x)-P(y)\big)^2}{P(y)}\ge 0$ é a **divergência
qui-quadrado de Pearson** entre $P(\cdot\mid x)$ e $P(\cdot)$.

**Por que $-\sum_y P(y\mid x)^2/P(y)=-(1+\chi^2_x)$?** Expandindo o quadrado e usando
$\sum_y P(y\mid x)=1$ e $\sum_y P(y)=1$:

$$
\chi^2_x=\sum_y\frac{P(y\mid x)^2}{P(y)}-2\underbrace{\sum_y P(y\mid x)}_{=1}+\underbrace{\sum_y P(y)}_{=1}
=\sum_y\frac{P(y\mid x)^2}{P(y)}-1 .
$$

### Sinal de $\partial L_x/\partial P(x)$

Por Cauchy–Schwarz, $\sum_y P(y\mid x)^2/P(y)\ge\big(\sum_y P(y\mid x)\big)^2/\sum_y P(y)=1$. Logo:

$$
\frac{\partial L_x}{\partial P(x)} = -(1+\chi^2_x)\;\le\;-1\;<\;0
\quad\textbf{(SEMPRE NEGATIVA).}
$$

A igualdade $=-1$ ocorre só quando $P(\cdot\mid x)=P(\cdot)$ (o grupo $x$ tem a mesma composição
do todo, i.e. não carrega informação). **Interpretação:** aumentar o peso $P(x)$ puxa a marginal
$P(y)$ na direção de $P(y\mid x)$, reduzindo a divergência $L_x$ — por isso $L_x$ sempre **decresce**.

---

## 4. Derivada de $M$ — passo a passo

**Objetivo:** $\dfrac{\partial M}{\partial P(x)}$, com $M=\sum_{x'}P(x')\,L_{x'}$.

**Passo 1 — regra do produto.** Há dois efeitos:

$$
\frac{\partial M}{\partial P(x)}
=\underbrace{\sum_{x'}\frac{\partial P(x')}{\partial P(x)}\,L_{x'}}_{\text{(i) efeito direto}}
\;+\;\underbrace{\sum_{x'}P(x')\,\frac{\partial L_{x'}}{\partial P(x)}}_{\text{(ii) efeito indireto via }P(y)} .
$$

**Passo 2 — efeito direto (i).** Como $\partial P(x')/\partial P(x)=\delta_{x'x}$, só resta $x'=x$:

$$
\text{(i)} = L_x .
$$

**Passo 3 — efeito indireto (ii).** Para cada $x'$, repetindo o raciocínio da Seção 3
(agora com $P(y\mid x')$ fixo e derivando o $P(y)$ comum):

$$
\frac{\partial L_{x'}}{\partial P(x)} = -\sum_y P(y\mid x')\,\frac{P(y\mid x)}{P(y)} .
$$

Somando com peso $P(x')$ e **trocando a ordem dos somatórios**:

$$
\text{(ii)} = -\sum_{x'}P(x')\sum_y \frac{P(y\mid x')\,P(y\mid x)}{P(y)}
= -\sum_y \frac{P(y\mid x)}{P(y)}\underbrace{\sum_{x'}P(x')\,P(y\mid x')}_{=\,P(y)} .
$$

O $P(y)$ que aparece **cancela** com o denominador, e usamos $\sum_y P(y\mid x)=1$:

$$
\text{(ii)} = -\sum_y P(y\mid x)\cdot\frac{P(y)}{P(y)} = -\sum_y P(y\mid x) = -1 .
$$

**Passo 4 — somar os dois efeitos:**

### Resultado 2

$$
\boxed{\;\dfrac{\partial M}{\partial P(x)} \;=\; L_x - 1\;}
\qquad\text{(com }\ln\text{; ver nota de base abaixo).}
$$

Notável: toda a complexidade do efeito indireto colapsa para a constante $-1$.

### Sinal de $\partial M/\partial P(x)$

Como $L_x\ge 0$ é uma divergência KL:

$$
\frac{\partial M}{\partial P(x)} > 0 \iff L_x > 1 \;\text{nat}
\qquad\qquad
\frac{\partial M}{\partial P(x)} < 0 \iff L_x < 1 \;\text{nat}.
$$

- **Positiva** ($L_x>1$): o grupo $x$ é muito "distinto" do todo (KL grande). Aumentar seu peso
  **aumenta** a informação mútua/segregação $M$.
- **Negativa** ($L_x<1$, inclui $L_x=0$, onde vale $-1$): o grupo é pouco distintivo; dar-lhe mais
  peso **reduz** $M$.
- **Zero** em $L_x=1$ exatamente (ponto de inflexão local).

---

## 5. Verificação numérica (triplo-check)

Exemplo $x\in\{A,B\}$, $y\in\{F,M\}$, com $P(F\mid A)=0.8$, $P(F\mid B)=0.3$, $P(A)=0.4$, $P(B)=0.6$
$\Rightarrow P(F)=P(M)=0.5$:

| Quantidade | Fórmula fechada | Diferença finita (h=$10^{-6}$) | Erro |
|---|---|---|---|
| $\partial L_A/\partial P(A)$ | $-(0.8^2/0.5+0.2^2/0.5)=-1.36$ | $-1.3600000000058$ | $5.8\times10^{-12}$ |
| $\partial M/\partial P(A)$ | $L_A-1=0.19274-1=-0.80726$ | $-0.80726$ | $3.4\times10^{-11}$ |

As fórmulas batem com a derivada numérica direta. ✓

---

## 6. Duas ressalvas importantes (dos revisores)

**(a) Unidade / base do logaritmo.** A constante "$1$" em $\partial M/\partial P(x)=L_x-1$ é um
artefato de usar $\ln$. Em base $b$ (com $L_x$ também medido em base $b$):

$$
\frac{\partial M}{\partial P(x)} = L_x - \frac{1}{\ln b}.
$$

Em **bits** ($b=2$): a constante é $1/\ln 2\approx 1.4427$, ou seja $\partial M/\partial P(x)=L_x-1.4427$.
Quem reimplementar em bits e usar "$-1$" comete erro sistemático.

**(b) Restrição $\sum_x P(x)=1$.** As fórmulas acima são as derivadas **parciais irrestritas**
(pedidas no enunciado). Sob a restrição de normalização, o que tem sentido operacional é
**mover massa** de um grupo $x_j$ para outro $x_i$; aí a constante $-1$ **cancela**:

$$
\frac{\partial M}{\partial P(x_i)}-\frac{\partial M}{\partial P(x_j)} = L_{x_i}-L_{x_j}.
$$

Ou seja, sob normalização o critério **não** é "$L_x$ vs $1$", e sim **comparar os $L_x$ entre si**:
deslocar peso para os grupos de **maior** $L_x$ aumenta $M$. No ótimo (condição de Lagrange /
algoritmo de Blahut–Arimoto), todos os $L_x$ do suporte se igualam a um valor comum $1+\lambda$.

---

## 7. Gráficos e leitura do sinal

Exemplo didático com mudança de sinal: $x\in\{A,B\}$, $P(F\mid A)=0.95$, $P(F\mid B)=0.05$,
variando $p=P(A)$ com $P(B)=1-p$ (composições fixas), $P(F)=0.05+0.90\,p$.

### Figura 1 — $\partial L_x/\partial P(x)$: sempre negativa

![Derivada de L_x](fig1_dL.png)

A curva fica **inteiramente abaixo de zero** e nunca passa de $-1$ por cima — confirmando
$\partial L_x/\partial P(x)=-(1+\chi^2_x)\le-1$. Aumentar o tamanho do grupo **sempre** reduz $L_x$.

### Figura 2 — $\partial M/\partial P(x)=L_x-1$: muda de sinal

![Derivada de M](fig2_dM.png)

- **Região verde (POSITIVA)**, $p<0.265$: aqui o grupo $A$ é pequeno e muito distinto do todo
  ($L_A>1$); **aumentar $P(A)$ eleva $M$**.
- **Região vermelha (NEGATIVA)**, $p>0.265$: o grupo $A$ já domina e o todo se parece com ele
  ($L_A<1$); **aumentar $P(A)$ reduz $M$**.
- **Cruzamento em $p\approx 0.265$**, onde $L_A=1$ e $\partial M/\partial P(A)=0$.

---

## 8. Resumo executivo

$$
\boxed{\;\dfrac{\partial L_x}{\partial P(x)} = -\sum_y \dfrac{P(y\mid x)^2}{P(y)} = -(1+\chi^2_x)\;\le\;-1\;}
\qquad\text{(sempre negativa)}
$$

$$
\boxed{\;\dfrac{\partial M}{\partial P(x)} = L_x - 1\;}
\qquad\text{positiva} \iff L_x>1\ \text{nat;}\quad\text{negativa}\iff L_x<1\ \text{nat}
$$
