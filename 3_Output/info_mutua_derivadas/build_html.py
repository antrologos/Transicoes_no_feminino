# -*- coding: utf-8 -*-
"""Gera um HTML self-contained (imagens em base64 + MathJax) a partir dos
resultados. Abra info_mutua_derivadas.html em qualquer navegador."""
import json, os

OUT = os.path.dirname(os.path.abspath(__file__))
with open(os.path.join(OUT, "_figs.json")) as f:
    M = json.load(f)

fig1 = "data:image/png;base64," + M["fig1"]
fig2 = "data:image/png;base64," + M["fig2"]
pc   = M["p_cross"]

HTML = r"""<!DOCTYPE html>
<html lang="pt-BR">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Derivadas do Índice de Informação Mútua M</title>
<script>
window.MathJax = {
  tex: {inlineMath: [['$','$']], displayMath: [['$$','$$']]},
  svg: {fontCache: 'global'}
};
</script>
<script src="https://cdn.jsdelivr.net/npm/mathjax@3/es5/tex-svg.js" async></script>
<style>
 body{font-family:-apple-system,Segoe UI,Roboto,Helvetica,Arial,sans-serif;
      max-width:900px;margin:0 auto;padding:32px 22px;color:#1a1a1a;line-height:1.6;}
 h1{font-size:1.9em;border-bottom:3px solid #2c3e50;padding-bottom:.3em;}
 h2{font-size:1.4em;margin-top:1.8em;color:#2c3e50;border-bottom:1px solid #ddd;padding-bottom:.2em;}
 h3{font-size:1.12em;color:#34495e;margin-top:1.3em;}
 blockquote{border-left:4px solid #8e44ad;background:#f7f3fb;margin:1em 0;
            padding:.6em 1em;border-radius:0 6px 6px 0;color:#3a2a4a;}
 table{border-collapse:collapse;width:100%;margin:1em 0;font-size:.95em;}
 th,td{border:1px solid #cbd5e0;padding:8px 10px;text-align:left;}
 th{background:#2c3e50;color:#fff;}
 tr:nth-child(even){background:#f5f7fa;}
 code{background:#eef1f4;padding:1px 5px;border-radius:4px;font-size:.92em;}
 img{max-width:100%;height:auto;display:block;margin:1.2em auto;
     border:1px solid #e2e8f0;border-radius:8px;box-shadow:0 2px 10px rgba(0,0,0,.08);}
 .box{background:#fbfcfd;border:1px solid #e2e8f0;border-radius:8px;padding:.4em 1em;margin:1em 0;}
 .pos{color:#1e8449;font-weight:bold;} .neg{color:#c0392b;font-weight:bold;}
 .tag{display:inline-block;background:#8e44ad;color:#fff;border-radius:12px;
      padding:2px 10px;font-size:.78em;margin-right:6px;}
 footer{margin-top:3em;border-top:1px solid #ddd;padding-top:1em;color:#777;font-size:.85em;}
</style>
</head>
<body>

<h1>Derivadas do Índice de Informação Mútua $M$ em relação a $P(x)$</h1>

<p>
<span class="tag">6 agentes matemáticos</span>
<span class="tag">triplo-check ×2</span>
<span class="tag">2 revisores</span>
<span class="tag">verificação numérica ~1e-11</span>
</p>

<h2>1. O objeto de estudo</h2>
<p>O <b>Índice de Informação Mútua</b> (em teoria da informação, $I(X;Y)$; em segregação, o
<i>Mutual Information Index</i> $M$) é a média ponderada pelas marginais $P(x)$ dos termos locais $L_x$:</p>
$$L_x = \sum_{y} P(y\mid x)\,\ln\frac{P(y\mid x)}{P(y)}\qquad\qquad M = \sum_{x} P(x)\,L_x$$
<p>Cada $L_x$ é a <b>divergência de Kullback–Leibler</b> entre a composição do grupo $x$ e a marginal:
$L_x = D_{\mathrm{KL}}\big(P(\cdot\mid x)\,\Vert\,P(\cdot)\big)\ge 0$.</p>
<blockquote><b>Nota.</b> A forma correta é a soma <i>ponderada</i> $M=\sum_x P(x)L_x$ (e não
$\sum_x L_x$) — é a única que reproduz $I(X;Y)=\sum_{x,y}P(x,y)\ln\frac{P(x,y)}{P(x)P(y)}$.
Usamos <b>logaritmo natural</b> ($\ln$).</blockquote>

<h2>2. A hipótese-chave</h2>
<table>
<tr><th>Quantidade</th><th>Papel na diferenciação</th></tr>
<tr><td>$P(y\mid x)$ — composição interna do grupo</td><td><b>FIXA</b></td></tr>
<tr><td>$P(x)$ — peso/tamanho do grupo</td><td><b>VARIÁVEL</b></td></tr>
<tr><td>$P(y)=\sum_{x'}P(x')P(y\mid x')$ — marginal</td><td><b>DEPENDE de $P(x)$</b></td></tr>
</table>
<p>O elo de dependência é o $P(y)$ no denominador do log. O fato fundamental:</p>
$$\frac{\partial P(y)}{\partial P(x)} = P(y\mid x)$$
<blockquote>Tratamos $P(x)$ como variável <b>livre</b> (derivada parcial irrestrita). A restrição
$\sum_x P(x)=1$ é discutida na Seção 6 — ela não muda as fórmulas, só a leitura do sinal.</blockquote>

<h2>3. Derivada de $L_x$ — passo a passo</h2>
<p><b>Passo 1 — separar a constante</b> (pois $P(y\mid x)$ é fixa):</p>
$$L_x = \underbrace{\sum_y P(y\mid x)\ln P(y\mid x)}_{\text{constante}} - \sum_y P(y\mid x)\,\ln P(y)$$
<p><b>Passo 2 — regra da cadeia</b> (só $P(y)$ depende de $P(x)$):</p>
$$\frac{\partial L_x}{\partial P(x)} = -\sum_y P(y\mid x)\cdot\frac{1}{P(y)}\cdot\frac{\partial P(y)}{\partial P(x)}$$
<p><b>Passo 3 — substituir $\partial P(y)/\partial P(x)=P(y\mid x)$:</b></p>
<div class="box">
$$\boxed{\;\frac{\partial L_x}{\partial P(x)} = -\sum_{y}\frac{P(y\mid x)^2}{P(y)} = -\bigl(1+\chi^2_x\bigr)\;}$$
</div>
<p>com $\chi^2_x=\sum_y\frac{(P(y\mid x)-P(y))^2}{P(y)}\ge 0$ (qui-quadrado de Pearson). A identidade
sai expandindo o quadrado e usando $\sum_y P(y\mid x)=\sum_y P(y)=1$.</p>
<h3>Sinal — sempre negativa</h3>
<p>Por Cauchy–Schwarz, $\sum_y P(y\mid x)^2/P(y)\ge 1$, logo
$\dfrac{\partial L_x}{\partial P(x)}=-(1+\chi^2_x)\le -1<0$. <span class="neg">Estritamente negativa</span>,
com piso $-1$ atingido quando $P(\cdot\mid x)=P(\cdot)$. Aumentar $P(x)$ puxa $P(y)$ para $P(y\mid x)$,
reduzindo a divergência $L_x$.</p>

<h2>4. Derivada de $M$ — passo a passo</h2>
<p><b>Passo 1 — regra do produto</b> em $M=\sum_{x'}P(x')L_{x'}$:</p>
$$\frac{\partial M}{\partial P(x)}=\underbrace{\sum_{x'}\frac{\partial P(x')}{\partial P(x)}L_{x'}}_{\text{(i) direto}}
+\underbrace{\sum_{x'}P(x')\frac{\partial L_{x'}}{\partial P(x)}}_{\text{(ii) indireto via }P(y)}$$
<p><b>Passo 2 — efeito direto (i):</b> como $\partial P(x')/\partial P(x)=\delta_{x'x}$, sobra $\;\text{(i)}=L_x$.</p>
<p><b>Passo 3 — efeito indireto (ii):</b> com $\dfrac{\partial L_{x'}}{\partial P(x)}=-\sum_y P(y\mid x')\dfrac{P(y\mid x)}{P(y)}$,</p>
$$\text{(ii)}=-\sum_y \frac{P(y\mid x)}{P(y)}\underbrace{\sum_{x'}P(x')P(y\mid x')}_{=\,P(y)}
=-\sum_y P(y\mid x)=-1$$
<p>(o $P(y)$ cancela; $\sum_y P(y\mid x)=1$). <b>Passo 4 — somar:</b></p>
<div class="box">
$$\boxed{\;\frac{\partial M}{\partial P(x)} = L_x - 1\;}$$
</div>
<p>Toda a complexidade do efeito indireto colapsa na constante $-1$.</p>
<h3>Sinal</h3>
<p>Como $L_x\ge 0$:&nbsp;
<span class="pos">$\partial M/\partial P(x)>0 \iff L_x>1$ nat</span>&nbsp;|&nbsp;
<span class="neg">$\partial M/\partial P(x)<0 \iff L_x<1$ nat</span>&nbsp;|&nbsp; zero em $L_x=1$.</p>

<h2>5. Verificação numérica</h2>
<p>Exemplo $P(F|A)=0.8,\,P(F|B)=0.3,\,P(A)=0.4,\,P(B)=0.6\Rightarrow P(F)=P(M)=0.5$:</p>
<table>
<tr><th>Derivada</th><th>Fórmula fechada</th><th>Diferença finita ($h=10^{-6}$)</th><th>Erro</th></tr>
<tr><td>$\partial L_A/\partial P(A)$</td><td>$-(0.8^2/0.5+0.2^2/0.5)=-1.36$</td><td>$-1.3600000000058$</td><td>$5.8\times10^{-12}$</td></tr>
<tr><td>$\partial M/\partial P(A)$</td><td>$L_A-1=-0.80726$</td><td>$-0.80726$</td><td>$3.4\times10^{-11}$</td></tr>
</table>

<h2>6. Duas ressalvas dos revisores</h2>
<p><b>(a) Base do logaritmo.</b> A constante "$1$" é artefato do $\ln$. Em base $b$:
$\;\partial M/\partial P(x)=L_x-\frac{1}{\ln b}$. Em <b>bits</b> ($b=2$): $L_x-1.4427$.</p>
<p><b>(b) Restrição $\sum_x P(x)=1$.</b> Sob normalização, o relevante é <b>mover massa</b> de $x_j$ para $x_i$;
a constante cancela:
$\;\partial M/\partial P(x_i)-\partial M/\partial P(x_j)=L_{x_i}-L_{x_j}$. O critério passa a ser
<b>comparar os $L_x$ entre si</b> (mover peso para o de maior $L_x$ aumenta $M$). No ótimo
(Lagrange / Blahut–Arimoto) todos os $L_x$ do suporte se igualam a $1+\lambda$.</p>

<h2>7. Gráficos e leitura do sinal</h2>
<p>Exemplo com mudança de sinal: $P(F|A)=0.95,\;P(F|B)=0.05$, variando $p=P(A)$, $P(B)=1-p$,
$P(F)=0.05+0.90\,p$.</p>

<h3>Figura 1 — $\partial L_x/\partial P(x)$: sempre negativa</h3>
<img src="__FIG1__" alt="Derivada de L_x">
<p>A curva fica inteiramente $\le -1$, confirmando $-(1+\chi^2_x)$. Aumentar o grupo <b>sempre</b> reduz $L_x$.</p>

<h3>Figura 2 — $\partial M/\partial P(x)=L_x-1$: muda de sinal</h3>
<img src="__FIG2__" alt="Derivada de M">
<ul>
<li><span class="pos">Verde (POSITIVA)</span>, $p<__PC__$: grupo $A$ pequeno e distinto ($L_A>1$) → aumentar $P(A)$ <b>eleva</b> $M$.</li>
<li><span class="neg">Vermelho (NEGATIVA)</span>, $p>__PC__$: grupo $A$ domina ($L_A<1$) → aumentar $P(A)$ <b>reduz</b> $M$.</li>
<li>Cruzamento em $p\approx __PC__$, onde $L_A=1$ e $\partial M/\partial P(A)=0$.</li>
</ul>

<h2>8. Resumo executivo</h2>
<div class="box">
$$\frac{\partial L_x}{\partial P(x)} = -\sum_y \frac{P(y\mid x)^2}{P(y)} = -(1+\chi^2_x)\le -1\quad\text{(sempre negativa)}$$
$$\frac{\partial M}{\partial P(x)} = L_x - 1\qquad\text{positiva}\iff L_x>1\text{ nat};\;\;\text{negativa}\iff L_x<1\text{ nat}$$
</div>

<footer>
Documento gerado com derivações independentes (6 agentes matemáticos + 2 revisores) e
verificação numérica. Logaritmo natural. Ponto de cruzamento $p\approx __PC__$.
</footer>
</body></html>
"""

HTML = (HTML.replace("__FIG1__", fig1)
            .replace("__FIG2__", fig2)
            .replace("__PC__", f"{pc:.3f}"))

dest = os.path.join(OUT, "info_mutua_derivadas.html")
with open(dest, "w", encoding="utf-8") as f:
    f.write(HTML)
print("HTML gerado:", dest, "(", round(len(HTML)/1024, 1), "KB )")
