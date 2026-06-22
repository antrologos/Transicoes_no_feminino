# -*- coding: utf-8 -*-
"""
Gráficos das derivadas do Índice de Informação Mútua (M)
em relação à marginal P(x).

Resultados (logaritmo natural):
    dL_x/dP(x) = - sum_y P(y|x)^2 / P(y)          (sempre <= -1 < 0)
    dM /dP(x)  = L_x - 1                            (muda de sinal em L_x = 1)

Exemplo didático (2 grupos x in {A,B}, y binário in {F,M}):
    P(F|A) = 0.95   (grupo A fortemente "F")
    P(F|B) = 0.05   (grupo B fortemente "M")
Variamos p = P(A) em (0,1), com P(B) = 1-p, mantendo P(y|x) FIXAS.
    P(F) = p*0.95 + (1-p)*0.05 = 0.05 + 0.90 p
"""
import numpy as np
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import base64, json, os

OUT = os.path.dirname(os.path.abspath(__file__))

# --- composições internas (FIXAS) ---
pFA, pFB = 0.95, 0.05          # P(F|A), P(F|B)
pMA, pMB = 1 - pFA, 1 - pFB    # P(M|A), P(M|B)

p = np.linspace(1e-3, 1 - 1e-3, 2000)   # p = P(A)
pF = p * pFA + (1 - p) * pFB             # P(F)
pM = 1 - pF                              # P(M)

# L_A = sum_y P(y|A) ln(P(y|A)/P(y))
L_A = pFA * np.log(pFA / pF) + pMA * np.log(pMA / pM)

# dL_A/dP(A) = -(P(F|A)^2/P(F) + P(M|A)^2/P(M))
dL = -(pFA**2 / pF + pMA**2 / pM)

# dM/dP(A) = L_A - 1
dM = L_A - 1.0

# ponto onde L_A = 1  (raiz de dM)
idx = np.argmin(np.abs(dM))
p_cross = p[idx]
# refino por interpolação linear do zero de dM
sign_change = np.where(np.diff(np.sign(dM)))[0]
if len(sign_change):
    i = sign_change[0]
    p_cross = p[i] - dM[i] * (p[i+1]-p[i])/(dM[i+1]-dM[i])

# ------------------------------------------------------------------
# FIGURA 1 : dL_x/dP(x)  -- sempre negativa
# ------------------------------------------------------------------
fig1, ax = plt.subplots(figsize=(8, 4.6))
ax.plot(p, dL, color="#c0392b", lw=2.4, label=r"$\partial L_A/\partial P(A)$")
ax.axhline(-1, color="#7f8c8d", ls="--", lw=1.2, label=r"piso $=-1$ (em $P(\cdot|A)=P(\cdot)$)")
ax.fill_between(p, dL, 0, color="#e74c3c", alpha=0.12)
ax.axhline(0, color="black", lw=0.8)
ax.set_xlabel(r"$p = P(A)$  (peso/tamanho do grupo A)")
ax.set_ylabel(r"$\partial L_A/\partial P(A)$")
ax.set_title(r"Derivada de $L_x$: SEMPRE NEGATIVA  $\;\leq -1$", fontsize=12)
ax.text(0.5, dL.min()*0.55, "região NEGATIVA\n(toda a curva)",
        ha="center", color="#c0392b", fontsize=11, weight="bold")
ax.legend(loc="lower left", framealpha=0.95)
ax.grid(alpha=0.25)
fig1.tight_layout()
fig1.savefig(os.path.join(OUT, "fig1_dL.png"), dpi=140)

# ------------------------------------------------------------------
# FIGURA 2 : dM/dP(x) = L_x - 1  -- muda de sinal
# ------------------------------------------------------------------
fig2, ax = plt.subplots(figsize=(8, 4.6))
ax.plot(p, dM, color="#2c3e50", lw=2.6, label=r"$\partial M/\partial P(A)=L_A-1$")
ax.plot(p, L_A, color="#2980b9", lw=1.6, ls=":", label=r"$L_A$ (divergência KL)")
ax.axhline(0, color="black", lw=0.9)

pos = dM >= 0
ax.fill_between(p, dM, 0, where=pos,  color="#27ae60", alpha=0.22)
ax.fill_between(p, dM, 0, where=~pos, color="#e74c3c", alpha=0.18)

ax.axvline(p_cross, color="#8e44ad", ls="--", lw=1.3)
ax.plot([p_cross], [0], "o", color="#8e44ad", ms=7)
ax.annotate(r"$L_A=1\;\Rightarrow\;\partial M/\partial P(A)=0$" + f"\n$p\\approx{p_cross:.3f}$",
            xy=(p_cross, 0), xytext=(p_cross+0.06, dM.min()*0.45),
            color="#8e44ad", fontsize=10,
            arrowprops=dict(arrowstyle="->", color="#8e44ad"))

ax.text(p_cross*0.45, dM.max()*0.55, "POSITIVA\n$L_A>1$\n(aumentar $P(A)$ ↑ $M$)",
        ha="center", color="#1e8449", fontsize=10, weight="bold")
ax.text((p_cross+1)/2 + 0.05, dM.min()*0.55, "NEGATIVA\n$L_A<1$\n(aumentar $P(A)$ ↓ $M$)",
        ha="center", color="#c0392b", fontsize=10, weight="bold")

ax.set_xlabel(r"$p = P(A)$  (peso/tamanho do grupo A)")
ax.set_ylabel(r"$\partial M/\partial P(A)$")
ax.set_title(r"Derivada de $M$: muda de sinal em $L_x = 1$ (nat)", fontsize=12)
ax.legend(loc="upper right", framealpha=0.95)
ax.grid(alpha=0.25)
fig2.tight_layout()
fig2.savefig(os.path.join(OUT, "fig2_dM.png"), dpi=140)

# ------------------------------------------------------------------
# base64 para embutir no HTML + valores-chave
# ------------------------------------------------------------------
def b64(fname):
    with open(os.path.join(OUT, fname), "rb") as f:
        return base64.b64encode(f.read()).decode()

meta = {
    "p_cross": round(float(p_cross), 4),
    "fig1": b64("fig1_dL.png"),
    "fig2": b64("fig2_dM.png"),
}
with open(os.path.join(OUT, "_figs.json"), "w") as f:
    json.dump(meta, f)

print("p_cross (L_A=1):", round(float(p_cross), 4))
print("dL range:", round(float(dL.min()),3), "..", round(float(dL.max()),3))
print("dM range:", round(float(dM.min()),3), "..", round(float(dM.max()),3))
print("L_A range:", round(float(L_A.min()),3), "..", round(float(L_A.max()),3))
print("figuras e _figs.json gerados em", OUT)
