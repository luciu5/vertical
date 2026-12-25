# Simultaneous pricing with circular production

Use `supply_chain(..., circular = TRUE)` for production with feedback and
supplied primitives. The default DAG validator continues to reject cycles.
This specification retains the definitions of
[markets, contract rights and sourcing](network-economics.md). The proposed
change concerns the accounting of intermediate deliveries and the domain of
the game. It assumes stationary flows, unlimited capacity and automatic
fulfillment. Initial inventories, production lags and financing of work in
progress lie outside this static model.

## 1. Build the economically active graph

Nodes in the interface remain markets. Contract $e$ supplies product $i$
to product $j$ for category $g$. Retain each contract and its control ID
even when several links connect the same products. A common posted quote
still belongs to one supplier product. Permit within-market deliveries,
including own use with an explicit internal valuation. A cycle between
markets need not imply any physical cycle between products.

1. Begin with enabled products and links. Repeatedly remove products missing
   a required category's last eligible source and their incident links until
   the set stabilizes. This computes the greatest structurally feasible set.
   Mutually supplied products can survive this step.
2. Apply existing final choice-set and new-category checks. Start at all
   surviving final offerings and trace every eligible input recursively,
   visiting each product once. Give unneeded components zero activity.
   Retain only live controls and validate their ownership and conduct.
3. Find strongly connected components (SCCs) of the **live product graph**
   with supplier-to-buyer arrows. Collapse SCCs for ordering only. A singleton
   without a self-loop uses the ordinary DAG pass. A singleton with a
   self-loop requires the same productivity check as a larger cycle.

Repeat after each structural edit and in every required disagreement. Save
disabled primitives for restoration. Structural feasibility alone says
nothing about how much gross output is needed.

## 2. Conditional allocation at fixed strategic choices

Let $z$ contain final Bertrand prices, distinct external posted quotes and
one transfer per negotiated link. A seller chooses its unilateral controls
simultaneously with other sellers and bilateral negotiations. During a
deviation freeze all other strategic choices. Compute sourcing, auction
outcomes and deliveries according to their specified rules. No downstream
price best response enters a seller's derivative.

Use the package tariff convention $d_e=w_e/(1-\tau_e)+t_e$ with positive
delivered prices and $\tau_e<1$. Internal valuations are exogenous to the
deviation. For category requirement $a$, weights $\omega_e$, elasticity
$\sigma>1$, utilities $v_e$ and slope $\gamma>0$, the indices are

$$
 P_C=\left(\sum_e\omega_e d_e^{1-\sigma}\right)^{1/(1-\sigma)},
 \qquad
 P_L=K-\gamma^{-1}\log\sum_e\exp(v_e-\gamma d_e).
$$

Use $h_e=a\,\partial P/\partial d_e$ and
$u_j=c_j+\sum_g a_{jg}P_{jg}$. Unit costs are local at given quotes.
An endogenous internal opportunity cost would require an additional
system of equations. Keep the Logit normalization fixed in disagreement
and include its resource adjustment only once through $u_j$.

Evaluate final sales $y$ and realized retail receipts per unit $p$ using
each market's demand and conduct. Intermediate-only products have $y_i=0$.
For $H_{ij}=\sum_{e:i\to j} h_e$ and $M=I-H$, solve

$$
 Mq=y,\qquad x_e=h_e q_j.
$$

In reverse topological order of the collapsed graph solve each block

$$
 (I-H_{CC})q_C=y_C+\sum_{D:C\to D} H_{CD}q_D.
$$

This counts a dual-use product's final sales once and accumulates every
intermediate delivery. Use sparse solves without forming an inverse.

## 3. Productivity and the domain of deviations

Require $\rho(H_{CC})<1$ for every live SCC. With nonnegative $H$, this
makes the geometric series $\sum_{k\ge0} H^k$ converge and gives a unique
nonnegative solution. Conversely, in a live irreducible block with positive
demand somewhere on its right-hand side $b$, a positive left Perron vector
$v$ gives $(1-\rho)v^\top q_C=v^\top b>0$. Thus no nonnegative finite
solution exists at or above one. A nonsingular matrix alone is insufficient.

**A productive baseline may fail under a unilateral price change.** As a
first supported domain, certify productivity over all admissible prices
separately for the active game and every disagreement. For each category
let $s_e$ denote the normalized CES expenditure share or Logit probability.
For CES,

$$
 h_e=a\,s_e P_C/d_e
     =a\,\omega_e^{-1/(\sigma-1)}s_e^{\sigma/(\sigma-1)}.
$$

For Logit $h_e=a s_e$. Replace $s_e$ by one to get a constant upper bound
per edge. Aggregate these bounds to $\bar H$. A positive vector $r$ with
$\bar H_{CC} r < r$ componentwise certifies productivity throughout the
block by a weighted maximum norm. A sharper test uses a positive vector of
product weights $l$ and checks, for every buyer $j$ in the block,

$$
 \sum_g \max_{e\in E_{jg},\ i(e)\in C}
   l_{i(e)}\bar h_e < l_j
$$

with an empty maximum equal to zero. This bounds $(H_{CC}^\top l)_j$
because shares sum to one and $s_e^{\sigma/(\sigma-1)}\le s_e$.
The second test avoids treating every substitute as simultaneously dominant.

Report an inconclusive bound separately from demonstrated nonproductivity.
Permit pointwise conditional accounting when certified at the evaluated
prices. Withhold unrestricted strategic equilibrium claims without a
uniform certificate or another proof covering the deviation domain.
Silently dropping an infeasible trial can manufacture an optimum. A game
with constrained deviations or shutdown needs explicit payoffs and a
separate equilibrium definition. Report the block, state, certificate
margin, conditioning estimate and scaled clearing error near the boundary.
Report a productivity gap or output amplification separately. For example,
$h=1-10^{-12}$ and $y=1$ imply $q$ near $10^{12}$ even though the scalar
matrix $1-h$ has condition number one and the clearing error can be zero.

A productive **sequence** of deviations can itself rule out equilibrium.
Let product B have one unit of final sales at fixed retail prices. A
requires one unit of B and supplies $a(w)=1.2/(1+\exp(w-3))$ per unit
of B against a competing quote of 3. At $w=3$, $a=.6$. For a fixed unit
cost of 1.25, A earns $(w-1.25)a/(1-a)$. As $w$ decreases toward
$3-\log 5$ from above, the positive margin survives and profit diverges.
A nominally successful local search cannot resolve that pathology.

## 4. Derivatives and ownership

For a direction in strategic controls, use dots for directional derivatives
in levels. Chain through log coordinates only in the numerical solver.

$$
 \dot d_e=\dot w_e/(1-\tau_e), \quad
 \dot h_g=a_g\nabla^2 P_g\,\dot d_g,\quad
 \dot u_j=\sum_{e:i\to j}h_e\dot d_e,
$$

$$
 M\dot q=\dot y+\dot H q,\qquad
 \dot x_e=q_j\dot h_e+h_e\dot q_j .
$$

Apply the existing category Jacobians. Reuse each block factorization
within a state. A changed share generally changes the numeric factorization.
Reuse symbolic structure only while the sparsity pattern remains valid.

Let $o_i$ indicate ownership by firm $A$. Define

$$
 b_j^A=\sum_{e:i\to j}o_i w_e h_e-o_j u_j,\qquad
 \Pi_A=\sum_i o_i p_i y_i+(b^A)^\top q.
$$

An internal transfer cancels in consolidated receipts and expenses,
leaving actual wedges and resource costs. Ownership spans every market.
For many controls per owner solve the adjoint $M^\top V^A=b^A$ in forward
component order. Differentiating the profit identity gives

$$
 \dot\Pi_A=\sum_i o_i(y_i\dot p_i+p_i\dot y_i)
 +\sum_j q_j\left[\sum_{e:i\to j}o_i(h_e\dot w_e+w_e\dot h_e)
                        -o_j\dot u_j\right]
 +(V^A)^\top(\dot y+\dot Hq).
$$

This includes paths that return to the owner's products arbitrarily many
times. Evaluate owner directions or adjoints in batches. Avoid storing a
dense product-by-owner matrix. The adjoint is an alternative to solving
the directional equations for each variable. Adding government wedge revenues to total
profits must leave final receipts less non-input costs and Logit resource
adjustments, with every supplying product included.

**Limits of local deviation checks.** Sourcing feedback changes buyers'
gross output even at frozen downstream prices. Disable the DAG shortcut
that treats it as fixed unless independence has been established. For
example, replace the previous loop by $a(w)=1/(1+\exp(w-3))$ and
$b=1/2$. At $w=3$ the derivative of $(w-1.25)a/(1-ab)$ is $-1/9$.
Holding B's output fixed instead gives $+1/12$. This reverses the
direction of a profitable deviation despite uniform productivity.

### Exact market aggregation and compact derivatives

Within a cyclic block, let $S$ sum quantities by market. Retain every
within-market input in $D$, including internal transfers. If the columns
of $H-D$ coincide for buyers in the same market, choose one such column
per market to construct $B$. Then $H=D+BS$. For any right hand side $r$,

$$
u=(I-D)^{-1}r,\qquad U=(I-D)^{-1}B,\qquad
Q=(I-SU)^{-1}Su,\qquad q=u+UQ.
$$

Substitution gives $q=r+Hq$. The solver tests exact column equality at
current delivered prices, checks the original equations after recovery,
and falls back to product clearing on failure. Productivity checks apply
to the original system. Identical columns need not stay identical after
a deviation. For derivatives, assemble $r=dy+dHq$ at the product level
before applying the same solve. This keeps heterogeneous changes in
sourcing even when levels coincide.

For a contract from $i$ to $j$, accumulate $q_j\,dh_{ij}$ only at
controls that affect its sourcing group. The remaining $h_{ij}\,dq_j$
term uses the product derivatives. Invoice-weighted sums enter profit
gradients directly. Large reported shipment Jacobians retain these two
terms separately until the requested rows and columns are selected.

Sourcing groups can share unit costs, shares and unit derivatives within
an evaluation when ordered supplier products, controls, price primitives,
tax wedges, model and preference parameters coincide. Multiply by each
buyer's physical requirement separately. The plan is rebuilt with the game
and the numerical values are recalculated at each price profile.

For large circular games the mapping from each contract to a unit recipe
also identifies its local derivative columns. The native revenue routine
sums invoices in contract order. For the term $w_{ij} h_{ij} \,dq_j$, the
native derivative routine needs only the columns for controls of the
seller's owner and the bargaining conditions where that owner buys.
The full product Jacobian remains available. A shared sourcing recipe
also gives identical candidate deviation prices for the same control.
Each grid point is tested once, including **all** corresponding sales.

### Starting prices across counterfactuals

The general solver carries accepted strategic prices forward by control
type, ID and supplier product. It preserves the specified prices as a
second starting point. A failed warm solve or failed economic check
triggers a cold retry. New controls use their supplied prices. A temporarily
inactive control can resume when its original terms return. Setting
`warm_start = FALSE` uses specified starting prices at each step.
Initialization can matter when equilibria are multiple. The same
simultaneous first-order conditions and acceptance checks apply to both
strategies. Diagnostics report the starting point and count all residual
evaluations across attempts.

### Reducing the unilateral deviation problem

In a uniformly certified game without auctions, let $R$ contain the owner's
live products, all retail alternatives in markets where it changes a retail
price and every supplier in the sourcing groups touched by its quotes.
Include substitutes even when their own prices stay fixed. In the
complement $E$, final demand and the rows of $H$ are fixed. Solve once per
owner for the intercept and slope in

$$
q_E=(I-H_{EE})^{-1}y_E+(I-H_{EE})^{-1}H_{ER}q_R.
$$

Uniform productivity also guarantees productivity of this principal
submatrix. Factor $I-H$ once at the candidate profile and reuse the
factorization across portfolios. For each portfolio solve $(I-H)U=I_{:,R}$
for the selected columns. The unchanged equations give
$(I-H_{EE})U_E=H_{ER}U_R$, so the required slope is
$F_E=U_E U_R^{-1}$. Recover the intercept as $b_E=q_E-F_E q_R$
at the candidate profile. If the basis change is ill-conditioned or
subtraction loses precision, solve the excluded block directly.

Only the rows for $R$ and its customers are retained. Denote their output by $q_T=b+Fq_R$, inserting zero
intercepts and identity rows for $R$. For every trial, update the affected
choices, set $B=H_{RT}$ and solve

$$
(I-BF)q_R=y_R+B b, \qquad
(I-BF)\dot q_R=\dot y_R+\dot B q_T.
$$

Recover $\dot q_T=F\dot q_R$. Differentiate every sale of the firm,
including fixed-price deliveries whose volumes changed. Its own input
prices are fixed because intrafirm transfers carry exogenous valuations.
The resulting profit and gradient feed the original portfolio checks.
This preserves return paths and simultaneous timing. Use full accounting
for auctions, uncertified states or numerically sensitive reductions.

## 5. Equilibrium and disagreement

Set each owner's unilateral price derivatives to zero at an interior
candidate. A shared quote changes all covered deliveries together. For
second-score markets, posted price deviations affect cost-based awards
and payments. During a bilateral transfer deviation hold awards and
payments fixed as in the existing auction equations.

For each external bilateral edge $e$, temporarily remove that agreement,
repeat the activation and productivity checks, and clear flows at surviving
controls. Preserve surviving auction payments and recompute awards on the
surviving set under the existing disagreement rule. Do not recalibrate or
reoptimize. Define $G_A=\Pi_A-\Pi_A^{-e}$ for seller $S$ and buyer $B$.
The **bilateral derivative** varies the negotiated transfer at fixed
awards and payments. The removed transfer disappears from disagreement
and the inherited payments are constants in this derivative, so
$\partial_{w_e}\Pi_A^{-e}=0$. For buyer weight $0<\lambda<1$, require both gains positive and

$$
 (1-\lambda)G_B\,\partial_{w_e}\Pi_S
 +\lambda G_S\,\partial_{w_e}\Pi_B=0 .
$$

The **equilibrium residual Jacobian** instead differentiates the whole
mapping from $z$ to those equations. Recompute auction payments for each
trial vector before passing them into all disagreements. For instance, if
a bidder survives the loss of contract $e$ with a substitute, its
disagreement profit contains $p(z)y^{-e}$. Even if $y^{-e}$ is independent
of $w_e$, this contributes $y^{-e}\,dp/dw_e$ to the total derivative. For
one Logit bidder, unit slope and outside good, $s=\operatorname{logit}^{-1}(\delta-u)$
and $p=u-\log(1-s)/s$. Thus $dp/du=-(1-s)\log(1-s)/s$. This dependence
does not enter the bilateral first-order condition.

Evaluate gains on the full owner portfolios. Remove negotiations on
integrated links. A failed disagreement calculation invalidates that
candidate. Report which contract failed.

**Captive demand.** To reject a game for unbounded posted profit, exhibit
a feasible deviation along which volume remains bounded below and the
owner's other profit changes do not offset the diverging receipts, or
provide another proof. A sole supplier to an intermediate product can
lose all sales through auction feedback. Let A supply one unit each to B
and C at the same quote $w$. B supplies $1/2$ per C and C supplies $1/4$
per B at fixed quotes. Only C has final demand, with auction awards
$y_C=1/(1+\exp(w-k))$. Then $q_B=4y_C/7$, $q_C=8y_C/7$ and A earns
$(w-c)12y_C/7\to0$ as $w\to\infty$. B's dependence on A alone does
not justify rejection. A disagreement with frozen surviving controls
does not require a new strategic optimum.

Solve all strategic equations jointly. Physical SCCs cannot in general
be solved as separate games because ownership, competition and contracts
couple them. Check unilateral portfolio curvature and deviations, bargaining
participation and deviations, captive demand and boundary behavior. A local
root plus sampled deviations is a candidate, with no general existence,
uniqueness or global optimality guarantee. Joint upstream Cournot remains
out of scope pending a complete off-equilibrium clearing rule. Preserve
the existing conditional quantity model.

## 6. Acceptance experiments

- **DAG reduction.** Force the component implementation on acyclic fixtures.
  Compare allocations, profits, gradients, disagreements, welfare and
  counterfactuals with the existing solver, including both observed cases.
- **False market cycle.** Place $A_1\to B_1$ and $B_2\to A_2$ in two
  markets. All four physical components are singletons.
- **Closed form.** For $H_{12}=a$, $H_{21}=b$, zero diagonal and $y=(0,Y)$,
  require $q=(aY,Y)/(1-ab)$. At $a=1/2,b=1/4,Y=7$, obtain $(4,8)$.
  The derivative with respect to $a$ is $(64/7,16/7)$.
  Reject $ab\ge1$ and test the one-product limit $q=y/(1-h)$.
- **Disagreement failure.** Let $a=1.2s$ with Logit probability $s=1/2$
  for the cyclic supplier and one independent alternative. With $b=1$
  the active loop is productive. Removing the alternative makes $a=1.2$.
  Flag the disagreement and reject an unrestricted game in which a price
  deviation can cross the same threshold.
- **Boundary and deviations.** Check the scalar amplification, sign reversal
  and captive auction examples above. Distinguish failure to prove a uniform
  bound from actual failure of clearing. Test an alternative's removal
  with the contract ID in the diagnostic.
- **Independent derivatives.** Compare direct solves, adjoints and centered
  differences on productive mixed CES and Logit loops with common ownership,
  shared quotes and tariffs. Fix auction outcomes for bilateral differences.
  Compare a differentiated residual to perturbations of the entire residual,
  including changes to other contracts' fallback payoffs.
- **Rewiring.** Break and restore a cycle, split and merge components,
  reassign ownership and chain tariff and merger shocks. Match a fresh
  reconstruction at each step. Test permutation invariance, unused loops,
  category shutdown and the aggregate accounting identity.
