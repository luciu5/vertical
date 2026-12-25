# Phase 0 working note — Simultaneous prices on a production DAG

## Markets, products and edges

**Nodes are markets. Edges are product-specific.** Let $m(i)$ be the market containing product $i$, and $I_m$ the products in market $m$. A product ID identifies a particular offering, including its establishment where relevant. Several owners can compete in one market, and the same owner can participate in several markets.

An edge $e=(i,j,g,r)$ supplies product $i$ to the producer of output $j$ for input category $g$ under relationship $r$. Its direction in the market graph is $m(i)\to m(j)$. Require this graph to be acyclic. Collapse parallel arcs only to order markets. Retain all product edges when computing costs and quantities. A market arc implies no trading relationship beyond those listed in the edge set.

For a fixed buyer product and category, define the eligible sourcing set

$$
 E_{jg}=\{e\in E:j(e)=j,\ g(e)=g\}.
$$

Two outputs can compete in the same market while using disjoint sets of inputs. Conversely, the same input can serve outputs in separate markets. In the [roadmap's labor examples](supply-chain-plan.md), two distinct labor services supply two distinct outputs. Equality of the services' market IDs determines labor overlap. Equality of the outputs' market IDs independently determines product overlap. The two edges remain distinct even when both pairs of IDs coincide.

## Conditional quantities

Product $i$ has constant non-input marginal cost $c_i$. Each unit of output requires $a_{jg}>0$ units of every listed category in fixed proportions. Assume unconstrained supply, price-taking cost minimization in procurement, and automatic fulfillment, even off equilibrium. These are substantive assumptions about contracts. Sellers simultaneously choose external factory-gate quotes $w_e$ and retail prices $p_k$ for their goods. A deviation holds every other quote fixed, including all retail prices during a wholesale deviation.

Here $t$ denotes the ad valorem rate and $u$ the specific duty. Buyer cost per physical unit is $d_e=(1+t_e)w_e+u_e>0$ with ad valorem and specific duties. For a nonempty $E_{jg}$, take all sums below over that set alone and use the CES unit expenditure function with positive weights and elasticity $\sigma>1$, suppressing buyer and category indices.

$$
 P=(\sum_e b_e d_e^{1-\sigma})^{1/(1-\sigma)},\quad
 s_e=b_e(d_e/P)^{1-\sigma},\quad
 h_e=a\,\partial_{d_e}P=a s_e P/d_e.
$$

Here $s$ measures expenditure and $h$ physical requirements per output unit. For quotes in this category,

$$
 \partial_{w_f} h_e=\sigma h_e(s_f-\mathbf1_{e=f})(1+t_f)/d_f .
$$

The direct edge derivative is zero outside $E_{jg}$.

## Changes in eligible suppliers

At step $s$, let $E^s$ be the active product edges. Apply disconnections $D$ and additions or restorations $A$ together,

$$
 E^{s+1}=(E^s\setminus D)\cup A.
$$

Reject conflicting edits to an ID. Recompute $E_{jg}$ from the new endpoints. The market graph used by igraph has one arc $m(i(e))\to m(j(e))$ per active edge, including parallel arcs. A change can leave the set of market pairs unchanged while changing a buyer's expenditure function. Rebuild the affected product rows and columns even in that case. Recheck acyclicity and required categories before solving. Removing the last source does not erase the physical requirement.

### Logit sourcing

For a category of interchangeable units, let $v_e$ denote link attractiveness, $\gamma>0$ price sensitivity and $K$ a fixed cost normalization in currency per category unit. Assume no outside source unless explicitly modeled. Suppress $j,g$ and sum only over eligible edges. Define

$$
 Z=\sum_e \exp(v_e-\gamma d_e),\quad
 P=K-\frac{\log Z}{\gamma},\quad
 r_e=\frac{\exp(v_e-\gamma d_e)}{Z}.
$$

Use log-sum-exp for numerical stability. The physical requirement and quote derivative are

$$
 h_e=a\,\partial_{d_e}P=a r_e,\qquad
 \partial_{w_f}h_e=\gamma h_e(r_f-\mathbf1_{e=f})(1+t_f).
$$

The shares are fractions of units and sum to one. A standalone supplier with a separately chosen quote, fixed buyer output and no other interests has $w_f-c_f=1/[\gamma(1+t_f)(1-r_f)]$. This is unrelated to the final consumer Logit slope.

**Cost accounting.** This version interprets Logit as minimizing delivered payments plus real sourcing costs. Unlike CES, its inclusive cost generally differs from the average invoice. Let

$$
 B_{jg}=a_{jg}\left(P-\sum_e r_e d_e\right)
 =a_{jg}\left[K+\frac{1}{\gamma}\sum_e r_e(\log r_e-v_e)\right].
$$

The second equality follows by substituting the shares. Anchor $K$ to a reference cost and fix a utility location. Shares alone cannot identify cost levels. Use $c_j+\sum_g B_{jg}$ in the owner profit and $V_j$ equations below, taking $B=0$ for CES. This adjustment counts sourcing costs once. For any quote $z$, add the direct term $-\sum_j o_j q_j\sum_g\partial_z B_{jg}$ to the corresponding profit derivative with

$$
 \partial_z B_{jg}=-\sum_{e\in E_{jg}} d_e\,\partial_z h_e.
$$

For a sale to an independent buyer the seller has no direct adjustment at that buyer. Pure invoice accounting would instead require its own behavioral model and cost derivative.

### Reference shares and cost changes

Hold delivered prices at a common reference vector $d^*$ while specifying a new relationship. Let $I$ contain surviving incumbents, $N$ the new links with requested shares $s_n^*$ and $S=\sum_{n\in N}s_n^*$. Require $I$ nonempty, each requested share positive and $S<1$. Include any directly specified additions in the known set $I$. If no known set exists, supply primitives directly or explicitly anchor the scale. The share targets apply to the revised choice set at reference prices only.

**CES.** Compute $T_I=\sum_{i\in I} b_i(d_i^*)^{1-\sigma}$. Preserve existing weights and set

$$
 b_n=\frac{s_n^*}{1-S}T_I(d_n^*)^{\sigma-1}.
$$

For one entrant this is $[s^*/(1-s^*)](P_I^*/d_n^*)^{1-\sigma}$. With no removals the unit cost ratio at reference prices is $(1-S)^{1/(\sigma-1)}$.

**Logit.** Compute $Z_I=\sum_{i\in I}\exp(v_i-\gamma d_i^*)$. Preserve incumbent utilities and set

$$
 v_n=\gamma d_n^*+\log Z_I+\log s_n^*-\log(1-S).
$$

Relative to $I$, the inclusive cost change is $\log(1-S)/\gamma$. Both inversions use one denominator for all entrants, so input order is immaterial.

**Optional normalization.** Let $P_0^*$ be the original reference cost and $P_1^*$ the revised cost before normalization. To hold that cost fixed, multiply all revised CES weights by $(P_0^*/P_1^*)^{1-\sigma}$ for positive costs, or add $P_0^*-P_1^*$ to the Logit normalization $K$. Both preserve the revised reference shares. CES physical input coefficients also change with scale. Store the transformation in the step history. Undoing a normalized edit requires restoring the prior primitives as well as the prior edges.

On ordinary disconnection, omit the disabled term from the sum and keep surviving primitives fixed. Restoration reuses stored parameters. Treat a new required category as a separate term $a_{jg}P_{jg}$ in unit cost. For disagreement, apply the temporary exclusion without recalibrating, renormalizing costs or solving new posted prices.

## Product flows and final demand

Define the **product-by-product** matrix $H_{ij}=\sum_{e:i\to j} h_e$, with zero for an unlisted pair. For market $m$, let $F_m\subseteq I_m$ contain its products offered to final customers. For $k\in F_m$ use market size $M_m$ and slope $\alpha_m>0$.

$$
 S_k=\frac{\exp(\delta_k-\alpha_m p_k)}
 {1+\sum_{l\in F_m}\exp(\delta_l-\alpha_m p_l)},\qquad y_k=M_m S_k.
$$

Set $y_k=0$ for intermediate-only products. A dual-use product has final sales and outgoing input deliveries. Then

$$
 q=y+Hq,\qquad x_e=h_e q_j,\qquad
 q_z=(I-H)^{-1}(y_z+H_z q).
$$

Subscripts denote partial derivatives. Compute output from buyers to suppliers. The inverse is a finite path sum by acyclicity, since ordering products by market makes $H$ strictly block upper triangular. Each supplying product accumulates its own deliveries across all buyers. This proves conditional flow uniqueness only.

## Ownership and deviations

Let $\bar c_i=c_i+\sum_g B_{ig}$, including the Logit sourcing adjustment above. Write $o_i=1$ if owner $A$ owns product $i$, zero otherwise. Define

$$
 L_e=o_i w_e-o_j d_e,\quad
 \Pi_A=\sum_k o_k p_k y_k+\sum_e L_e x_e-\sum_i o_i \bar c_i q_i,
 \qquad
 V_j=-o_j \bar c_j+\sum_{e:i\to j} h_e(L_e+V_i).
$$

The upstream-to-downstream recursion gives $A$'s incremental nonretail profit from one more unit at $j$, including all induced upstream activity. Internal payments cancel except actual duties. With internal valuations exogenous to the deviation and all other procurement purely local, differentiate the flow identity or expand paths. For an external quote $f$ sold by $A$ in $G=E_{jg}$, and a retail price $p_k$ controlled by $A$ in market $m=m(k)$, the respective interior conditions for an independent buyer on the quoted edge and fixed internal valuations are

$$
 0=x_f+q_j\sum_{e\in G}(L_e+V_{i(e)})\partial_{w_f} h_e,
 \qquad
 0=y_k-\alpha_m y_k\left[R_k-\sum_{l\in F_m} S_l R_l\right],
 \quad R_l=o_l p_l+V_l .
$$

Include rival retail goods in the sum because they may use affiliated inputs. For the baseline common quote across external customers, sum these edge derivatives before setting the result to zero. The single-edge condition applies only to a separately controlled price. Joint optimality still requires checking simultaneous deviations in all the owner's controls, boundaries and participation.

## Four reductions

Letters $U,B,D$ denote particular products along a path through three markets. Each market can contain other products. In the single final market examples write $\alpha$ for its price sensitivity.

* **Two tiers.** A standalone single-product supplier to an independent retailer earns margin $m=w-c$. With no specific duty its condition reduces to $m/w=1/[\sigma(1-s)]$. The retailer with one final good has $p-c_j-aP=1/[\alpha(1-S)]$.
* **Three tiers.** On $U\to B\to D$, with independent alternatives at each input stage, let requirements on these links be $h,k$. Then $q_U=hk y_D$ for exclusive outlets. A change in $w_{BD}$ gives $q'_U=hk' y_D$. If $U,B$ share an owner and internal sourcing is fixed per unit, the selling margin becomes $w_{BD}-c_B-hc_U-C_B$, where $C_B$ includes other purchased inputs and duties. A change solely in an external input quote to $B$ leaves $k$ fixed.
* **Branching.** Suppose $U$ sells to two independent outlets at a common price, with requirements $h_1,h_2$. Its condition is $0=\sum_j y_j[h_j+(w-c_U)h'_j]$. If instead one owner supplies competing varieties into one category, the condition for variety 1 includes $m_2 h'_2$ per buyer unit, capturing substitution to variety 2.
* **Skip-tier ownership.** Let $U,D$ share ownership across independent $B$. With one final good and other inputs independent, $R_D=p_D-c_D-C_D+kh(w_{UB}-c_U)$, where $C_D$ includes the full delivered purchase from $B$. The retail condition uses this entire margin. The upstream condition remains $0=k y_D[h+(w_{UB}-c_U)h']$ because the intermediary's quote stays fixed.

**Numerical check.** Two equal independent varieties with weights 0.5, $a=1,\sigma=4,w=2,c=1$, zero duties and 100 buyer units imply $P=2,h=0.5,x=50$ each. Raising one quote marginally gives own and rival flow derivatives −50 and +50. The seller's derivative is $50-50=0$. This checks stationarity alone.

## Bargaining and unresolved choices

[Sheu and Taragin](https://econweb.umd.edu/~sweeting/Bargaining_Sims_Sheu_Taragin_02132018.pdf) pair simultaneous bilateral wholesale bargaining with downstream competition. In their Logit price model disagreement removes the retailer–wholesaler offering and reallocates final demand at surviving prices. For buyer bargaining weight $0<\lambda<1$, set $G_A=\Pi_A-\Pi_A^{-f}$ for each party. Replace the unilateral wholesale equation by

$$
 0=\lambda G'_B/G_B+(1-\lambda)G'_S/G_S
$$

for positive gains, alongside retail conditions. With fixed quantity, pure transfers and fixed disagreement, the buyer gets fraction $\lambda$ of joint gains. CES substitution and duties can break this split. A seller optimum also satisfies interior bargaining only if buyer gains are stationary there, assuming quote-independent disagreement. A seller-only objective still faces participation constraints.

A DAG extension must specify the failed contract bundle. Removing a CES or Logit edge can trigger resourcing without any final diversion. Losing the last essential source can disable downstream goods recursively. Decide whether surviving weights stay fixed, which alternatives are feasible, and whether diversion follows Logit or additional evidence. For affiliates choose explicit procurement rules, such as resource-cost valuation or consolidated sourcing with opportunity costs. An arbitrary internal invoice can distort CES allocations even when payments cancel. Endogenous internal values require additional derivative terms.

Two independent suppliers qualify even with a tiny fringe. But $\sigma(1-s)\le1$ at observed quotes precludes positive implied cost in the standalone benchmark. This local inversion failure does not establish global nonexistence. Shares alone cannot separate elasticity, cost and bargaining weight. Specify independent identifying variation or restrictions, then separately investigate finite best responses, equilibrium existence and multiplicity.

## Independent check of skip-tier incentives

Let the intermediate requirement be fixed at 0.5 units per final unit at the test prices. The final producer has other costs of 1 and spends 2 on the composite. The upstream affiliate has cost 1 and competes against a supplier quoting 2. Use the equal-weight CES technology from the numerical check and final demand $y(p)=100/(1+\exp(p-4))$. Consolidated profit at these fixed intermediary quotes is

$$
y(p)[p-3+0.5h(w)(w-1)].
$$

At $w=2,p=4$, the wholesale derivative is zero. The retail derivative falls from 25 under separate ownership to 18.75 under common ownership because each extra retail sale earns 0.25 upstream and the retail demand slope is −25. At $w=2.2,p=4.1$, the integrated derivatives are −2.38003 and 13.97123 respectively. Centered differences with step 0.00001 agree with both analytical derivatives within 0.0000001 at both points. These are incentives at given prices, not solved merger effects.
