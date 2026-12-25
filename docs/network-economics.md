# Phase 0 working note — Simultaneous decisions on a production DAG

## Markets, products and edges

**Nodes are markets. Edges are product-specific.** Let $m(i)$ be the market containing product $i$, and $I_m$ the products in market $m$. A product ID identifies a particular offering, including its establishment where relevant. Several owners can compete in one market, and the same owner can participate in several markets.

An edge $e=(i,j,g,r)$ supplies product $i$ to the producer of output $j$ for input category $g$ under relationship $r$. Its direction in the market graph is $m(i)\to m(j)$. Require this graph to be acyclic. Collapse parallel arcs only to order markets. Retain all product edges when computing costs and quantities. A market arc implies no trading relationship beyond those listed in the edge set.

For a fixed buyer product and category, define the eligible sourcing set

$$
 E_{jg}=\{e\in E:j(e)=j,\ g(e)=g\}.
$$

Two outputs can compete in the same market while using disjoint sets of inputs. Conversely, the same input can serve outputs in separate markets. In the [roadmap's labor examples](supply-chain-plan.md), two distinct labor services supply two distinct outputs. Equality of the services' market IDs determines labor overlap. Equality of the outputs' market IDs independently determines product overlap. The two edges remain distinct even when both pairs of IDs coincide.

## Final demand and conduct by market

A market with final sales selects a pair of demand and supply rules.
The same equations apply when products also have intermediate buyers.
Input-only markets receive derived orders. They can specify a common
posted or bargaining rule, or mix contracts by edge. The
[bicycle example](../vignettes/mixed-markets.Rmd) links two different
final games through common posted tire prices.

For Bertrand pricing, write $v_i=\\delta_i-\\alpha_m p_i$, with
$\\alpha_m>0$. For a nest $g$, define
$I_g=\\sigma_g\\log\\sum_{i\\in g}\\exp(v_i/\\sigma_g)$.
The probability of buying $i$ is the product of its Logit share
within $g$ and the Logit share of $I_g$ across nests. The outside
good, when present, adds one to the market denominator. The scale
$0<\\sigma_g\\leq 1$ is common to a nest. Setting every scale to one
recovers flat Logit. Bertrand price deviations use the resulting
quantity Jacobian and the owner's profits across all products.

For a flat Logit second-score auction, substitute each product's
physical cost plus the price of its input bundle for $p_i$. Denote
the resulting win probability by $s_i$ and total probability of
a win by owner $f$ by $S_f=\\sum_{i\\in f}s_i$. Conditional on winning,
the expected payment is bid plus
$-\\log(1-S_f)/(\\alpha_m S_f)$. Per tender, buyer surplus equals
the inclusive value divided by $\\alpha_m$ less
$\\sum_f[-\\log(1-S_f)]/\\alpha_m$. These formulas require a rival
bidder or an outside option. They impose cost bidding even for an
owner with other positions in the network. Strategic bid shading
to recapture upstream profit is outside this model.

A posted quote changes the cost-based allocation and the expected
payment through the sourcing envelope. Both derivatives enter the
owner's profit gradient. In the simultaneous bargaining equations,
the parties instead vary one negotiated transfer holding wins and
conditional payments fixed. At disagreement the graph loses that
contract, recalculates feasible sourcing and win probabilities, and
keeps surviving conditional payments fixed. These assumptions match
the original dedicated-input auction equations. They matter for
counterfactuals with substitution across contracts.

For calibrated pairs, the dedicated equations retain the original
price, normalization and policy conventions. An edit to a full-chain
network without tier policy carries the fitted utility, dissimilarity,
costs and current ownership into the general equations. A constant
by market aligns the level of buyer surplus at the transition. It
does not affect subsequent changes in surplus. Partial pricing and
tier policy require fixed links, apart from linked exits.

## What counts as a new alternative?

Parallel product edges are useful for contracts. Two records can also describe the same purchasing opportunity. If an identical offer is recorded twice at unchanged terms, its contribution to the CES sum or Logit denominator doubles. With two equal suppliers this changes the recorded supplier's total share from 1/2 to 2/3. At elasticity 4 the CES cost falls by about 12.64%. At Logit slope one the inclusive cost falls by about 0.4055 per unit. Neither change is justified by a bookkeeping split.

Give each economic alternative a stable identifier independent of contract and quote identifiers. Evaluate one choice term per alternative. Where splitting is genuinely equivalent and all terms are identical, preserve the sum of CES weights or the sum of exponentiated Logit mean utilities. Keep the same controlled quote and remove contracts according to the actual bargaining bundle. An independent new variety can have a new choice term. Test a record split and its reversal against unchanged prices, physical totals, profit and disagreement outcomes when the underlying rights are unchanged.

In the equations below $e$ indexes an economic sourcing alternative after grouping equivalent records. An administrative split allocates its flow across records with shares summing to one. Every alternative maps to a single control or a fixed outside price. Several alternatives may share one posted price. Do not add a separate negotiated price equation for that same control.

## Conditional quantities

Product $i$ has constant non-input marginal cost $c_i$. Each unit of output requires $a_{jg}>0$ units of every listed category in fixed proportions. Assume unconstrained supply, price-taking cost minimization in procurement, and automatic fulfillment, even off equilibrium. These are substantive assumptions about contracts. In the posted-price benchmark sellers simultaneously choose external factory-gate quotes $w_e$ and retail prices $p_k$ for their goods. A partial derivative holds other controls fixed. An owner may jointly deviate in all its unilateral controls, holding rival choices fixed. Market clearing can change realized prices and flows. A buyer shutdown following disagreement is distinct from an option to refuse a posted price.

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

The Logit sourcing adjustment can be negative. With $r^0$ proportional to $\exp(v)$, the adjustment satisfies

$$
 B/a=K-\log(\sum_e\exp v_e)/\gamma + D_{KL}(r\Vert r^0)/\gamma .
$$

For the default interpretation as nonnegative resource costs for every positive delivered price vector, require $K\ge\log(\sum_e\exp v_e)/\gamma$. Equal delivered prices attain the lower bound. Adding alternatives can violate it. Alternatively, allow a signed productivity adjustment explicitly and check the interpretation of welfare. Preserve the original normalization in disagreement calculations.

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
 {o_m+\sum_{l\in F_m}\exp(\delta_l-\alpha_m p_l)},\qquad y_k=M_m S_k.
$$

Set $o_m=1$ for a normalized outside good and $o_m=0$ for fixed total inside demand. In the latter case shares identify utility differences only. Hold the normalization fixed across counterfactuals to compare surplus changes. An empty choice set is undefined, including in disagreement. A single owner controlling all final prices can raise them together without losing sales, so exclude that equilibrium. A single remaining owner at frozen disagreement prices is admissible. This final-demand flag leaves upstream Cournot clearing requirements unchanged.

Set $y_k=0$ for intermediate-only products. A dual-use product has final sales and outgoing input deliveries. Then

$$
 q=y+Hq,\qquad x_e=h_e q_j,\qquad
 q_z=(I-H)^{-1}(y_z+H_z q).
$$

Subscripts denote partial derivatives. Compute output from buyers to suppliers. The inverse is a finite path sum by acyclicity, since ordering products by market makes $H$ strictly block upper triangular. Each supplying product accumulates its own deliveries across all buyers. This proves conditional flow uniqueness only.

## Simultaneous upstream Cournot

A supplier chooses a quantity. Rival strategic quantities, posted prices, negotiated terms and downstream strategic choices stay fixed during its deviation. Market-clearing prices and allocations can change. The graph orders physical calculations only. Never substitute a downstream equilibrium response or a downstream marginal revenue schedule into the supplier's objective. This applies even when downstream firms also choose quantities.

### Differentiated inputs

Consider one buyer-category with fixed requirement $Y=a_{jg}q_j>0$ during the supplier deviation. Each strategic supplier delivers $x_i$ to this buyer. With no outside supply, conditional CES demand is invariant to proportional changes in delivered prices and Logit demand to a common additive shift. In both cases quantities fail to identify absolute prices. For CES, invert delivered prices before applying the tariff map. Specific duties need not preserve homogeneity in net quotes.

**Require an explicit outside sourcing option for these two systems.** Use a nonstrategic source 0 available at a supplied finite delivered price $d_0$, with positive weight or finite utility and the ability to fill residual requirements. It participates in cost, input flow and tariff accounting but has no strategic equation. Neither a small strategic rival nor the consumer outside good provides this price anchor. Do not insert a synthetic share. A differently specified inverse demand would require its own identification and clearing argument.

For Logit require $x_i>0$ and $x_0=Y-\sum_i x_i>0$. With mean utilities on the same scale,

$$
 d_i=d_0+\frac{v_i-v_0-\log(x_i/x_0)}{\gamma},
 \qquad
 \frac{\partial d_i}{\partial x_k}
 =-\frac{1}{\gamma}\left(\frac{\mathbf1_{i=k}}{x_i}+\frac1{x_0}\right).
$$

For CES take $d_0>0$, $b_0>0$, $x_i>0$ and define $\rho=(\sigma-1)/\sigma$. Substituting $x_i=Y b_i(P/d_i)^\sigma$ in the expenditure function gives

$$
 A=\sum_{i\ne0} b_i^{1/\sigma}(x_i/Y)^\rho,\qquad
 s_0=1-A>0,\qquad
 P=d_0(s_0/b_0)^{1/(\sigma-1)}.
$$

$$
 d_i=P(Yb_i/x_i)^{1/\sigma},\qquad
 x_0=Yb_0(P/d_0)^\sigma,\qquad
 \frac{\partial d_i}{\partial x_k}
 =-\frac{d_i}{\sigma}\left(\frac{\mathbf1_{i=k}}{x_i}
 +\frac{s_k}{s_0 x_k}\right).
$$

Here $s_k=b_k^{1/\sigma}(x_k/Y)^\rho$ is an expenditure share. CES quantities generally do not sum to $Y$. In either model recover $w_i=(d_i-u_i)/(1+t_i)$ with $1+t_i>0$. With independent single-product suppliers and constant cost the interior condition is

$$
 0=w_i-c_i+\frac{x_i}{1+t_i}\frac{\partial d_i}{\partial x_i}.
$$

For multiple owned varieties differentiate all owned receipts and costs. If a downstream decision changes $Y$, differentiate the clearing prices with respect to that decision as well. The posted-price retail equation below cannot be reused when wholesale prices clear endogenously.

### Homogeneous inputs and feasibility

With a fixed one-for-one requirement $Y$, use an outside supply schedule $S_0(d)$ and solve $S_0(d)=Y-\sum_i x_i$. On a strictly increasing differentiable segment with positive slope, the inverse slope is $-1/S'_0(d)$. A constant-price import source alone gives a flat price while imports are positive and needs a boundary rule when imports vanish. Require a specified residual inverse demand or responsive outside supply and explicit treatment of excess supply, rationing and capacity limits. The differentiated formulas do not apply.

The formulas above describe interior clearing. They do not define a complete game for arbitrary deviations. In the conditional benchmark, restrict deviations to feasible quantities with a positive residual and admissible net prices. Check limiting profits near the boundary. Shared feasibility constraints imply a constrained game. Before solving a joint network, specify payoffs for overdelivery or a joint feasibility rule for every player, including downstream deviations that reduce requirements below committed deliveries. Check rank and conditioning of the clearing system after each edit and in every required disagreement state. Flag unsupported states explicitly. A positive but tiny residual is admissible and can make derivatives very large. A numerical failure is not evidence of nonexistence.

## Ownership and deviations under posted prices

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

### Portfolio derivative and bargaining

For any wholesale control $z$ holding retail prices and primitives fixed, collect the induced output changes through $V_i$ to obtain

$$
 D_z\Pi_A=\sum_e x_e(o_i w'_e-o_j d'_e)
 +\sum_e q_j(L_e+V_i)h'_e
 -\sum_j o_j q_j\sum_g B'_{jg}.
$$

Primes denote derivatives with respect to $z$. For a buyer bargaining over one input $f$ in category $G$ at output $j$, the sourcing envelope gives

$$
 D_{w_f}\Pi_B=-(1+t_f)x_f+
 q_j\sum_{e\in G}(o_{i(e)}w_e+V_{i(e)})\partial_{w_f}h_e.
$$

This assumes all other quotes stay fixed and the buyer does not own the seller. The sum vanishes without upstream interests. For each party subtract any derivative of disagreement profits if the control survives on other links.

This expression includes the Logit cost derivative exactly once. Use the tariff map for all edges sharing the control. In a mixed game account for any induced changes in clearing prices. For a joint deviation changing retail prices as well, include retail receipts and final demand responses.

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

Remove precisely the contracts in the failed agreement. Preserve available alternatives and their primitives. For a lost essential category, stop the affected product, propagate lost supply forward, then recompute consumer diversion and source requirements at surviving strategic decisions. Trace positive demand backward. A supplier with no remaining use has zero flow. Suppress only equations for controls with no surviving exposure, mark their prices unidentified and omit zero-gain negotiations from the log objective. Retain the original state for restoration.

With fixed quantity, no portfolio spillovers, fixed disagreement and a pure ad valorem tariff, the seller's derivative is $x_f$ and the buyer's is $-(1+t_f)x_f$. Hence $\lambda G_S=(1-\lambda)G_B/(1+t_f)$. Substitution or surviving portfolio interests require the full derivatives. Validate positive gains, boundary solutions and global optimality over feasible agreements.

For integrated links remove bilateral bargaining. Specify the sourcing valuation separately from the invoice. For a fixed valuation benchmark use a supplied resource cost independent of accounting transfers. Varying a bookkeeping entry must leave physical choices unchanged. For endogenous opportunity costs derive the additional terms before admitting the model. Keep actual duties explicit. Restore external terms after divestiture.

Allow a tiny independent fringe subject to equilibrium checks. But $\sigma(1-s)\le1$ at observed quotes precludes positive implied cost in the standalone benchmark. This local inversion failure does not establish global nonexistence. Shares alone cannot separate elasticity, cost and bargaining weight. Specify independent identifying variation or restrictions, then separately investigate finite best responses, equilibrium existence and multiplicity.

## Independent check of skip-tier incentives

Let the intermediate requirement be fixed at 0.5 units per final unit at the test prices. The final producer has other costs of 1 and spends 2 on the composite. The upstream affiliate has cost 1 and competes against a supplier quoting 2. Use the equal-weight CES technology from the numerical check and final demand $y(p)=100/(1+\exp(p-4))$. Consolidated profit at these fixed intermediary quotes is

$$
y(p)[p-3+0.5h(w)(w-1)].
$$

At $w=2,p=4$, the wholesale derivative is zero. The retail derivative falls from 25 under separate ownership to 18.75 under common ownership because each extra retail sale earns 0.25 upstream and the retail demand slope is −25. At $w=2.2,p=4.1$, the integrated derivatives are −2.38003 and 13.97123 respectively. Centered differences with step 0.00001 agree with both analytical derivatives within 0.0000001 at both points. These are incentives at given prices, not solved merger effects.

## A sharp CES test for rewiring

Consider one buyer with fixed positive composite demand, $n\ge2$ independent single-product suppliers, positive weights and costs, no duties, no outside supply and no other uses of their quotes. In this conditional posted-price game a unique finite pure equilibrium exists exactly when

$$
 \sigma > n/(n-1).
$$

The markup equation requires $s_i<1-1/\sigma$ for every supplier. Adding up gives necessity. For sufficiency, write

$$
 w_i(s)=\frac{c_i}{1-1/[\sigma(1-s)]},\qquad
 P_i(s)=w_i(s)(s/b_i)^{1/(\sigma-1)}.
$$

On the admissible interval, $P_i$ increases continuously from zero to infinity. At a common index $P$, the inverse shares sum to a strictly increasing function from zero to $n(1-1/\sigma)$. It crosses one exactly once under the stated condition. Each price is globally optimal because, holding rivals fixed, $\sigma(1-c_i/w_i)(1-s_i(w_i))$ rises strictly from zero to $\sigma$ above cost, and the profit derivative changes sign when this expression crosses one.

With gross-price tariff fraction $r_i<1$ and specific duty $u_i$, substitute the delivered price $d_i$ for $w_i$ and effective cost $c_i/(1-r_i)+u_i$ for $c_i$. Profit is scaled by the positive constant $1-r_i$, so the same threshold applies when all effective costs are positive. In particular, with two suppliers and elasticity two, a tiny observed residual at nearly zero but positive costs cannot establish equilibrium.

With $\sigma=1.8$, three symmetric firms with cost one each post 6. Remove one supplier. Both survivors would need shares below 4/9, which cannot sum to one. The graph remains valid and connected. Report a proven failure of equilibrium existence in this special case. Do not generalize this screen to multiproduct ownership, multiple buyers sharing a price, or bargaining.

## A simultaneous common-price game without a finite pure equilibrium

The uniform-price model uses one posted price per supplier product across buyers. Consider two independent suppliers with identical constant cost $c>0$, each posting one price to two buyers. Each buyer needs one physical unit at fixed retail prices. Assume full procurement, no tariffs, no price caps and no outside source. The Logit sourcing slope is one. With equal quotes, buyer 1's probabilities for A and B are 0.99 and 0.01. Buyer 2 has the reverse. Equivalently, the utility advantages for A are $\pm\log 99$.

Write $d=w_A-w_B$ and $Q(d)$ for A's total sales. B sells $2-Q(d)$. Let $F(d)=-Q'(d)>0$. At any finite pure equilibrium both suppliers have interior positive markups, since pricing above cost always gives positive profits and every finite price has positive sales. The first-order conditions imply

$$
 w_A-c=Q(d)/F(d),\qquad w_B-c=(2-Q(d))/F(d).
$$

Subtract to obtain $d=2[Q(d)-1]/F(d)$. Since $Q$ is strictly decreasing and $Q(0)=1$, the two sides have opposite signs for every nonzero $d$. Thus only equal prices can be candidates. At equality $F(0)=0.0198$ and both markups are $1/0.0198=50.50505$. Each supplier's own second derivative of profit is $-0.0396$ because $Q''(0)=0$. Both prices are strict local best responses.

If A cuts its quote by 6 while B holds fixed, A's shares become 0.999975 and 0.802957. Its profit rises from 50.50505 to 80.23958. This eliminates the sole candidate. No finite pure equilibrium exists in this fixed-output pricing game. The calculation also rejects a full-network candidate at which those quantities obtain. A proof about every possible equilibrium of a larger model with endogenous output would require a separate argument.

### Reproduce the deviation in R

```r
advantage <- c(log(99), -log(99))
q <- function(d) sum(plogis(advantage - d))
markup <- 1 / (2 * .99 * .01)
profit <- function(d) (markup + d) * q(d)
c(before = profit(0), after = profit(-6))
stopifnot(profit(-6) > profit(0), profit(-.01) < profit(0),
          profit(.01) < profit(0))
```

This is a regression case for rejecting a spurious equilibrium. Do not impose a share floor. Search for profitable deviations across economically distinct price ranges, including where each buyer changes preferred supplier. Record a found deviation and its profit gain. A search that finds none is a diagnostic unless backed by a sufficient optimality result. Keep buyer-specific posted prices as an explicit alternative game.

### A profitable price increase in a complete network

Now consider two final markets. A supplies both buyers at 3. Each buyer has a distinct competing supplier quoting 5. Logit sourcing has slope one, unit input requirements, no duties, $K=12$, and A's shares are $r=(0.25,0.999999)$. Set the competing suppliers' utilities to zero and A's mean utilities to $-2+\log(r_j/(1-r_j))$. At buyer outputs $q=(8,1)$ use

$$
 c_A=3-\frac{\sum_j q_j r_j}{\sum_j q_j r_j(1-r_j)},\qquad c_{B_j}=5-1/r_j.
$$

Give each buyer an independent final market of size twice its output and a final demand slope of one. Set the retail price two above unit cost and mean utility equal to the price. Retail shares are one half. Each supplier and retailer satisfies its own first-order condition with negative own curvature. At a trial quote $w$, A's share at buyer $j$ becomes $r_j/[r_j+(1-r_j)\exp(w-3)]$. This gives A a cost of 1.000002, own profit curvature of −1.500006 at 3, and a profit increase from 5.999992 to 10.915200 at 12. This rejects that candidate without ruling out other equilibria.

### Captive demand

The roadmap's cans example is valid as a network. It fails as an unrestricted independent posted-price game if Y has positive output and must buy from B at every price. That one relationship makes B's profit unbounded as its common price rises, even if X can switch to A. Test all buyers after each edit. A negotiated price, an explicit outside option or a different commitment rule each changes this conclusion through a different economic mechanism.
