
## Time-series Analysis
[Rcode_1](https://github.com/Hiroki-Ando1998/R/blob/main/INLA/01.INLA.R):
In wastewater surveillance, a detection method used can be changed midway.
For instance, wastewater scan changed primers for IAV from "infa1" to "infa1 and infa2 combined" during the study period.
The change of detection methods leads to change in the senstivity and observed values of wastewater concentration, hindering the accurate understanding of wastewater concentration dynamics over time.
To incorporate the change of methods, we modified the above simplest state-space model as follows
([R-code](https://github.com/Hiroki-Ando1998/USA-National-Wastewater-Surveillance/blob/main/2_R/02_StateSpace.R)
and [Stan_code](https://github.com/Hiroki-Ando1998/USA-National-Wastewater-Surveillance/blob/main/2_R/02_StateSpace.stan)):

$$
\begin{align*}
\mu_t &\sim \mathcal{N}(2\mu_{t-1} - \mu_{t-2}, \sigma_1) && \mathrm{(1)} \\
y^{\mathrm{scan},1}_t &\sim \mathcal{N}(\mu_{t_i}, \sigma_{2,\mathrm{scan},1}) \quad (t \le T) && \mathrm{(2-A)} \\
y^{\mathrm{scan},2}_t &\sim \mathcal{N}(\mu_{t_i} + \delta_{\mathrm{scan}}, \sigma_{2,\mathrm{scan},2}) \quad (t > T) && \mathrm{(2-B)} \\
y^{\mathrm{state}}_t &\sim \mathcal{N}(\mu_{t_i} + \delta_{\mathrm{state}}, \sigma_{2,\mathrm{state}}) && \mathrm{(2-C)} \\
z^{\mathrm{scan},1}_t &\sim \mathrm{Bernoulli}(\mathrm{logit}^{-1}(c_{1,\mathrm{scan},1} + c_{2,\mathrm{scan},1} \times \mu_{t_i})) \quad (t \le T) && \mathrm{(3-A)} \\
z^{\mathrm{scan},2}_t &\sim \mathrm{Bernoulli}(\mathrm{logit}^{-1}(c_{1,\mathrm{scan},2} + c_{2,\mathrm{scan},2} \times \mu_{t_i})) \quad (t > T) && \mathrm{(3-B)} \\
z^{\mathrm{state}}_t &\sim \mathrm{Bernoulli}(\mathrm{logit}^{-1}(c_{1,\mathrm{state}} + c_{2,\mathrm{state}} \times \mu_{t_i})) && \mathrm{(3-C)}
\end{align*}
$$

We observed that adding these equations complicates parameter convergence, 
particularly for $\sigma_1$, $\delta_{\mathrm{scan}}$, and $\delta_{\mathrm{state}}$.
Because $\sigma_1$ is empirically known to be around 0.01, we fixed it at 0.015. 
This enabled convergence across all parameters.

## Spatial modeling
