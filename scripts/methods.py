"""Public examples. Each body runs against its exact registry release."""
from dataclasses import dataclass

@dataclass(frozen=True)
class Library:
    name: str
    version: str
    title: str
    summary: str
    guidance: str

libraries = {
    'reserving': Library('reserving-kernels', '0.7.4', 'Loss reserving',
        'Estimate ultimate losses from a triangle and compare the variability over the next year with the variability through ultimate.',
        'I use paid losses to estimate total unpaid loss and reported losses to estimate IBNR. Leave future development periods blank. Entering zero tells the model you observed a zero.'),
    'pricing': Library('pricing-kernels', '0.4.3', 'Insurance pricing',
        'What does it cost to increase a policy limit? How much loss falls in a particular layer?',
        'I use the same two limited expected values for both calculations. The ratio gives the increased limits factor. The difference gives the expected loss in the layer per ground-up claim.'),
    'bayesian-transfer': Library('bayesian-transfer-kernels', '0.2.0', 'Bayesian transfer learning',
        'Combine historical and current experience, estimate a common event rate or update an estimate over time.',
        'If all I have is a prior estimate and its standard error, I start with Gaussian transfer and vary the assumed difference between populations. With the underlying experience, I can also discount the historical likelihood using a power prior.'),
    'actuarial-core': Library('actuarial-core', '0.2.6', 'Portfolio risk',
        'Allocate portfolio risk by line of business using the losses from the same simulated scenarios.',
        'I use actuarial-core for calculations that come up in both pricing and reserving, including numerical integration, dependence modeling and capital allocation. The example uses four scenarios so you can check the allocation by hand.'),
}

@dataclass(frozen=True)
class Method:
    slug: str
    library: str
    title: str
    symbol: str
    question: str
    inputs: str
    formula: str
    explanation: str
    caution: str
    result: str
    body: str
    source: str
    source_url: str

    @property
    def code(self):
        crate = libraries[self.library].name.replace('-', '_')
        imports = '' if self.slug == 'mack-chain-ladder' else f'use {crate}::prelude::*;\n\n'
        return (imports +
                'fn main() -> std::result::Result<(), Box<dyn std::error::Error>> {\n'
                + '\n'.join('    ' + line if line else '' for line in self.body.splitlines())
                + '\n    Ok(())\n}\n')

bayes = 'https://github.com/SinisterRob/bayesian-transfer-kernels/blob/v0.2.0/docs/'
pricing = 'https://github.com/SinisterRob/pricing-kernels/blob/main/docs/SOURCES.md'
methods = [
    Method('mack-chain-ladder', 'reserving', 'Mack chain ladder', 'Triangle::mack',
        'How much IBNR do we get on the RAA triangle? What is the standard error?',
        'The Reinsurance Association of America (RAA) triangle has ten years of cumulative incurred losses. In $000s, I get 160,987 reported on the latest diagonal and 213,122.23 at ultimate. The difference is IBNR.',
        '213,122.23 − 160,987 = 52,135.23',
        'For each development age, divide the sum at the next age by the sum at the current age using only paired observations. Multiply each latest value by its remaining factors and sum the resulting ultimates. Mack’s method estimates prediction error from process variation and uncertainty in the factors.',
        'The same selected factors apply to multiple years. Adding the individual variances misses that covariance. The total Mack standard error is $26.9 million, or 51.6% of IBNR.',
        'Reserve 52135.23 | Mack SE 26909.01',
        """let triangle = reserving_kernels::datasets::raa();
let fit = triangle.mack()?;
println!("Reserve {:.2} | Mack SE {:.2}",
    fit.total_reserve, fit.total_standard_error);""",
        'Mack (1993) · Distribution-free standard errors', 'https://doi.org/10.2143/AST.23.2.2005092'),
    Method('one-year-cdr', 'reserving', 'One-year claims development result', 'Triangle::merz_wuthrich',
        'How much reserve uncertainty could emerge at the next annual valuation?',
        'Start with four accident years of cumulative losses. Each development period is one year. The oldest year has four observations and the most recent has one.',
        'CDR = opening ultimate − revised ultimate',
        'The Merz–Wüthrich calculation considers the next diagonal and the effect of refitting development factors. Compare its one-year standard error with the Mack error through ultimate on exactly the same triangle.',
        'I get a one-year standard error of 3.38 and an ultimate standard error of 3.41. Both are in loss units. To estimate a percentile, you also need a distributional assumption.',
        'One year 3.38 | Ultimate 3.41',
        """let t = triangle![
    [100, 160, 195, 205], [120, 190, 232],
    [135, 218], [150],
]?;
println!("One year {:.2} | Ultimate {:.2}",
    t.merz_wuthrich()?.total_cdr_standard_error,
    t.mack()?.total_standard_error);""",
        'Merz–Wüthrich and Mack · Implementation references', 'https://github.com/SinisterRob/reserving-kernels/blob/main/docs/SOURCES.md'),
    Method('increased-limits-factors', 'pricing', 'Increased limits factors', 'SeverityDistribution::increased_limits_factor',
        'How much does expected loss increase when a policy limit rises from $500,000 to $1 million?',
        'Assume ground-up losses follow a Lomax distribution with shape 2.2 and scale $150,000. Hold claim frequency constant and assume no deductible.',
        'ILF = $114,151.19 ÷ $103,485.88',
        'Integrate the survival probability up to each limit to get the limited expected value. Dividing the higher value by the base value gives a factor of 1.1031, or about 10.31% more expected loss.',
        'I’d apply 1.1031 to the loss component. Expenses, risk loads and differences in the mix of business can change the premium ratio.',
        'ILF 1.1031',
        """let loss = SeverityDistribution::Lomax {
    alpha: 2.2, theta: 150_000.0,
};
let ilf = loss.increased_limits_factor(1_000_000., 500_000.)?;
println!("ILF {ilf:.4}");""",
        'Severity and limit factors · Pricing references', pricing),
    Method('excess-layer', 'pricing', 'Expected loss in an excess layer', 'CommercialLayer::layer_expected_loss',
        'What is the expected payment per ground-up claim for a $4 million layer attaching at $1 million?',
        'Assume 100% participation in $4 million excess of $1 million. For a Lomax severity with shape 2.2 and scale $150,000, take the difference in limited expected values at $5 million and $1 million.',
        '$123,205.06 − $114,151.19 = $9,053.87',
        'A claim below attachment pays zero. Above attachment, subtract $1 million and cap the payment at $4 million. The expectation is the limited expected value at the top minus the value at attachment.',
        'This average includes claims that never reach the layer. To estimate annual loss under independent frequency and severity, multiply by expected ground-up count. Applying the layer-hit probability again would count it twice.',
        'Layer cost 9053.87',
        """let loss = SeverityDistribution::Lomax {
    alpha: 2.2, theta: 150_000.0,
};
let layer = CommercialLayer::try_new(1_000_000., 4_000_000., 1.)?;
println!("Layer cost {:.2}", layer.layer_expected_loss(&loss)?);""",
        'Loss layers · Pricing references', pricing),
    Method('gaussian-transfer', 'bayesian-transfer', 'Gaussian transfer learning', 'Commensurate::transfer + blend',
        'The historical estimate is 100. The new estimate is 140. How much weight should each get?',
        'For the starting assumptions, I use standard deviations of 5 for the historical estimate and 20 for the new estimate. I allow for an independent shift between populations with mean zero and standard deviation 10.',
        '100 + (140 − 100) × 125 / 525 = 109.52',
        'The shift adds variance to the historical estimate, giving 5² + 10² = 125. The target variance is 20² = 400. Inverse-variance weighting gives the target 125 / (125 + 400) of the combined estimate.',
        'The sliders use standard deviations. The Rust constructors take variances. Shared observations between the two estimates would violate the independence assumption.',
        'Mean 109.52 | Target 23.8%',
        """let source = Normal::new(100., 25.)?;
let prior = Commensurate(100.).transfer(&source)?.prior;
let fit = blend(prior, Normal::new(140., 400.)?)?;
println!("Mean {:.2} | Target {:.1}%",
    fit.prior.mean(), 100. * fit.weights[1]);""",
        'Gaussian transfer · Derivation and assumptions', bayes + 'THEORY.md'),
    Method('poisson-waiting-times', 'bayesian-transfer', 'Poisson counts and waiting times', 'SharedRate::transfer',
        'Can event counts and waiting times update the same unknown rate?',
        'Start with a Gamma prior of shape 2 and rate 3. Observe four events in two time units, then two complete, independent waiting times of 0.25 and 0.75 units.',
        'Gamma(2 + 4 + 2, 3 + 2 + 1) = Gamma(8, 6)',
        'Under a homogeneous Poisson process, each event increments shape and time at risk increments rate. The posterior expected count in the next unit is 8 / 6. Mixing over the uncertain rate raises the predictive variance above the mean.',
        'I get 1.33 expected events in the next time unit. Use the same time units throughout. If the waiting times came from the original four events, you’d count the same experience twice.',
        'Mean 1.3333 | Variance 1.5556',
        """let counts = GammaPoisson::new(2., 3.)?
    .update(&Count { events: 4, exposure: 2. })?;
let waits = SharedRate.transfer(&counts)?.prior;
let fit = waits.batch(&[0.25, 0.75])?;
let next = SharedRate.transfer(&fit)?.prior;
let (mean, var) = next.count_moments(1.)?;
println!("Mean {mean:.4} | Variance {var:.4}");""",
        'Shared rate · Model assumptions', bayes + 'THEORY.md'),
    Method('normalized-power-prior', 'bayesian-transfer', 'Normalized power priors', 'normalized_power_prior',
        'How does a conflicting observation change the weight assigned to historical data?',
        'Start with a uniform prior on a success probability and a uniform prior on the discount a. Observe one historical success and one new failure.',
        'E[a | data] = 1 / ln(1.5) − 2',
        'Raising the historical likelihood to the power a and normalizing gives a Beta(1 + a, 1) prior for the new study. Its failure probability is 1 / (2 + a). Weighting the uniform discount by this probability shifts its mean from 0.5 to about 0.4663.',
        'I get a mean weight of 46.63% on the historical likelihood. For prediction, use the full mixture. Plugging in 46.63% loses the uncertainty around that weight.',
        'Mean discount 0.4663',
        """use bayesian_transfer_kernels::adaptive::*;
let baseline = BetaBinomial::new(1., 1.)?;
let source = [Trials { successes: 1, total: 1 }];
let target = [Trials { successes: 0, total: 1 }];
let fit = normalized_power_prior(
    &baseline, &source, &target,
    DiscountPrior::beta(1., 1.)?, Quadrature::default(),
)?;
println!("Mean discount {:.4}", fit.mean);""",
        'Carvalho and Ibrahim · On the normalized power prior', 'https://arxiv.org/abs/2004.14912'),
    Method('kalman-smoothing', 'bayesian-transfer', 'Kalman filtering and smoothing', 'DynamicLinearModel::filter',
        'How does a later observation change the estimate for a missing reading?',
        'Take a local level with starting mean zero and variance one. Both the process and measurement variances are one. The readings are 3, missing, and 1.',
        'Smoothed gap = 2 + (5 / 11) × (1 − 2)',
        'The first forecast variance is two, so observing 3 moves the level to 2. The missing step adds process variance without moving the mean. The backward smoother then uses the final reading to revise the gap estimate to 17 / 11.',
        'At the time of the missing observation, the estimate was 2. It drops to 1.5455 once the last reading comes in. I’d use 2 to backtest a forecast made at the time.',
        'Filtered 2.0000 | Smoothed 1.5455',
        """use bayesian_transfer_kernels::dynamics::DynamicLinearModel;
use bayesian_transfer_kernels::regression::RegressionRow;
let model = DynamicLinearModel::local_level(Normal::new(0., 1.)?, 1.)?;
let trace = model.filter(&[
    Some(RegressionRow::new(vec![1.], 3., 1.)?),
    None,
    Some(RegressionRow::new(vec![1.], 1., 1.)?),
])?;
println!("Filtered {:.4} | Smoothed {:.4}",
    trace.steps()[1].filtered.mean()[0],
    trace.smooth()?.states[2].mean()[0]);""",
        'Dynamic models · Filtering and smoothing', bayes + 'DYNAMICS.md'),
    Method('euler-tvar', 'actuarial-core', 'Euler allocation of tail value at risk', 'euler_tvar_allocation',
        'Which business lines contribute to the worst quarter of portfolio losses?',
        'Use four equally likely scenarios. Line A loses 100, 120, 150 and 320. In those same scenarios line B loses 80, 110, 140 and 260.',
        'TVaR at 75% = 320 + 260 = 580',
        'The portfolio totals are 180, 230, 290 and 580. Only the fourth scenario falls in the worst 25%. Line A contributes 320 and line B contributes 260. Swap the last two values for line B and TVaR falls to 460, even though neither line’s marginal distribution changed.',
        'Keep scenarios aligned across lines. Sorting each line separately destroys the original dependence. When the tail boundary splits tied scenarios, their probability weights matter.',
        'Line A 320 | Line B 260 | Total 580',
        """let a = [100., 120., 150., 320.];
let b = [80., 110., 140., 260.];
let risk = euler_tvar_allocation(&[&a, &b], 0.75)?;
println!("Line A {} | Line B {} | Total {}",
    risk.allocated_total[0], risk.allocated_total[1],
    risk.portfolio_risk_measure);""",
        'Portfolio allocation · actuarial-core', 'https://docs.rs/actuarial-core/0.2.6/actuarial_core/capital_allocation/'),
]
