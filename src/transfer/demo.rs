//! Stateless bridge for the Gaussian transfer demonstration.
use bayesian_transfer_kernels::prelude::*;

#[unsafe(no_mangle)]
pub extern "C" fn estimate(shift_sd: f64, target_sd: f64, field: u32) -> f64 {
    compute(shift_sd, target_sd, field).unwrap_or(f64::NAN)
}

fn compute(shift_sd: f64, target_sd: f64, field: u32) -> Result<f64> {
    let source = Normal::new(100., 25.)?;
    let prior = Commensurate(shift_sd * shift_sd).transfer(&source)?.prior;
    let target = Normal::new(140., target_sd * target_sd)?;
    let fit = blend(prior, target)?;
    Ok(match field {
        0 => fit.prior.mean(),
        1 => fit.weights[1],
        2 => fit.prior.variance().sqrt(),
        _ => f64::NAN,
    })
}
