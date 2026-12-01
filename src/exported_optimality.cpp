// [[Rcpp::depends(RcppEigen)]]

#include <RcppEigen.h>
#include <cmath>
#include <limits>
using namespace Rcpp;

// [[Rcpp::export]]
double DOptimality(const Eigen::MatrixXd& currentDesign) {
  Eigen::MatrixXd XtX = currentDesign.transpose() * currentDesign;
  return(XtX.partialPivLu().determinant());
}

// [[Rcpp::export]]
double DOptimalityLog(const Eigen::MatrixXd& currentDesign) {
  Eigen::MatrixXd XtX = currentDesign.transpose()*currentDesign;
  return(exp(XtX.completeOrthogonalDecomposition().logAbsDeterminant()/currentDesign.cols())/currentDesign.rows());
}

// [[Rcpp::export]]
double DOptimalityBlocked(const Eigen::MatrixXd& currentDesign, const Eigen::MatrixXd& blockedVar) {
  Eigen::MatrixXd XtX = currentDesign.transpose() * blockedVar.householderQr().solve(currentDesign);
  return(XtX.partialPivLu().determinant());
}

// [[Rcpp::export]]
double DOptimalityBlockedLog(const Eigen::MatrixXd& currentDesign, const Eigen::MatrixXd& blockedVar) {
  const Eigen::Index num_runs = currentDesign.rows();
  const Eigen::Index num_parameters = currentDesign.cols();
  if (num_runs == 0 || num_parameters == 0) {
    Rcpp::stop("skpr: blocked D-efficiency requires at least one run and one parameter.");
  }
  if (blockedVar.rows() != num_runs || blockedVar.cols() != num_runs) {
    Rcpp::stop("skpr: blocked covariance must be square with one row per design run.");
  }
  if (!currentDesign.allFinite() || !blockedVar.allFinite()) {
    Rcpp::stop("skpr: blocked D-efficiency requires finite design and covariance entries.");
  }
  const double covariance_scale = blockedVar.cwiseAbs().maxCoeff();
  if ((blockedVar - blockedVar.transpose()).cwiseAbs().maxCoeff() >
      Eigen::NumTraits<double>::dummy_precision() * covariance_scale) {
    Rcpp::stop("skpr: blocked covariance must be symmetric.");
  }
  Eigen::LLT<Eigen::MatrixXd> covariance_cholesky(blockedVar);
  if (covariance_cholesky.info() != Eigen::Success) {
    Rcpp::stop("skpr: blocked covariance must be positive definite.");
  }
  if (num_parameters > num_runs) {
    return(0.0);
  }

  // Scale before whitening so extreme predictor units cannot overflow the solve.
  // Restore all column scales in log space when calculating the determinant.
  Eigen::MatrixXd whitened_design = currentDesign;
  double log_column_scales = 0.0;
  for (Eigen::Index column = 0; column < num_parameters; ++column) {
    const double scale = whitened_design.col(column).cwiseAbs().maxCoeff();
    if (scale == 0.0) {
      return(0.0);
    }
    whitened_design.col(column) /= scale;
    log_column_scales += std::log(scale);
  }

  // V = L L' gives X' V^-1 X = (L^-1 X)' (L^-1 X). Factor the
  // whitened design directly to avoid squaring its condition number.
  whitened_design = covariance_cholesky.matrixL().solveInPlace(whitened_design);
  if (!whitened_design.allFinite()) {
    Rcpp::stop("skpr: blocked D-efficiency whitening exceeded numerical range.");
  }
  for (Eigen::Index column = 0; column < num_parameters; ++column) {
    const double scale = whitened_design.col(column).stableNorm();
    if (scale == 0.0) {
      return(0.0);
    }
    if (!std::isfinite(scale)) {
      Rcpp::stop("skpr: blocked D-efficiency column scaling exceeded numerical range.");
    }
    whitened_design.col(column) /= scale;
    log_column_scales += std::log(scale);
  }

  // Unit column norms make numerical rank independent of predictor units.
  // Treat relative QR pivots at or below N * machine epsilon as zero.
  Eigen::ColPivHouseholderQR<Eigen::MatrixXd> design_qr(whitened_design);
  design_qr.setThreshold(std::numeric_limits<double>::epsilon() * num_runs);
  if (design_qr.rank() < num_parameters) {
    return(0.0);
  }
  const double log_determinant = 2.0 * (log_column_scales +
    design_qr.matrixR().diagonal().head(num_parameters).cwiseAbs().array().log().sum());

  // Return normalized D-efficiency; the R evaluators apply the percentage factor.
  // Include N inside the exponential to avoid an overflowing intermediate value.
  return(std::exp(log_determinant / num_parameters - std::log(static_cast<double>(num_runs))));
}


// [[Rcpp::export]]
double calculateDEfficiency(const Eigen::MatrixXd& currentDesign) {
  Eigen::MatrixXd XtX = currentDesign.transpose() * currentDesign;
  return(pow(XtX.partialPivLu().determinant(), 1/currentDesign.cols()) / currentDesign.rows());  //works without partialPivLu()
}

// [[Rcpp::export]]
double AOptimality(const Eigen::MatrixXd& currentDesign) {
  Eigen::MatrixXd XtX = currentDesign.transpose()*currentDesign;
  return(100 * currentDesign.cols() / ((currentDesign.rows() * (XtX.partialPivLu().inverse())).trace()));
}
