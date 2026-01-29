#include <RcppEigen.h>
// [[Rcpp::depends(RcppEigen)]]

using namespace Rcpp;
using Eigen::Map;
using Eigen::MatrixXd;
using Eigen::VectorXd;

// Funzione di check per la regressione quantile
// [[Rcpp::export]]
double chfun_mqmm_cpp(const Eigen::Map<Eigen::VectorXd>& beta,
                      const Eigen::Map<Eigen::MatrixXd>& X,
                      const Eigen::Map<Eigen::VectorXd>& y,
                      const Eigen::Map<Eigen::MatrixXd>& Z,
                      const Eigen::Map<Eigen::VectorXd>& u,
                      const Eigen::Map<Eigen::VectorXd>& Sigmainv_diag,
                      double tau) {

  int n = X.rows();
//  int p = X.cols();
  int q = Z.cols();

  // Calcola residui: y - X*beta - Z*u
  VectorXd resid = y - X * beta - Z * u;

  // Check function per quantile
  double check_sum = 0.0;
  for(int i = 0; i < n; i++) {
    double r = resid(i);
    if(r < 0) {
      check_sum += (tau - 1.0) * r;
    } else {
      check_sum += tau * r;
    }
  }

  // Penalità per effetti random: u' * Sigma^(-1) * u / 2
  double penalty = 0.0;
  for(int j = 0; j < q; j++) {
    penalty += u(j) * u(j) * Sigmainv_diag(j);
  }
  penalty *= 0.5;

  return check_sum + penalty;
}

// Gradiente della funzione di check
// [[Rcpp::export]]
List chfunD_mqmm_cpp(const Eigen::Map<Eigen::VectorXd>& beta,
                     const Eigen::Map<Eigen::MatrixXd>& X,
                     const Eigen::Map<Eigen::VectorXd>& y,
                     const Eigen::Map<Eigen::MatrixXd>& Z,
                     const Eigen::Map<Eigen::VectorXd>& u,
                     const Eigen::Map<Eigen::VectorXd>& Sigmainv_diag,
                     double tau) {

  int n = X.rows();
//  int p = X.cols();
  int q = Z.cols();

  // Calcola residui
  VectorXd resid = y - X * beta - Z * u;

  // Pesi per quantile regression
  VectorXd w(n);
  for(int i = 0; i < n; i++) {
    w(i) = (resid(i) < 0) ? (tau - 1.0) : tau;
  }

  // Gradiente rispetto a beta: -X' * w
  VectorXd grad_beta = -X.transpose() * w;

  // Gradiente rispetto a u: -Z' * w + Sigma^(-1) * u
  VectorXd grad_u = -Z.transpose() * w;
  for(int j = 0; j < q; j++) {
    grad_u(j) += Sigmainv_diag(j) * u(j);
  }

  // Calcola valore della funzione
  double fval = chfun_mqmm_cpp(beta, X, y, Z, u, Sigmainv_diag, tau);

  return List::create(
    Named("value") = fval,
    Named("gradient_beta") = grad_beta,
    Named("gradient_u") = grad_u
  );
}

// Funzione ausiliaria per estrarre blocchi dalla matrice di design
// [[Rcpp::export]]
List extract_subject_data(const Eigen::Map<Eigen::MatrixXd>& X,
                          const Eigen::Map<Eigen::MatrixXd>& Z,
                          const Eigen::Map<Eigen::VectorXd>& y,
                          const IntegerVector& subject_ids,
                          int subject) {

  // Trova righe per questo soggetto
  std::vector<int> idx;
  for(int i = 0; i < subject_ids.size(); i++) {
    if(subject_ids[i] == subject) {
      idx.push_back(i);
    }
  }

  int n_i = idx.size();
  int p = X.cols();
  int q = Z.cols();

  // Estrai sotto-matrici
  MatrixXd X_i(n_i, p);
  MatrixXd Z_i(n_i, q);
  VectorXd y_i(n_i);

  for(int j = 0; j < n_i; j++) {
    X_i.row(j) = X.row(idx[j]);
    Z_i.row(j) = Z.row(idx[j]);
    y_i(j) = y(idx[j]);
  }

  return List::create(
    Named("X") = X_i,
    Named("Z") = Z_i,
    Named("y") = y_i,
    Named("n") = n_i
  );
}
