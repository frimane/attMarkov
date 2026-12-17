`.sourceCpp_1_DLLInfo` <- dyn.load('/home/creature90/Desktop/Similarity-Based Attention for Solar Forecasting/Rcode/.cpp_cache/sourceCpp-x86_64-pc-linux-gnu-1.1.1.1.1/sourcecpp_3600467c14f1a/sourceCpp_2.so')

regime_feats <- Rcpp:::sourceCppFunction(function(kc, idx, L) {}, FALSE, `.sourceCpp_1_DLLInfo`, 'sourceCpp_1_regime_feats')
regime_assign <- Rcpp:::sourceCppFunction(function(kc, idx, L, centre, spread, centres) {}, FALSE, `.sourceCpp_1_DLLInfo`, 'sourceCpp_1_regime_assign')
ctx_group <- Rcpp:::sourceCppFunction(function(ctx, K) {}, FALSE, `.sourceCpp_1_DLLInfo`, 'sourceCpp_1_ctx_group')
markov_val <- Rcpp:::sourceCppFunction(function(mod, qctx, y, atoms, a) {}, FALSE, `.sourceCpp_1_DLLInfo`, 'sourceCpp_1_markov_val')
kernel_grid <- Rcpp:::sourceCppFunction(function(qctx, qid, y, keys, kptr, kbin, kcnt, prior_mod, atoms, tau, alpha) {}, FALSE, `.sourceCpp_1_DLLInfo`, 'sourceCpp_1_kernel_grid')
sim_paths <- Rcpp:::sourceCppFunction(function(mod, dat, W0, kc0, S, U1, U2) {}, FALSE, `.sourceCpp_1_DLLInfo`, 'sourceCpp_1_sim_paths')
score_paths <- Rcpp:::sourceCppFunction(function(X, S, Y, V) {}, FALSE, `.sourceCpp_1_DLLInfo`, 'sourceCpp_1_score_paths')

rm(`.sourceCpp_1_DLLInfo`)
