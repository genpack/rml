# Package index

## Base classes

Every model inherits from `MODEL`. Classifiers and regressors add what
they share through `CLASSIFIER` and `REGRESSOR`; the scikit-learn
wrappers share `TRM.SKLEARN`.

- [`MODEL-class`](https://genpack.github.io/rml/reference/MODEL-class.md)
  [`MODEL`](https://genpack.github.io/rml/reference/MODEL-class.md) :
  Abstract base class of all rml models
- [`CLASSIFIER-class`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md)
  [`CLASSIFIER`](https://genpack.github.io/rml/reference/CLASSIFIER-class.md)
  : Abstract base class of classifiers
- [`REGRESSOR-class`](https://genpack.github.io/rml/reference/REGRESSOR-class.md)
  [`REGRESSOR`](https://genpack.github.io/rml/reference/REGRESSOR-class.md)
  : Abstract base class of regressors
- [`TRM.SKLEARN-class`](https://genpack.github.io/rml/reference/TRM.SKLEARN-class.md)
  [`TRM.SKLEARN`](https://genpack.github.io/rml/reference/TRM.SKLEARN-class.md)
  : Wrapper for scikit-learn transformers and models

## Classifiers

Classifiers for binary and multi-class targets. They return
probabilities, logits (softmax margins for multi-class targets) or
classes.

- [`CLS.E1071.NB-class`](https://genpack.github.io/rml/reference/CLS.E1071.NB-class.md)
  [`CLS.E1071.NB`](https://genpack.github.io/rml/reference/CLS.E1071.NB-class.md)
  : Naive Bayes classifier (e1071)
- [`CLS.GLMNET.ENET-class`](https://genpack.github.io/rml/reference/CLS.GLMNET.ENET-class.md)
  [`CLS.GLMNET.ENET`](https://genpack.github.io/rml/reference/CLS.GLMNET.ENET-class.md)
  : Elastic net logistic regression (glmnet)
- [`CLS.HDPENREG.FLASSO-class`](https://genpack.github.io/rml/reference/CLS.HDPENREG.FLASSO-class.md)
  [`CLS.HDPENREG.FLASSO`](https://genpack.github.io/rml/reference/CLS.HDPENREG.FLASSO-class.md)
  : Fused lasso logistic regression (HDPenReg)
- [`CLS.KERAS.DNN-class`](https://genpack.github.io/rml/reference/CLS.KERAS.DNN-class.md)
  [`CLS.KERAS.DNN`](https://genpack.github.io/rml/reference/CLS.KERAS.DNN-class.md)
  : Deep neural network classifier (keras)
- [`CLS.MLR-class`](https://genpack.github.io/rml/reference/CLS.MLR-class.md)
  [`CLS.MLR`](https://genpack.github.io/rml/reference/CLS.MLR-class.md)
  : Any mlr classification learner
- [`CLS.RANGER.RF-class`](https://genpack.github.io/rml/reference/CLS.RANGER.RF-class.md)
  [`CLS.RANGER.RF`](https://genpack.github.io/rml/reference/CLS.RANGER.RF-class.md)
  : Random forest classifier (ranger)
- [`CLS.RPART.DT-class`](https://genpack.github.io/rml/reference/CLS.RPART.DT-class.md)
  [`CLS.RPART.DT`](https://genpack.github.io/rml/reference/CLS.RPART.DT-class.md)
  : Decision tree classifier (rpart)
- [`CLS.SKLEARN-class`](https://genpack.github.io/rml/reference/CLS.SKLEARN-class.md)
  [`CLS.SKLEARN`](https://genpack.github.io/rml/reference/CLS.SKLEARN-class.md)
  : Wrapper for scikit-learn binary classifiers
- [`CLS.SKLEARN.DT-class`](https://genpack.github.io/rml/reference/CLS.SKLEARN.DT-class.md)
  [`CLS.SKLEARN.DT`](https://genpack.github.io/rml/reference/CLS.SKLEARN.DT-class.md)
  : Decision tree classifier (scikit-learn)
- [`CLS.SKLEARN.KNN-class`](https://genpack.github.io/rml/reference/CLS.SKLEARN.KNN-class.md)
  [`CLS.SKLEARN.KNN`](https://genpack.github.io/rml/reference/CLS.SKLEARN.KNN-class.md)
  : K-nearest neighbours classifier (scikit-learn)
- [`CLS.SKLEARN.LR-class`](https://genpack.github.io/rml/reference/CLS.SKLEARN.LR-class.md)
  [`CLS.SKLEARN.LR`](https://genpack.github.io/rml/reference/CLS.SKLEARN.LR-class.md)
  : Logistic regression (scikit-learn)
- [`CLS.SKLEARN.MNB-class`](https://genpack.github.io/rml/reference/CLS.SKLEARN.MNB-class.md)
  [`CLS.SKLEARN.MNB`](https://genpack.github.io/rml/reference/CLS.SKLEARN.MNB-class.md)
  : Multinomial naive Bayes classifier (scikit-learn)
- [`CLS.SKLEARN.SVM-class`](https://genpack.github.io/rml/reference/CLS.SKLEARN.SVM-class.md)
  [`CLS.SKLEARN.SVM`](https://genpack.github.io/rml/reference/CLS.SKLEARN.SVM-class.md)
  : Support vector machine classifier (scikit-learn)
- [`CLS.SKLEARN.XGB-class`](https://genpack.github.io/rml/reference/CLS.SKLEARN.XGB-class.md)
  [`CLS.SKLEARN.XGB`](https://genpack.github.io/rml/reference/CLS.SKLEARN.XGB-class.md)
  : XGBoost classifier (Python xgboost)
- [`CLS.SPARKLYR.GBT-class`](https://genpack.github.io/rml/reference/CLS.SPARKLYR.GBT-class.md)
  [`CLS.SPARKLYR.GBT`](https://genpack.github.io/rml/reference/CLS.SPARKLYR.GBT-class.md)
  : Gradient boosted trees on Spark (sparklyr)
- [`CLS.STATS.LR-class`](https://genpack.github.io/rml/reference/CLS.STATS.LR-class.md)
  [`CLS.STATS.LR`](https://genpack.github.io/rml/reference/CLS.STATS.LR-class.md)
  : Logistic regression (stats::glm)
- [`CLS.XGBOOST-class`](https://genpack.github.io/rml/reference/CLS.XGBOOST-class.md)
  [`CLS.XGBOOST`](https://genpack.github.io/rml/reference/CLS.XGBOOST-class.md)
  : XGBoost classifier (R xgboost)
- [`gb_supporting_classifiers`](https://genpack.github.io/rml/reference/gb_supporting_classifiers.md)
  : Classifiers that support gradient transformers
- [`mc_supporting_classifiers`](https://genpack.github.io/rml/reference/mc_supporting_classifiers.md)
  [`mc_gb_supporting_classifiers`](https://genpack.github.io/rml/reference/mc_supporting_classifiers.md)
  : Classifiers by multi-class capability

## Regressors

Regressors for a numeric target. All of them can be boosted by gradient
transformers.

- [`REG.E1071.SVM-class`](https://genpack.github.io/rml/reference/REG.E1071.SVM-class.md)
  [`REG.E1071.SVM`](https://genpack.github.io/rml/reference/REG.E1071.SVM-class.md)
  : Support vector regression (e1071)
- [`REG.GLMNET.ENET-class`](https://genpack.github.io/rml/reference/REG.GLMNET.ENET-class.md)
  [`REG.GLMNET.ENET`](https://genpack.github.io/rml/reference/REG.GLMNET.ENET-class.md)
  : Elastic net regression (glmnet)
- [`REG.KERAS.DNN-class`](https://genpack.github.io/rml/reference/REG.KERAS.DNN-class.md)
  [`REG.KERAS.DNN`](https://genpack.github.io/rml/reference/REG.KERAS.DNN-class.md)
  : Deep neural network regressor (keras)
- [`REG.RANGER.RF-class`](https://genpack.github.io/rml/reference/REG.RANGER.RF-class.md)
  [`REG.RANGER.RF`](https://genpack.github.io/rml/reference/REG.RANGER.RF-class.md)
  : Random forest regressor (ranger)
- [`REG.RPART.DT-class`](https://genpack.github.io/rml/reference/REG.RPART.DT-class.md)
  [`REG.RPART.DT`](https://genpack.github.io/rml/reference/REG.RPART.DT-class.md)
  : Decision tree regressor (rpart)
- [`REG.SKLEARN.XGB-class`](https://genpack.github.io/rml/reference/REG.SKLEARN.XGB-class.md)
  [`REG.SKLEARN.XGB`](https://genpack.github.io/rml/reference/REG.SKLEARN.XGB-class.md)
  : XGBoost regressor (Python xgboost)
- [`REG.STATS.LNR-class`](https://genpack.github.io/rml/reference/REG.STATS.LNR-class.md)
  [`REG.STATS.LNR`](https://genpack.github.io/rml/reference/REG.STATS.LNR-class.md)
  : Linear regression (stats::lm)
- [`REG.XGBOOST-class`](https://genpack.github.io/rml/reference/REG.XGBOOST-class.md)
  [`REG.XGBOOST`](https://genpack.github.io/rml/reference/REG.XGBOOST-class.md)
  : XGBoost regressor (R xgboost)
- [`REGRESSOR-class`](https://genpack.github.io/rml/reference/REGRESSOR-class.md)
  [`REGRESSOR`](https://genpack.github.io/rml/reference/REGRESSOR-class.md)
  : Abstract base class of regressors

## Encoders

Turn categorical columns into numeric features.

- [`ENC.CATEGORY_ENCODERS-class`](https://genpack.github.io/rml/reference/ENC.CATEGORY_ENCODERS-class.md)
  [`ENC.CATEGORY_ENCODERS`](https://genpack.github.io/rml/reference/ENC.CATEGORY_ENCODERS-class.md)
  : Wrapper for encoders of the Python package category_encoders
- [`ENC.CATEGORY_ENCODERS.CATB-class`](https://genpack.github.io/rml/reference/ENC.CATEGORY_ENCODERS.CATB-class.md)
  [`ENC.CATEGORY_ENCODERS.CATB`](https://genpack.github.io/rml/reference/ENC.CATEGORY_ENCODERS.CATB-class.md)
  : CatBoost encoder (category_encoders)
- [`ENC.CATEGORY_ENCODERS.HLMRT-class`](https://genpack.github.io/rml/reference/ENC.CATEGORY_ENCODERS.HLMRT-class.md)
  [`ENC.CATEGORY_ENCODERS.HLMRT`](https://genpack.github.io/rml/reference/ENC.CATEGORY_ENCODERS.HLMRT-class.md)
  : Helmert encoder (category_encoders)
- [`ENC.CATEGORY_ENCODERS.JSTN-class`](https://genpack.github.io/rml/reference/ENC.CATEGORY_ENCODERS.JSTN-class.md)
  [`ENC.CATEGORY_ENCODERS.JSTN`](https://genpack.github.io/rml/reference/ENC.CATEGORY_ENCODERS.JSTN-class.md)
  : James-Stein encoder (category_encoders)
- [`ENC.CATEGORY_ENCODERS.TE-class`](https://genpack.github.io/rml/reference/ENC.CATEGORY_ENCODERS.TE-class.md)
  [`ENC.CATEGORY_ENCODERS.TE`](https://genpack.github.io/rml/reference/ENC.CATEGORY_ENCODERS.TE-class.md)
  : Target encoder (category_encoders)
- [`ENC.FASTDUMMIES.OHE-class`](https://genpack.github.io/rml/reference/ENC.FASTDUMMIES.OHE-class.md)
  [`ENC.FASTDUMMIES.OHE`](https://genpack.github.io/rml/reference/ENC.FASTDUMMIES.OHE-class.md)
  : One-hot encoder (fastDummies)
- [`ENC.RML.FE-class`](https://genpack.github.io/rml/reference/ENC.RML.FE-class.md)
  [`ENC.RML.FE`](https://genpack.github.io/rml/reference/ENC.RML.FE-class.md)
  : Feature encoder: numeric aggregates per category
- [`ENC.RML.ME-class`](https://genpack.github.io/rml/reference/ENC.RML.ME-class.md)
  [`ENC.RML.ME`](https://genpack.github.io/rml/reference/ENC.RML.ME-class.md)
  : Model encoder: one model per category
- [`ENC.RML.MEB-class`](https://genpack.github.io/rml/reference/ENC.RML.MEB-class.md)
  [`ENC.RML.MEB`](https://genpack.github.io/rml/reference/ENC.RML.MEB-class.md)
  : Model encoder with fallback to the global model
- [`ENC.RML.TE-class`](https://genpack.github.io/rml/reference/ENC.RML.TE-class.md)
  [`ENC.RML.TE`](https://genpack.github.io/rml/reference/ENC.RML.TE-class.md)
  : Target encoder
- [`ENC.SKLEARN.OHE-class`](https://genpack.github.io/rml/reference/ENC.SKLEARN.OHE-class.md)
  [`ENC.SKLEARN.OHE`](https://genpack.github.io/rml/reference/ENC.SKLEARN.OHE-class.md)
  : One-hot encoder (scikit-learn)
- [`CATCONCATER-class`](https://genpack.github.io/rml/reference/CATCONCATER-class.md)
  [`CATCONCATER`](https://genpack.github.io/rml/reference/CATCONCATER-class.md)
  : Categorical concatenator

## Mappers

One-to-one column transformations such as scalers, projections and
metric learning.

- [`MAP.PYLMNN.LMNN-class`](https://genpack.github.io/rml/reference/MAP.PYLMNN.LMNN-class.md)
  [`MAP.PYLMNN.LMNN`](https://genpack.github.io/rml/reference/MAP.PYLMNN.LMNN-class.md)
  : Large margin nearest neighbour projection (pylmnn)
- [`MAP.RML.IDT-class`](https://genpack.github.io/rml/reference/MAP.RML.IDT-class.md)
  [`MAP.RML.IDT`](https://genpack.github.io/rml/reference/MAP.RML.IDT-class.md)
  : Identity mapper
- [`MAP.RML.MMS-class`](https://genpack.github.io/rml/reference/MAP.RML.MMS-class.md)
  [`MAP.RML.MMS`](https://genpack.github.io/rml/reference/MAP.RML.MMS-class.md)
  : Min-max scaler
- [`MAP.RML.ZFS-class`](https://genpack.github.io/rml/reference/MAP.RML.ZFS-class.md)
  [`MAP.RML.ZFS`](https://genpack.github.io/rml/reference/MAP.RML.ZFS-class.md)
  : Z-factor (standard) scaler
- [`MAP.SKLEARN.MMS-class`](https://genpack.github.io/rml/reference/MAP.SKLEARN.MMS-class.md)
  [`MAP.SKLEARN.MMS`](https://genpack.github.io/rml/reference/MAP.SKLEARN.MMS-class.md)
  : Min-max scaler (scikit-learn)
- [`MAP.SKLEARN.NRM-class`](https://genpack.github.io/rml/reference/MAP.SKLEARN.NRM-class.md)
  [`MAP.SKLEARN.NRM`](https://genpack.github.io/rml/reference/MAP.SKLEARN.NRM-class.md)
  : Row normaliser (scikit-learn)
- [`MAP.SKLEARN.QT-class`](https://genpack.github.io/rml/reference/MAP.SKLEARN.QT-class.md)
  [`MAP.SKLEARN.QT`](https://genpack.github.io/rml/reference/MAP.SKLEARN.QT-class.md)
  : Quantile transformer (scikit-learn)
- [`MAP.SKLEARN.ZFS-class`](https://genpack.github.io/rml/reference/MAP.SKLEARN.ZFS-class.md)
  [`MAP.SKLEARN.ZFS`](https://genpack.github.io/rml/reference/MAP.SKLEARN.ZFS-class.md)
  : Standard scaler (scikit-learn)
- [`MAP.STATS.PCA-class`](https://genpack.github.io/rml/reference/MAP.STATS.PCA-class.md)
  [`MAP.STATS.PCA`](https://genpack.github.io/rml/reference/MAP.STATS.PCA-class.md)
  : Principal component analysis (stats::prcomp)

## Binners and clustering

- [`BIN.KMEANS.KMC-class`](https://genpack.github.io/rml/reference/BIN.KMEANS.KMC-class.md)
  [`BIN.KMEANS.KMC`](https://genpack.github.io/rml/reference/BIN.KMEANS.KMC-class.md)
  : K-means cluster binner (stats::kmeans)
- [`BIN.RML.GROUPER-class`](https://genpack.github.io/rml/reference/BIN.RML.GROUPER-class.md)
  [`BIN.RML.GROUPER`](https://genpack.github.io/rml/reference/BIN.RML.GROUPER-class.md)
  : Categorical feature grouper
- [`BIN.RML.OBB-class`](https://genpack.github.io/rml/reference/BIN.RML.OBB-class.md)
  [`BIN.RML.OBB`](https://genpack.github.io/rml/reference/BIN.RML.OBB-class.md)
  : Optimal binary binner
- [`BIN.SKLEARN.KMC-class`](https://genpack.github.io/rml/reference/BIN.SKLEARN.KMC-class.md)
  [`BIN.SKLEARN.KMC`](https://genpack.github.io/rml/reference/BIN.SKLEARN.KMC-class.md)
  : K-means cluster binner (scikit-learn)
- [`BIN.SMBINNING.OB-class`](https://genpack.github.io/rml/reference/BIN.SMBINNING.OB-class.md)
  [`BIN.SMBINNING.OB`](https://genpack.github.io/rml/reference/BIN.SMBINNING.OB-class.md)
  : Optimal binner (smbinning)
- [`cluster_tree()`](https://genpack.github.io/rml/reference/cluster_tree.md)
  : Hierarchical clustering tree
- [`elbow()`](https://genpack.github.io/rml/reference/elbow.md) : Use
  this function to find the best number of clusters
- [`best_num_clusters()`](https://genpack.github.io/rml/reference/best_num_clusters.md)
  : Best number of clusters

## Feature generators and function transformers

- [`FET.RML.D2MUL-class`](https://genpack.github.io/rml/reference/FET.RML.D2MUL-class.md)
  [`FET.RML.D2MUL`](https://genpack.github.io/rml/reference/FET.RML.D2MUL-class.md)
  : Degree-2 multiplier
- [`FET.SKLEARN.MFG-class`](https://genpack.github.io/rml/reference/FET.SKLEARN.MFG-class.md)
  [`FET.SKLEARN.MFG`](https://genpack.github.io/rml/reference/FET.SKLEARN.MFG-class.md)
  : Polynomial feature generator (scikit-learn)
- [`FNT.RML.INV-class`](https://genpack.github.io/rml/reference/FNT.RML.INV-class.md)
  [`FNT.RML.INV`](https://genpack.github.io/rml/reference/FNT.RML.INV-class.md)
  : Inverse transformer
- [`FNT.RML.LOG-class`](https://genpack.github.io/rml/reference/FNT.RML.LOG-class.md)
  [`FNT.RML.LOG`](https://genpack.github.io/rml/reference/FNT.RML.LOG-class.md)
  : Logarithm transformer
- [`FNT.RML.LOGIT-class`](https://genpack.github.io/rml/reference/FNT.RML.LOGIT-class.md)
  [`FNT.RML.LOGIT`](https://genpack.github.io/rml/reference/FNT.RML.LOGIT-class.md)
  : Logit transformer
- [`FNT.RML.POLY-class`](https://genpack.github.io/rml/reference/FNT.RML.POLY-class.md)
  [`FNT.RML.POLY`](https://genpack.github.io/rml/reference/FNT.RML.POLY-class.md)
  : Polynomial function transformer

## Ensemblers

- [`ENS.RML.AGGR-class`](https://genpack.github.io/rml/reference/ENS.RML.AGGR-class.md)
  [`ENS.RML.AGGR`](https://genpack.github.io/rml/reference/ENS.RML.AGGR-class.md)
  : Aggregating ensembler
- [`ENS.RML.BS-class`](https://genpack.github.io/rml/reference/ENS.RML.BS-class.md)
  [`ENS.RML.BS`](https://genpack.github.io/rml/reference/ENS.RML.BS-class.md)
  : Binary supervisor ensembler

## Building, saving and managing models

- [`model_from_config()`](https://genpack.github.io/rml/reference/model_from_config.md)
  : Build a model from a yaml or json config
- [`model_save()`](https://genpack.github.io/rml/reference/model_save.md)
  [`model_load()`](https://genpack.github.io/rml/reference/model_save.md)
  : Save and load models
- [`model_reset()`](https://genpack.github.io/rml/reference/model_reset.md)
  : Reset a model
- [`model_update()`](https://genpack.github.io/rml/reference/model_update.md)
  : Rebuild a model with current class definitions
- [`model_size()`](https://genpack.github.io/rml/reference/model_size.md)
  : Memory used by a model
- [`model_types()`](https://genpack.github.io/rml/reference/model_types.md)
  : Model types of a model network
- [`model_features()`](https://genpack.github.io/rml/reference/model_features.md)
  : Features used by a model network
- [`model_make_unique_transformer_names()`](https://genpack.github.io/rml/reference/model_make_unique_transformer_names.md)
  : Changes duplicated transformer names of a given model to ensure all
  transformers have distinct names
- [`build_model_from_template()`](https://genpack.github.io/rml/reference/build_model_from_template.md)
  : builds a model object from a template which is given in a list of
  templates.
- [`build_model_instance_from_template()`](https://genpack.github.io/rml/reference/build_model_instance_from_template.md)
  : Build one model from a template
- [`default_templates`](https://genpack.github.io/rml/reference/default_templates.md)
  : Default model templates

## Fitting, comparing and searching models

- [`fit_models()`](https://genpack.github.io/rml/reference/fit_models.md)
  [`predict_models()`](https://genpack.github.io/rml/reference/fit_models.md)
  : Fit or predict a list of models
- [`service_models()`](https://genpack.github.io/rml/reference/service_models.md)
  : Fit, score and rank a list of models
- [`evaluate_models()`](https://genpack.github.io/rml/reference/evaluate_models.md)
  [`evaluate_models.multicore()`](https://genpack.github.io/rml/reference/evaluate_models.md)
  : Cross-validate a list of models
- [`evaluate_features()`](https://genpack.github.io/rml/reference/evaluate_features.md)
  : Score each column against the target
- [`feature_booster()`](https://genpack.github.io/rml/reference/feature_booster.md)
  : Try adding features to a model
- [`hp_booster()`](https://genpack.github.io/rml/reference/hp_booster.md)
  : Try values of one hyper-parameter

## Metrics

- [`correlation()`](https://genpack.github.io/rml/reference/correlation.md)
  : Use this function to get correlation of two vectors with various
  metrics.
- [`multiclass_performance()`](https://genpack.github.io/rml/reference/multiclass_performance.md)
  : Performance of a multi-class classifier
- [`scorer()`](https://genpack.github.io/rml/reference/scorer.md) :
  Computes various predictive performance scores between two binary
  columns of a table
- [`scorer_downsampled()`](https://genpack.github.io/rml/reference/scorer_downsampled.md)
  : Computes actual performance scores assuming the test set is
  down-sampled for class 0, by 'weight' times The precision is expected
  to be lower than scorer, but recall remains the same.
- [`auc_binary()`](https://genpack.github.io/rml/reference/auc_binary.md)
  : Area under the ROC curve
- [`log_loss()`](https://genpack.github.io/rml/reference/log_loss.md) :
  Logistic loss
- [`rmse()`](https://genpack.github.io/rml/reference/error_metrics.md)
  [`mae()`](https://genpack.github.io/rml/reference/error_metrics.md)
  [`medae()`](https://genpack.github.io/rml/reference/error_metrics.md)
  : Error metrics for numeric predictions
- [`mape()`](https://genpack.github.io/rml/reference/mape.md)
  [`geo_mape()`](https://genpack.github.io/rml/reference/mape.md) : Mean
  absolute percentage error
- [`cross_accuracy()`](https://genpack.github.io/rml/reference/binary_agreement.md)
  [`cross_f1()`](https://genpack.github.io/rml/reference/binary_agreement.md)
  : Accuracy and F1 between binary vectors
- [`optSplit.chi()`](https://genpack.github.io/rml/reference/optimal_split.md)
  [`optSplitColumns.f1()`](https://genpack.github.io/rml/reference/optimal_split.md)
  [`optSplitColumns.chi()`](https://genpack.github.io/rml/reference/optimal_split.md)
  [`dte()`](https://genpack.github.io/rml/reference/optimal_split.md)
  [`optSplit.f1()`](https://genpack.github.io/rml/reference/optimal_split.md)
  : Optimal binary split of a score
- [`pmg_accuracy()`](https://genpack.github.io/rml/reference/xgboost_eval_functions.md)
  [`pmg_gini()`](https://genpack.github.io/rml/reference/xgboost_eval_functions.md)
  [`pmg_logloss()`](https://genpack.github.io/rml/reference/xgboost_eval_functions.md)
  [`pmg_lift()`](https://genpack.github.io/rml/reference/xgboost_eval_functions.md)
  : Custom xgboost evaluation functions

## Charts

- [`plot_metrics()`](https://genpack.github.io/rml/reference/plot_metrics.md)
  [`plot_variance_explained()`](https://genpack.github.io/rml/reference/plot_metrics.md)
  [`plot_residual_distributions()`](https://genpack.github.io/rml/reference/plot_metrics.md)
  [`plot_metric_vs_time()`](https://genpack.github.io/rml/reference/plot_metrics.md)
  [`plot_importance()`](https://genpack.github.io/rml/reference/plot_metrics.md)
  : Compare models in charts

- [`rml_palette()`](https://genpack.github.io/rml/reference/rml_charts.md)
  [`chart_backend()`](https://genpack.github.io/rml/reference/rml_charts.md)
  [`chart_scatter()`](https://genpack.github.io/rml/reference/rml_charts.md)
  [`chart_distribution()`](https://genpack.github.io/rml/reference/rml_charts.md)
  [`chart_bar()`](https://genpack.github.io/rml/reference/rml_charts.md)
  [`chart_lines()`](https://genpack.github.io/rml/reference/rml_charts.md)
  [`chart_pie()`](https://genpack.github.io/rml/reference/rml_charts.md)
  [`chart_heatmap()`](https://genpack.github.io/rml/reference/rml_charts.md)
  : Chart helpers used by rml plotters

- [`plot_bindensity()`](https://genpack.github.io/rml/reference/plot_bindensity.md)
  :

  This function plots density of vector `x` for elements for which `y`
  is 0 in black and another density plot for elements for which `y` is 1
  in red.

- [`binary_class_bar()`](https://genpack.github.io/rml/reference/binary_class_plots.md)
  [`binary_class_pie()`](https://genpack.github.io/rml/reference/binary_class_plots.md)
  : Interactive class counts by feature threshold

## Data preparation

- [`feature_info_numeric()`](https://genpack.github.io/rml/reference/feature_info.md)
  [`feature_info_categorical()`](https://genpack.github.io/rml/reference/feature_info.md)
  : Summary statistics of columns
- [`group_features()`](https://genpack.github.io/rml/reference/group_features.md)
  : Group columns by number of distinct values
- [`remove_invariant_features()`](https://genpack.github.io/rml/reference/remove_invariant_features.md)
  : Remove constant columns
- [`trim_outliers()`](https://genpack.github.io/rml/reference/trim_outliers.md)
  : Clip outliers
- [`outlier()`](https://genpack.github.io/rml/reference/outlier.md) :
  This function gets a vector and returns a vector of logical which is
  TRUE if the corresponding value is an outlier
- [`na2median()`](https://genpack.github.io/rml/reference/na2median.md)
  : Imputes missing values with the median of non-existing values in
  each column
- [`scale_columns()`](https://genpack.github.io/rml/reference/scale_columns.md)
  : Scale columns
- [`numerize_columns()`](https://genpack.github.io/rml/reference/numerize_columns.md)
  : Convert all columns to numeric
- [`int_ordinals()`](https://genpack.github.io/rml/reference/int_ordinals.md)
  : Convert whole-number columns to integer
- [`encode_nominals()`](https://genpack.github.io/rml/reference/encode_nominals.md)
  : Recode categorical values
- [`column_rename()`](https://genpack.github.io/rml/reference/column_tools.md)
  [`column_drop()`](https://genpack.github.io/rml/reference/column_tools.md)
  : Drop or rename columns
- [`ranker()`](https://genpack.github.io/rml/reference/ranker.md) : This
  function gets a data.frame and replaces each cell with its rank among
  all the cells in its column.
- [`bucket_moments()`](https://genpack.github.io/rml/reference/bucket_moments.md)
  : Bucket sums and counts
- [`moment()`](https://genpack.github.io/rml/reference/moment.md) :
  Returns desired moments of a given numeric vector
- [`smart_divide()`](https://genpack.github.io/rml/reference/smart_divide.md)
  : Division without infinite values
- [`randint()`](https://genpack.github.io/rml/reference/randint.md) :
  Random integers
- [`logit_fwd()`](https://genpack.github.io/rml/reference/logit.md)
  [`logit_inv()`](https://genpack.github.io/rml/reference/logit.md) :
  Logit and inverse logit

## Python, Spark and data structures

- [`python_setup`](https://genpack.github.io/rml/reference/python_setup.md)
  : Setting up Python for rml
- [`spark.binchisq()`](https://genpack.github.io/rml/reference/spark_tools.md)
  [`spark.optSplit.chi()`](https://genpack.github.io/rml/reference/spark_tools.md)
  [`spark.dte()`](https://genpack.github.io/rml/reference/spark_tools.md)
  [`spark.optSplitColumns.chi()`](https://genpack.github.io/rml/reference/spark_tools.md)
  [`spark.optSplitColumns.f1()`](https://genpack.github.io/rml/reference/spark_tools.md)
  [`spark.optSplit.f1()`](https://genpack.github.io/rml/reference/spark_tools.md)
  [`spark.scorer()`](https://genpack.github.io/rml/reference/spark_tools.md)
  : Optimal splits and scores on Spark tables
- [`wt_colnames()`](https://genpack.github.io/rml/reference/widetable_helpers.md)
  [`wt_as_matrix()`](https://genpack.github.io/rml/reference/widetable_helpers.md)
  [`wt_as_data_frame()`](https://genpack.github.io/rml/reference/widetable_helpers.md)
  : Helpers for data.frames and WIDETABLE objects
- [`xgb_dmatrix()`](https://genpack.github.io/rml/reference/xgboost_helpers.md)
  [`xgb_train()`](https://genpack.github.io/rml/reference/xgboost_helpers.md)
  : xgboost helpers
