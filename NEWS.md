# ANTsR (development version)

* NEW: the `"lbfgs"` optimizer step uses a backtracking Armijo line search
  when `full_energy_function` is supplied (as `simlr()` and `nsa_flow()` do),
  so a step never increases the energy, whatever the learning rate. The
  search starts from a unit step when curvature information is used, and
  from the learning rate otherwise. If the curvature direction gives no
  decrease, the inverse-Hessian estimate is reset and the plain descent
  direction is searched instead. Without `full_energy_function` the step is
  unchanged (learning rate times the search direction).
* FIX: the `"lbfgs"` optimizer is now limited-memory: it keeps the last
  `memory` (default 10) curvature pairs instead of a dense inverse Hessian,
  which needed 7.2 GB for 30,000 coefficients. Its line search keeps the
  parameters' `dimnames` (an objective that relies on them rejected every
  trial step), and a rejected or non-finite direction leaves the parameters
  unchanged instead of making them `NaN`. `reset_optimizer_state()` clears
  its curvature history and previous iterate, so a restart starts afresh,
  and `create_optimizer("lbfgs")` checks `memory` (a whole number >= 1) and
  `learning_rate` (finite and > 0) up front.

* BREAKING: `statFieldThresh(threshType = "pFDR")` is topological peak FDR
  (Chumbley et al., 2010; as SPM's `spm_uc_peakFDR`): Benjamini-Hochberg on
  the conditional p-values of the local maxima above the primary height
  (`pp`), returning the observed height of the last passing peak, never
  below the primary height. A flat plateau of equal values counts as one
  peak, and non-finite voxels (`NA`, `NaN`, `Inf`, `-Inf`) are never peaks.
  `"cFDR"` keeps the primary height and applies BH to the clusters' extent
  p-values, returning the FDR extent threshold in resels in
  `attr(u, "extentResels")` and, without an RPV image, in voxels in
  `attr(u, "k")`; new `RPVImg` (checked to be on the grid of `x`) measures
  extents from a resels-per-voxel image, where no voxel count separates
  passing from failing clusters, so `attr(u, "k")` is then not set. Both used variables that were never set and evaluated every voxel
  at the image maximum. The primary height of a chi-square field uses
  `df[2]`, as in `euler()`.
* FIX: `getCentroids()` keeps every label of an image without background
  (it dropped the first label, assuming it was 0).
* FIX: `rftResults()` reports the FDR values the threshold used: peak
  `Pfdr` comes from all local maxima above the reference height (the
  primary height for `"pFDR"`), and cluster `Pfdr` from all clusters at the
  height before small clusters are dropped, with the same extent model
  (including `RPVImg`) as `"cFDR"`, which now reports exactly the clusters
  that passed. A peak that passed at 5% was reported with `Pfdr = 1`.
  Non-finite voxels are never part of a cluster or a peak, at any
  threshold (`Inf` was reported as a peak). Clusters now use full
  connectivity (26 neighbours in 3D), as local maxima do, and each
  cluster's peak `Pfdr` is that of its own highest local maximum, located
  by voxel (matching by height gave a non-peak voxel another peak's value). Table rows line up with the cluster centroids, no
  surviving clusters gives a warning and an empty result, and the peak `Z`
  is computed from the upper tail, so strong peaks stay finite.
* FIX: `euler()` uses the Gaussian `rho_0 = 1 - pnorm(u)` for Z fields (it
  passed `df[2]` as the mean), and `resels()` has no z-direction terms for
  2D masks (they were counted as 1).
* FIX: `estSmooth()` uses the determinant of the 2D gradient covariance for
  the resels per voxel (it added `2 * Vxy`). With fewer images than
  dimensions, e.g. a single 2D or 3D image, that covariance is
  rank-deficient (an all-zero RPV image and an infinite FWHM), so it is
  pooled over the mask for a global estimate; a single image is
  standardized within the mask first, so the FWHM no longer scales with
  the image intensity.
  Its `RPVImg` now has the mask's origin, spacing and direction (it was
  always at origin 0 with unit spacing, so `rftResults()` rejected it for
  any other mask) and is floating point even for an integer mask.
* FIX: `statFieldThresh(threshType = "pRFT" / "cRFT")` returns the lowest
  height whose corrected p-value is at most `pval`; stepping down by 0.01
  returned one step too low (e.g. a corrected p of 0.0512 for 0.05). The
  search samples heights every 0.01 (or 1/10000 of the value range if
  larger) and stops at the smallest finite value of `x`: when no sampled
  height fails, it returns that value with a warning instead of looping
  forever. The corrected p-value need not be monotone, so a crossing
  narrower than the step can be missed; the warning says so.

# ANTsR 0.7.0

* MAINT: requires ANTsRCore >= 0.10.0, which builds ANTs `24e85d3b`
  (ANTs main, 2026-11-19) against ITKR 0.7.0 (ITK `18d89fd6`). Changes
  that reach ANTsR through its image methods:
  * `/`, `%%` and `%/%` on an integer (`unsigned int` or `unsigned char`)
    image are computed in double, as in R, and return a `float` image:
    `5 / 2` is `2.5`, and dividing by zero gives `Inf` or `NaN` instead of
    killing R. `%%` and `%/%` follow R's rules for every pixel type (e.g.
    `-1 %% 5` is `4`).
  * Mismatched masks, out-of-range indices and wrong-length spacing or
    origin raise an R error instead of reading or writing outside the
    image.
  * `createJacobianDeterminantImage()` may give slightly different results
    for warps whose images have a non-identity direction matrix.

* CI: checks and coverage run on `ubuntu-latest` again. ITKR 0.7.0's ITK
  includes the fix that lets it build with GCC 15.

* MAINT: since ANTsRCore 0.8.6, a failed ANTs routine is an R error
  instead of a silent return value of 1. `n3BiasFieldCorrection()`
  now errors when N3 fails (it no longer warns and returns the input
  uncorrected).

* FIX: `antsApplyTransformsToPoints()` called the image tool
  `AntsApplyTransforms`, which always failed on a point set, so points came
  back unchanged. It now calls `AntsApplyTransformsToPoints`.

* FIX: `antsApplyTransforms()` and `resampleImageToTarget()` compute in
  double precision when the fixed (target) or moving image is double. A
  double image was read as float by the native code, giving garbage values
  (e.g. `cropImageFromCenterPoint()` of a double image), and results were
  rounded to single precision even with a double target. Other images are
  still computed in single precision.

* MAINT: requires ANTsRCore >= 0.8.5, where the raw Rcpp bindings
  `fastMarchingExtension`, `robustMatrixTransform` and `antsImageMutualInformation`
  were renamed with a `cpp_` prefix so they no longer clash with the ANTsR
  functions of the same name. `fastMarchingExtension()` and
  `robustMatrixTransform()` now call the `cpp_` versions.

* FIX: on Windows, ANTsR now selects ITK's `Platform` threader at load time
  (unless `ITK_GLOBAL_DEFAULT_THREADER` is already set). With ITK's default
  thread pool, R did not exit after running ITK filters, so `R CMD check`
  hung after the examples and the tests (including on r-universe).
* API: `antsSetSpacing()` now errors on non-numeric, NA/NaN, zero or
  negative spacing (negative spacing was previously accepted with an ITK
  warning). `antsSetOrigin()` and `antsSetDirection()` now error on
  non-finite values, and `antsSetDirection()` requires a numeric matrix.
* API: `getANTsRData()` reports and deletes failed downloads. Its new
  `backup` argument (default `FALSE`) returns a synthetic `makeImage()`
  stand-in instead of erroring.
* ENH: new manifold-regularized fused ridge regression: `fusedRidge()`,
  `fusedRidgeDirect()` and `fusedRidgeTorch()` (Python torch backend), each
  with a `predict()` method, `topK` sparsity control and an explicit
  `lambda` (`lambda = NULL` skips cross-validation); fused logistic variants.
* ENH: `decode_pymm_names()` and `humanize_anatomical_name()` turn ANTsPyMM
  column names into readable anatomical labels; SiMLR updates.
* FIX: `&`, `|` and `which()` methods for `antsImage`, and `ripmmarc()`,
  `ripmmarcPop()`, `ripmmarcBasisImage()` and `scaleSpaceFeatureDetection()`,
  were left out of the built package by `.Rbuildignore` and are exported again.
* FIX: `setANTsDeterministic()` now actually takes effect, and `Repro` label
  registration honors explicit and option seeds.
* FIX: B-spline displacement-field weights and label-registration metrics are
  preserved (#462).
* FIX: point/index transforms no longer transpose N x d point matrices, and
  return a vector for a single point, as in ANTsPy.
* FIX: `n3BiasFieldCorrection()` / `n4BiasFieldCorrection()` cast images to
  float before calling ANTs; crop functions accept non-float images.
* FIX: `imagesToMatrix()` rejects images whose size differs from the mask.
* FIX: optional arguments documented as vectors, matrices, data frames or
  arrays (e.g. `quantifySNPs(traitvecin)`, `filterfMRIforNetworkAnalysis(nuisancein)`,
  `antsrMetricCreate(fixed.mask, moving.mask)`) no longer error or get
  silently ignored; NA-containing inputs now give a clear error.
* FIX: `exists()` checks no longer pick up same-named objects from the
  global environment.
* FIX: `plot.antsImage()` no longer requires the unused `misc3d` package.
* DEP: `entropy` and `spls` dropped from Suggests; unused `torch` R
  dependency removed; README installs ANTsRCore and ITKR from r-universe.

* FIX: the SiMLR optimizer generic `step()` has been renamed to
  `optimizer_step()` (methods are now `optimizer_step.adam()`,
  `optimizer_step.nadam()`, ...). The exported `step()` generic masked
  `stats::step()`, so `step(lm(...))` failed with "no applicable method"
  once ANTsR was attached. ANTsR no longer exports `step()`; code that called
  `step(optimizer, ...)` (or `ANTsR::step()`) directly should call
  `optimizer_step()` instead.

* FIX: `sd()` on non-`antsImage` input ignored `na.rm`, so
  `sd(c(1, 2, NA, 4), na.rm = TRUE)` returned `NA` once ANTsR was attached.
  It now matches `stats::sd()`.

* FIX: `nsa_flow()` no longer resets the global random number stream or
  changes `RNGkind()` on every call. Its `seed` (default 42) is now applied
  locally and the caller's `.Random.seed` / `RNGkind()` are restored on exit;
  `seed = NULL` uses the ambient stream. The same applies to the fixed
  initialisation seeds in `nsa_flow_pca()` / `nsa_flow_pca_fa()` and to
  `antsr_random_features()`.

* FIX: SiMLR optimizer fixes: `riemannian_adam` stepped uphill; the
  bidirectional line search (used by the default `bidirectional_lookahead`)
  never tried `-d`; `lookahead` discarded Adam's moment estimates; several
  optimizers ignored the `learning_rate` / `myit` passed by `simlr()` and
  `nsa_flow()`; `estimate_learning_rate_nsa()` searched along the ascent
  direction and returned the lower bound of its search range; `lbfgs` stepped
  uphill on its first step (and whenever the curvature condition failed),
  applied the learning rate twice, and built its curvature pairs from the
  descent rather than the ascent gradient, so the BFGS update never ran on
  convex objectives.

* BREAKING: with `optimizationStyle` set to `rmsprop`, `nadam`, `lars`,
  `psgd`, `sgd_momentum` or `adagrad`, `simlr()` results change. These
  optimizers now follow `simlr()`'s learning-rate schedule, which starts at
  1.0 (as `adam` already did). Previously they used their own defaults
  (0.001 to 0.1), so they barely moved from the initial solution. The default
  `bidirectional_lookahead`, which uses a line search, is not affected.

* BREAKING: `invariant_orthogonality_defect()` is now the scale-invariant
  version (a non-normalized duplicate in `simlr.R` was masking it), and
  `gradient_invariant_orthogonality_defect()` returns its exact gradient.
  The defect is now divided by `||A||_F^4`, so its values change scale. This
  changes `simlr()` results with an `"ortho"` constraint (e.g.
  `constraint = "orthox0.1x1"`): the orthogonality penalty weighed against
  the similarity term is scaled by `1 / ||V||_F^4`. With typical loadings
  `||V||_F` is about 0.5, so the penalty is roughly 10x heavier; lower the
  weight (the second field of `constraint`) to recover the old balance. The
  default `"nsaflowx0.5x10"` constraint does not use this penalty, but the
  `feature_orthogonality` values that `simlr()` reports in `energyPath`
  change scale. `simlr_feature_orth()`, `orth_residual()` and
  `nsa_flow_torch()` also now report or use the scale-invariant value.
  Identical duplicate definitions of `optimal_simlr_initializer()`,
  `plot_energy_decomposition()`, `clip_gradient_norm()` and internal helpers
  were removed.

# ANTsR 0.6.7

* ENH: `nsa_flow()` family for non-negative, (semi-)orthogonal matrix factorization: `nsa_flow_retract()`, `nsa_flow_retract_auto()`, `nsa_flow_pca()`, `nsa_flow_pca_fa()`, `nsa_flow_pca_fa_2()`, `posthoc_fa_summary()`, `compute_communalities()`, `compute_variance_explained_per_factor()`, plus diagram helpers `nsa_flow_fa_diagram()` and `nsa_flow_flowchart()`.
* ENH: torch-backed variants `nsa_flow_torch()`, `nsa_flow_torch_ag()` and `nsa_flow_autograd()` (via `reticulate`), with automatic learning-rate estimation (`estimate_learning_rate_nsa()`).
* ENH: `simlr()` gains an `"nsaflow"` constraint (now the default), `"newton-schulz"` and `"ica-newton"` mixing algorithms, and a `sparse_gradient` argument; `sparsenessQuantiles`, `positivities`, `initialUMatrix` and `vmats` now default to `NULL`, and `expBeta` defaults to 0.9.
* ENH: `extend_simlr_embedding_with_new_modalities()` adds modalities to an existing SiMLR embedding; `backup_simlr()` added.
* ENH: matrix transform helpers `transform_matrix()`, `apply_transform_matrix()`, `undo_transform_matrix()` and `inv_sqrt_sym_newton()`.
* ENH: new optimizer `step()` methods `lars`, `psgd`, `riemannian_adam` and `vsgd`, plus `clip_gradient_norm()` and `reset_optimizer_state()`.
* ENH: `cropImageFromCenterPoint()` crops a patch around a physical-space center point (#440).
* FIX: `apply_simlr_matrices()` name collision and handling of old parameters; more robust rank estimation, low-rank visualization and correlation (NaN) handling.
* DEP: `reticulate`, `reshape2` and `GPArotation` added to Imports; `forcats`, `numDeriv` and `rlang` dropped from Imports; `torch` and several analysis packages (e.g. `RGCCA`, `PMA`, `sparsepca`, `elasticnet`, `psych`, `DiagrammeR`) added to Suggests.

# ANTsR 0.6.6

* API: `antspymm_simlr()` and `antspymm_simlr_update_residuals()` renamed to `NNHEmbed()` and `NNHEmbed_update_residuals()`.
* ENH: `nsa_flow()` for non-negative Stiefel-manifold optimization, with helpers `frob()`, `symm()`, `inv_sqrt_sym()`, `orth_residual()` and `neg_violation()`.
* ENH: multi-view CCA baselines `antsr_mcca_features()`, `antsr_rgcca_baseline()` and `antsr_rgcca_sparse()`.

# ANTsR 0.6.4

* ENH: `write_simlr()` and `read_simlr()` to save and restore SiMLR results.
* ENH: additional SiMLR optimizers (`lookahead`, `bidirectional_lookahead`, `armijo_gradient`, `bidirectional_armijo_gradient`, `lbfgs`, `amsgrad`, `adadelta`, among others); `simlr()` default `optimizationStyle` is now `"bidirectional_lookahead"` and default `constraint` is `"orthox0x1"`.
* ENH: `optimal_simlr_initializer()`, `fast_whiten()` and `transform_prior_rows_to_uncorrelated()`.
* ENH: domain-knowledge priors supported in the ANTsPyMM SiMLR wrapper.
* FIX: portability of SiMLR read/write; PCA features keep row names; `constraint_weight` must be >= 0; canonical correlation computation.

# ANTsR 0.6.3

* API: `simlr()` interface reworked: `voxmats` renamed to `data_matrices`, `orthogonalize` replaced by `orthogonalizeU`, new `domainMatrices`/`domainLambdas` for domain-knowledge priors, many new `energyType` options, and new defaults (`iterations = 500`, `optimizationStyle = "adam"`, `sparsenessAlg = "soft"`, `randomSeed = 0`).
* ENH: optimizer framework for SiMLR: `create_optimizer()`, `list_simlr_optimizers()` and `step()` methods (`sgd_momentum`, `adam`, `nadam`, `adagrad`, `rmsprop`, line-search variants, `hybrid_adam`).
* ENH: `mapAsymVar()` and `mapLRAverageVar()` for asymmetry and left/right-average variable mapping.
* ENH: `antsr_spca_features()` fast sparse PCA default, `estimate_joint_rank()`, `estimate_rank_by_permutation_rv()`, `select_joint_k()`, `safe_pca()` and `plot_energy_decomposition()`.
* ENH: non-negative orthonormal projections `project_to_orthonormal_nonnegative()` and `project_to_partially_orthonormal_nonnegative()`; `simlr_sparseness()`, `ensembled_sparsity()`, soft Dice helpers.
* DEP: `forcats`, `ggplot2`, `numDeriv`, `purrr`, `rlang` and `tibble` added to Imports.

# ANTsR 0.6.2

* ENH: functionality migrated from ANTsRNet: `dataAugmentation()`, `randomlyTransformImageData()`, `extractImagePatches()`, `extractImagePatchCoordinates()`, `reconstructImageFromPatches()`, `histogramWarpImageIntensities()`, `regressionMatchImage()`, `simulateBiasField()`, `cropImageCenter()`, `padImageByFactor()` and `padOrCropImageToSize()` (#426); `dataAugmentation()` can apply the same bias field across modalities (#438).
* ENH: `labelImageRegistration()` for registering label images, supporting explicit identity and deformable-only transforms; `typeOfLinearTransform` subsumed into `initialTransforms`.
* ENH: `segmentationToOneHot()` and `oneHotToSegmentation()` (#431).
* ENH: `hessianObjectness()` interface to the ITK Hessian objectness filter.
* API: `ants.set.seed()` removed; use `setANTsDeterministic()` (options `ants.deterministic` and `ants.randomSeed`) to control reproducibility across registration, motion correction and preprocessing (#439).
* ENH: `antsRegistration()` supports deformable-only `antsRegistrationSyN*[so]`/`[bo]` transforms and uses an identity (not center-of-mass) initial transform when no linear stage is run.
* ENH: `antsRegistration()` `antsRegistrationSyN` defaults changed: CC radius 4 -> 2 and SyN gradient step 0.1 -> 0.2; `labelImageRegistration()` gradient step 0.1 -> 0.2.
* ENH: `fitBsplineObjectToScatteredData()` checks closed parametric dimensions; label geometry measures fixed (#421).
* ENH: SiMLR additions: `simlr.search()`, `simlr.parameters()`, `simlr.perm()`, `multiview_pca()`, `rvcoef()`, `adjusted_rvcoef()`, orthogonality-defect measures, `ba_svd()`, `antsr_pca_features()`, `antsr_random_features()`, interpretation and visualization helpers, and ANTsPyMM helpers (`antspymm_simlr()`, `antspymm_predictors()`, etc.).
* DEP: `dplyr`, `stringr` and `rsvd` added to Imports; plotting packages (`GGally`, `ggpubr`, `patchwork`, `tsne`, etc.) and `salad` added to Suggests.

# ANTsR 0.6.1

* ENH: `histogramEqualizeImage()` (rescaled to the original intensity range).
* ENH: `histogramMatchImage2()`: Nyul/B-spline histogram matching with masking.
* FIX: `antsRegistration()` no longer errors when the initial transform contains multiple files.
* FIX: `fitTransformToPairedPoints()` diffeomorphic fitting now measures error against the original moving points; removed a broken verbose message.
* FIX: `antsImageClone()` for multi-channel images, `splitChannels()`, and `mergeChannels()`.
* FIX: removed function name collisions with ANTsRCore.
* API: removed rarely used functions `regressionNetworkViz()`, `renderImageLabels()`, `renderSurfaceFunction()` and `invariantImageSimilarity()`.
* DEP: ANTsRCore moved from Depends to Imports and now requires ANTsRCore >= 0.8.1; dropped dependencies including `wmtsa`, `ifultools`, `DMwR`, `misc3d`, `networkD3`, `R.matlab`, `visreg` and `glmnet`.

# ANTsR 0.6.0

* ENH: ANTsR is now an R-only package: all compiled code moved to ANTsRCore, and the R-level image class, I/O, registration and transform functions previously in ANTsRCore are now provided by ANTsR.
* DEP: no longer links to ITKR/ANTsRCore and no longer needs compilation (`cmake`, `git`, `clang` system requirements removed).

# ANTsR 0.5.6.1 - 0.5.7.5

* ENH: New `addNoiseToImage()` (additive Gaussian, salt-and-pepper, shot and
  speckle noise, implemented in C++).
* ENH: New `functionalLungSegmentation()` for ventilation MRI, modelled on
  `antsAtroposN4.sh`. It exposes Atropos/N4 iteration counts
  (`numberOfIterations`, `numberOfAtroposIterations`) and other parameters.
  This release also fixes its handling of masks, scale factors and a variable
  number of clusters.
* ENH: New exported `segmentationRefinement.predict()`, to go with
  `segmentationRefinement.train()`.
* ENH: New `reflectionMatrix()` helper alongside `reflectImage()`.
* ENH: `predictSimlr()` is improved, and `simlr()` gains a source-matrix
  option, more parameters and new defaults (including a Grassmann
  optimisation option).
* API: `simlr2()` is no longer exported.
* FIX: `simlr()` no longer sets the random seed internally.
* FIX: `robustMatrixTransform()` now applies `data.matrix()` to its input.
* DEP: Suggests `ifultools`, which comes from the CRAN archive through Remotes
  along with `wmtsa`.

# ANTsR 0.5.4 - 0.5.6.0

* API: The `symilr` family was renamed, first to `symlr*` and then to
  `simlr*`. The current names are `simlr()`, `simlrU()`, `initializeSimlr()`,
  `regularizeSimlr()` and `predictSimlr()`. `symilr()`/`symilr2()` are no
  longer exported.
* ENH: `simlr()` gains sym-CCA/ICA "connector" options, low-rank and
  normalized variants, a `lowDimensionalError` option, and better output: it
  reports the initial and total energy and returns the best solution.
* ENH: New `simulateDisplacementField()`, which simulates B-spline and
  exponential displacement fields.
* ENH: New `fitBsplineObjectToScatteredData()`.
* ENH: New `labelOverlapMeasures()`.
* ENH: New `generateAifMaskImage()`, which generates the AIF mask
  automatically for `bloodPerfusionSVD()`.
* ENH: `reflectImage()` passes `...` through to `antsRegistration()`.
* ENH: `sparseDistanceMatrix()` gains a `kPackage` argument for choosing the
  k-NN backend (`"FNN"` by default, or `"RcppHNSW"`), and HNSW search is
  faster.
* FIX: Fixed a bad default for `sinkhorn` and failures when
  `lowDimensionalError` is too small in the sparse-distance/SiMLR code.
* FIX: `getASLNoisePredictors()` handles rounding problems and gains a
  tolerance argument.
* FIX: `makePowersPointsImage()` checks correctly whether points are inside
  the image.
* FIX: In `eigSeg()`, the class now returns a 2-vector.
* FIX: `fsl2antsrTransform()` builds against recent ITK.
* API: Removed the unused C++ routines `confidenceConnectedImage` and
  `connectedThresholdImage`.
* DEP: Requires `ANTsRCore (>= 0.7.4)`. The k-NN backends are now `FNN` and
  `RcppHNSW` (Suggests). The briefly added `nabor`, `RANN` and `RSpectra` were
  dropped again.

# ANTsR 0.4.7 - 0.5.1

* ENH: `abpBrainExtraction()` gains `pad` (zero-padding through `iMath`) and
  verbose options.
* ENH: `reflectImage()` gains a `verbose` argument.
* ENH: `symilr()` gains a `randomSeed` argument for repeatable ICA-based
  decompositions.
* FIX: `save.ANTsR()`/`load.ANTsR()` work again.
* FIX: `preprocessfMRI()` fixes `meanBoldFixedImageForMotionCorrection`, and
  nuisance-variable checks no longer fail on `is.na()`.
* FIX: Fixed `fillHoles` usage in brain-extraction code.
* FIX: Defaults across many functions changed from `NA` to `NULL`.
* PERF: The k-NN code in `sparseDistanceMatrix()` uses `FNN` instead of
  `rflann`.
* DEP: Dropped the `rflann` dependency, and `mFilter` now comes from CRAN.
  Requires `ANTsRCore (>= 0.5.8)` (0.4.9) and later `>= 0.7.0` (0.5.0).

# ANTsR 0.4.3 - 0.4.6

* API: `jointLabelFusion()` moved to ANTsRCore. ANTsR adds `jlfProp()` for
  label propagation.
* API: `imagesToMatrix()`, `imageListToMatrix()` and `matrixToImages()` are no
  longer exported from ANTsR. They are provided by ANTsRCore.
* API: `confidenceConnected()` and `connectedThresholdImage()` were removed
  from the exports.
* API: `maskImage()` moved to ANTsRCore and is re-exported from ANTsR, so
  `importFrom(ANTsR, maskImage)` keeps working. `getCentroids()` also moved
  to ANTsRCore.
* ENH: `abpBrainExtraction()` gains a `reproducible` argument, and
  `antsrMotionCalculation()` gains a `seed` argument, for reproducible
  results.
* ENH: `antsrMotionCalculation()` passes extra arguments through to
  `antsRegistration()`.
* FIX: Some functions took spacing, origin or dimension from the wrong image.
* FIX: Fixed broken example code.
* DEP: Uses `hdf5r` instead of the deprecated `h5`. `makeGraph()` no longer
  needs `psych`.

# ANTsR 0.4.1 - 0.4.2.9000

* API: The core image class, operators, I/O, registration, resampling,
  `iMath`, cropping, smoothing, N3/N4 bias correction, transforms and related
  C++ code moved to ANTsRCore, which ANTsR now Depends on. The `NAMESPACE`
  now uses explicit exports in place of `exportPattern`.
* ENH: New `skeletonize()` (with a `propagationOption` constraint).
* ENH: New `localGyrificationIndex()`.
* ENH: New `histogramMatchImage()`.
* ENH: New k-NN smoothing tools: `knnSmoothImage()` and
  `knnSmoothingMatrix()`.
* ENH: New regression and decomposition tools: `smoothRegression()`,
  `smoothMultiRegression()`, `smoothMatrixPrediction()`,
  `jointSmoothMatrixReconstruction()`, `milr()`/`milr.predict()`, `mild()`
  and the multi-view `symilr()`/`symilr2()`. These include random-effect,
  orthogonalization, Sinkhorn and line-search options.
* ENH: Added `connectedThresholdImage()` and `confidenceConnected()`
  region-growing wrappers. They were later removed in 0.4.3.
* ENH: `antsrSurf()` gains a `backgroundColor` option.
* ENH: `reflectImage()` gains a `metric` argument.
* ENH: `createJacobianDeterminantImage()` gains `geom`/log options.
* ENH: `readNormalizedPopulationData()`/`writeNormalizedPopulationData()` can
  use a directory.
* ENH: Improved `plotBasicNetwork()`, and the `DesikanKillianyTourville` data
  gains a descriptor with fixed labels.
* FIX: `plot.antsImage()` outputs a title.
* FIX: Fixed direction handling in the revised motion correction, a broken
  `antsMotionCalculation()`, and CBF mask/mean bugs.
* FIX: `timeseries2matrix()` works when a label has a single voxel.
* FIX: Fixed the global-signal dimension and the smoothing call in rs-fMRI
  preprocessing.

# ANTsR 0.4.0

* ENH: better compilation and release style.
* ENH: return boolean same size as image
* ENH: improved decomposition methods
* ENH: easier to use antsrSurf and antsrVol

# ANTsR 0.3.3

* ENH: spare distance matrix, multi scale svd

# ANTsR 0.3.2

* ENH: added domainImg option to plot.antsImage which can standardize plot.

* COMP: test for DVCL define requirement to improve clang and gcc compilations

* WIP: transform objects can be created on the fly and manipulated thanks to jeff duda

* ENH: automation for eigenanatomy

* ENH: reworked SCCAN and eanat

* ENH: mrvnrfs

* ENH: resting state Vignette

* DOC: clarify/extend antsApplyTransforms

* ENH: multidimensional images

* STYLE: iMath not ImageMath in ANTsR

# ANTsR 0.3.1

* WIP: iMath improvements

* WIP: ASL pipeline fuctionality

* BUG: Fixed image indexing bug

* BUG: plot.antsImage improvements

* ENH: more antsRegistration options

* ENH: geoSeg

* ENH: JointLabelFusion and JointIntensityFusion

* ENH: Enable negating images

* ENH: weingarten curvature

* ENH: antsApplyTransformsToPoints with example

* ENH: renormalizeProbabilityImages

* ENH: Suppress output from imageWrite.

# ANTsR 0.3.0

First official release.

<!-- Maintainer note, not release notes:

# Tagging a beta release

```
git tag -d beta
git push origin :refs/tags/beta
git tag beta
git push  --tags origin
```

-->
