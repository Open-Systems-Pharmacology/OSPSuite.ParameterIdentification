# run() under mle stops for the PL intervals before the fit

    Code
      task$run()
    Condition
      Error:
      ! `ciMethod` "PL" is not available with `objectiveType = "mle"`.
      Use `ciMethod = "hessian"` or `"bootstrap"`, or set `autoEstimateCI = FALSE` to fit without confidence intervals.

# estimateCI() under mle stops for the PL intervals

    Code
      task$estimateCI()
    Condition
      Error:
      ! `ciMethod` "PL" is not available with `objectiveType = "mle"`.
      Use `ciMethod = "hessian"` or `"bootstrap"`, or set `autoEstimateCI = FALSE` to fit without confidence intervals.

