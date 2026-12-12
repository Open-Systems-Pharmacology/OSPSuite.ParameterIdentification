# run() under mle stops for the hessian and PL intervals before the fit

    Code
      task$run()
    Condition
      Error:
      ! `ciMethod` "hessian" is not available with `objectiveType = "mle"`.
      Use `ciMethod = "bootstrap"`, or set `autoEstimateCI = FALSE` to fit without confidence intervals.

---

    Code
      task$run()
    Condition
      Error:
      ! `ciMethod` "PL" is not available with `objectiveType = "mle"`.
      Use `ciMethod = "bootstrap"`, or set `autoEstimateCI = FALSE` to fit without confidence intervals.

# estimateCI() under mle stops for the hessian and PL intervals

    Code
      task$estimateCI()
    Condition
      Error:
      ! `ciMethod` "hessian" is not available with `objectiveType = "mle"`.
      Use `ciMethod = "bootstrap"`, or set `autoEstimateCI = FALSE` to fit without confidence intervals.

---

    Code
      task$estimateCI()
    Condition
      Error:
      ! `ciMethod` "PL" is not available with `objectiveType = "mle"`.
      Use `ciMethod = "bootstrap"`, or set `autoEstimateCI = FALSE` to fit without confidence intervals.

