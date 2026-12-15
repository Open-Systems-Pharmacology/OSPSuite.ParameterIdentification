# run() with pkOutputMappings stops for objectiveType mle

    Code
      task$run()
    Condition
      Error:
      ! PK metric targets are scored by least squares, but `objectiveType` is "mle".
      Set `objectiveType = "lsq"`, or use `outputMappings` instead of `pkOutputMappings`.

# an error that is not a failed simulation stops a PK evaluation

    Code
      objectiveClosure(task)(task$parameters[[1]]$startValue)
    Condition
      Error in `ospsuite::calculatePKAnalyses()`:
      ! PK analysis not available

