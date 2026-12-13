# PIResult stops on cost details without the documented structure

    Code
      PIResult$new(optimResult, costDetails = costDetails)
    Condition
      Error in `.validateModelCost()`:
      ! Internal error: the cost details passed to the result lack the field costVariables$nObservations. Please report this at <https://github.com/Open-Systems-Pharmacology/OSPSuite.ParameterIdentification/issues>.

# toList() produces expected output

    Code
      piResult$toList()
    Output
      $finalParameters
      [1] 1.31349
      
      $objectiveValue
      [1] 156.2675
      
      $initialParameters
      [1] -0.097
      
      $convergence
      [1] FALSE
      
      $convergenceMessage
      [1] "NLOPT_MAXEVAL_REACHED: Optimization stopped because maxeval (above) was reached."
      
      $algorithm
      [1] "BOBYQA"
      
      $elapsed
      [1] 0
      
      $iterations
      [1] 10
      
      $fnEvaluations
      [1] 12
      
      $ciMethod
      [1] "hessian"
      
      $ciElapsed
      [1] 0
      
      $ciError
      NULL
      
      $ciDetails
      $ciDetails$hessian
               [,1]
      [1,] 727.0411
      
      $ciDetails$covMat
                 [,1]
      [1,] 0.04298725
      
      $ciDetails$eigen
      [1] 0.04298725
      
      $ciDetails$corMat
           [,1]
      [1,]    1
      
      
      $sd
      [1] 0.2073337
      
      $cv
      [1] 0.1578494
      
      $se
      [1] NA
      
      $rse
      [1] NA
      
      $lowerCI
      [1] 0.8515218
      
      $upperCI
      [1] 1.775458
      
      $ciType
      [1] NA
      
      $paramNames
      [1] "Lipophilicity"
      
      $costDetails
      $modelCost
      [1] 156.2675
      
      $negLogLikelihood
      [1] 30.20353
      
      $objectiveType
      [1] "lsq"
      
      $errorModel
      [1] "constant"
      
      $costVariables
        nObservations M3Contribution   rawSSR weightedSSR sumLogSigma
      1            11              0 156.2675    156.2675           0
      
      $residualDetails
         index                                 dataSet          x  yObserved
      1      1 AciclovirLaskinData.Laskin 1982.Group A   16.36364 10.5248388
      2      1 AciclovirLaskinData.Laskin 1982.Group A   29.09091 13.0828911
      3      1 AciclovirLaskinData.Laskin 1982.Group A   45.45455 13.6647399
      4      1 AciclovirLaskinData.Laskin 1982.Group A   69.09090 13.6647399
      5      1 AciclovirLaskinData.Laskin 1982.Group A   96.36366  9.6476182
      6      1 AciclovirLaskinData.Laskin 1982.Group A  118.18182  8.5906572
      7      1 AciclovirLaskinData.Laskin 1982.Group A  180.00000  5.8069446
      8      1 AciclovirLaskinData.Laskin 1982.Group A  301.81818  3.2507177
      9      1 AciclovirLaskinData.Laskin 1982.Group A  420.00000  1.9284467
      10     1 AciclovirLaskinData.Laskin 1982.Group A  658.18201  0.7297269
      11     1 AciclovirLaskinData.Laskin 1982.Group A 1141.81799  0.1173436
         ySimulated scaleFactor errorWeights robustWeights userWeights totalWeights
      1  15.9581718           1            1             1           1            1
      2  10.3705034           1            1             1           1            1
      3   8.2325211           1            1             1           1            1
      4   6.6754460           1            1             1           1            1
      5   5.4353247           1            1             1           1            1
      6   4.6898885           1            1             1           1            1
      7   3.3294468           1            1             1           1            1
      8   2.1837821           1            1             1           1            1
      9   1.7249435           1            1             1           1            1
      10  1.2656922           1            1             1           1            1
      11  0.7997594           1            1             1           1            1
         rawResiduals weightedResiduals
      1     5.4333331         5.4333331
      2    -2.7123876        -2.7123876
      3    -5.4322189        -5.4322189
      4    -6.9892939        -6.9892939
      5    -4.2122935        -4.2122935
      6    -3.9007687        -3.9007687
      7    -2.4774978        -2.4774978
      8    -1.0669356        -1.0669356
      9    -0.2035032        -0.2035032
      10    0.5359653         0.5359653
      11    0.6824158         0.6824158
      
      attr(,"class")
      [1] "modelCost"
      

# print() produces expected output

    Code
      piResult$print()
    Output
      <PIResult>
      Optimization Summary:
        * Algorithm: BOBYQA
        * CI Method: hessian
        * Convergence: FALSE
        * Convergence message: NLOPT_MAXEVAL_REACHED: Optimization stopped because
        maxeval (above) was reached.
        * Objective value: 156.3
        * Iterations: 10
        * Function evaluations: 12
        * Elapsed (optimization): 0.00e+00 s
        * Elapsed (CI): 0.00e+00 s
      Parameter Estimates:
        * Lipophilicity: Estimate = 1.313, SD = 0.2073, CV = 0.1578, CI = [0.8515,
        1.775]

# toDataFrame() produces expected output

    Code
      piResult$toDataFrame()
    Output
        group          name                                   path      unit estimate
      1     1 Lipophilicity Vergin 1995 IV|Aciclovir|Lipophilicity Log Units  1.31349
               sd        cv   lowerCI  upperCI ciType initialValue
      1 0.2073337 0.1578494 0.8515218 1.775458   <NA>       -0.097

# PIResult reports se and rse for profile likelihood intervals

    Code
      result$print()
    Output
      <PIResult>
      Optimization Summary:
        * Algorithm: BOBYQA
        * CI Method: PL
        * Convergence: TRUE
        * Objective value: 778.1
        * Iterations: 3
        * Function evaluations: 3
        * Elapsed (optimization): 1.510 s
        * Elapsed (CI): 0.5000 s
      Parameter Estimates:
        * Lipophilicity: Estimate = 2.000, SE = 0.2000, RSE = 0.1000, CI = [0.9000,
        1.700]

