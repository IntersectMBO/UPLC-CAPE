(program
  1.1.0
  (lam
    v0-0
    (case
      [ [ (builtin lessThanEqualsInteger) v0-0 ] (con integer -1) ]
      (case
        [ [ (builtin lessThanEqualsInteger) (con integer 26) ] v0-0 ]
        (case
          v0-0
          (con integer 0)
          (con integer 1)
          (con integer 1)
          (con integer 2)
          (con integer 3)
          (con integer 5)
          (con integer 8)
          (con integer 13)
          (con integer 21)
          (con integer 34)
          (con integer 55)
          (con integer 89)
          (con integer 144)
          (con integer 233)
          (con integer 377)
          (con integer 610)
          (con integer 987)
          (con integer 1597)
          (con integer 2584)
          (con integer 4181)
          (con integer 6765)
          (con integer 10946)
          (con integer 17711)
          (con integer 28657)
          (con integer 46368)
          (con integer 75025)
        )
        [
          (lam
            v1-1
            (case
              (constr 0 v1-1 (con integer 75025) (con integer 121393))
              [
                (lam
                  v2-2
                  [
                    (lam
                      v3-3
                      [
                        (lam v4-4 [ v4-4 v4-4 ])
                        (lam
                          v5-5
                          (lam
                            v6-6
                            (lam
                              v7-7
                              (lam
                                v8-8
                                (case
                                  [ v2-2 v6-6 ]
                                  v7-7
                                  [
                                    [ [ [ v5-5 v5-5 ] [ v3-3 v6-6 ] ] v8-8 ]
                                    [ [ (builtin addInteger) v7-7 ] v8-8 ]
                                  ]
                                )
                              )
                            )
                          )
                        )
                      ]
                    )
                    [ (builtin addInteger) (con integer -1) ]
                  ]
                )
                [ (builtin lessThanInteger) (con integer 0) ]
              ]
            )
          )
          [ [ (builtin subtractInteger) v0-0 ] (con integer 25) ]
        ]
      )
      v0-0
    )
  )
)
