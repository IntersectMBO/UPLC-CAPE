(program
  1.1.0
  (lam
    v0-0
    (case
      [ [ (builtin lessThanEqualsInteger) (con integer 4) ] v0-0 ]
      (case
        [ [ (builtin lessThanEqualsInteger) v0-0 ] (con integer 1) ]
        [
          [ (builtin multiplyInteger) v0-0 ]
          [ [ (builtin subtractInteger) v0-0 ] (con integer 1) ]
        ]
        (con integer 1)
      )
      [
        (lam
          v1-1
          (case
            [ v1-1 v0-0 ]
            [
              (lam
                v2-2
                [
                  [
                    (builtin multiplyInteger)
                    [
                      [
                        (builtin multiplyInteger)
                        [
                          [ (builtin multiplyInteger) v0-0 ]
                          [ v2-2 (con integer 1) ]
                        ]
                      ]
                      [ v2-2 (con integer 2) ]
                    ]
                  ]
                  [ v2-2 (con integer 3) ]
                ]
              )
              [ (builtin subtractInteger) v0-0 ]
            ]
            [
              [
                (lam
                  v3-3
                  [
                    (lam
                      v4-4
                      [
                        (lam
                          v5-5
                          [
                            (lam
                              v6-6
                              [
                                (lam v7-7 [ v7-7 v7-7 ])
                                (lam
                                  v8-8
                                  (lam
                                    v9-9
                                    (case
                                      [ v1-1 v9-9 ]
                                      [
                                        (lam
                                          v10-10
                                          (case
                                            [ v10-10 (con integer 3) ]
                                            [
                                              [
                                                (builtin multiplyInteger)
                                                [
                                                  [
                                                    (builtin multiplyInteger)
                                                    [
                                                      [
                                                        (builtin
                                                          multiplyInteger
                                                        )
                                                        v9-9
                                                      ]
                                                      [ v3-3 v9-9 ]
                                                    ]
                                                  ]
                                                  [ v4-4 v9-9 ]
                                                ]
                                              ]
                                              [ v5-5 v9-9 ]
                                            ]
                                            (case
                                              [ v10-10 (con integer 1) ]
                                              [
                                                [
                                                  (builtin multiplyInteger) v9-9
                                                ]
                                                [ v3-3 v9-9 ]
                                              ]
                                              (con integer 1)
                                            )
                                          )
                                        )
                                        [ (builtin lessThanEqualsInteger) v9-9 ]
                                      ]
                                      [
                                        [
                                          (builtin multiplyInteger)
                                          [
                                            [
                                              (builtin multiplyInteger)
                                              [
                                                [
                                                  (builtin multiplyInteger)
                                                  [
                                                    [
                                                      (builtin multiplyInteger)
                                                      v9-9
                                                    ]
                                                    [ v3-3 v9-9 ]
                                                  ]
                                                ]
                                                [ v4-4 v9-9 ]
                                              ]
                                            ]
                                            [ v5-5 v9-9 ]
                                          ]
                                        ]
                                        [ [ v8-8 v8-8 ] [ v6-6 v9-9 ] ]
                                      ]
                                    )
                                  )
                                )
                              ]
                            )
                            [ (builtin addInteger) (con integer -4) ]
                          ]
                        )
                        [ (builtin addInteger) (con integer -3) ]
                      ]
                    )
                    [ (builtin addInteger) (con integer -2) ]
                  ]
                )
                [ (builtin addInteger) (con integer -1) ]
              ]
              v0-0
            ]
          )
        )
        [ (builtin lessThanInteger) (con integer 5) ]
      ]
    )
  )
)
