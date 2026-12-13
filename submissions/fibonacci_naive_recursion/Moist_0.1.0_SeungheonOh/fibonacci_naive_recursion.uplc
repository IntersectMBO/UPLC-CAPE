(program
  1.1.0
  [
    (lam
      v0-0
      [
        (lam
          v1-1
          [
            (lam
              v2-2
              [
                (lam v3-3 [ v3-3 v3-3 ])
                (lam
                  v4-4
                  (lam
                    v5-5
                    (case
                      [ v0-0 v5-5 ]
                      v5-5
                      [
                        [ (builtin addInteger) [ [ v4-4 v4-4 ] [ v1-1 v5-5 ] ] ]
                        [ [ v4-4 v4-4 ] [ v2-2 v5-5 ] ]
                      ]
                    )
                  )
                )
              ]
            )
            [ (builtin addInteger) (con integer -2) ]
          ]
        )
        [ (builtin addInteger) (con integer -1) ]
      ]
    )
    [ (builtin lessThanInteger) (con integer 1) ]
  ]
)
