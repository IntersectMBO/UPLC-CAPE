(program
  1.1.0
  [
    (lam
      v0-0
      [
        (lam
          v1-1
          [
            (lam v2-2 [ v2-2 v2-2 ])
            (lam
              v3-3
              (lam
                v4-4
                (case
                  [ v0-0 v4-4 ]
                  (con integer 1)
                  [
                    [ (builtin multiplyInteger) v4-4 ]
                    [ [ v3-3 v3-3 ] [ v1-1 v4-4 ] ]
                  ]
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
