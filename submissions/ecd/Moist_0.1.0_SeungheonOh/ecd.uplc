(program
  1.1.0
  [
    (lam
      v0-0
      [
        (lam v1-1 [ v1-1 v1-1 ])
        (lam
          v2-2
          (lam
            v3-3
            (lam
              v4-4
              (case
                [ v0-0 v4-4 ]
                [
                  [ [ v2-2 v2-2 ] v4-4 ] [ [ (builtin modInteger) v3-3 ] v4-4 ]
                ]
                (case
                  [ [ (builtin lessThanInteger) (con integer -1) ] v3-3 ]
                  [ [ (builtin subtractInteger) (con integer 0) ] v3-3 ]
                  v3-3
                )
              )
            )
          )
        )
      ]
    )
    [ (builtin equalsInteger) (con integer 0) ]
  ]
)
