(program
  1.1.0
  [
    (lam
      a-0
      (lam
        b-1
        [
          (lam c-2 (case (constr 0 c-2 (con integer 1) (con integer 2)) c-2))
          (lam
            c-2
            (lam
              d-3
              (lam
                e-4
                (case
                  [ [ (builtin lessThanEqualsInteger) e-4 ] b-1 ]
                  d-3
                  (case
                    (constr
                      0
                      c-2
                      [ [ (builtin multiplyInteger) d-3 ] e-4 ]
                      [ a-0 e-4 ]
                    )
                    c-2
                  )
                )
              )
            )
          )
        ]
      )
    )
    [ (builtin addInteger) (con integer 1) ]
  ]
)
