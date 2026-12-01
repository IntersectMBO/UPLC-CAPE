(program
  1.1.0
  (case
    (constr
      0
      [ (builtin addInteger) (con integer -1) ]
      [ (builtin addInteger) (con integer -2) ]
      [ (builtin lessThanInteger) (con integer 1) ]
    )
    (lam
      a-0
      (lam
        b-1
        (lam
          c-2
          [
            (lam d-3 [ d-3 d-3 ])
            (lam
              d-3
              (lam
                e-4
                (case
                  [ c-2 e-4 ]
                  e-4
                  [
                    [ (builtin addInteger) [ [ d-3 d-3 ] [ b-1 e-4 ] ] ]
                    [ [ d-3 d-3 ] [ a-0 e-4 ] ]
                  ]
                )
              )
            )
          ]
        )
      )
    )
  )
)
