(program
  1.1.0
  (case
    (constr
      0
      [ (builtin addInteger) (con integer 1) ]
      [ (builtin lessThanInteger) (con integer 1) ]
    )
    (lam
      a-0
      (lam
        b-1
        (lam
          c-2
          (case
            [ b-1 c-2 ]
            c-2
            (case
              [
                (lam
                  d-3
                  (case
                    (constr
                      0 d-3 (con integer 1) (con integer 0) (con integer 2)
                    )
                    d-3
                  )
                )
                (lam
                  d-3
                  (lam
                    e-4
                    (lam
                      f-5
                      (lam
                        g-6
                        (case
                          [ [ (builtin lessThanEqualsInteger) g-6 ] c-2 ]
                          (constr 0 e-4 f-5)
                          (case
                            (constr
                              0
                              d-3
                              [ [ (builtin addInteger) f-5 ] e-4 ]
                              e-4
                              [ a-0 g-6 ]
                            )
                            d-3
                          )
                        )
                      )
                    )
                  )
                )
              ]
              (lam d-3 (lam e-4 d-3))
            )
          )
        )
      )
    )
  )
)
