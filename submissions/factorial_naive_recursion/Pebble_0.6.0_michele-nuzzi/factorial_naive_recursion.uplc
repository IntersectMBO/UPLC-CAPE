(program
  1.1.0
  (case
    (constr
      0
      [ (builtin addInteger) (con integer -1) ]
      [ (builtin lessThanInteger) (con integer 0) ]
    )
    (lam
      a-0
      (lam
        b-1
        [
          (lam c-2 [ c-2 c-2 ])
          (lam
            c-2
            (lam
              d-3
              (case
                [ b-1 d-3 ]
                (con integer 1)
                [
                  [ (builtin multiplyInteger) d-3 ] [ [ c-2 c-2 ] [ a-0 d-3 ] ]
                ]
              )
            )
          )
        ]
      )
    )
  )
)
