# a subvec matrix prints as a matrix

    Code
      print(m)
    Output
      <subvec<list>[2,3]>
        [,1] [,2] [,3]
      a 1    3    b   
      b 2    a    c   
    Code
      print(m, max = 3L)
    Output
      <subvec<list>[2,3]>
        [,1] [,2] [,3]
      a 1    3    b   
       [ reached 'max' / getOption("max.print") -- omitted 1 row ]
    Code
      print(array(sv_list(), dim = c(1L, 3L, 2L)))
    Output
      <subvec<list>[1,3,2]>
      , , 1
      
           [,1] [,2] [,3]
      [1,] 1    2    3   
      
      , , 2
      
           [,1] [,2] [,3]
      [1,] a    b    c   
      

# binding mismatched dimensions errors

    Code
      cbind(x[1:3], x[1:4])
    Condition
      Error in `sv_abind()`:
      ! All arguments must have matching dimensions, other than `along` (2).
      i Argument 2 has dimensions 4 and 1, but expected 3 at the other dimensions.

