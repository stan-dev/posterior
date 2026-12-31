# printing a draws_summary keeps column formats set by the user

    Code
      print(x)
    Output
      # A tibble: 10 x 3
         variable  mean      rhat
         <chr>    <dbl> <num:.3!>
       1 mu        4.18     1.022
       2 tau       4.16     1.015
       3 theta[1]  6.75     1.014
       4 theta[2]  5.25     1.015
       5 theta[3]  3.04     1.014
       6 theta[4]  4.86     1.023
       7 theta[5]  3.22     1.005
       8 theta[6]  3.99     1.020
       9 theta[7]  6.50     1.004
      10 theta[8]  4.57     1.023

---

    Code
      print(x, num_args = list(digits = 1))
    Output
      # A tibble: 10 x 3
         variable  mean      rhat
         <chr>    <dbl> <num:.1!>
       1 mu         4.2       1.0
       2 tau        4.2       1.0
       3 theta[1]   6.7       1.0
       4 theta[2]   5.3       1.0
       5 theta[3]   3.0       1.0
       6 theta[4]   4.9       1.0
       7 theta[5]   3.2       1.0
       8 theta[6]   4.0       1.0
       9 theta[7]   6.5       1.0
      10 theta[8]   4.6       1.0

---

    Code
      print(x)
    Output
      # A tibble: 10 x 3
         variable  mean      rhat
         <chr>    <dbl> <num:.3!>
       1 mu         4.2     1.022
       2 tau        4.2     1.015
       3 theta[1]   6.7     1.014
       4 theta[2]   5.3     1.015
       5 theta[3]   3.0     1.014
       6 theta[4]   4.9     1.023
       7 theta[5]   3.2     1.005
       8 theta[6]   4.0     1.020
       9 theta[7]   6.5     1.004
      10 theta[8]   4.6     1.023

