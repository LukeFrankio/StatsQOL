$env:PATH = "D:\rtools45\x86_64-w64-mingw32.static.posix\bin;D:\rtools45\usr\bin;" + $env:PATH

$GPP     = "D:\rtools45\x86_64-w64-mingw32.static.posix\bin\g++.exe"
$RT_INC  = "D:/Installed Programs/rtools45/x86_64-w64-mingw32.static.posix/include"
$DS_INC  = "D:/Documents/.RcppDeepState/deepstate-master/src/include"
$DS_LIB  = "D:/Documents/.RcppDeepState/deepstate-master/build"
$R_INC   = "D:/Installed Programs/R-4.6.1/include"
$RCPP_INC= "D:/Installed Programs/R-4.6.1/library/Rcpp/include"
$RIA_INC = "D:/Installed Programs/R-4.6.1/library/RcppArmadillo/include"
$RI_INC  = "D:/Installed Programs/R-4.6.1/library/RInside/include"
$RDS_INC = "D:/Installed Programs/R-4.6.1/library/RcppDeepState/include"
$QS2_INC = "D:/Installed Programs/R-4.6.1/library/qs2/include"
$RI_LIB  = "D:/Installed Programs/R-4.6.1/library/RInside/lib/x64"
$R_LIB   = "D:/Installed Programs/R-4.6.1/bin/x64"
$SRC_CPP = "D:/DEV/R/StatsQOL/src/statsQOL.cpp"
$H_CPP   = "D:/DEV/R/StatsQOL/inst/testfiles/cpp_sum_of_squares/cpp_sum_of_squares_DeepState_TestHarness.cpp"
$H_EXE   = "D:/DEV/R/StatsQOL/inst/testfiles/cpp_sum_of_squares/cpp_sum_of_squares_DeepState_TestHarness.exe"

& $GPP -std=c++17 -O1 -g `
  -I"$RT_INC" -I"$R_INC" -I"$RCPP_INC" -I"$RIA_INC" -I"$RI_INC" `
  -I"$RDS_INC" -I"$QS2_INC" -I"$DS_INC" -I"$DS_LIB" `
  "$SRC_CPP" "$H_CPP" -o "$H_EXE" `
  -L"$RI_LIB" -L"$DS_LIB" -L"$R_LIB" `
  -lR -lRInside -ldeepstate 2>&1 |
  Where-Object { $_ -match "undefined reference|cannot find|error:" } |
  Select-Object -First 20
