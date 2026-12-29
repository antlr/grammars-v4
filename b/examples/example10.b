main( ) {
  extrn x, y, z;
  auto i, j;
  i = 0;
  j = -x;
  while (i++ < 10) {
    j = j & y | z;
  }
}
