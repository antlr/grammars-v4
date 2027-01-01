maxval 100;

table 1, 2, 3, 4, 5;

main( ) {
  extrn maxval, table;
  auto x;
  x = maxval ? 1 : 0;
  putnumb(x);
}
