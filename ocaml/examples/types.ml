type color =
  | Red
  | Green
  | Blue
  | Custom of int * int * int

type 'a tree =
  | Leaf
  | Node of 'a tree * 'a * 'a tree

type point = { x : int; y : int; mutable label : string }

type pair = int * string

type 'a option_list = 'a option list
