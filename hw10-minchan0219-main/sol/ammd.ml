open! Src.Types
open! Src.Cs17_setup_hw10

(*helper: int_tree*bool*int -> path*int
  input: tree, a Node consisting of a number and a left and right int_tree
         is_it_max, a boolean indicating whether or not the 
                    current evaluation is max
         depth, an int describing the limited depth
  output: the path and final number resulting from alternating a search of 
          the largest and smallest value in each branch of the tree 
          up until depth
*)
let rec helper = function
  | tree, is_it_max, depth -> (
      match tree with
      | Node (number, left, right) -> (
          if depth <= 0 then ([], number)
          else
            match (left, right) with
            | Empty, Empty -> ([], number)
            | Node (number, left_tree, right_tree), Empty ->
                let resulting_path, greedy_result =
                  helper
                    ( Node (number, left_tree, right_tree),
                      not is_it_max,
                      depth - 1 )
                in
                (L :: resulting_path, greedy_result)
            | Empty, Node (number, left_tree, right_tree) ->
                let resulting_path, greedy_result =
                  helper
                    ( Node (number, left_tree, right_tree),
                      not is_it_max,
                      depth - 1 )
                in
                (R :: resulting_path, greedy_result)
            | ( Node (number_1, left_tree_1, right_tree_1),
                Node (number_2, left_tree_2, right_tree_2) ) ->
                if is_it_max then
                  if number_1 < number_2 then
                    let resulting_path, greedy_result =
                      helper
                        ( Node (number_2, left_tree_2, right_tree_2),
                          not is_it_max,
                          depth - 1 )
                    in
                    (R :: resulting_path, greedy_result)
                  else
                    let resulting_path, greedy_result =
                      helper
                        ( Node (number_1, left_tree_1, right_tree_1),
                          not is_it_max,
                          depth - 1 )
                    in
                    (L :: resulting_path, greedy_result)
                else if number_1 > number_2 then
                  let resulting_path, greedy_result =
                    helper
                      ( Node (number_2, left_tree_2, right_tree_2),
                        not is_it_max,
                        depth - 1 )
                  in
                  (R :: resulting_path, greedy_result)
                else
                  let resulting_path, greedy_result =
                    helper
                      ( Node (number_1, left_tree_1, right_tree_1),
                        not is_it_max,
                        depth - 1 )
                  in
                  (L :: resulting_path, greedy_result)))

(*ammd: int_tree*int -> path*int
  input: tree, a Node consisting of a number and a left and right int_tree
         depth, an int describing the limited depth
  output: the path and final number resulting from alternating a search of 
          the largest and smallest value in each branch of the tree 
          up until depth
*)
let ammd = function tree, depth -> helper (tree, true, depth)
let amm = function tree -> helper (tree, true)

let my_tree =
  Node
    ( 7,
      Node (4, Node (6, Empty, Empty), Node (2, Empty, Empty)),
      Node (11, Node (1, Empty, Empty), Node (9, Empty, Empty)) )

let twig = Node (42, Empty, Empty)
let single_child = Node (10, Node (20, Empty, Node (5, Empty, Empty)), Empty);;

check_expect_path_and_int (ammd (my_tree, 0), ([], 7), "depth 0");;
check_expect_path_and_int (ammd (my_tree, 1), ([ R ], 11), "depth 1");;
check_expect_path_and_int (ammd (my_tree, 2), ([ R; L ], 1), "depth 2");;

check_expect_path_and_int
  (ammd (my_tree, 5), ([ R; L ], 1), "limit depth > actual depth");
check_expect_path_and_int (ammd (twig, 3), ([], 42), "twig node");
check_expect_path_and_int
  (ammd (single_child, 1), ([ L ], 20), "single_child depth 1")
