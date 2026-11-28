(*amm vs minimax
 - amm only looks at the children's values at each step, so it ignores other 
 branches if their value didn't correspond with the largest/smallest
 - minimax evalutes the tree to the leaves and then finds whatever value 
 is the most optimal to the algorithm

 essentially, minimax looks at every brach & leaf 
 while amm ignores branches that are not optimal

Ex:
  let my_tree = 
    Node (10, 
      Node (8, 
        Node (7, Empty, Empty),
        Node (6, Empty, Empty)),
      Node (9, 
        Node (1, Empty, Empty), 
        Node (2, Empty, Empty)))

  amm my_tree evaluates to = ([R, L], 1)
  minimax evaluates to = ([L, R], 6)


*)

open! Src.Types
open! Src.Cs17_setup_hw10

(*helper: int_tree*bool -> path*int
  input: tree, a Node consisting of a number and a left and right int_tree
         is_it_max, a boolean indicating whether or not the 
                    current evaluation is max
  output: the path and final number resulting from alternating a search of 
          the largest and smallest value in each depth of the tree
*)
let rec helper = function
  | tree, is_it_max -> (
      match tree with
      | Node (number, Empty, Empty) -> ([], number)
      | Node (_, Node (number, left_tree, right_tree), Empty) ->
          let resulting_path, greedy_result =
            helper (Node (number, left_tree, right_tree), not is_it_max)
          in
          (L :: resulting_path, greedy_result)
      | Node (_, Empty, Node (number, left_tree, right_tree)) ->
          let resulting_path, greedy_result =
            helper (Node (number, left_tree, right_tree), not is_it_max)
          in
          (R :: resulting_path, greedy_result)
      | Node
          ( _,
            Node (number_1, left_tree_1, right_tree_1),
            Node (number_2, left_tree_2, right_tree_2) ) ->
          if is_it_max then
            if number_1 < number_2 then
              let resulting_path, greedy_result =
                helper
                  (Node (number_2, left_tree_2, right_tree_2), not is_it_max)
              in
              (R :: resulting_path, greedy_result)
            else
              let resulting_path, greedy_result =
                helper
                  (Node (number_1, left_tree_1, right_tree_1), not is_it_max)
              in
              (L :: resulting_path, greedy_result)
          else if number_1 > number_2 then
            let resulting_path, greedy_result =
              helper (Node (number_2, left_tree_2, right_tree_2), not is_it_max)
            in
            (R :: resulting_path, greedy_result)
          else
            let resulting_path, greedy_result =
              helper (Node (number_1, left_tree_1, right_tree_1), not is_it_max)
            in
            (L :: resulting_path, greedy_result))

(*amm: int_tree -> path*int
  input: tree, a Node consisting of a number and a left and right int_tree
  output: the path and final number resulting from alternating a search of 
          the largest and smallest value in each depth of the tree
*)
let amm = function tree -> helper (tree, true)

let my_tree =
  Node
    ( 7,
      Node (4, Node (6, Empty, Empty), Node (2, Empty, Empty)),
      Node (11, Node (1, Empty, Empty), Node (9, Empty, Empty)) )

let twig = Node (42, Empty, Empty)
let single_child = Node (10, Node (20, Empty, Node (5, Empty, Empty)), Empty);;

check_expect_path_and_int (amm my_tree, ([ R; L ], 1), "my_tree");;
check_expect_path_and_int (amm twig, ([], 42), "twig");;
check_expect_path_and_int (amm single_child, ([ L; R ], 5), "single_child")
