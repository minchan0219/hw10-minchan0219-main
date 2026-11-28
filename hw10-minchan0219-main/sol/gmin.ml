open! Src.Types
open! Src.Cs17_setup_hw10

(*gmin: int_tree -> path*int
  input: tree, a Node consisting of a number and a left and right int_tree
  output: the path and final number resulting from 
          finding the smallest value at each Node bracnh
*)
let rec gmin = function
  | tree -> (
      match tree with
      | Node (number, Empty, Empty) -> ([], number)
      | Node (_, Node (number, left_tree, right_tree), Empty) ->
          let resulting_path, greedy_result =
            gmin (Node (number, left_tree, right_tree))
          in
          (L :: resulting_path, greedy_result)
      | Node (_, Empty, Node (number, left_tree, right_tree)) ->
          let resulting_path, greedy_result =
            gmin (Node (number, left_tree, right_tree))
          in
          (R :: resulting_path, greedy_result)
      | Node
          ( _,
            Node (number_1, left_tree_1, right_tree_1),
            Node (number_2, left_tree_2, right_tree_2) ) ->
          if number_1 > number_2 then
            let resulting_path, greedy_result =
              gmin (Node (number_2, left_tree_2, right_tree_2))
            in
            (R :: resulting_path, greedy_result)
          else
            let resulting_path, greedy_result =
              gmin (Node (number_1, left_tree_1, right_tree_1))
            in
            (L :: resulting_path, greedy_result))
