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
                  gmin
                    ( Node (number, left_tree, right_tree),
                      not is_it_max,
                      depth - 1 )
                in
                (L :: resulting_path, greedy_result)
            | Empty, Node (number, left_tree, right_tree) ->
                let resulting_path, greedy_result =
                  gmin
                    ( Node (number, left_tree, right_tree),
                      not is_it_max,
                      depth - 1 )
                in
                (R :: resulting_path, greedy_result)
            | Node
                ( Node (number_1, left_tree_1, right_tree_1),
                  Node (number_2, left_tree_2, right_tree_2) ) ->
                if is_it_max then
                  if number_1 < number_2 then
                    let resulting_path, greedy_result =
                      gmin
                        ( Node (number_2, left_tree_2, right_tree_2),
                          not is_it_max,
                          depth - 1 )
                    in
                    (R :: resulting_path, greedy_result)
                  else
                    let resulting_path, greedy_result =
                      gmin
                        ( Node (number_1, left_tree_1, right_tree_1),
                          not is_it_max,
                          depth - 1 )
                    in
                    (L :: resulting_path, greedy_result)
                else if number_1 > number_2 then
                  let resulting_path, greedy_result =
                    gmin
                      ( Node (number_2, left_tree_2, right_tree_2),
                        not is_it_max,
                        depth - 1 )
                  in
                  (R :: resulting_path, greedy_result)
                else
                  let resulting_path, greedy_result =
                    gmin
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
