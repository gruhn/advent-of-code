import gleam/dict.{type Dict}
import gleam/float
import gleam/int
import gleam/io
import gleam/list
import gleam/pair
import gleam/result
import gleam/set.{type Set}
import gleam/string
import simplifile

type Pos =
  #(Float, Float)

type Graph =
  Dict(Int, Set(Int))

fn parse_line(str: String) -> Graph {
  let assert [source_str, targets_str] = str |> string.split("-")
  let assert Ok(targets) =
    targets_str |> string.split(",") |> list.map(int.parse) |> result.all
  let assert Ok(source) = source_str |> int.parse

  let out_edge = #(source, targets |> set.from_list)
  let in_edges =
    targets |> list.map(fn(target) { #(target, set.from_list([source])) })

  dict.from_list([out_edge, ..in_edges])
}

fn combine_graphs(graph1: Graph, graph2: Graph) -> Graph {
  dict.combine(graph1, graph2, set.union)
}

fn parse_input() -> Graph {
  let assert Ok(input) = simplifile.read("input/06.txt")
  input
  |> string.trim()
  |> string.split("\n")
  |> list.map(parse_line)
  |> list.fold(dict.new(), combine_graphs)
}

fn find_corners(graph: Graph) -> Set(Int) {
  graph
  |> dict.filter(fn(_, targets) { set.size(targets) == 2 })
  |> dict.keys()
  |> set.from_list()
}

fn to_grid(graph: Graph) -> Dict(Int, Pos) {
  let assert [corner, ..] = find_corners(graph) |> set.to_list()
  to_grid_aux(graph, dict.new(), dict.from_list([#(corner, #(0.0, 0.0))]))
}

fn drop_one_pos_option(
  undetermined: Dict(Int, Set(Pos)),
) -> Dict(Int, Set(Pos)) {
  let assert [#(node, poses), ..] = dict.to_list(undetermined)
  let assert [_, rest_poses] = set.to_list(poses)
  dict.insert(undetermined, node, set.from_list([rest_poses]))
}

fn narrow_down(undetermined: Dict(Int, Set(Pos))) -> Dict(Int, Pos) {
  case dict.is_empty(undetermined) {
    True -> dict.new()
    False -> {
      let #(new_determined, rest_undetermined) =
        undetermined
        |> dict.to_list()
        |> list.map(fn(node_poses) {
          let #(node, poses) = node_poses
          case set.size(poses) == 1 {
            True -> {
              let assert [pos] = set.to_list(poses)
              Ok(#(node, pos))
            }
            False -> {
              Error(#(node, poses))
            }
          }
        })
        |> result.partition()

      case list.is_empty(new_determined) {
        True -> {
          narrow_down(drop_one_pos_option(undetermined))
        }
        False -> {
          let new_determined_poses =
            new_determined
            |> list.map(pair.second)
            |> list.fold(set.new(), set.insert)

          let rest_undetermined_narrowed =
            rest_undetermined
            |> dict.from_list()
            |> dict.map_values(fn(_, poses) {
              set.difference(poses, new_determined_poses)
            })

          assert !list.is_empty(new_determined) as "won't terminate"
          dict.combine(
            dict.from_list(new_determined),
            narrow_down(rest_undetermined_narrowed),
            fn(_, _) { panic },
          )
        }
      }
    }
  }
}

fn to_grid_aux(
  graph: Graph,
  partial_grid: Dict(Int, Pos),
  boundary: Dict(Int, Pos),
) {
  case dict.is_empty(boundary) {
    True -> partial_grid
    False -> {
      let new_partial_grid =
        dict.combine(partial_grid, boundary, fn(_, _) { panic })

      let pos_candidates: Dict(Int, Set(Pos)) =
        boundary
        |> dict.to_list()
        |> list.fold(dict.new(), fn(acc, node_pos) {
          let #(node, #(x, y)) = node_pos
          let pos_options = set.from_list([#(x +. 1.0, y), #(x, y +. 1.0)])

          let assert Ok(neighbors) = dict.get(graph, node)
          let unseen_neighbors =
            neighbors
            |> set.filter(fn(neighbor) { !dict.has_key(partial_grid, neighbor) })

          assert set.size(unseen_neighbors) <= 2

          unseen_neighbors
          |> set.to_list()
          |> list.map(fn(neighbor) {
            dict.from_list([#(neighbor, pos_options)])
          })
          |> list.fold(acc, fn(dict1, dict2) {
            dict.combine(dict1, dict2, set.intersection)
          })
        })

      let new_boundary = narrow_down(pos_candidates)
      to_grid_aux(graph, new_partial_grid, new_boundary)
    }
  }
}

fn get_side_length(grid: Dict(Int, Pos)) -> Float {
  let volume = dict.size(grid)
  let assert Ok(result) = int.square_root(volume)
  result
}

fn vec_diff(pos1: Pos, pos2: Pos) -> Pos {
  #(pos1.0 -. pos2.0, pos1.1 -. pos2.1)
}

type Matrix2x2 =
  #(#(Float, Float), #(Float, Float))

fn inverse(mat: Matrix2x2) -> Matrix2x2 {
  let #(#(a, c), #(b, d)) = mat
  let det = a *. d -. b *. c
  assert det != 0.0
  #(#(d /. det, float.negate(c /. det)), #(float.negate(b /. det), a /. det))
}

fn mat_vec_mul(mat: Matrix2x2, pos: Pos) -> Pos {
  let #(#(m_11, m_21), #(m_12, m_22)) = mat
  let #(x, y) = pos
  #(m_11 *. x +. m_12 *. y, m_21 *. x +. m_22 *. y)
}

fn mat_mat_mul(mat1: Matrix2x2, mat2: Matrix2x2) -> Matrix2x2 {
  let #(col1, col2) = mat2
  #(mat_vec_mul(mat1, col1), mat_vec_mul(mat1, col2))
}

pub fn main() -> Nil {
  let grid = to_grid(parse_input())

  let side_length = get_side_length(grid)
  let center = #(
    float.floor(side_length /. 2.0),
    float.floor(side_length /. 2.0),
  )
  let assert Ok(#(part1, _)) =
    grid
    |> dict.to_list
    |> list.find(fn(node_pos) { node_pos.1 == center })

  io.println("Part 1: " <> int.to_string(part1))

  let target_pos_1 = #(47.0, 30.0)
  let target_pos_2 = #(29.0, 59.0)
  let target_pos_3 = #(56.0, 35.0)
  let assert Ok(current_pos_1) = dict.get(grid, 1)
  let assert Ok(current_pos_2) = dict.get(grid, 2)
  let assert Ok(current_pos_3) = dict.get(grid, 3)

  let grid_transform_matrix =
    mat_mat_mul(
      #(
        vec_diff(target_pos_1, target_pos_2),
        vec_diff(target_pos_1, target_pos_3),
      ),
      inverse(#(
        vec_diff(current_pos_1, current_pos_2),
        vec_diff(current_pos_1, current_pos_3),
      )),
    )

  let shift =
    vec_diff(mat_vec_mul(grid_transform_matrix, current_pos_1), target_pos_1)

  let assert Ok(current_pos_4) = dict.get(grid, 2026)
  let part2 = vec_diff(mat_vec_mul(grid_transform_matrix, current_pos_4), shift)

  io.print(
    "Part 2: "
    <> int.to_string(float.truncate(part2.0))
    <> ","
    <> int.to_string(float.truncate(part2.1)),
  )
}
