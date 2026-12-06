import Batteries

inductive Color where
  | any
  | fixed (char : Char)
deriving BEq

instance : ToString Color where
  toString color :=
    match color with
    | Color.any => "?"
    | Color.fixed char => char.toString

def parseColor (char : Char) : Color :=
  match char with
  | '?' => Color.any
  | _   => Color.fixed char

def parseColors (str : String) : List Color :=
  str.toList |> List.map parseColor

def unifyColor (color1 color2 : Color) : Option Color :=
  match color1, color2 with
  | _, Color.any => Option.some color1
  | Color.any, _ => Option.some color2
  | Color.fixed c1, Color.fixed c2 =>
    if c1 == c2 then
      Option.some color1
    else
      Option.none

-- TODO: expect same length
def unify (colors1 colors2 : List Color) : Option (List Color) :=
  List.zipWith unifyColor colors1 colors2
  |> List.allSome

theorem unify_self :
  forall (colors : List Color), unify colors colors = Option.some colors :=
  fun colors => sorry

def unifyAll (list_of_colors : List (List Color)) : Option (List Color) :=
  match list_of_colors with
  | [] => Option.some [] -- TODO: double check
  | [colors] => Option.some colors
  | first :: second :: rest =>
    match unify first second with
    | Option.none => Option.none
    | Option.some result => unifyAll (result :: rest)
termination_by
  list_of_colors.length

def toChunksPadded (pad : a) (chunkSize : Nat) (fullList : List a) : List (List a) :=
  if chunkSizeGtZero : 0 < chunkSize then
    let rec go (list : List a) :=
      match splitAtValue : list.splitAt chunkSize with
      | (lastChunk, []) => [lastChunk ++ List.replicate (chunkSize - lastChunk.length) pad]
      | (chunk, restList@(_::_)) =>
        have : restList.length < list.length := by
          rename_i h
          rw [List.splitAt_eq] at splitAtValue
          rw [Prod.mk.injEq] at splitAtValue
          have h2 := List.take_append_drop chunkSize list
          rw [<- h] at splitAtValue
          rw [splitAtValue.1, splitAtValue.2] at h2
          rw [<- h2]
          rw [List.length_append]
          have : chunk.length > 0 :=
            match chunkValue : chunk with
            | x::xs => by simp
            | [] => by
              simp at h2
              have contra := List.length_drop (i := chunkSize) (l := list)
              rw [splitAtValue.2, <- h2, h] at contra
              simp at contra
              omega
          omega
        chunk :: go restList
    termination_by
      list.length
    go fullList
  else
    []

theorem splitAt_fixpoint :
  forall (n : Nat) (list : List a) (_ : n = list.length),
    List.splitAt n list = (list, []) := by
  intro n list pre
  rw [List.splitAt_eq]
  rw [Prod.mk.injEq]
  constructor
  . rw [List.take_of_length_le]
    omega
  . rw [List.drop_of_length_le]
    omega

theorem toChunksPadded_fixpoint :
  forall (pad : a) (chunkSize : Nat) (list : List a),
    0 < chunkSize /\ chunkSize = list.length ->
      toChunksPadded pad chunkSize list = [list] := by
  intros pad chunkSize list pre
  simp [toChunksPadded]
  rw [dite_eq_left pre.1]
  unfold toChunksPadded.go
  split
  . rename_i h
    rw [splitAt_fixpoint chunkSize list pre.2] at h
    rw [Prod.mk.injEq] at h
    rw [pre.2, h.1]
    simp
  . rename_i contra
    rw [splitAt_fixpoint chunkSize list pre.2] at contra
    simp at contra

def shortestPatternAux (colors : List Color) (size : Nat) (pre : size <= colors.length) : List Color :=
  let chunks := toChunksPadded Color.any size colors

  have terminatesWhenSizeEqLen : size = colors.length -> Not (unifyAll chunks = Option.none) := by
    intro sizeEqLen
    have outputIsSome : unifyAll chunks = Option.some colors :=
      if sizeEqZero : size = 0 then by
        unfold chunks
        rw [sizeEqZero]
        have : colors = [] :=
          match colors with
          | [] => by rfl
          | x :: xs => by
            rw [sizeEqZero] at sizeEqLen
            contradiction
        rw [this]
        unfold toChunksPadded
        simp
        unfold unifyAll
        rfl
      else by
        have sizeGtZero : 0 < size := by omega
        have h1 : chunks = [colors] := toChunksPadded_fixpoint Color.any size colors (And.intro sizeGtZero sizeEqLen)
        rw [h1]
        simp [unifyAll]
    intro outputIsNone
    rw [outputIsSome] at outputIsNone
    contradiction

  match branch : unifyAll chunks with
  | Option.none =>
    have post : size + 1 <= colors.length :=
      match Nat.le_iff_lt_or_eq.mp pre with
      | Or.inl isLessThan => by omega
      | Or.inr isEqual =>
        have := terminatesWhenSizeEqLen isEqual
        by contradiction
    shortestPatternAux colors (size + 1) post
  | Option.some res => res
termination_by
  colors.length - size

def shortestPattern (colors : List Color) : List Color :=
  if h : 1 <= colors.length then
    shortestPatternAux colors 1 h
  else
    []

def main : IO Unit := do
  let input ← IO.FS.readFile "input/04.txt"
  let lines := input.trimAscii.toString.split "\n" |> Std.Iter.map toString

  let part1 :=
    lines.map (fun line => shortestPattern (parseColors line) |> List.length)
    |> Std.Iter.fold (· + ·) 0

  IO.println <| "Part 1: " ++ toString part1

  let singleLine := lines.fold (fun acc line => acc ++ line) ""
  let part2 := shortestPattern (parseColors singleLine) |> List.length

  IO.println <| "Part 2: " ++ toString part2

-------------------------------------------------------------------------------

-- theorem toChunksPadded_all_chunks_match_size :
--   forall (pad : a) (chunkSize : Nat) (list : List a),
--     let chunks := toChunksPadded pad chunkSize list
--     chunks.all (fun chunk => chunk.length == chunkSize) := sorry

-- #eval shortestPattern (parseColors "o??v???y")
-- #eval shortestPattern (parseColors "??bg?v??")
-- #eval shortestPattern (parseColors "o??v???y")

def repeatPattern (pattern : List Color) (pre : 1 <= pattern.length) (targetLen : Nat) :=
  if targetLen <= pattern.length then
    pattern.take targetLen
  else
    pattern ++ repeatPattern pattern pre (targetLen - pattern.length)
termination_by
  targetLen

def isSolution (input : List Color) (output : List Color) : Bool :=
  if h : 1 <= output.length then
    Option.isSome <| unify input (repeatPattern output h input.length)
  else
    input.length == 0

theorem shortestPattern_correct :
  forall
    (input : List Color)
    (alternativeSolution : List Color)
    (altIsSol : isSolution input alternativeSolution),
  let output := shortestPattern input
  isSolution input output /\ output.length <= alternativeSolution.length := by
    intro input alternativeSolution altIsSol output
    constructor

    -- proof: isSolution input output
    . subst output
      unfold shortestPattern
      cases h_input : input with
      | nil =>
          unfold isSolution
          simp
      | cons input_head input_tail =>
          simp
          induction input_tail with
          | nil =>
              unfold shortestPatternAux
              simp
              have h_toChunksPadded : toChunksPadded Color.any 1 [input_head] = [[input_head]] := by
                apply toChunksPadded_fixpoint Color.any 1 [input_head]
                simp
              split
              . rename_i contra
                rw [h_toChunksPadded] at contra
                unfold unifyAll at contra
                contradiction
              . rename_i output heq
                rw [h_toChunksPadded] at heq
                unfold unifyAll at heq
                injection heq with heq
                rw [<- heq]
                simp [isSolution, repeatPattern, unify]
                have unifyColor_eq : forall (c : Color), unifyColor c c = c := sorry
                simp [unifyColor_eq, List.allSome, Option.isSome]
          | cons x xs =>
              sorry

    -- proof: output.length <= alternativeSolution.length
    . sorry
