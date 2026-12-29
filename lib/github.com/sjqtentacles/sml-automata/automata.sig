(* automata.sig

   Cellular automata in pure Standard ML: Wolfram elementary 1D automata and
   Conway's Game of Life on a finite grid.

   Everything is integer/boolean and fully deterministic: no FFI, threads,
   clock or randomness, so the same inputs always produce the same outputs
   under MLton and Poly/ML. *)

signature AUTOMATA =
sig
  (* ---- Elementary 1D cellular automata (Wolfram rules 0..255) ---- *)

  (* The local transition for a Wolfram `rule` (0..255): given the
     (left, centre, right) cell states, returns the new centre state. The
     neighbourhood (l,c,r) indexes bit 4l+2c+r of the rule number. *)
  val rule : int -> bool * bool * bool -> bool

  (* Run an elementary CA. The lattice has fixed `width` and WRAPS AROUND
     (toroidal boundary: cell -1 is cell width-1, etc.). `init` is the first
     row; it is padded with `false` (or truncated) to `width` cells. Returns
     `steps + 1` rows (the initial row plus one per step). *)
  val elementary :
        { rule : int, width : int, steps : int, init : bool list }
        -> bool list list

  (* Render a single row / a whole run with '#' for live and '.' for dead. *)
  val rowToString : bool list -> string
  val elementaryString :
        { rule : int, width : int, steps : int, init : bool list } -> string

  (* ---- Conway's Game of Life (finite grid, dead boundary) ---- *)

  type grid

  (* `grid (rows, cols)`: an all-dead grid. Here and in `fromCoords` a negative
     size counts as 0. *)
  val grid : int * int -> grid
  (* Build a grid of the given size with the listed (row, col) cells live. *)
  val fromCoords : int * int -> (int * int) list -> grid

  val rows : grid -> int
  val cols : grid -> int
  val get  : grid -> int * int -> bool            (* out of bounds -> false *)
  (* Live cells as a list of (row, col), in ascending row-major order. *)
  val liveCells  : grid -> (int * int) list
  val population : grid -> int

  (* One Life generation (B3/S23). Cells outside the grid count as dead. *)
  val lifeStep : grid -> grid
  (* `lifeRun g n`: apply `lifeStep` n times (n <= 0 returns g). *)
  val lifeRun  : grid -> int -> grid

  (* Render a grid with '#'/'.' rows, each terminated by a newline. *)
  val gridToString : grid -> string

  (* Pattern helpers, each on a sensibly sized grid. *)
  val block   : grid     (* 4x4 still life       *)
  val blinker : grid     (* 5x5 period-2 oscillator *)
  val glider  : grid     (* 12x12 spaceship      *)

  (* ---- Bonus: generic life-like (outer-totalistic) rule ---- *)
  (* `lifeLikeStep {birth, survive}` runs one generation of the life-like
     rule: a dead cell is born iff its live-neighbour count is in `birth`; a
     live cell survives iff its count is in `survive`. Conway's Life is
     `{birth=[3], survive=[2,3]}`. *)
  val lifeLikeStep : { birth : int list, survive : int list } -> grid -> grid
end
