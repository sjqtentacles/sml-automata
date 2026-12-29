(* automata.sml

   Elementary 1D Wolfram automata (toroidal) and Conway's Game of Life on a
   finite grid with a dead boundary. Bit operations on the rule number go
   through `Word` (MLton's default `int` has no bitwise ops); everything else
   is plain integer/boolean and deterministic. *)

structure Automata :> AUTOMATA =
struct

  (* ---------------- Elementary 1D CA ---------------- *)

  fun rule r (l, c, rt) =
    let
      val idx = (if l then 4 else 0) + (if c then 2 else 0) + (if rt then 1 else 0)
      val w = Word.fromInt r
    in
      Word.andb (Word.>> (w, Word.fromInt idx), 0w1) = 0w1
    end

  (* first `width` cells of `xs`, padded with false *)
  fun toRowVec width xs =
    let
      val arr = Array.array (width, false)
      fun fill (_, []) = ()
        | fill (i, b :: bs) =
            if i >= width then () else (Array.update (arr, i, b); fill (i + 1, bs))
      val () = fill (0, xs)
    in
      Array.vector arr
    end

  fun vecToBoolList v = Vector.foldr (op ::) [] v

  fun stepRow ru width v =
    Vector.tabulate
      (width,
       fn i =>
         let
           val l  = Vector.sub (v, (i - 1 + width) mod width)
           val c  = Vector.sub (v, i)
           val rt = Vector.sub (v, (i + 1) mod width)
         in rule ru (l, c, rt) end)

  fun elementary { rule = ru, width, steps, init } =
    if width <= 0 then []
    else
      let
        fun loop (v, k, acc) =
          if k <= 0 then List.rev (vecToBoolList v :: acc)
          else loop (stepRow ru width v, k - 1, vecToBoolList v :: acc)
      in
        loop (toRowVec width init, steps, [])
      end

  fun rowToString row =
    String.implode (List.map (fn b => if b then #"#" else #".") row)

  fun elementaryString args =
    String.concatWith "\n" (List.map rowToString (elementary args))

  (* ---------------- Conway's Game of Life ---------------- *)

  type grid = { rows : int, cols : int, cells : bool vector }

  fun rows ({ rows = r, ... } : grid) = r
  fun cols ({ cols = c, ... } : grid) = c

  fun get ({ rows = r, cols = c, cells } : grid) (i, j) =
    if i < 0 orelse j < 0 orelse i >= r orelse j >= c then false
    else Vector.sub (cells, i * c + j)

  fun clampSize (r, c) = (Int.max (r, 0), Int.max (c, 0))

  fun grid size =
    let val (r, c) = clampSize size
    in { rows = r, cols = c, cells = Vector.tabulate (r * c, fn _ => false) } end

  fun fromCoords size coords =
    let
      val (r, c) = clampSize size
      fun isLive (i, j) =
        List.exists (fn (a, b) => a = i andalso b = j) coords
      val cells =
        Vector.tabulate (r * c, fn k => isLive (k div c, k mod c))
    in
      { rows = r, cols = c, cells = cells }
    end

  fun liveCells (g as { rows = r, cols = c, ... } : grid) =
    List.filter (fn (i, j) => get g (i, j))
      (List.tabulate (r * c, fn k => (k div c, k mod c)))

  fun population g = List.length (liveCells g)

  val deltas =
    [(~1, ~1), (~1, 0), (~1, 1), (0, ~1), (0, 1), (1, ~1), (1, 0), (1, 1)]

  fun neighbours g (i, j) =
    List.foldl
      (fn ((di, dj), acc) => if get g (i + di, j + dj) then acc + 1 else acc)
      0 deltas

  fun lifeLikeStep { birth, survive } (g as { rows = r, cols = c, ... } : grid) =
    let
      fun mem (n, xs) = List.exists (fn x => x = n) xs
      val cells =
        Vector.tabulate
          (r * c,
           fn k =>
             let
               val i = k div c
               val j = k mod c
               val n = neighbours g (i, j)
             in
               if get g (i, j) then mem (n, survive) else mem (n, birth)
             end)
    in
      { rows = r, cols = c, cells = cells }
    end

  fun lifeStep g = lifeLikeStep { birth = [3], survive = [2, 3] } g

  fun lifeRun g n = if n <= 0 then g else lifeRun (lifeStep g) (n - 1)

  fun gridToString ({ rows = r, cols = c, cells } : grid) =
    String.concat
      (List.tabulate
         (r,
          fn i =>
            String.implode
              (List.tabulate
                 (c, fn j => if Vector.sub (cells, i * c + j) then #"#" else #"."))
            ^ "\n"))

  (* Pattern helpers *)
  val block   = fromCoords (4, 4) [(1, 1), (1, 2), (2, 1), (2, 2)]
  val blinker = fromCoords (5, 5) [(2, 1), (2, 2), (2, 3)]
  val glider  = fromCoords (12, 12) [(0, 1), (1, 2), (2, 0), (2, 1), (2, 2)]
end
