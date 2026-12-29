(* Tests for sml-automata. Reference vectors are the canonical Wolfram and
   Conway patterns, verified independently: the Rule 30 triangle, the Rule 90
   Sierpinski pattern, and Life's blinker (period 2), block (still life) and
   glider (returns translated by (1,1) after 4 steps). *)

structure Tests =
struct
  open Harness
  structure A = Automata

  fun bl2il bs = List.map (fn b => if b then 1 else 0) bs
  fun coordStr xs =
    "[" ^ String.concatWith ";"
            (List.map (fn (a, b) => "(" ^ Int.toString a ^ "," ^ Int.toString b ^ ")") xs)
    ^ "]"
  fun checkCoords name (e, a) = checkString name (coordStr e, coordStr a)

  (* width-21 lattice, single live cell in the centre (index 10) *)
  val width = 21
  val centre = List.tabulate (width, fn i => i = 10)

  (* expected Rule 30 rows (rows 0..8) *)
  val rule30 =
    [ [0,0,0,0,0,0,0,0,0,0,1,0,0,0,0,0,0,0,0,0,0],
      [0,0,0,0,0,0,0,0,0,1,1,1,0,0,0,0,0,0,0,0,0],
      [0,0,0,0,0,0,0,0,1,1,0,0,1,0,0,0,0,0,0,0,0],
      [0,0,0,0,0,0,0,1,1,0,1,1,1,1,0,0,0,0,0,0,0],
      [0,0,0,0,0,0,1,1,0,0,1,0,0,0,1,0,0,0,0,0,0],
      [0,0,0,0,0,1,1,0,1,1,1,1,0,1,1,1,0,0,0,0,0],
      [0,0,0,0,1,1,0,0,1,0,0,0,0,1,0,0,1,0,0,0,0],
      [0,0,0,1,1,0,1,1,1,1,0,0,1,1,1,1,1,1,0,0,0],
      [0,0,1,1,0,0,1,0,0,0,1,1,1,0,0,0,0,0,1,0,0] ]

  (* expected Rule 90 rows (Sierpinski) *)
  val rule90 =
    [ [0,0,0,0,0,0,0,0,0,0,1,0,0,0,0,0,0,0,0,0,0],
      [0,0,0,0,0,0,0,0,0,1,0,1,0,0,0,0,0,0,0,0,0],
      [0,0,0,0,0,0,0,0,1,0,0,0,1,0,0,0,0,0,0,0,0],
      [0,0,0,0,0,0,0,1,0,1,0,1,0,1,0,0,0,0,0,0,0],
      [0,0,0,0,0,0,1,0,0,0,0,0,0,0,1,0,0,0,0,0,0],
      [0,0,0,0,0,1,0,1,0,0,0,0,0,1,0,1,0,0,0,0,0],
      [0,0,0,0,1,0,0,0,1,0,0,0,1,0,0,0,1,0,0,0,0],
      [0,0,0,1,0,1,0,1,0,1,0,1,0,1,0,1,0,1,0,0,0],
      [0,0,1,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,1,0,0] ]

  fun runAll () =
    let
      val () = section "rule: local transition table"
      (* Rule 30 = 0b00011110: neighbourhoods 100,011,010,001 -> 1; rest 0 *)
      val () = checkBool "rule30 (1,1,1)=0" (false, A.rule 30 (true,true,true))
      val () = checkBool "rule30 (1,0,0)=1" (true,  A.rule 30 (true,false,false))
      val () = checkBool "rule30 (0,1,1)=1" (true,  A.rule 30 (false,true,true))
      val () = checkBool "rule30 (0,0,0)=0" (false, A.rule 30 (false,false,false))
      val () = checkBool "rule90 (1,0,1)=0" (false, A.rule 90 (true,false,true))
      val () = checkBool "rule90 (1,0,0)=1" (true,  A.rule 90 (true,false,false))

      val () = section "elementary: Rule 30 triangle"
      val r30 = A.elementary { rule = 30, width = width, steps = 8, init = centre }
      val () = checkInt "produces steps+1 rows" (9, List.length r30)
      val () =
        List.app
          (fn (i, exp) =>
             checkIntList ("rule30 row " ^ Int.toString i)
               (exp, bl2il (List.nth (r30, i))))
          (ListPair.zip (List.tabulate (9, fn i => i), rule30))

      val () = section "elementary: Rule 90 Sierpinski"
      val r90 = A.elementary { rule = 90, width = width, steps = 8, init = centre }
      val () =
        List.app
          (fn (i, exp) =>
             checkIntList ("rule90 row " ^ Int.toString i)
               (exp, bl2il (List.nth (r90, i))))
          (ListPair.zip (List.tabulate (9, fn i => i), rule90))

      val () = section "elementary: trivial rules 0 and 255"
      val r0 = A.elementary { rule = 0, width = 7, steps = 1, init = centre }
      val () = checkIntList "rule 0 kills everything"
                 ([0,0,0,0,0,0,0], bl2il (List.nth (r0, 1)))
      val r255 = A.elementary { rule = 255, width = 7, steps = 1,
                                init = List.tabulate (7, fn _ => false) }
      val () = checkIntList "rule 255 fills everything"
                 ([1,1,1,1,1,1,1], bl2il (List.nth (r255, 1)))
      val () = checkString "rowToString" ("##.#", A.rowToString [true,true,false,true])

      val () = section "Life: grid basics"
      val () = checkInt "block rows" (4, A.rows A.block)
      val () = checkInt "block cols" (4, A.cols A.block)
      val () = checkBool "block (1,1) live" (true, A.get A.block (1,1))
      val () = checkBool "block (0,0) dead" (false, A.get A.block (0,0))
      val () = checkBool "out of bounds dead" (false, A.get A.block (~1, 99))
      val () = checkInt "block population" (4, A.population A.block)

      val () = section "Life: block is a still life"
      val blockCells = A.liveCells A.block
      val () = checkCoords "block coords"
                 ([(1,1),(1,2),(2,1),(2,2)], blockCells)
      val () = checkCoords "block unchanged after 1 step"
                 (blockCells, A.liveCells (A.lifeStep A.block))
      val () = checkCoords "block unchanged after 10 steps"
                 (blockCells, A.liveCells (A.lifeRun A.block 10))

      val () = section "Life: blinker oscillates with period 2"
      val gen1Grid = A.lifeStep A.blinker
      val gen0 = A.liveCells A.blinker
      val gen1 = A.liveCells gen1Grid
      val gen2 = A.liveCells (A.lifeRun A.blinker 2)
      val () = checkCoords "blinker gen0 (horizontal)"
                 ([(2,1),(2,2),(2,3)], gen0)
      val () = checkCoords "blinker gen1 (vertical)"
                 ([(1,2),(2,2),(3,2)], gen1)
      val () = check "blinker gen1 differs from gen0" (gen0 <> gen1)
      val () = checkCoords "blinker gen2 == gen0 (period 2)" (gen0, gen2)
      val () = checkInt "blinker population constant" (3, A.population gen1Grid)

      val () = section "Life: glider translates by (1,1) every 4 steps"
      val g0 = A.liveCells A.glider
      val g4 = A.liveCells (A.lifeRun A.glider 4)
      val expected = List.map (fn (r, c) => (r + 1, c + 1)) g0
      val () = checkCoords "glider gen0 cells"
                 ([(0,1),(1,2),(2,0),(2,1),(2,2)], g0)
      val () = checkCoords "glider after 4 steps = gen0 + (1,1)" (expected, g4)
      val () = checkInt "glider population stays 5" (5, A.population (A.lifeRun A.glider 4))
      val () = checkInt "glider population at step 1" (5, A.population (A.lifeStep A.glider))

      val () = section "Life: gridToString rendering"
      val () = checkString "block as text"
                 ("....\n.##.\n.##.\n....\n", A.gridToString A.block)
      val () = checkString "blinker gen1 as text"
                 (".....\n..#..\n..#..\n..#..\n.....\n",
                  A.gridToString (A.lifeStep A.blinker))

      val () = section "Life: negative sizes count as 0"
      fun checkEmpty name (r, c, str) g =
        ( checkInt (name ^ " rows") (r, A.rows g)
        ; checkInt (name ^ " cols") (c, A.cols g)
        ; checkInt (name ^ " population") (0, A.population g)
        ; checkCoords (name ^ " cells") ([], A.liveCells g)
        ; checkString (name ^ " text") (str, A.gridToString g)
        ; checkString (name ^ " text after a step") (str, A.gridToString (A.lifeStep g)) )
        handle Size => check (name ^ " does not raise Size") false
      val () = checkEmpty "grid (0,5)" (0, 5, "") (A.grid (0, 5))
      val () = checkEmpty "grid (~1,5)" (0, 5, "") (A.grid (~1, 5))
      val () = checkEmpty "grid (2,~1)" (2, 0, "\n\n") (A.grid (2, ~1))
      val () = checkEmpty "grid (~2,~3)" (0, 0, "") (A.grid (~2, ~3))
      fun checkFrom name expect size =
        checkEmpty name expect (A.fromCoords size [(0, 0)])
        handle Size => check (name ^ " can be built") false
      val () = checkFrom "fromCoords (~1,5)" (0, 5, "") (~1, 5)
      val () = checkFrom "fromCoords (2,~1)" (2, 0, "\n\n") (2, ~1)
      val () = checkFrom "fromCoords (~2,~3)" (0, 0, "") (~2, ~3)

      val () = section "Bonus: life-like rule (B3/S23 == Conway)"
      val () = checkCoords "lifeLikeStep B3/S23 matches lifeStep on glider"
                 (A.liveCells (A.lifeStep A.glider),
                  A.liveCells (A.lifeLikeStep {birth=[3],survive=[2,3]} A.glider))
      (* B36/S23 (HighLife) differs: just check it runs and is deterministic *)
      val hl = A.lifeLikeStep {birth=[3,6],survive=[2,3]} A.blinker
      val () = checkCoords "HighLife on blinker still period-2-ish gen1"
                 ([(1,2),(2,2),(3,2)], A.liveCells hl)
    in
      Harness.run ()
    end

  val run = runAll
end
