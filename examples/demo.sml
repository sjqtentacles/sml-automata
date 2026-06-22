(* demo.sml - a Rule 30 triangle, a Rule 90 Sierpinski gasket, and a few
   generations of Conway's Game of Life. Fully deterministic: integer/boolean
   only, identical output under MLton and Poly/ML. *)

structure A = Automata

(* elementary CA with a single live cell in the centre of `width` *)
fun triangle (ruleNo, width, steps) =
  let val init = List.tabulate (width, fn i => i = width div 2)
  in A.elementaryString { rule = ruleNo, width = width, steps = steps, init = init } end

val () = print "Wolfram Rule 30 (single centre cell, 16 steps):\n"
val () = print (triangle (30, 33, 16) ^ "\n\n")

val () = print "Wolfram Rule 90 (Sierpinski gasket, 16 steps):\n"
val () = print (triangle (90, 33, 16) ^ "\n\n")

val () = print "Conway's Game of Life - glider, generations 0..4:\n"
fun showGen (g, n) =
  (print ("gen " ^ Int.toString n ^ " (population "
          ^ Int.toString (A.population g) ^ "):\n");
   print (A.gridToString g);
   print "\n")
val () = List.app (fn n => showGen (A.lifeRun A.glider n, n)) [0,1,2,3,4]

val () = print "Blinker (period 2): gen0 -> gen1 -> gen2:\n"
val () = print (A.gridToString A.blinker)
val () = print "->\n"
val () = print (A.gridToString (A.lifeStep A.blinker))
val () = print "->\n"
val () = print (A.gridToString (A.lifeRun A.blinker 2))
