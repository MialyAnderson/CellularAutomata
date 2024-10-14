open CellularAutomataLib
let () =
  if Array.length Sys.argv <> 4 then
    failwith "Usage: CellularAutomata <debut> <fin> <iterations>"
  else
    let debut = int_of_string Sys.argv.(1) in
    let fin = int_of_string Sys.argv.(2) in
    let n = int_of_string Sys.argv.(3) in
    let sierpinski = Automata.set_value Examples.sierpinski 0 1 in
    let val_to_string = (fun x -> if x = 0 then "." else "*") in
    let ruban = Evolutions.string_representation sierpinski (debut, fin) n val_to_string in
    print_endline ruban


