(*Nom : RAKOTONDRADANO 
  Prenom : Mialy Anderson
  Code permanent : RAKM80300506*)
 
let () =
  if Array.length Sys.argv <> 4 then
    failwith "Erreur d'argument"
  else
    let debut = int_of_string Sys.argv.(1) in
    let fin = int_of_string Sys.argv.(2) in
    let n = int_of_string Sys.argv.(3) in
    let sierpinski = CellularAutomata.Automata.set_value CellularAutomata.Examples.sierpinski 0 1 in
    let val_to_string = (fun x -> if x = 0 then "." else "*") in
    let ruban = CellularAutomata.Evolutions.string_representation sierpinski (debut, fin) n val_to_string in
    print_endline ruban

