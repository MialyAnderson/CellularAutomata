open CellularAutomataLib
(* Fonction principale *)
let () =
  (* Vérifier que trois arguments sont passés en ligne de commande *)
  if Array.length Sys.argv <> 4 then
    failwith "Usage: CellularAutomata <debut> <fin> <iterations>"
  else
    (* Récupérer les arguments en tant qu'entiers *)
    let debut = int_of_string Sys.argv.(1) in
    let fin = int_of_string Sys.argv.(2) in
    let n = int_of_string Sys.argv.(3) in

    (* Initialiser l'automate de Sierpinski avec la case d'indice 0 à 1 *)
    let sierpinski = Automata.set_value Examples.sierpinski 0 1 in

    (* Définir la fonction pour convertir les valeurs en chaînes de caractères *)
    let val_to_string = (fun x -> if x = 0 then "." else "*") in

    (* Faire évoluer l'automate et afficher les rubans successifs *)
      let ruban = Evolutions.string_representation sierpinski (debut, fin) n val_to_string in
      print_endline ruban
;;

