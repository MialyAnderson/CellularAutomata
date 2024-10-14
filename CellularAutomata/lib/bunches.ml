(*Nom : RAKOTONDRADANO 
  Prenom : Mialy Anderson
  Code permanent : RAKM80300506*)

open Automata 
open Tools

type bunches = int * int;;

let get_bunch_values automate ((debut, fin) : bunches) =
  let rec boucle i =
    if i <= fin then  
      get_value automate i :: boucle (i + 1)
    else 
      []
  in
  boucle debut
  
let to_string automate bunches fonction =
	list_to_string (fonction) (get_bunch_values automate bunches)
	
let has_factor automate bunches liste = 
	is_factor_lists liste (get_bunch_values automate bunches)
	
let has_subword automate bunches liste = 
	is_subword_lists liste (get_bunch_values automate bunches)
  

