let evolution automate =
  (* Définir une fonction interne qui reçoit la fonction mémoïsée comme argument *)
  let evolution_avec_memo memo_ribbon =
    { automate with
      ribbon = (fun i -> automate.evol (memo_ribbon (i - 1), memo_ribbon i, memo_ribbon (i + 1)))
    }
  in
  evolution_avec_memo (memo automate.ribbon)
;;

;;

  	
let evolutions automate iteration = 
	let rec boucle automate i = 
		if i < iteration then
			automate :: boucle (evolution automate) (i + 1)
		else 
			[]
		in
	boucle automate 0

let evolutions_bunch automate bunches iteration = 
	get_bunch_values automate bunches 
	 
let evolutions_bunch automate ((debut, fin) : bunches) iteration =  
		List.map (fun i -> get_bunch_values i (debut, fin)) (evolutions automate (iteration + 1)) 

let string_representation automate bunches iteration fonction = 
	let rec concatene lst =
    	if lst = [] then
      		""  
    	else if List.tl lst = [] then
        	List.hd lst 
    	else
      		List.hd lst ^ "\n" ^ concatene (List.tl lst)  
  	in
	concatene (List.map (fun i -> list_to_string fonction i) (evolutions_bunch automate bunches iteration))
		 
let is_resurgent automate bunches iteration = 
	not (is_duplicate_free (evolutions_bunch automate bunches iteration))
