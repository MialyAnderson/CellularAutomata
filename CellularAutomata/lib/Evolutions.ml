(*Nom : RAKOTONDRADANO 
  Prenom : Mialy Anderson
  Code permanent : RAKM80300506*)

let evolution automate =
  let evolution_avec_memo memo_ribbon =
      	{
      		Automata.ribbon = (fun i -> automate.Automata.evol (memo_ribbon (i - 1), memo_ribbon i, memo_ribbon (i + 1)));
      		Automata.evol = automate.Automata.evol;
      		Automata.void = automate.Automata.void
 		}
  in
  evolution_avec_memo (Memoization.memo automate.ribbon)

let evolutions automate iteration = 
	let rec boucle automate i = 
		if i < iteration then
			automate :: boucle (evolution automate) (i + 1)
		else 
			[]
		in
	boucle automate 0
	 
let evolutions_bunch automate ((debut, fin) : Bunches.bunches) iteration =  
		List.map (fun i -> Bunches.get_bunch_values i (debut, fin)) (evolutions automate (iteration + 1)) 

let string_representation automate bunches iteration fonction = 
	let rec concatene lst =
    	if lst = [] then
      		""  
    	else if List.tl lst = [] then
        	List.hd lst 
    	else
      		List.hd lst ^ "\n" ^ concatene (List.tl lst)  
  	in
	concatene (List.map (fun i -> Tools.list_to_string fonction i) (evolutions_bunch automate bunches iteration))
		 
let is_resurgent automate bunches iteration = 
	not (Tools.is_duplicate_free (evolutions_bunch automate bunches iteration))
