let evolution automate =
	let evol = get_evol automate in
  	{ automate with
    	ribbon = (fun i ->
      	evol (automate.ribbon (i - 1), automate.ribbon i, automate.ribbon (i + 1))
    	)
  	}
  	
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
