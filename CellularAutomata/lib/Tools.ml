(*Nom : RAKOTONDRADANO 
  Prenom : Mialy Anderson
  Code permanent : RAKM80300506*)
		
let rec interval debut fin = 
	if debut > fin then 
		[] 
	else if debut <= fin then 
		debut :: interval (debut + 1) fin 
	else 
		[]
		
let list_to_string commande tableau = 
	let rec boucle tableau =
		if List.length tableau > 0 then
			commande (List.hd tableau) ^ boucle (List.tl tableau)
		else
			""
		in
		boucle tableau
	
let compose_iter fonction debut_element longueur_tableau = 
	let rec boucle tableau i = 
		if i < longueur_tableau then
			boucle ((fonction (List.hd tableau)) :: tableau) (i + 1)
		else 
			List.rev tableau
		in
		boucle [debut_element] 0
	
let is_prefix_lists premier_tableau deuxieme_tableau = 
	let rec boucle premier_tableau deuxieme_tableau =
		if List.length premier_tableau = 0 then
			true
		else if List.length deuxieme_tableau = 0 then
			false
		else if List.hd premier_tableau = List.hd deuxieme_tableau then
			boucle (List.tl premier_tableau) (List.tl deuxieme_tableau)
		else 
			false
	in 
	boucle premier_tableau deuxieme_tableau
	
let has_factor automate bunches liste = 
  is_factor_lists liste (get_bunch_values automate bunches)

let is_factor_lists premier_tableau deuxieme_tableau = 
	let rec deuxieme_boucle premier_tableau deuxieme_tableau = 
    	if List.length premier_tableau = 0 then
      		true
    	else if List.length deuxieme_tableau = 0 then
      		false
    	else if List.hd premier_tableau = List.hd deuxieme_tableau then 
      		deuxieme_boucle (List.tl premier_tableau) (List.tl deuxieme_tableau) 
    	else 
      		false
  	in
            
  	let rec boucle premier_tableau deuxieme_tableau = 
    	if List.length premier_tableau = 0 then
      		true
    	else if List.length deuxieme_tableau = 0 then  
      		false
    	else if List.hd premier_tableau <> List.hd deuxieme_tableau then
      		boucle premier_tableau (List.tl deuxieme_tableau)
    	else
      		deuxieme_boucle (List.tl premier_tableau) (List.tl deuxieme_tableau)
  		in
  		boucle premier_tableau deuxieme_tableau

		
let is_subword_lists premier_tableau deuxieme_tableau = 
	let rec boucle premier_tableau deuxieme_tableau =
		if List.length deuxieme_tableau < List.length premier_tableau then
			false
		else if List.length premier_tableau = 0 then
			true
		else if List.hd premier_tableau = List.hd deuxieme_tableau then
			boucle (List.tl premier_tableau) (List.tl deuxieme_tableau)
		else if List.hd premier_tableau <> List.hd deuxieme_tableau then
			boucle premier_tableau (List.tl deuxieme_tableau)
		else 
			false
		in
	boucle premier_tableau deuxieme_tableau
	
let is_duplicate_free premier_tableau = 
	let rec boucle tableau premier_tableau = 
		if List.length tableau = 1 && List.length premier_tableau = 0 then
			 true 
		else if List.length premier_tableau = 0 then
				boucle (List.hd (List.tl tableau) :: premier_tableau ) (List.tl (List.tl tableau))
	 	else if List.hd tableau <> List.hd premier_tableau then
	 		boucle (List.rev (List.hd premier_tableau :: List.rev tableau)) (List.tl premier_tableau)
	 	else 
	 		false
	 	in
	 if List.length premier_tableau <> 0 then
	 	boucle [List.hd premier_tableau] (List.tl premier_tableau) 
	 else
		true


	

	
				
		
		 
		
		
		
		
