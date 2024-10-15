(*Nom : RAKOTONDRADANO 
  Prenom : Mialy Anderson
  Code permanent : RAKM80300506*)

type 'a automata = {
	ribbon : int -> 'a;
	evol : 'a * 'a * 'a -> 'a;
	void : 'a
}

let create evol void = {ribbon = (fun _ -> void); evol; void}

let get_value automata indice = automata.ribbon indice

let set_value automate indice valeur =   
	{ 
		ribbon = (fun i -> if i = indice then valeur else automate.ribbon i);
		evol = automate.evol;
		void = automate.void 
    }
    
let shift automate decalage = 
  	let rec boucle automate i = 
    	if i < abs decalage then
    	  let automate_modifie = 
    	    if decalage < 0 then
    	      { 
    	        ribbon = (fun j -> automate.ribbon (j - 1));
    	        evol = automate.evol;
				void = automate.void 
    	      }
    	    else
    	      { 
    	        ribbon = (fun j -> automate.ribbon (j + 1));
    	        evol = automate.evol;
				void = automate.void 
    	      }
    	  in
    	  boucle automate_modifie (i + 1)
    	else 
    	  automate
  	in
  	boucle automate 0

let mirror automate =
	{ 
		ribbon = (fun i -> automate.ribbon (-i));
		evol = automate.evol;
		void = automate.void 
	}
	
let map fonction automate = 
 	{ 
 		ribbon = (fun i -> fonction (automate.ribbon (i)));
 		evol = automate.evol;
		void = automate.void 
	}
	
let get_evol automate =
	automate.evol


