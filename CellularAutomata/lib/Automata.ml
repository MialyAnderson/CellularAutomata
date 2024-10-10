type 'a automata = {
	ribbon : int -> 'a;
	evol : 'a * 'a * 'a -> 'a;
	void : 'a
}

let create evol void = {ribbon = (fun x -> void); evol; void}

let get_value automata indice = automata.ribbon indice

let set_value automata indice valeur =   
	{ automata with
    ribbon = (fun i -> if i = indice then valeur else automata.ribbon i)
  }



