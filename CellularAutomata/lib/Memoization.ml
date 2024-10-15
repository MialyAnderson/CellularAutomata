(*Nom : RAKOTONDRADANO 
  Prenom : Mialy Anderson
  Code permanent : RAKM80300506*)
  
(*question 25 : Pour evolutions aut 14, la commande génère une liste de 15 automates et pour la commande string_representation aut (-8, 8) 14 string_of_int |> print_endline prend le même automate initial et affiche la portion du ruban de l'indice -8 à 8, après 14 évolutions. pour la première commande elle est un peu lente car chaque itération elle appelle la fonction d'évolution et pour la deuxième commande elle est lente car quand la fonction accède au ruban pour une position elle doit recalculer sa valeur *)

let aut = Automata.set_value Examples.sierpinski 0 1;;

let memo f =
	let memory = ref [] in
	fun x ->
		match !memory |> List.assoc_opt x with
			|None ->
				let y = f x in
				memory := (x, y) :: !memory;
				y
			|Some y -> y
