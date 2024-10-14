(*Nom : RAKOTONDRADANO 
  Prenom : Mialy Anderson
  Code permanent : RAKM80300506*)

open Automata
open Examples

let aut = set_value sierpinski 0 1;;

let memo f =
	let memory = ref [] in
	fun x ->
		match !memory |> List.assoc_opt x with
			|None ->
				let y = f x in
				memory := (x, y) :: !memory;
				y
			|Some y -> y
