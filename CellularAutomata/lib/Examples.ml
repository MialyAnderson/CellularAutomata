(*Nom : RAKOTONDRADANO 
  Prenom : Mialy Anderson
  Code permanent : RAKM80300506*)

open Automata

let sierpinski = {
  ribbon = (fun _ -> 0); 
  evol = (fun (a, b, c) -> (a + b + c) mod 2); 
  void = 0;
}

type wb = White | Black

let evolution (a, b, c) = 
  match (a, b, c) with
  | (Black, Black, Black) -> White
  | (Black, Black, White) -> White
  | (Black, White, Black) -> White
  | (Black, White, White) -> Black
  | (White, Black, Black) -> Black
  | (White, Black, White) -> Black
  | (White, White, Black) -> Black
  | (White, White, White) -> White

let chaos = {
  ribbon = (fun _ -> White); 
  evol = evolution;  
  void = White;  
}


