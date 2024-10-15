(*Nom : RAKOTONDRADANO 
  Prenom : Mialy Anderson
  Code permanent : RAKM80300506*)

let sierpinski = {
  Automata.ribbon = (fun _ -> 0); 
  Automata.evol = (fun (a, b, c) -> (a + b + c) mod 2); 
  Automata.void = 0;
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
  Automata.ribbon = (fun _ -> White); 
  Automata.evol = evolution;  
  Automata.void = White;  
}


