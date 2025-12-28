(* Basile Dufrene; Stephane Castan *)

#use "tools.ml" ;;


(*Partie1*)
let rec get_keys_aux (table,acc : (string, string) Hashtbl.t * string list) : string list =
  if Hashtbl.length(table) = 0
  then acc  (* Si la table est vide, on retourne l'accumulateur *)
  else
    let key, _ = Hashtbl.fold (fun k v acc -> (k, v) :: acc) table [] |> List.hd in
    (* Prendre la première clé avec `List.hd` et la retirer de la table pour éviter de la récupérer deux fois *)
    Hashtbl.remove table key;
    get_keys_aux table (key :: acc);;  (* Ajouter la clé à l'accumulateur et appeler la fonction récursivement *)

let get_keys (table : (string, string) Hashtbl.t) : string list =
  get_keys_aux table [];;


(* Fonction qui ajoute une paire dans la table de hachage si elle n'existe pas déjà *)
let add_to_hash_table (table,login, password : (string, string) Hashtbl.t * string * string) : unit =
  let already_exists = ref false in
  (* Parcours de la table pour vérifier si le login est déjà présent *)
  for i = 0 to (Hashtbl.length table) - 1
  do
    let key = Hashtbl.fold (fun clef _ acc -> clef :: acc) table [] in
    if List.mem login key
    then already_exists := true;
  done;
  (* Si le login n'est pas déjà dans la table, on l'ajoute *)
  if not !already_exists
  then Hashtbl.add table login password;;




(* Fonction pour fusionner les fichiers et enlever les doublons, en utilisant une table de hachage *)
let merge_files_and_remove_duplicates files =
  let table = Hashtbl.create 100 in (* Créer une table de hachage vide *)
  
  (* Boucle pour parcourir chaque fichier *)
  let rec process_files files =
    if files = [] then () (* Fin de la liste de fichiers *)
    else 
      let file = List.hd files in  (* On récupère le premier fichier de la liste *)
      let file_data = read_data_from_file file in  (* On lit les données du fichier *)
      
      (* Boucle pour parcourir chaque paire (login, password) du fichier *)
      for i = 0 to List.length file_data - 1 do
        let (login, password) = List.nth file_data i in
        add_to_hash_table table (login, password)  (* On ajoute la paire à la table *)
      done;
      
      (* Appel récursif pour le fichier suivant *)
      process_files (List.tl files)
  in
  process_files files;
  
  (* Conversion de la table de hachage en une liste de paires *)
  let result = ref [] in
  Hashtbl.iter (fun login password -> result := (login, password) :: !result) table;
  !result;;

(* Fonction pour écrire les données dans un fichier *)
let write_data_to_file filename data =
  let oc = open_out filename in
  (* Boucle pour écrire chaque paire (login, password) dans le fichier *)
  for i = 0 to List.length data - 1 do
    let (login, password) = List.nth data i in
    output_string oc (login ^ "\n");
    output_string oc (password ^ "\n")
  done;
  close_out oc;;

(* Exemple d'utilisation *)
let fichier_depensetout =
  let depensetout = merge_files_and_remove_duplicates ["depensetout01.txt"; "depensetout02.txt"] in
  write_data_to_file "depensetout.txt" depensetout;;

let fichier_slogram =
  let slogram = merge_files_and_remove_duplicates ["slogram01.txt"; "slogram02.txt"] in
  write_data_to_file "slogram.txt" slogram;;

let fichier_tetedamis =
  let tetedamis = merge_files_and_remove_duplicates ["tetedamis01.txt"; "tetedamis02.txt"] in
  write_data_to_file "tetedamis.txt" tetedamis;;
