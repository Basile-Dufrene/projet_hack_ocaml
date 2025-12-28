(* Basile Dufrene; Stephane Castan *)

#use "tools.ml" ;;


(*Partie1*)

(* Vérifier si un mot de passe est déjà haché (simple critère pour illustration) *)
let is_clear (password : string) : bool =
  let len : int = String.length(password)in
  if len <> 43 || not(password.[len-1] = '=')
  then true
  else false
;;


(* Fonction qui verifie si un element paire existe deja dans une liste de paires (string * string) *)
let rec is_present (elem, lst : (string * string) * (string * string) list) : bool =
  if lst = []  (* Si la liste est vide, l'element n'est pas present *)
  then
    false
  else
    if List.hd(lst) = elem  (* Si l'element actuel est egal a l'element recherche, on retourne true *)
    then
      true
    else
      is_present (elem,List.tl(lst));; (* Sinon, on continue la recherche dans le reste de la liste *)


(* Fonction qui fusionne les donnees de plusieurs fichiers tout en supprimant les doublons*)
let rec add_data_to_accumulator (file_data,acc : (string*string) list * (string*string) list) : (string * string) list =
  if file_data = []  (* Si la liste des fichiers est vide, retourner une liste vide *)
  then
    acc  
  else
    let  (current_login,current_password) = List.hd file_data in
    if is_clear(current_password)
    then
      let hashed_password = hash_password (current_password) in
      add_data_to_accumulator (List.tl file_data, (current_login,hashed_password) :: acc)
    else
      (* Sinon, vérifier si l'élément est déjà présent dans l'accumulateur *)
      if is_present ((current_login, current_password), acc)
      then
        add_data_to_accumulator (List.tl file_data, acc)  (* Si présent, on continue sans ajouter *)
      else
        add_data_to_accumulator (List.tl file_data, (current_login, current_password) :: acc)  (* Sinon, on l'ajoute *)
;;


let merge_files_and_remove_duplicates (files : string array) : (string * string) list =
  if Array.length files = 0
  then []
  else
    let acc = ref [] in
    for i = 0 to Array.length files - 1
    do
      let file_data = read_data_from_file (files.(i)) in
      acc := add_data_to_accumulator (file_data, !acc)
    done;
    !acc
;;

(*Nous ne savions pas comment faire alors nous avons tapé le prompt avec Copilot "comment faire une fonction dans ocaml qui prend en paramètres le nom du fichier que nous voulons créer et une liste de donnees de type (string * string) list

let write_data_to_file filename data =
  let oc = open_out filename in
  let rec write_lines = function
    | [] -> close_out oc
    | (login, password) :: tl -> 
        output_string oc (login ^ "\n");
        output_string oc (password ^ "\n");
        write_lines tl
  in
  write_lines data;; *)

let depensetout = merge_files_and_remove_duplicates [|"depensetout01.txt"; "depensetout02.txt"|];;

let slogram = merge_files_and_remove_duplicates [|"slogram01.txt"; "slogram02.txt"|];;

let tetedamis = merge_files_and_remove_duplicates [|"tetedamis01.txt"; "tetedamis02.txt"|];;


(*Partie 2*)


let login_password = Hashtbl.create 1;;

let rec add_login_key_with_file (data_site, name_site : (string * string) list * string) : unit =
  if data_site = []
  then
    ()
  else
    let (current_login, current_password) : string * string = List.hd data_site in
    if Hashtbl.mem login_password current_login
    then
      (* Si le login existe déjà, on récupère la liste associée et on ajoute le nouveau site *)
      let existing_list = Hashtbl.find login_password current_login in
      Hashtbl.replace login_password current_login ((current_password, name_site) :: existing_list)
    else
      (* Si le login n'existe pas, on l'ajoute avec le premier couple (password, site) *)
      Hashtbl.add login_password current_login [(current_password, name_site)];
    (* Appel récursif sur le reste de la liste *)
    add_login_key_with_file (List.tl data_site, name_site)
;;

let rec add_login_key_with_leaks (files : ((string * string) list * string) list) : unit =
  if files = []
  then
    ()
  else
    let (data_site, name_site) = List.hd files in
    add_login_key_with_file (data_site, name_site);
    (* Appel récursif sur le reste des fichiers *)
    add_login_key_with_leaks (List.tl files)
;;

let rec check_all_same (value_key,password : (string * string) list * string) : bool =
  if value_key = []
  then true
  else
    if fst (List.hd value_key) <> password
    then false
    else check_all_same ((List.tl value_key),password)
;;

let rec process_keys (keys : string list) : unit  =
    if keys = []
    then ()
    else
      let login = List.hd keys in
      let value_key = Hashtbl.find login_password login in
      let (first_password,name_site) = List.hd(value_key) in
      if List.length value_key > 1
      then (
        (* Vérification si tous les mots de passe sont identiques *)
        let all_same = check_all_same(value_key,first_password) in
        (* Affichage du résultat *)
        if all_same
        then
          Printf.printf "Le login '%s' est présent dans plusieurs fuites avec des mots de passe identiques.\n" login
        else()
      );
      (* Appel récursif pour le reste des clés *)
      process_keys (List.tl keys)
;;
(* Hashtbl.fold itère sur chaque paire clé-valeur du Hashtbl et ajoute chaque clé à une liste 
accumulée *)
let check_logins_for_multiple_leaks () =
  let get_keys = Hashtbl.fold (fun key _ acc -> key :: acc) login_password [] in
  process_keys(get_keys)
;;


add_login_key_with_leaks([(depensetout,"depensetout");(slogram,"slogram");(tetedamis,"tetedamis")]);;

check_logins_for_multiple_leaks ();;


(*Partie 3*)


let password_logins = Hashtbl.create 200;;

(* Fonction pour ajouter les mots de passe et leurs logins associés dans la table *)
let rec add_password_logins_with_file (data_site : (string * string) list) : unit =
  if data_site = []
  then
    ()
  else
    let (current_login, current_password) = List.hd data_site in
    if Hashtbl.mem password_logins current_password
    then
      (* Si le mot de passe existe déjà, ajouter le login à la liste associée *)
      let existing_logins = Hashtbl.find password_logins current_password in
      Hashtbl.replace password_logins current_password (current_login :: existing_logins)
    else
      (* Si le mot de passe n'existe pas, créer une nouvelle liste avec le login *)
      Hashtbl.add password_logins current_password [current_login];
    (* Appel récursif sur le reste des données *)
    add_password_logins_with_file (List.tl data_site)
;;

(* Ajoute les données de plusieurs fichiers dans la table *)
let rec add_password_logins_with_leaks (files : ((string * string) list) list) : unit =
  if files = []
  then
    ()
  else
    let data_site = List.hd files in
    add_password_logins_with_file data_site;
    (* Appel récursif sur les fichiers restants *)
    add_password_logins_with_leaks (List.tl files)
;;

(* Vérifie si un mot de passe est associé à plusieurs logins *)
let rec check_passwords (keys : string list) : unit =
  if keys = []
  then
    ()
  else
    let password = List.hd keys in
    let logins = Hashtbl.find password_logins password in
    if List.length logins > 1
    then
      (* Affiche les résultats si le mot de passe est associé à plusieurs logins *)
      Printf.printf "Le mot de passe '%s' est présent dans plusieurs fuites, associé aux logins : %s\n"
        password (String.concat ", " logins);
    (* Appel récursif pour le reste des mots de passe *)
    check_passwords (List.tl keys)
;;

(* Fonction principale pour vérifier les mots de passe dans plusieurs fuites *)
let check_passwords_for_multiple_leaks () =
  let keys = Hashtbl.fold (fun key _ acc -> key :: acc) password_logins [] in
  check_passwords keys
;;

(* Ajout des données dans la table *)
add_password_logins_with_leaks [depensetout; slogram; tetedamis];;

(* Vérification des mots de passe associés à plusieurs logins *)
check_passwords_for_multiple_leaks();;


(*Partie 4*)


(* Fonction auxiliaire pour extraire les mots de passe d'une liste *)
let rec extract_password_aux (file_data : (string * string) list) : string list =
  if file_data = []
  then []  (* Si la liste est vide, on retourne une liste vide *)
  else
    let (_, password) = List.hd file_data in  (* On prend le mot de passe (ignorer le login) *)
    password :: extract_password_aux (List.tl file_data)  (* Appel récursif avec le reste de la liste *)
;;

(* Fonction principale pour extraire les mots de passe à partir d'un fichier *)
let extract_password (file : string) : string list =
  let file_data : (string * string) list = read_data_from_file file in  (* Lecture des données du fichier *)
  extract_password_aux file_data  (* Appel de la fonction auxiliaire pour extraire les mots de passe *)
;;

(* Fonction auxiliaire pour ajouter les entrées correspondantes aux résultats *)
let rec add_matching_entries (entries : (string * string) list) (results : (string * string) list ref) : unit =
  if entries = []
  then
    ()
  else
    let (login, site) = List.hd entries in
    results := (site, login) :: !results;
    add_matching_entries (List.tl entries) results
;;

(* Fonction auxiliaire pour traiter une liste de mots de passe clairs *)
let rec process_clear_passwords (clear_passwords, results : string list * string list ref) : unit =
  if clear_passwords = []
  then
    ()
  else
    let clear_password = List.hd clear_passwords in
    let hashed_password = hash_password clear_password in
    (* Vérifier si le mot de passe haché existe dans la table password_logins *)
    if Hashtbl.mem password_logins hashed_password
    then
      let matching_entries = Hashtbl.find password_logins hashed_password in
      (* Pour chaque entrée correspondante, ajouter (site, login) aux résultats *)
      add_matching_entries matching_entries results;
    (* Appel récursif pour traiter le reste des mots de passe clairs *)
    process_clear_passwords (List.tl clear_passwords, results)
;;

(* Fonction principale pour extraire les couples (application web, login) correspondant à une liste de mots de passe clairs *)
let extract_matching_logins (clear_passwords : string list) : (string * string) list =
  let results = ref [] in
  process_clear_passwords (clear_passwords, results);
  !results
;;




let clear_passwords = extract_password("french_passwords_top20000.txt");;

extract_matching_logins(clear_passwords);;        












