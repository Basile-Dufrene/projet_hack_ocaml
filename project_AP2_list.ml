(* Basile Dufrene; Stephane Castan *)
  

#use "tools.ml" ;;



(*Ce projet a ete dur a realiser, on a essaye du mieux qu'on a pu de resoudre le probleme de complexite. Nous avons recommence deux fois le projet, ici c'est la version qui fonctionne mais avec un tres gros probleme de complexite. *)






(*Partie 1 *)


(* Fonction qui verifie si un element paire existe deja dans une liste de paires (string * string) *)
let rec is_present (elem, lst : (string * string) * (string * string) list) : bool =
  if lst = []  (* Si la liste est vide, l'element n'est pas present *)
  then
    false
  else
    if List.hd lst = elem  (* Si l'element actuel est egal a l'element recherche, on retourne true *)
    then
      true
    else
      is_present (elem,List.tl lst);; (* Sinon, on continue la recherche dans le reste de la liste *)

(* Fonction qui elimine les doublons d'une liste de paires en accumulant les resultats dans une autre liste *)
let rec add_data_to_accumulator_and_remove_duplicates (file_data, acc : (string * string) list * (string * string) list) : (string * string) list =
  if file_data = []  (* Si la liste est vide, on retourne l'accumulateur *)
  then
    acc
  else
    let hd = List.hd file_data in  (* Recuperer le premier element de la liste *)
    let tl = List.tl file_data in  (* Recuperer le reste de la liste *)
    if is_present (hd, acc)  (* Verifie si l'element est deja present dans l'accumulateur *)
    then
      add_data_to_accumulator_and_remove_duplicates (tl, acc)  (* Si l'element est deja present, on continue avec le reste de la liste sans ajouter l'element actuel *)
    else
      add_data_to_accumulator_and_remove_duplicates (tl, (hd :: acc))  (* Sinon, on l'ajoute a l'accumulateur et on continue avec le reste de la liste *)

(* Fonction qui fusionne les donnees de plusieurs fichiers tout en supprimant les doublons
   grace a l'appel de 'add_data_to_accumulator_and_remove_duplicates' pour chaque fichier. *)
let rec merge_files_and_remove_duplicates (files : string list) : (string * string) list =
  if files = []  (* Si la liste des fichiers est vide, retourner une liste vide *)
  then
    []  
  else
    let file = List.hd files in  (* Recuperer le premier fichier de la liste *)
    let file_data = read_data_from_file file in  (* Lire les donnees du fichier *)
    let rest_data = merge_files_and_remove_duplicates (List.tl files) in  (* Appel recursif pour traiter les fichiers restants dans la liste *)
    add_data_to_accumulator_and_remove_duplicates (file_data, rest_data);;  (* Fusionner les donnees du fichier courant avec les donnees des fichiers restants tout en supprimant les doublons *)


(* Partie 2*)




(*première question*)





type t_login_present = {login : string ; number_connection : int ; site : string};;
(* Definition d'un type enregistreur (record) pour representer un login avec :
   - login : le nom d'utilisateur sous forme de chaine de caracteres
   - number_connection : le nombre de fois que l'utilisateur s'est connecte
   - site : le nom du site auquel l'utilisateur est associe *)

type t_password = {login : string ; passwords : string list ; site : string};;
(* Definition d'un type enregistreur pour representer un mot de passe avec :
   - login : le nom d'utilisateur sous forme de chaine de caracteres
   - passwords : une liste de mots de passe associes a cet utilisateur
   - site : le nom du site auquel l'utilisateur est associe *)


(* Fonction qui verifie si un login est present dans les donnees d'un fichier *)
let rec login_is_present_in_file(p_login, file_data, site_name : string * (string * string) list *
                                                                   string) : t_login_present =
  let rec aux (file_data, count) =
    if file_data = []  (* Si la liste de paires est vide *)
    then
      { login = p_login; number_connection = count; site = site_name } (* Retourne un enregistrement 
vide *)
    else
      let (current_login, _) = List.hd file_data in  (* Recuperer le premier element de la liste *)
      let rest = List.tl file_data in  (* Recuperer le reste de la liste *)
      let new_count = if current_login = p_login
                      then count + 1  (* Si le login correspond a celui recherche, incremente le 
compteur *)
                      else count in
      aux (rest, new_count)  (* Appel recursif avec le reste de la liste et le nouveau compteur *)
  in
  aux (file_data, 0)  (* Lance la fonction auxiliaire avec la liste complete et un compteur initial a 0 *)
;;


(* Fonction qui trouve les logins dans plusieurs fuites de donnees *)
let rec find_login_in_leaks (p_login, sites : string * ((string * string) list) list) : t_login_present list =
  if List.length sites <> 3
  then
    failwith "Erreur dans find_login_in_leaks : la liste doit contenir exactement 3 fuites de donnees"  (* Verifie qu'il y a exactement 3 sites dans la liste, sinon genere une erreur *)
  else
    let site_data1 = List.hd sites in  (* Recuperer les donnees du premier site *)
    let site_data2 = List.hd (List.tl sites) in  (* Recuperer les donnees du deuxieme site *)
    let site_data3 = List.hd (List.tl (List.tl sites)) in  (*Recuperer les donnees du troisieme site*)

    let result1 = login_is_present_in_file (p_login, site_data1, "depensetout") in  (* Appel de la 
fonction pour verifier la presence du login dans le premier site *)
    let result2 = login_is_present_in_file (p_login, site_data2, "slogram") in  (* Idem pour le 
deuxieme site *)
    let result3 = login_is_present_in_file (p_login, site_data3, "tetedamis") in  (* Idem pour le 
troisieme site *)

    [result1; result2; result3]  (* Retourne une liste des resultats pour chaque site *)
;;





(* deuxieme question *)




(* Fonction qui recupere les mots de passe associes a un login dans un fichier *)
let rec get_password_and_hash_for_login (p_login, file_data, site_name1 : string * (string * string) list *
                                                                   string) : t_password =
  if file_data = []  (* Si la liste est vide, on retourne un enregistrement avec une liste vide de 
mots de passe *)
  then
    { login = p_login; passwords = []; site = site_name1 }
  else
    let (current_login, current_password) = List.hd file_data in  (* Recuperer le premier element de 
la liste *)
    let rest = List.tl file_data in  (* Recuperer le reste de la liste *)
    let { login = _; passwords = p_passwords; site = _ } = get_password_and_hash_for_login(p_login, rest,
                                                                                  site_name1) in
                                                (* Appel recursif pour recuperer les mots de passe *)
    let len_pwd : int = String.length(current_password) in  (* Verifie la longueur du mot de passe 
actuel *)
    if not(current_password.[len_pwd-1] = '=' && len_pwd = 64) && current_login = p_login  (* Si le 
mot de passe n'est pas hache et que le login correspond *)
    then
      {login = p_login; passwords = hash_password current_password :: p_passwords; site = site_name1}  (* Conversion et ajoute le mot de passe hache a la liste *)
    else
        if current_login = p_login  (* Si le login correspond, mais que le mot de passe correspond aux criteres de hashage *)
        then
          { login = p_login; passwords = current_password :: p_passwords; site = site_name1 }
            (* Ajoute simplement le mot de passe actuel *)
        else
          { login = p_login; passwords = p_passwords; site = site_name1 }  (* Sinon, ne fait rien *)
;;


(* Fonction principale pour verifier si les mots de passe sont identiques *)
let rec find_passwords_in_leaks_aux (login, sites, site_numero : string * ((string * string) list) list * int) : t_password list =
  if sites = []  (* Vérifie que la liste n'est pas vide *)
  then
    []  (* Retourne une liste vide si aucun site n'est fourni *)
  else
    let hd = List.hd sites in  (* Récupère les données du premier site *)
    let rest = List.tl sites in  (* Récupère le reste des sites *)
    let result = get_password_and_hash_for_login (login, hd, "site" ^ string_of_int site_numero) in
    result :: find_passwords_in_leaks_aux (login, rest,site_numero + 1);;(* Passe au site suivant *)

let find_passwords_in_leaks(login, sites : string * ((string * string) list) list) : t_password list =
  find_passwords_in_leaks_aux (login, sites,1);; (* Appel initial avec le compteur de site à 1 *)


(* Fonction pour verifier si tous les mots de passe sont identiques *)
let passwords_are_identical (login, sites : string * ((string * string) list) list) : bool =
  (* Recupere les mots de passe associes au login pour chaque site *)
  let passwords_results = find_passwords_in_leaks (login, sites) in
  if List.length passwords_results <> 3
  then
    (* Si le nombre de resultats n'est pas egal a 3, cela signifie qu'il y a un probleme avec les donnees *)
    failwith "Erreur interne : le nombre de resultats n'est pas egal a 3"
  else
    (* Extraction des resultats pour chaque site *)
    let result1 = List.hd passwords_results in  (* Premier resultat correspondant au premier site *)
    let rest1 = List.tl passwords_results in    (* Transition *)
    let result2 = List.hd rest1 in              (* Deuxieme resultat correspondant au deuxieme site *)
    let rest2 = List.tl rest1 in                (* Transition *)
    let result3 = List.hd rest2 in              (* Troisieme resultat correspondant au troisieme site *)

    (* Compare les mots de passe des trois sites pour verifier s'ils sont identiques *)
    if result1 = result2 && result2 = result3
    then true  (* Tous les mots de passe sont identiques *)
    else false (* Les mots de passe ne sont pas identiques *)
;;



(*Partie 3*)




(* Definition d'un type enregistreur pour representer une association login-mot de passe hache *)
type t_login_password = {login_associate : string list ; password_hash : string ; site : string};;
(* 
   - login_asssociate : une liste de logins associes a un mot de passe donne
   - password_hash : le mot de passe hache correspondant 
*)

(* Fonction pour rechercher tous les logins associes a un mot de passe hache dans un fichier *)
let rec find_password_hash_in_file (password, file_data, site_name : string * (string * string) list * string) : t_login_password =
  if file_data = []  (* Si la liste de donnees est vide *)
  then {login_associate = [] ; password_hash = password ; site = site_name} (* Retourne un enregistrement vide avec le hash fourni *)
  else
    let (current_login, current_password) = List.hd file_data in  (* Recupere le premier couple *)
    let rest = List.tl file_data in                              (* Recupere le reste des donnees *)
    let {login_associate = rest_associate; password_hash = _ ; site = _} = 
      find_password_hash_in_file (password, rest, site_name) in (* Appel recursif pour traiter le reste de la 
liste *)
    if password = current_password  (* Si le mot de passe actuel correspond au hash recherche *)
    then {login_associate = current_login :: rest_associate ; password_hash = password ; site = site_name} 
         (* Ajoute le login actuel a la liste des associations *)
    else {login_associate = rest_associate ; password_hash = password ; site = site_name} 
         (* Sinon, retourne le resultat sans modification *)
;;

(* Fonction pour rechercher les logins associes a un mot de passe dans plusieurs fuites de donnees *)
let rec find_password_hash_in_leaks_aux(password, sites, site_numero : string * ((string * string) list) list * int) : t_login_password list =
 if sites = []  (* Vérifie que la liste n'est pas vide *)
  then
    []  (* Retourne une liste vide si aucun site n'est fourni *)
  else
    let hd = List.hd sites in  (* Récupère les données du premier site *)
    let rest = List.tl sites in  (* Récupère le reste des sites *)
    let result = find_password_hash_in_file (password, hd,"site" ^ string_of_int site_numero) in
    result :: find_password_hash_in_leaks_aux (password, rest, site_numero + 1);;(* Passe au site suivant *)

let find_password_hash_in_leaks(password, sites : string * ((string * string) list) list) : t_login_password list =
  find_password_hash_in_leaks_aux(password, sites,1);;



(*Partie 4*)




(* Ce type represente une association entre un site, une liste de logins correspondants et le mot de 
passe en clair. *)
type t_login_password_hash = { site : string ; login_list : string list ; password : string};;

(* Cette fonction prend une liste d'associations et retourne une liste de triplets (site, logins, mot de passe).*)
let rec take_login_and_site(list_associate, password_clear : t_login_password list * string) : t_login_password_hash list =
  if list_associate = []  (* Si la liste d'associations est vide, retourner une liste vide *)
  then []
  else
    (* Le premier element contient les informations du login, du mot de passe hache, et du site *)
    let {login_associate = login_list2; password_hash = _; site = site_name} = List.hd(list_associate) in
    (* Prendre le reste de la liste d'associations *)
    let rest = List.tl(list_associate) in
    if login_list2 <> []  (* Si la liste de logins n'est pas vide, créer une association *)
    then {site = site_name; login_list = login_list2; password = password_clear} :: take_login_and_site(rest, password_clear)  (* Ajouter l'association à la liste de résultats et traiter récursivement le reste de la liste *)
    else take_login_and_site(rest, password_clear)  (* Si la liste de logins est vide, ignorer cette 
entrée et continuer avec le reste de la liste *)
;;

(* Cette fonction prend une liste de mots de passe en clair et des fichiers contenant des associations de mots de passe haches avec des sites. 
   Elle renvoie une liste de triplets (site, logins, mot de passe) pour chaque mot de passe en clair dont le hash est trouvé dans les fichiers fournis. *)
let rec find_login_with_password_clear (password_clear, files : string list * ((string * string) list) list) : t_login_password_hash list =
  if password_clear = []  (* Si la liste de mots de passe est vide, retourner une liste vide *)
  then []
  else
    (* Prendre le premier mot de passe clair de la liste *)
    let head_password_clear = List.hd(password_clear) in
    (* Calculer le hash du mot de passe clair *)
    let hash_password = hash_password(head_password_clear) in
    (* Trouver les associations (site, logins) pour ce mot de passe hache dans les fichiers fournis *)
    let list_associate = find_password_hash_in_leaks(hash_password, files) in
    (* Récupérer le reste de la liste de mots de passe *)
    let rest_password = List.tl(password_clear) in
    (* Extraire les sites, logins et mot de passe associé à ce mot de passe clair *)
    let list_login = take_login_and_site(list_associate, head_password_clear) in
    (* Concaténer la liste obtenue avec le résultat récursif pour les autres mots de passe *)
    list_login @ find_login_with_password_clear(rest_password, files)  (* Concaténer les résultats de cette étape avec ceux du reste de la recherche pour les mots de passe restants *)
;;


