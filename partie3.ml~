(* Basile Dufrene; Stephane Castan *)
 
#use "partie2.ml" ;;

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

