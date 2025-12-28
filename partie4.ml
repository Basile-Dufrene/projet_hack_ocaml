(* Basile Dufrene; Stephane Castan *)
  
#use "partie3.ml" ;;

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
