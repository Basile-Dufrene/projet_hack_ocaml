(* Basile Dufrene; Stephane Castan *)

#use "partie2.ml" ;;

let login_facebook = [("user1","pass1");("user1","pass1");("user1","pass3");
                 ("user2","pass1");("user3","pass1");("user3","pass2")];;

let login_twitter = [("user1","pass1");("user4","pass4");("user5","pass5");("user6","pass6");
                 ("user7","pass7");("user9","pass9");("user11","pass11")];;

let login_instagram = [("user1","pass1");("user30","pass30");("user34","pass34");("user35","pass35");
                 ("user40","pass40");("user41","pass41");("user45","pass45");];;

let test_login_is_present_in_file() : bool =
  if login_is_present_in_file("user3",login_facebook,"facebook") =
       {login = "user3"; number_connection = 2; site = "facebook"}
  then true
  else false;;

test_login_is_present_in_file();;

let test_find_login_in_leaks() : bool =
  if find_login_in_leaks("user45",[login_facebook;login_twitter;login_instagram]) =
       [{login = "user45"; number_connection = 0; site = "depensetout"};
        {login = "user45"; number_connection = 0; site = "slogram"};
        {login = "user45"; number_connection = 1; site = "tetedamis"}]
  then true
  else false;;

test_find_login_in_leaks();;

let test_get_password_and_hash_for_login() : bool =
  if get_password_and_hash_for_login("user1",login_facebook,"facebook") =
       {login = "user1";
        passwords =["5sPaWyBmNNfz81htdH/9s2tcZ1dXs4DGpf5cVwxxQ0k=";
                    "5sPaWyBmNNfz81htdH/9s2tcZ1dXs4DGpf5cVwxxQ0k=";
                    "OstZMG725mDPgy0dNMT7o9iNYW8LtcKp4PgtGO9vwWc="];
        site = "facebook"}
  then true
  else false;;

test_get_password_and_hash_for_login();;

let test_find_passwords_in_leaks() : bool =
  if find_passwords_in_leaks("user1",[login_facebook;login_twitter;login_instagram]) =
       [{login = "user1";
         passwords = ["5sPaWyBmNNfz81htdH/9s2tcZ1dXs4DGpf5cVwxxQ0k=";
                      "5sPaWyBmNNfz81htdH/9s2tcZ1dXs4DGpf5cVwxxQ0k=";
                      "OstZMG725mDPgy0dNMT7o9iNYW8LtcKp4PgtGO9vwWc="];
         site = "site1"};
        {login = "user1";
         passwords = ["5sPaWyBmNNfz81htdH/9s2tcZ1dXs4DGpf5cVwxxQ0k="];
         site = "site2"};
        {login = "user1";
         passwords = ["5sPaWyBmNNfz81htdH/9s2tcZ1dXs4DGpf5cVwxxQ0k="];
         site = "site3"}]
  then true
  else false;;

test_find_passwords_in_leaks();;

let test_passwords_are_identical() : bool =
  if passwords_are_identical("user1",[login_facebook;login_twitter;login_instagram]) = false
  then true
  else false;;

test_passwords_are_identical();;
       
