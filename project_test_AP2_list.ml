(* Basile Dufrene; Stephane Castan *)

#use "project_AP2_list.ml" ;;


(* test partie 1 *)


let test_data_1 = [("user1", "pass1"); ("user2", "pass2"); ("user3", "pass3")] ;;
let test_data_2 = [("user3", "pass3"); ("user4", "pass4"); ("user5", "pass5"); ("user6", "pass6")] ;;

let test_is_present () : bool =
  if is_present(("user1","pass1"),test_data_1) = true
  then true
  else false;;

test_is_present();;

let test_add_data_to_accumulator_and_remove_duplicates() : bool =
  if add_data_to_accumulator_and_remove_duplicates(test_data_1,test_data_2) = [("user2", "pass2");
                                                                               ("user1", "pass1");
                                                                               ("user3", "pass3");
                                                                               ("user4", "pass4");
                                                                               ("user5", "pass5");
                                                                               ("user6", "pass6")]
  then true
  else false;;

test_add_data_to_accumulator_and_remove_duplicates();;

let test_merge_files_and_remove_duplicates() : bool =
  if merge_files_and_remove_duplicates(["test_doublons1.txt"; "test_doublons2.txt";
                                        "test_doublons3.txt"; "test_doublons4.txt"])
     = [("user2\r", "pass2\r"); ("user5\r", "pass5");
        ("user1\r", "pass1\r");("user3\r", "pass3\r");
        ("user4\r", "pass4\r"); ("user6\r", "pass6");
        ("user5\r", "pass5\r")]
  then true
  else false;;

test_merge_files_and_remove_duplicates();;



(* test partie 2 *)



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



(* test partie 3 *)




let login_hash_facebook = [("user1","ScEGeII3/0nr/prIG+BsMC/+h0YMOpbfPMbJkNu1EzY=");
                           ("user2","ASJ0CzGewmG6QUABr7nKxA8X90kFdL9Lv6ZoIWVqiBs=");
                           ("user3","XsWN6X2oUOfnHyfJWjIRsM8LQeo5spn4vFHAp+26c6w=");
                           ("user4","zl+8PPON2rf7i+pw3e3wiV6NpS/u/0wjdLgkO/doBR0=]")];;

let login_hash_twitter = [("user5","zKLsa3COGWlAfdzJUxRmETj9C459aA0yJe0NyqKtdh8=");
                          ("user6","SlnY9Psui9a1u2CjfAbnemocIgqXqheNZsCFuxOBg2o=");
                          ("user7","k2mwfrDjYgtbI+0Hx6Qb3z7taTxlyjFbpVyuj0QBRBk=");
                          ("user8","KN6LQKxjlNkLt/rBlc2ilPtdly1czzSsjlnFmzC/WGU=")];;

let login_hash_instagram = [("user9","UPlWM6TnW/kLHLmqy/gc0PiO7NuLcIjpe80Ravxab5M=");
                            ("user10","gysiOGB2PBd73RnUktz27EiUl+BVHgmKTbxg9UDXw54=");
                            ("user11","a5qLd7acpuPovA/uGpB/dkSbnBDZDvbof1VVA7SLrcY=");
                            ("user12","MDA7q2enzysszLRlSmJpSyM8XgHwlXswiZLMlLpBsls=")];;


let test_find_password_hash_in_file() : bool =
  if find_password_hash_in_file("zl+8PPON2rf7i+pw3e3wiV6NpS/u/0wjdLgkO/doBR0=]",login_hash_facebook,"site1") =
       {login_associate = ["user4"];
        password_hash = "zl+8PPON2rf7i+pw3e3wiV6NpS/u/0wjdLgkO/doBR0=]";
        site = "site1"}
  then true
  else false;;

test_find_password_hash_in_file();;

let test_find_password_hash_in_leaks() : bool =
  if find_password_hash_in_leaks("SlnY9Psui9a1u2CjfAbnemocIgqXqheNZsCFuxOBg2o=",[login_hash_facebook;
                                                                             login_hash_twitter;
                                                                             login_hash_instagram]) =
       [{login_associate = [];
         password_hash = "SlnY9Psui9a1u2CjfAbnemocIgqXqheNZsCFuxOBg2o=";
         site = "site1"};
        {login_associate = ["user6"];
         password_hash = "SlnY9Psui9a1u2CjfAbnemocIgqXqheNZsCFuxOBg2o=";
         site = "site2"};
        {login_associate = [];
         password_hash = "SlnY9Psui9a1u2CjfAbnemocIgqXqheNZsCFuxOBg2o=";
         site = "site3"}]
  then true
  else false;;

test_find_password_hash_in_leaks();;




(* test partie 4 *)




let login_hash_facebook = [("user1","ScEGeII3/0nr/prIG+BsMC/+h0YMOpbfPMbJkNu1EzY=");
                           ("user2","ASJ0CzGewmG6QUABr7nKxA8X90kFdL9Lv6ZoIWVqiBs=");
                           ("user3","XsWN6X2oUOfnHyfJWjIRsM8LQeo5spn4vFHAp+26c6w=");
                           ("user4","zl+8PPON2rf7i+pw3e3wiV6NpS/u/0wjdLgkO/doBR0=]")];;

let login_hash_twitter = [("user5","zKLsa3COGWlAfdzJUxRmETj9C459aA0yJe0NyqKtdh8=");
                          ("user6","SlnY9Psui9a1u2CjfAbnemocIgqXqheNZsCFuxOBg2o=");
                          ("user7","k2mwfrDjYgtbI+0Hx6Qb3z7taTxlyjFbpVyuj0QBRBk=");
                          ("user8","KN6LQKxjlNkLt/rBlc2ilPtdly1czzSsjlnFmzC/WGU=")];;

let login_hash_instagram = [("user9","UPlWM6TnW/kLHLmqy/gc0PiO7NuLcIjpe80Ravxab5M=");
                            ("user10","gysiOGB2PBd73RnUktz27EiUl+BVHgmKTbxg9UDXw54=");
                            ("user11","a5qLd7acpuPovA/uGpB/dkSbnBDZDvbof1VVA7SLrcY=");
                            ("user12","MDA7q2enzysszLRlSmJpSyM8XgHwlXswiZLMlLpBsls=")];;


let test_find_password_hash_in_file() : bool =
  if find_password_hash_in_file("zl+8PPON2rf7i+pw3e3wiV6NpS/u/0wjdLgkO/doBR0=]",login_hash_facebook,"site1") =
       {login_associate = ["user4"];
        password_hash = "zl+8PPON2rf7i+pw3e3wiV6NpS/u/0wjdLgkO/doBR0=]";
        site = "site1"}
  then true
  else false;;

test_find_password_hash_in_file();;

let test_find_password_hash_in_leaks() : bool =
  if find_password_hash_in_leaks("SlnY9Psui9a1u2CjfAbnemocIgqXqheNZsCFuxOBg2o=",[login_hash_facebook;
                                                                             login_hash_twitter;
                                                                             login_hash_instagram]) =
       [{login_associate = [];
         password_hash = "SlnY9Psui9a1u2CjfAbnemocIgqXqheNZsCFuxOBg2o=";
         site = "site1"};
        {login_associate = ["user6"];
         password_hash = "SlnY9Psui9a1u2CjfAbnemocIgqXqheNZsCFuxOBg2o=";
         site = "site2"};
        {login_associate = [];
         password_hash = "SlnY9Psui9a1u2CjfAbnemocIgqXqheNZsCFuxOBg2o=";
         site = "site3"}]
  then true
  else false;;

test_find_password_hash_in_leaks();;
