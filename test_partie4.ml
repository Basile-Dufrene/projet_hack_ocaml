(* Basile Dufrene; Stephane Castan *)
  
#use "partie4.ml" ;;

let test_login_associate = [{login_associate = ["user6"];
          password_hash = "SlnY9Psui9a1u2CjfAbnemocIgqXqheNZsCFuxOBg2o=";
          site = "site1"};
         {login_associate = ["user6";"user3"];
          password_hash = "SlnY9Psui9a1u2CjfAbnemocIgqXqheNZsCFuxOBg2o=";
          site = "site2"};
         {login_associate = ["user5"];
          password_hash = "SlnY9Psui9a1u2CjfAbnemocIgqXqheNZsCFuxOBg2o=";
          site = "site3"}];;

let test_take_login_and_site() : bool =
  if take_login_and_site(test_login_associate,"pass1") =
       [{site = "site1"; login_list = ["user6"]; password = "pass1"};
        {site = "site2"; login_list = ["user6"; "user3"]; password = "pass1"};
        {site = "site3"; login_list = ["user5"]; password = "pass1"}]
  then true
  else false
;;

test_take_login_and_site();;

let password_clear = ["password1"; "password2"; "password3"];;

let hash_password1 = hash_password "password1";;
let hash_password2 = hash_password "password2";;
let hash_password3 = hash_password "password3";;

let login_hash_facebook = [("user1","ScEGeII3/0nr/prIG+BsMC/+h0YMOpbfPMbJkNu1EzY=");
                           ("user2","ASJ0CzGewmG6QUABr7nKxA8X90kFdL9Lv6ZoIWVqiBs=");
                           ("user3",hash_password1);
                           ("user4",hash_password2)];;

let login_hash_twitter = [("user5",hash_password3);
                          ("user6","SlnY9Psui9a1u2CjfAbnemocIgqXqheNZsCFuxOBg2o=");
                          ("user7",hash_password3);
                          ("user8","KN6LQKxjlNkLt/rBlc2ilPtdly1czzSsjlnFmzC/WGU=")];;

let login_hash_instagram = [("user9",hash_password1);
                            ("user10","gysiOGB2PBd73RnUktz27EiUl+BVHgmKTbxg9UDXw54=");
                            ("user11","a5qLd7acpuPovA/uGpB/dkSbnBDZDvbof1VVA7SLrcY=");
                            ("user12","MDA7q2enzysszLRlSmJpSyM8XgHwlXswiZLMlLpBsls=")];;

let test_find_login_with_password_clear() : bool =
  if find_login_with_password_clear(password_clear,[login_hash_facebook;login_hash_twitter;login_hash_instagram]) =
       [{site = "site1"; login_list = ["user3"]; password = "password1"};
        {site = "site3"; login_list = ["user9"]; password = "password1"};
        {site = "site1"; login_list = ["user4"]; password = "password2"};
        {site = "site2"; login_list = ["user5"; "user7"]; password = "password3"}]
  then true
  else false;;

test_find_login_with_password_clear();;
