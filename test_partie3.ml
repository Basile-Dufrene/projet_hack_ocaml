(* Basile Dufrene; Stephane Castan *)
  
#use "partie3.ml" ;;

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

