(* Basile Dufrene; Stephane Castan *)

#use "partie1.ml" ;;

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

