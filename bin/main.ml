let f = Sys.argv.(1)
let most_common = bool_of_string Sys.argv.(2)

let read_lines (filepath : string) : string list = 
    In_channel.with_open_text filepath In_channel.input_lines

let unique = Hashtbl.create 100

let () = List.iter (fun (elem : string) ->
    let num = int_of_string elem in
    match Hashtbl.find_opt unique num with
    | Some n -> Hashtbl.replace unique num (n + 1)
    | None -> Hashtbl.add unique num 1
) (read_lines f)

let sorted = Hashtbl.fold (fun value cnt acc -> (value, cnt) :: acc) unique []
    |> List.sort (fun (_,a) (_,b) -> 
        if most_common then compare b a else compare a b
    )

let () = 
    List.take 3 sorted        (* take first 3 elements in list*)
    |> List.map fst           (* apply fst to all list values, breaks sorted tuples into just sorted cnts *)
    |> List.fold_left ( * ) 1 (* folds by value * acc. ( * ) == (fun v acc -> v * acc)*)
    |> Printf.printf "Multipled %d\n"
