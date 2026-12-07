open Printf

let day1 () = 
    let f = Sys.argv.(1) in
    let most_common = bool_of_string Sys.argv.(2) in

    let unique = Hashtbl.create 100 in

    let () = List.iter (fun (elem : string) ->
        let num = int_of_string elem in
        match Hashtbl.find_opt unique num with
        | Some n -> Hashtbl.replace unique num (n + 1)
        | None -> Hashtbl.add unique num 1
    ) (Shared.read_lines f) in

    let sorted = Hashtbl.fold (fun value cnt acc -> (value, cnt) :: acc) unique []
        |> List.sort (fun (_,a) (_,b) -> 
            if most_common then compare b a else compare a b
        ) in

        List.take 3 sorted        (* take first 3 elements in list*)
        |> List.map fst           (* apply fst to all list values, breaks sorted tuples into just sorted cnts *)
        |> List.fold_left ( * ) 1 (* folds by value * acc. ( * ) == (fun v acc -> v * acc)*)
        |> printf "Multipled %d\n"

let day2 () = 
    let f = Sys.argv.(1) in
    let is_sorted = bool_of_string Sys.argv.(2) in
    let s = Shared.read_all f in
    let seq = 
        if is_sorted then (
        String.to_seq s |> List.of_seq |> List.sort (fun a b ->

            let char_to_num c = 
            match c with
                | 'r' -> Some 0
                | 'o' -> Some 5
                | 'y' -> Some 4
                | 'g' -> Some 3
                | 'b' -> Some 2
                | 'v' -> Some 1
                | _ -> None
            in

            compare (char_to_num a) (char_to_num b)

        ) |> List.to_seq
        ) else (
            String.to_seq s
        ) in
    let cnt = Seq.fold_left (fun acc v ->

        let new_letter =
            match v with
            | 'r' -> Some 0
            | 'o' -> Some 1
            | 'y' -> Some 2
            | 'g' -> Some 3
            | 'b' -> Some 4
            | 'v' -> Some 5
            | _ -> None
        in

        match new_letter with
        | Some new_letter ->

            let curr_letter = acc mod 6 in

            let inc = 
            if curr_letter >= new_letter then (
                new_letter - curr_letter + 6
            ) else (
                new_letter - curr_letter
            ) in

            acc + inc

        | None -> acc

    ) 0 seq in

    printf "Cnt %d\n" cnt

let day3 () = 
    let f = Sys.argv.(1) in

    let coords = 
        Shared.read_lines f
        |> List.mapi (fun y line -> 
            String.to_seq line
            |> Seq.mapi (fun x ch -> if ch = '#' then Some x else None)
            |> Seq.filter_map Fun.id
            |> List.of_seq
        )
    in

    let cnt = ref 0 in
    List.iteri (fun y1 line ->
        List.iteri (fun x1i x1 ->
            List.filteri (fun i x -> i > x1i) line
            |> List.iteri (fun i x2 -> 

                match List.nth_opt coords (x2 - x1 + y1) with
                | Some y ->

                    let matches = List.fold_left (fun matches x ->
                        if x == x1 || x == x2 then matches + 1 else matches
                    ) 0 y
                    in

                    if matches == 2 then cnt := !cnt + 1;


                | None -> ()
            )
        ) line;

    ) coords;

    printf "cnt %d" !cnt
