module CLI = Minicli.CLI

let partial_cut_code = "\n\n\n\x1b\x6d\n\n\n"
let full_cut_code = "\n\n\n\x1b\x69\n\n\n"

let match_substring str substr =
    Str.string_match (Str.regexp substr) str 0

let rec search_lp file_descriptors =
    let file_descriptors = Array.to_list file_descriptors in
    match file_descriptors with
    | [] -> ""
    | x :: xs -> if match_substring x "lp" then x
        else Array.of_list xs |> search_lp

let () =
    let argc, args = CLI.init () in
    if argc = 1 then
        (print_endline "Usage:\nct-s651 {-t|--text} <text> {-o|--output} <path> \
        -n -c -C";
        exit 1);
    let text = CLI.get_string ["-t"; "--text"] args in
    let output_filename_opt = CLI.get_string_opt ["-o"; "--output"] args in
    let newline = CLI.get_set_bool ["-n"] args in
    let partial_cut = CLI.get_set_bool ["-c"] args in
    let full_cut = CLI.get_set_bool ["-C"] args in
    CLI.finalize ();

    let output_filename =
        match output_filename_opt with
        | None -> "/dev/usb/" ^ (Sys.readdir "/dev/usb" |> search_lp)
        | Some filename -> filename
    in

    let output_file = open_out output_filename in
        let escapes = ref "" in
        if newline then escapes := !escapes ^ "\n";
        if partial_cut then escapes := !escapes ^ partial_cut_code else
        if full_cut then escapes := !escapes ^ full_cut_code;
        Printf.fprintf output_file "%s" (text ^ !escapes);
    close_out output_file;
