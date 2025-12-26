module CLI = Minicli.CLI

let partial_cut_code = "\n\n\n\x1b\x6d\n\n\n"
let full_cut_code = "\n\n\n\x1b\x69\n\n\n"

let ocaml_img = open_in "ocaml-img-code"
let ocaml_img_code = try In_channel.input_all ocaml_img
with e ->
    close_in_noerr ocaml_img;
    raise e

let test_print = "
    \n\x1b\x61\x31
    CT-S651 OCaml Driver\n
    \n\x1b\x61\x31
    Test strip\n
    \x1b\x61\x30\n
    \x1b\x21\x08
    aAbBcCdDeEfFgGhHiIjJkKlLmMnNoOpPqQrRsStTuUvVwWxXyYzZ
    \x1b\x21\x00
    \x1b\x21\x10
    aAbBcCdDeEfFgGhHiIjJkKlLmMnNoOpPqQrRsStTuUvVwWxXyYzZ
    \x1b\x21\x00
    \x1b\x21\x20
    aAbBcCdDeEfFgGhHiIjJkKlLmMnNoOpPqQrRsStTuUvVwWxXyYzZ
    \x1b\x21\x00
    \x1b\x21\x80
    aAbBcCdDeEfFgGhHiIjJkKlLmMnNoOpPqQrRsStTuUvVwWxXyYzZ
    \x1b\x21\x00
    \x1b\x21\x01
    aAbBcCdDeEfFgGhHiIjJkKlLmMnNoOpPqQrRsStTuUvVwWxXyYzZ
    \x1b\x21\x00
" ^ ocaml_img_code ^ partial_cut_code


let pattern_test_print = "
    \n\x1D\x28\x41\x02\x00\x00\x03
" ^ ocaml_img_code ^ partial_cut_code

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
        -n -c -C --test";
        exit 1);
    let text = CLI.get_string ["-t"; "--text"] args in
    let output_filename_opt = CLI.get_string_opt ["-o"; "--output"] args in
    let newline = CLI.get_set_bool ["-n"] args in
    let partial_cut = CLI.get_set_bool ["-c"] args in
    let full_cut = CLI.get_set_bool ["-C"] args in
    let test = CLI.get_set_bool ["--test"] args in
    let pattern_test = CLI.get_set_bool ["--pattern-test"] args in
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
        if test then
            Printf.fprintf output_file "%s" (test_print)
        else if pattern_test then
            Printf.fprintf output_file "%s" (pattern_test_print)
        else
            Printf.fprintf output_file "%s" (text ^ !escapes);
    close_out output_file;
