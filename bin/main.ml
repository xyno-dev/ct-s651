let text = ref ""
let output_filename = ref ""
let newline = ref false
let partial_cut = ref false
let full_cut = ref false

let partial_cut_code = "\n\n\n\x1b\x6d\n\n\n"
let full_cut_code = "\n\n\n\x1b\x69\n\n\n"

let speclist =
    [
        ("-o", Arg.Set_string output_filename, "File to output to" );
        ("-n", Arg.Set newline, "Whether to append a newline or not");
        ("-c", Arg.Set partial_cut, "Whether to make a partial cut or not");
        ("-C", Arg.Set full_cut, "Whether to make a full cut or not");
    ]

let match_substring str substr =
    Str.string_match (Str.regexp substr) str 0

let rec search_lp file_descriptors =
    let file_descriptors = Array.to_list file_descriptors in
    match file_descriptors with
    | [] -> ""
    | x :: xs -> if match_substring x "lp" then x
        else Array.of_list xs |> search_lp

let () =
    output_filename := "/dev/usb/" ^ (Sys.readdir "/dev/usb" |> search_lp);
    Arg.parse speclist (fun inp_text -> text := inp_text) "";
    let output_file = open_out !output_filename in
        let escapes = ref "" in
        if !newline then escapes := !escapes ^ "\n";
        if !partial_cut then escapes := !escapes ^ partial_cut_code else
        if !full_cut then escapes := !escapes ^ full_cut_code;
        Printf.fprintf output_file "%s" (!text ^ !escapes);
    close_out output_file;
