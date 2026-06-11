open TokenTypes

let preprocess_input input =
  (* Replace spaces within strings with a placeholder character *)
  let input = Str.global_substitute (Str.regexp "\"[^\"]*\"") (fun s -> Str.global_replace (Str.regexp " ") "\x01" (Str.matched_string s)) input in
 
  (*makes sure parenthesis have a single space between them and other tokens*)
  let input = Str.global_replace (Str.regexp_string "(") " ( " input in
  let input = Str.global_replace (Str.regexp_string ")") " ) " input in


  (*add spaces around special characters that share a character with another token*)
  let input = Str.global_substitute (Str.regexp "\\([^>]\\)-\\([^>]\\)") (fun s -> Str.matched_group 1 s ^ " - " ^ Str.matched_group 2 s) input in
  let input = Str.global_substitute (Str.regexp "\\([^<>]\\)=\\([^<>]\\)") (fun s -> Str.matched_group 1 s ^ " = " ^ Str.matched_group 2 s) input in
  let input = Str.global_substitute (Str.regexp "(?<!<)(?<!<>)(?<!<=)>(?!<=|>)") (fun s -> Str.matched_group 1 s ^ " > " ^ Str.matched_group 2 s) input in
  let input = Str.global_substitute (Str.regexp "(?<!<)(?<!<>)(?<!<=)<(?!<=|>)") (fun s -> Str.matched_group 1 s ^ " < " ^ Str.matched_group 2 s) input in
 
  (*add spaces around operators*)
  let input = Str.global_replace (Str.regexp_string "<>") " <> " input in
  let input = Str.global_replace (Str.regexp_string ">=") " >= " input in
  let input = Str.global_replace (Str.regexp_string "<=") " <= " input in
  let input = Str.global_replace (Str.regexp_string "->") " -> " input in
  let input = Str.global_replace (Str.regexp_string "||") " || " input in
  let input = Str.global_replace (Str.regexp_string "&&") " && " input in
  let input = Str.global_replace (Str.regexp_string ";;") " ;; " input in
  let input = Str.global_replace (Str.regexp_string "+") " + " input in
  let input = Str.global_replace (Str.regexp_string "*") " * " input in
  let input = Str.global_replace (Str.regexp_string "/") " / " input in
  let input = Str.global_replace (Str.regexp_string "^") " ^ " input in
  

  (*makes sure all operators only have a single space between them and other tokens*)
  let input = Str.global_replace (Str.regexp "[ \t\n]+") " " input in
  (*removes extra spaces from beginning and end of input*)
  String.trim input

let concat_and_print_strings str_list =
  let concatenated_string = String.concat " " str_list in
  print_endline concatenated_string

  
let tokenize (input: string) : token list =
  (*get rid of extra spaces from input*)
  let input = preprocess_input input in
  (*split string into list of strings*)
  let words = String.split_on_char ' ' input in
  
  (*converts string to token*)
  let to_token (s: string) : token =
    match s with
    | ")" -> Tok_RParen 
    | "(" -> Tok_LParen
    | "=" -> Tok_Equal
    | "<>" -> Tok_NotEqual
    | ">" -> Tok_Greater
    | "<" -> Tok_Less
    | ">=" -> Tok_GreaterEqual
    | "<=" -> Tok_LessEqual
    | "||" -> Tok_Or
    | "&&" -> Tok_And
    | "not" -> Tok_Not
    | "if" -> Tok_If
    | "then" -> Tok_Then
    | "else" -> Tok_Else
    | "+" -> Tok_Add
    | "-" -> Tok_Sub
    | "*" -> Tok_Mult
    | "/" -> Tok_Div
    | "^" -> Tok_Concat
    | "let" -> Tok_Let
    | "rec" -> Tok_Rec
    | "in" -> Tok_In
    | "def" -> Tok_Def
    | "fun" -> Tok_Fun
    | "->" -> Tok_Arrow
    | ";;" -> Tok_DoubleSemi
    | _ ->
      try Tok_Int (int_of_string s) with
      | Failure _ ->
        try Tok_Bool (bool_of_string s) with
        | Invalid_argument _ ->
          if String.length s > 1 && s.[0] = '"' && s.[String.length s - 1] = '"'
          then Tok_String (String.sub s 1 (String.length s - 2) |> Str.global_replace (Str.regexp "\x01") " ")
          else if Str.string_match (Str.regexp "^[a-zA-Z_][a-zA-Z0-9_]*$") s 0
          then Tok_ID s
          else
            let msg = Printf.sprintf "Invalid input: %s" s in
            raise (InvalidInputException msg)
    
  in
  List.map to_token words