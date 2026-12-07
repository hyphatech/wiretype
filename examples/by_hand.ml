module J = Wiretype

let show name = function
  | Ok s -> Printf.printf "%s: %s\n" name s
  | Error (u : J.Unwritable.t) ->
      Printf.printf "%s: %s\n" name (J.Unwritable.to_string u)

let read name description text =
  match J.Json.decode description text with
  | Ok _ -> Printf.printf "%s: read\n" name
  | Error problems ->
      Printf.printf "%s: %s\n" name (J.Problem.list_to_string problems)

let () =
  show "line"
    (J.Json.encode Line_by_hand.line_shape
       { sku = "A1"; quantity = 2; note = None });
  show "size" (J.Json.encode Size.size_shape Medium);
  show "tags" (J.Json.encode Collections.tags [ "tea"; "green" ]);
  show "point" (J.Json.encode Collections.point (1.5, -2.));
  show "scores" (J.Json.encode Collections.scores [ ("ada", 3); ("alan", 2) ]);
  show "parent" (J.Json.encode Collections.parent None);
  show "figure" (J.Json.encode Figure.figure_shape (Circle 2.));
  show "id" (J.Json.encode Flexible_id.id_shape 7);
  show "order number" (J.Json.encode Order_number.order_number_shape 42);
  show "comment"
    (J.Json.encode Comment.comment_shape
       { text = "First"; replies = [ { text = "Second"; replies = [] } ] });
  read "figure" Figure.figure_shape {|{"side": 3, "type": "square"}|};
  read "figure" Figure.figure_shape {|{"type": "hexagon"}|};
  read "id" Flexible_id.id_shape {|"7"|};
  read "id" Flexible_id.id_shape {|"seven"|};
  read "order number" Order_number.order_number_shape {|"ord_x"|}
