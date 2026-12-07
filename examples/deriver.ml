module J = Wiretype

let () =
  let ctx = J.Schema.create () in
  let walk name description =
    ignore (J.Schema.walk ctx Encode ~at:name description : J.Schema.t)
  in
  walk "product" Product.product_shape;
  walk "drawing" Drawing.drawing_shape;
  walk "answer" Answer.answer_shape;
  walk "person" Person.shape;
  walk "products" Page.products;
  walk "tree" Tree.tree_shape;
  walk "event" Event.event_shape;
  print_string (J.Schema.Zod.components (J.Schema.components ctx))
