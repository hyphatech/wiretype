type 'a page = { items : 'a list; next : string option } [@@deriving wiretype]

let products = page_shape Product.product_shape
