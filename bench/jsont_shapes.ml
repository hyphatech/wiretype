(* The documents' types described for jsont, as its user writes them: a map
   of each member, with how it is read and how it is written. *)

module D = Documents

let rating =
  Jsont.Object.map (fun score count : D.rating -> { score; count })
  |> Jsont.Object.mem "score" Jsont.int ~enc:(fun (r : D.rating) -> r.score)
  |> Jsont.Object.mem "count" Jsont.int ~enc:(fun (r : D.rating) -> r.count)
  |> Jsont.Object.finish

let priced =
  Jsont.Object.map
    (fun id name category price quantity active tags rating total : D.priced ->
      { id; name; category; price; quantity; active; tags; rating; total })
  |> Jsont.Object.mem "id" Jsont.int ~enc:(fun (p : D.priced) -> p.id)
  |> Jsont.Object.mem "name" Jsont.string ~enc:(fun (p : D.priced) -> p.name)
  |> Jsont.Object.mem "category" Jsont.string ~enc:(fun (p : D.priced) ->
      p.category)
  |> Jsont.Object.mem "price" Jsont.int ~enc:(fun (p : D.priced) -> p.price)
  |> Jsont.Object.mem "quantity" Jsont.int ~enc:(fun (p : D.priced) ->
      p.quantity)
  |> Jsont.Object.mem "active" Jsont.bool ~enc:(fun (p : D.priced) -> p.active)
  |> Jsont.Object.mem "tags" (Jsont.list Jsont.string)
       ~enc:(fun (p : D.priced) -> p.tags)
  |> Jsont.Object.mem "rating" rating ~enc:(fun (p : D.priced) -> p.rating)
  |> Jsont.Object.mem "total" Jsont.int ~enc:(fun (p : D.priced) -> p.total)
  |> Jsont.Object.finish

let answer =
  Jsont.Object.map (fun items count : D.answer -> { items; count })
  |> Jsont.Object.mem "items" (Jsont.list priced) ~enc:(fun (a : D.answer) ->
      a.items)
  |> Jsont.Object.mem "count" Jsont.int ~enc:(fun (a : D.answer) -> a.count)
  |> Jsont.Object.finish

let user =
  Jsont.Object.map
    (fun
      id screen_name name description followers_count verified url : D.user ->
      { id; screen_name; name; description; followers_count; verified; url })
  |> Jsont.Object.mem "id" Jsont.int ~enc:(fun (u : D.user) -> u.id)
  |> Jsont.Object.mem "screen_name" Jsont.string ~enc:(fun (u : D.user) ->
      u.screen_name)
  |> Jsont.Object.mem "name" Jsont.string ~enc:(fun (u : D.user) -> u.name)
  |> Jsont.Object.mem "description" Jsont.string ~enc:(fun (u : D.user) ->
      u.description)
  |> Jsont.Object.mem "followers_count" Jsont.int ~enc:(fun (u : D.user) ->
      u.followers_count)
  |> Jsont.Object.mem "verified" Jsont.bool ~enc:(fun (u : D.user) ->
      u.verified)
  |> Jsont.Object.opt_mem "url" Jsont.string ~enc:(fun (u : D.user) -> u.url)
  |> Jsont.Object.finish

let hashtag =
  Jsont.Object.map (fun text indices : D.hashtag -> { text; indices })
  |> Jsont.Object.mem "text" Jsont.string ~enc:(fun (h : D.hashtag) -> h.text)
  |> Jsont.Object.mem "indices" (Jsont.list Jsont.int)
       ~enc:(fun (h : D.hashtag) -> h.indices)
  |> Jsont.Object.finish

let status =
  Jsont.Object.map
    (fun
      id
      created_at
      text
      user
      hashtags
      retweet_count
      favorited
      in_reply_to_status_id
      lang
      :
      D.status
    ->
      {
        id;
        created_at;
        text;
        user;
        hashtags;
        retweet_count;
        favorited;
        in_reply_to_status_id;
        lang;
      })
  |> Jsont.Object.mem "id" Jsont.int ~enc:(fun (s : D.status) -> s.id)
  |> Jsont.Object.mem "created_at" Jsont.string ~enc:(fun (s : D.status) ->
      s.created_at)
  |> Jsont.Object.mem "text" Jsont.string ~enc:(fun (s : D.status) -> s.text)
  |> Jsont.Object.mem "user" user ~enc:(fun (s : D.status) -> s.user)
  |> Jsont.Object.mem "hashtags" (Jsont.list hashtag)
       ~enc:(fun (s : D.status) -> s.hashtags)
  |> Jsont.Object.mem "retweet_count" Jsont.int ~enc:(fun (s : D.status) ->
      s.retweet_count)
  |> Jsont.Object.mem "favorited" Jsont.bool ~enc:(fun (s : D.status) ->
      s.favorited)
  |> Jsont.Object.opt_mem "in_reply_to_status_id" Jsont.int
       ~enc:(fun (s : D.status) -> s.in_reply_to_status_id)
  |> Jsont.Object.mem "lang" Jsont.string ~enc:(fun (s : D.status) -> s.lang)
  |> Jsont.Object.finish

let timeline =
  Jsont.Object.map (fun statuses count : D.timeline -> { statuses; count })
  |> Jsont.Object.mem "statuses" (Jsont.list status)
       ~enc:(fun (t : D.timeline) -> t.statuses)
  |> Jsont.Object.mem "count" Jsont.int ~enc:(fun (t : D.timeline) -> t.count)
  |> Jsont.Object.finish

let geometry =
  Jsont.Object.map (fun type_ coordinates : D.geometry ->
      { type_; coordinates })
  |> Jsont.Object.mem "type" Jsont.string ~enc:(fun (g : D.geometry) -> g.type_)
  |> Jsont.Object.mem "coordinates"
       Jsont.(list (list (list number)))
       ~enc:(fun (g : D.geometry) -> g.coordinates)
  |> Jsont.Object.finish

let properties =
  Jsont.Object.map (fun name : D.properties -> { name })
  |> Jsont.Object.mem "name" Jsont.string ~enc:(fun (p : D.properties) ->
      p.name)
  |> Jsont.Object.finish

let feature =
  Jsont.Object.map (fun type_ properties geometry : D.feature ->
      { type_; properties; geometry })
  |> Jsont.Object.mem "type" Jsont.string ~enc:(fun (f : D.feature) -> f.type_)
  |> Jsont.Object.mem "properties" properties ~enc:(fun (f : D.feature) ->
      f.properties)
  |> Jsont.Object.mem "geometry" geometry ~enc:(fun (f : D.feature) ->
      f.geometry)
  |> Jsont.Object.finish

let geo =
  Jsont.Object.map (fun type_ features : D.geo -> { type_; features })
  |> Jsont.Object.mem "type" Jsont.string ~enc:(fun (g : D.geo) -> g.type_)
  |> Jsont.Object.mem "features" (Jsont.list feature) ~enc:(fun (g : D.geo) ->
      g.features)
  |> Jsont.Object.finish
