Each example as its page shows it run.

  $ ./quick_start.exe
  1:27: quantity: This must be at most 99. (too_large)
  1:40: note: This must be text, not a number. (unexpected_type)
  $ ./text.exe
  20 -> 20
  200 -> too_large: This must be at most 100.
  many -> unexpected_type: This must be a whole number.
  say "hi"
  $ ./schemas.exe
  {"$schema":"https://json-schema.org/draft/2020-12/schema","$ref":"#/$defs/Line","$defs":{"Line":{"description":"A line of an order.","type":"object","properties":{"sku":{"type":"string"},"quantity":{"type":"integer","minimum":1,"maximum":99,"description":"how many"},"note":{"type":"string","maxLength":200}},"required":["sku","quantity"]}}}
  /** A line of an order. */
  export const LineSchema = z.object({
    sku: z.string(),
    /** how many */
    quantity: z.int().check(z.gte(1), z.lte(99)),
    note: z.optional(z.string().check(z.maxLength(200))),
  });
  export type Line = z.infer<typeof LineSchema>;
  
  $ ./by_hand.exe
  line: {"sku":"A1","quantity":2}
  size: "medium"
  tags: ["tea","green"]
  point: [1.5,-2]
  scores: {"ada":3,"alan":2}
  parent: null
  figure: {"type":"circle","radius":2}
  id: 7
  order number: "ord_42"
  comment: {"text":"First","replies":[{"text":"Second","replies":[]}]}
  figure: read
  figure: 1:10: type: This must be one of "circle" or "square". (unknown_word)
  id: read
  id: 1:1: the document: This must be a whole number. (malformed)
  order number: 1:1: the document: This must be ord_ and its digits. (malformed)
  $ ./deriver.exe
  /** A product in the catalogue. */
  export const ProductSchema = z.object({
    /** given by the server */
    id: z.optional(z.uuid()),
    name: z.string().check(z.minLength(1), z.maxLength(80)),
    price: z.number().check(z.gt(0), z.multipleOf(0.01)),
    stock: z.optional(z.int().check(z.gte(0))),
    tags: z.optional(z.array(z.string()).check(z.maxLength(10))),
    color: z.optional(z.string()),
    /** @deprecated use [id] */
    code: z.string(),
  });
  export type Product = z.infer<typeof ProductSchema>;
  
  export const PointSchema = z.object({
    x: z.number(),
    y: z.number(),
  });
  export type Point = z.infer<typeof PointSchema>;
  
  /** Something drawn. */
  export const DrawingSchema = z.discriminatedUnion("kind", [
    z.object({
      kind: z.literal("dot"),
      x: z.number(),
      y: z.number(),
    }),
    z.object({
      kind: z.literal("line"),
      from: PointSchema,
      to: PointSchema,
    }),
    z.object({
      kind: z.literal("blank"),
    }),
  ]);
  export type Drawing = z.infer<typeof DrawingSchema>;
  
  export const PersonSchema = z.object({
    firstName: z.string(),
    lastName: z.string(),
    type: z.string(),
  });
  export type Person = z.infer<typeof PersonSchema>;
  
  export const TreeSchema = z.object({
    label: z.string(),
    get children() {
      return z.array(TreeSchema);
    },
  });
  export type Tree = z.infer<typeof TreeSchema>;
  
  export const EventSchema = z.object({
    at: z.iso.datetime({ offset: true }),
    lasted: z.iso.duration().check(z.regex(/^P(?:\d+W|(?=\d|T\d)(?:\d+D)?(?:T(?=\d)(?:\d+H)?(?:\d+M)?(?:\d+(?:[.,]\d+)?S)?)?)$/)),
    where: z.tuple([z.number(), z.number()]),
    scores: z.record(z.string(), z.int()).check(z.refine((o) => Object.keys(o).length <= 20)),
    extra: z.unknown(),
    state: z.enum(["draft", "published", "gone"]),
    total: z.number().check(z.gte(0)),
  });
  export type Event = z.infer<typeof EventSchema>;
  
  $ ./problems.exe
  body.items[1].count too_small
  body.items[1].sku required
  body.items[2].sku unexpected_type
  body.items[2].count required
  $ ./too_many.exe
  1:2: [0]: This must be a whole number, not true or false. (unexpected_type); 1:7: [1]: This must be a whole number, not true or false. (unexpected_type); the document: This has more problems than the 2 listed, and was read no further. (too_many_problems)
  $ ./strict.exe
  1:11: items: This must have at least 1 item. (too_few)
  1:15: items: This member is given more than once. (repeated_member)
  1:12: items[0]: This is not JSON: a value was expected at byte 11, and '}' was found. (syntax)
  1:12: items[0]: This is nested more than 2 deep. (too_deep)
  $ ./absent.exe
  id 0, note none
  id 0, note none
  id 0, note ring
  $ ./unknown_members.exe
  1:15: colour: This is not a member this object has. (unknown_member)
  $ ./any_json.exe
  count 2
  $ ./json_lines.exe
  1 started
  2:19: event: This is not JSON: a value was expected at byte 48, and the end of the line was found. (syntax)
  3 stopped
  {"at":4,"event":"restarted"}
  $ ./toml_document.exe
  kept to the byte: true
  # Where the server listens.
  [server]
  host = "127.0.0.1"  # every interface
  workers = 4
  $ ./toml_config.exe
  sonnet, 3 stages, 20 to spend
  2:10: stages: This must be at most 8. (too_large)
  model = "opus"
  stages = 2
  $ ./write.exe
  {"id":7,"email":"ada@example.com","balance":0.30000000000000004}
  $ ./refused.exe
  email: This must be at most 254 characters long. (out_of_bounds)
  the value: nan is no JSON number. (unspellable)
  the value: This text is not UTF-8. (not_utf8)
  the value: This value is read and never written. (read_only)
  $ ./to_value.exe
  [1,"one"]
  $ ./nullable_twice.exe
  Wiretype.nullable: integer or null writes null for a value of its own, so None and Some of it would both be written as null; tell them apart with a variant
  $ ./bounds.exe
  quantity 0: 1:1: the document: This must be at least 1. (too_small)
  quantity 1e1: read
  even     7: 1:1: the document: This must be a multiple of 2. (not_a_multiple)
  price    19.99: read
  price    19.999: 1:1: the document: This must be a multiple of 0.01. (not_a_multiple)
  ratio    1: 1:1: the document: This must be less than 1. (too_large)
  name     "café": read
  name     "cafés": 1:1: the document: This must be at most 4 characters long. (too_long)
  tags     ["a", "b", "c"]: 1:1: the document: This must have at most 2 items. (too_many)
  scores   {}: 1:1: the document: This must have at least 1 member. (too_few)
  $ ./no_value.exe
  Wiretype.int_bounded: min is 10 and max 1, which no integer meets
  $ ./kinds.exe
  instant   "2026-09-30T14:00:00.123456+02:00" -> "2026-09-30T12:00:00.123Z"
  date      "2026-09-30" -> "2026-09-30"
  duration  "PT1H30M" -> "PT1H30M"
  uuid      "0190F6E8-7E0B-7C55-8F1A-3C1D2B4A5E6F" -> "0190f6e8-7e0b-7c55-8f1a-3c1d2b4a5e6f"
  base64    "aGVsbG8=" -> "aGVsbG8="
  base64url "aGVsbG8" -> "aGVsbG8"
  uri       "https://example.com/a?b=c" -> "https://example.com/a?b=c"
  uri       "https://example.com:99999/": 1:1: the document: This must be a URI with its scheme, like https://example.com/path. (malformed)
  ipv4      "192.168.0.1" -> "192.168.0.1"
  ipv4      "192.168.0.01": 1:1: the document: This must be an IPv4 address, like 192.0.2.1. (malformed)
  ipv6      "FE80::1" -> "FE80::1"
  $ ./booking.exe
  {"starts":"2026-09-30T12:00:00.000Z","lasts":"P7D","guest":"0190f6e8-7e0b-7c55-8f1a-3c1d2b4a5e6f"}
  $ ./user_schemas.exe
  UserInput: {"description":"A user of the shop.","type":"object","properties":{"email":{"type":"string"},"password":{"type":"string"},"nickname":{"anyOf":[{"type":"string"},{"type":"null"}]}},"required":["email"]}
  User: {"description":"A user of the shop.","type":"object","properties":{"id":{"type":"integer"},"email":{"type":"string"},"nickname":{"type":"string"}},"required":["email"]}
  {"$schema":"https://json-schema.org/draft/2020-12/schema","$ref":"#/$defs/UserInput","$defs":{"UserInput":{"description":"A user of the shop.","type":"object","properties":{"email":{"type":"string"},"password":{"type":"string"},"nickname":{"anyOf":[{"type":"string"},{"type":"null"}]}},"required":["email"]},"User":{"description":"A user of the shop.","type":"object","properties":{"id":{"type":"integer"},"email":{"type":"string"},"nickname":{"type":"string"}},"required":["email"]}}}
  {"$ref":"#/components/schemas/User"}
  $ ./loose.exe
  second: Two different descriptions share the kind that names Item. (kind_shared)
  big: a bound past 2^53, which a double holds only roughly
  extra: any JSON (Wiretype.Value.shape), which says nothing of its shape
  $ ./zod.exe
  import * as z from "zod/mini";
  
  export const PointSchema = z.object({
    x: z.number(),
    y: z.number(),
  });
  export type Point = z.infer<typeof PointSchema>;
  
  /** Something drawn. */
  export const DrawingSchema = z.discriminatedUnion("type", [
    z.object({
      type: z.literal("dot"),
      x: z.number(),
      y: z.number(),
    }),
    z.object({
      type: z.literal("line"),
      from: PointSchema,
      to: PointSchema,
    }),
  ]);
  export type Drawing = z.infer<typeof DrawingSchema>;
  
  /** A note on a drawing. */
  export const NoteInputSchema = z.object({
    text: z.string().check(z.maxLength(500)),
    drawing: DrawingSchema,
    hidden: z.optional(z.nullable(z.boolean())),
  });
  export type NoteInput = z.infer<typeof NoteInputSchema>;
  
  /** A note on a drawing. */
  export const NoteSchema = z.object({
    id: z.optional(z.int()),
    text: z.string().check(z.maxLength(500)),
    drawing: DrawingSchema,
    hidden: z.optional(z.boolean()),
  });
  export type Note = z.infer<typeof NoteSchema>;
  
  $ ./melange.exe > /dev/null
  $ ./walk.exe
  id: uuid
  placed: instant
  lines: a map of an integer
  size: one of small, large
  gift: text, or null
