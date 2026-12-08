namespace LeanLS

inductive ThemeChoice where
  | auto | dark | light | highContrast | terminal
  deriving BEq, Inhabited

structure RGB where
  r : UInt8
  g : UInt8
  b : UInt8
  deriving Inhabited, BEq

namespace RGB

private def component (s : String) : Option UInt8 := do
  guard (0 < s.length && s.length ≤ 4)
  let n ← s.toList.foldlM (fun acc c => do
    let digit ← if '0' ≤ c && c ≤ '9' then some (c.toNat - '0'.toNat)
      else if 'a' ≤ c.toLower && c.toLower ≤ 'f' then some (10 + c.toLower.toNat - 'a'.toNat) else none
    return acc * 16 + digit) 0
  let scale := 16 ^ s.length - 1
  return ((255 * n + scale / 2) / scale).toUInt8

/-- X11 rgb: components each have 1–4 hex digits. The alternative # notation uses equal component widths. -/
def ofReport (value : String) : Option RGB := do
  if let some fields := value.dropPrefix? "rgb:" then
    let [r, g, b] := fields.toString.splitOn "/" | none
    return ⟨← component r, ← component g, ← component b⟩
  let digits ← value.dropPrefix? "#"
  let n := digits.toString.length
  guard (n % 3 == 0)
  let k := n / 3
  return ⟨← component (digits.take k).toString, ← component ((digits.drop k).take k).toString,
    ← component (digits.drop (2 * k)).toString⟩

/-- Conventional ANSI slots, followed by the xterm 6×6×6 cube and grayscale ramp. -/
def ofIndex (index : UInt8) : RGB := Id.run do
  let n := index.toNat
  if n < 16 then
    let base : Array RGB := #[
      ⟨0, 0, 0⟩, ⟨128, 0, 0⟩, ⟨0, 128, 0⟩, ⟨128, 128, 0⟩,
      ⟨0, 0, 128⟩, ⟨128, 0, 128⟩, ⟨0, 128, 128⟩, ⟨192, 192, 192⟩,
      ⟨128, 128, 128⟩, ⟨255, 0, 0⟩, ⟨0, 255, 0⟩, ⟨255, 255, 0⟩,
      ⟨0, 0, 255⟩, ⟨255, 0, 255⟩, ⟨0, 255, 255⟩, ⟨255, 255, 255⟩
    ]
    return base[n]!
  if n ≥ 232 then
    let v := (8 + 10 * (n - 232)).toUInt8
    return ⟨v, v, v⟩
  let level := fun k => if k == 0 then 0 else (55 + 40 * k).toUInt8
  let c := n - 16
  return ⟨level (c / 36), level (c / 6 % 6), level (c % 6)⟩

def ofColorFGBG (value : String) : Option RGB := do
  let fields := value.splitOn ";"
  guard (fields.length ≥ 2)
  let n ← (← fields.getLast?).trimAscii.toString.toNat?
  guard (n < 256)
  return ofIndex n.toUInt8

private def linear (channel : UInt8) : Float :=
  let v := channel.toFloat / 255
  if v ≤ 0.04045 then v / 12.92 else ((v + 0.055) / 1.055) ^ (2.4 : Float)

def luminance (color : RGB) : Float := 0.2126 * linear color.r + 0.7152 * linear color.g + 0.0722 * linear color.b

end RGB

/-- A named accent owns its basic-terminal SGR and its preferred dark- and light-background indices. -/
structure Swatch where
  basic : String
  dark : UInt8
  light : UInt8

namespace Swatch

def muted : Swatch := ⟨"2", 246, 241⟩
def ignored : Swatch := ⟨"2;90", 244, 242⟩
def blue : Swatch := ⟨"34", 75, 25⟩
def sky : Swatch := ⟨"36", 117, 24⟩
def teal : Swatch := ⟨"36", 80, 23⟩
def green : Swatch := ⟨"32", 114, 28⟩
def mint : Swatch := ⟨"32", 121, 29⟩
def gold : Swatch := ⟨"33", 222, 94⟩
def amber : Swatch := ⟨"33", 215, 130⟩
def orange : Swatch := ⟨"33", 209, 166⟩
def red : Swatch := ⟨"31", 203, 124⟩
def violet : Swatch := ⟨"35", 141, 91⟩
def pink : Swatch := ⟨"35", 211, 125⟩

end Swatch

inductive Face where
  | plain | strong
  | ink (swatch : Swatch) | bold (swatch : Swatch) | badge (swatch : Swatch)
  | dircolors (parameters : String)
  deriving Inhabited

def Face.muted := Face.ink .muted
def Face.ignored := Face.ink .ignored

private structure Oklab where
  l : Float
  a : Float
  b : Float
  deriving Inhabited

/-- Linear sRGB to Oklab, using the D65 matrices at https://bottosson.github.io/posts/oklab/. -/
private def Oklab.ofRGB (rgb : RGB) : Oklab :=
  let r := RGB.linear rgb.r
  let g := RGB.linear rgb.g
  let b := RGB.linear rgb.b
  let l := (0.4122214708 * r + 0.5363325363 * g + 0.0514459929 * b).cbrt
  let m := (0.2119034982 * r + 0.6806995451 * g + 0.1073969566 * b).cbrt
  let s := (0.0883024619 * r + 0.2817188376 * g + 0.6299787005 * b).cbrt
  ⟨0.2104542553 * l + 0.7936177850 * m - 0.0040720468 * s,
   1.9779984951 * l - 2.4285922050 * m + 0.4505937099 * s,
   0.0259040371 * l + 0.7827717662 * m - 0.8086757660 * s⟩

private def distanceSquared (x y : Oklab) : Float :=
  let square := fun (d : Float) => d * d
  square (x.l - y.l) + square (x.a - y.a) + square (x.b - y.b)

private structure Sample where
  index : UInt8
  lab : Oklab
  hue : Option (Float × Float)
  luminance : Float
  deriving Inhabited

private def samples : Array Sample := (Array.range 256).map fun i =>
  let index := i.toUInt8
  let rgb := RGB.ofIndex index
  let lab := Oklab.ofRGB rgb
  let chroma := (lab.a * lab.a + lab.b * lab.b).sqrt
  let hue := if rgb.r == rgb.g && rgb.g == rgb.b then none else some (lab.a / chroma, lab.b / chroma)
  ⟨index, lab, hue, rgb.luminance⟩

/-- Prefer the same hue family (within 30° in Oklab). Grays have no hue and stay together. -/
private def relatedHues (x y : Sample) : Bool :=
  match x.hue, y.hue with
  | some (a, b), some (c, d) => a * c + b * d ≥ 0.8660254
  | none, none => true
  | _, _ => false

private def contrast (a b : Float) := (max a b + 0.05) / (min a b + 0.05)

private def darkInk (background : Float) : Bool := contrast 0 background ≥ contrast 1 background

/-- Restrict to readable indices on the chosen side of the background. Keep neutral accents on the gray ramp. -/
private def corrected (background goal : Float) (lightBackground : Bool) : UInt8 → UInt8 := Id.run do
  let extreme : UInt8 := if lightBackground then 16 else 231
  let readable := fun (s : Sample) => s.index ≥ 16 &&
    (if lightBackground then s.luminance < background else s.luminance > background) &&
    contrast s.luminance background ≥ goal
  let eligible := samples.filter readable
  if eligible.isEmpty then return fun _ => extreme
  let table := samples.map fun s => Id.run do
    if readable s then return s.index
    let family := eligible.filter (relatedHues s)
    let candidates := if family.isEmpty then eligible else family
    let best := candidates.foldl (fun (best : Option (Float × UInt8)) c =>
      let d := distanceSquared c.lab s.lab
      if best.all (d < ·.1) then some (d, c.index) else best) none
    return (best.map Prod.snd).getD extreme
  return fun index => table[index.toNat]!

inductive ColorScheme where
  | off | basic
  | indexed (resolve : Swatch → UInt8)
  deriving Inhabited

def ColorScheme.enabled : ColorScheme → Bool
  | .off => false
  | _ => true

def ColorScheme.forBackground (choice : ThemeChoice) (reported : Option RGB) : ColorScheme := Id.run do
  if choice == .terminal then return .basic
  let dark : RGB := ⟨24, 26, 32⟩
  let light : RGB := ⟨250, 248, 245⟩
  let bg := match choice with
    | .dark => dark
    | .light => light
    | _ => reported.getD dark
  let lightBackground := darkInk bg.luminance
  let adjust := corrected bg.luminance (if choice == .highContrast then 7 else 4.5) lightBackground
  return .indexed fun swatch => adjust (if lightBackground then swatch.light else swatch.dark)

def ColorScheme.sgr (colors : ColorScheme) (face : Face) : String := Id.run do
  if !colors.enabled then return ""
  match face with
  | .plain => return ""
  | .strong => return "1"
  | .dircolors parameters => return parameters
  | .ink swatch | .bold swatch | .badge swatch =>
    let bold := if face matches .bold _ then "1;" else ""
    let badge := face matches .badge _
    if let .indexed resolve := colors then
      let index := resolve swatch
      if badge then
        let text := if darkInk (RGB.ofIndex index).luminance then 16 else 231
        return s!"38;5;{text};48;5;{index}"
      return s!"{bold}38;5;{index}"
    return (if badge then "7;" else bold) ++ swatch.basic

end LeanLS
