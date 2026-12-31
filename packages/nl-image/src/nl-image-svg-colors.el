;;; nl-image-svg-colors.el --- CSS colour names  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The named colours of CSS, printed from the colour table of Pillow.

;;; Code:

(defconst nl-image-svg--colors
  '(
    ("aliceblue" . #xf0f8ffff) ("antiquewhite" . #xfaebd7ff) ("aqua" . #x00ffffff)
    ("aquamarine" . #x7fffd4ff) ("azure" . #xf0ffffff) ("beige" . #xf5f5dcff)
    ("bisque" . #xffe4c4ff) ("black" . #x000000ff) ("blanchedalmond" . #xffebcdff)
    ("blue" . #x0000ffff) ("blueviolet" . #x8a2be2ff) ("brown" . #xa52a2aff)
    ("burlywood" . #xdeb887ff) ("cadetblue" . #x5f9ea0ff) ("chartreuse" . #x7fff00ff)
    ("chocolate" . #xd2691eff) ("coral" . #xff7f50ff) ("cornflowerblue" . #x6495edff)
    ("cornsilk" . #xfff8dcff) ("crimson" . #xdc143cff) ("cyan" . #x00ffffff)
    ("darkblue" . #x00008bff) ("darkcyan" . #x008b8bff) ("darkgoldenrod" . #xb8860bff)
    ("darkgray" . #xa9a9a9ff) ("darkgreen" . #x006400ff) ("darkgrey" . #xa9a9a9ff)
    ("darkkhaki" . #xbdb76bff) ("darkmagenta" . #x8b008bff) ("darkolivegreen" . #x556b2fff)
    ("darkorange" . #xff8c00ff) ("darkorchid" . #x9932ccff) ("darkred" . #x8b0000ff)
    ("darksalmon" . #xe9967aff) ("darkseagreen" . #x8fbc8fff) ("darkslateblue" . #x483d8bff)
    ("darkslategray" . #x2f4f4fff) ("darkslategrey" . #x2f4f4fff) ("darkturquoise" . #x00ced1ff)
    ("darkviolet" . #x9400d3ff) ("deeppink" . #xff1493ff) ("deepskyblue" . #x00bfffff)
    ("dimgray" . #x696969ff) ("dimgrey" . #x696969ff) ("dodgerblue" . #x1e90ffff)
    ("firebrick" . #xb22222ff) ("floralwhite" . #xfffaf0ff) ("forestgreen" . #x228b22ff)
    ("fuchsia" . #xff00ffff) ("gainsboro" . #xdcdcdcff) ("ghostwhite" . #xf8f8ffff)
    ("gold" . #xffd700ff) ("goldenrod" . #xdaa520ff) ("gray" . #x808080ff)
    ("green" . #x008000ff) ("greenyellow" . #xadff2fff) ("grey" . #x808080ff)
    ("honeydew" . #xf0fff0ff) ("hotpink" . #xff69b4ff) ("indianred" . #xcd5c5cff)
    ("indigo" . #x4b0082ff) ("ivory" . #xfffff0ff) ("khaki" . #xf0e68cff)
    ("lavender" . #xe6e6faff) ("lavenderblush" . #xfff0f5ff) ("lawngreen" . #x7cfc00ff)
    ("lemonchiffon" . #xfffacdff) ("lightblue" . #xadd8e6ff) ("lightcoral" . #xf08080ff)
    ("lightcyan" . #xe0ffffff) ("lightgoldenrodyellow" . #xfafad2ff) ("lightgray" . #xd3d3d3ff)
    ("lightgreen" . #x90ee90ff) ("lightgrey" . #xd3d3d3ff) ("lightpink" . #xffb6c1ff)
    ("lightsalmon" . #xffa07aff) ("lightseagreen" . #x20b2aaff) ("lightskyblue" . #x87cefaff)
    ("lightslategray" . #x778899ff) ("lightslategrey" . #x778899ff) ("lightsteelblue" . #xb0c4deff)
    ("lightyellow" . #xffffe0ff) ("lime" . #x00ff00ff) ("limegreen" . #x32cd32ff)
    ("linen" . #xfaf0e6ff) ("magenta" . #xff00ffff) ("maroon" . #x800000ff)
    ("mediumaquamarine" . #x66cdaaff) ("mediumblue" . #x0000cdff) ("mediumorchid" . #xba55d3ff)
    ("mediumpurple" . #x9370dbff) ("mediumseagreen" . #x3cb371ff) ("mediumslateblue" . #x7b68eeff)
    ("mediumspringgreen" . #x00fa9aff) ("mediumturquoise" . #x48d1ccff) ("mediumvioletred" . #xc71585ff)
    ("midnightblue" . #x191970ff) ("mintcream" . #xf5fffaff) ("mistyrose" . #xffe4e1ff)
    ("moccasin" . #xffe4b5ff) ("navajowhite" . #xffdeadff) ("navy" . #x000080ff)
    ("oldlace" . #xfdf5e6ff) ("olive" . #x808000ff) ("olivedrab" . #x6b8e23ff)
    ("orange" . #xffa500ff) ("orangered" . #xff4500ff) ("orchid" . #xda70d6ff)
    ("palegoldenrod" . #xeee8aaff) ("palegreen" . #x98fb98ff) ("paleturquoise" . #xafeeeeff)
    ("palevioletred" . #xdb7093ff) ("papayawhip" . #xffefd5ff) ("peachpuff" . #xffdab9ff)
    ("peru" . #xcd853fff) ("pink" . #xffc0cbff) ("plum" . #xdda0ddff)
    ("powderblue" . #xb0e0e6ff) ("purple" . #x800080ff) ("rebeccapurple" . #x663399ff)
    ("red" . #xff0000ff) ("rosybrown" . #xbc8f8fff) ("royalblue" . #x4169e1ff)
    ("saddlebrown" . #x8b4513ff) ("salmon" . #xfa8072ff) ("sandybrown" . #xf4a460ff)
    ("seagreen" . #x2e8b57ff) ("seashell" . #xfff5eeff) ("sienna" . #xa0522dff)
    ("silver" . #xc0c0c0ff) ("skyblue" . #x87ceebff) ("slateblue" . #x6a5acdff)
    ("slategray" . #x708090ff) ("slategrey" . #x708090ff) ("snow" . #xfffafaff)
    ("springgreen" . #x00ff7fff) ("steelblue" . #x4682b4ff) ("tan" . #xd2b48cff)
    ("teal" . #x008080ff) ("thistle" . #xd8bfd8ff) ("tomato" . #xff6347ff)
    ("turquoise" . #x40e0d0ff) ("violet" . #xee82eeff) ("wheat" . #xf5deb3ff)
    ("white" . #xffffffff) ("whitesmoke" . #xf5f5f5ff) ("yellow" . #xffff00ff)
    ("yellowgreen" . #x9acd32ff))
  "Names and values #xRRGGBBAA of the CSS colours.")

(provide 'nl-image-svg-colors)
;;; nl-image-svg-colors.el ends here
