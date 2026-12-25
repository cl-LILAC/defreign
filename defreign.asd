(asdf:defsystem "defreign"
  :description "DEFREIGN: Romance of the Three Kingdoms meets Civilization II in true-PS1 3D"
  :depends-on ("defreign/core" "defreign/render"))

(asdf:defsystem "defreign/core"
  :description "Deterministic headless 48x32 WeGo grand strategy, dual tech trees, governors, and prep-only auto-battler"
  :serial t
  :components ((:file "src/data")
               (:file "src/doctrines")
               (:file "src/world")
               (:file "src/battle")
               (:file "src/sim")))

(asdf:defsystem "defreign/render"
  :description "True-PS1 3D software rasterizer and Ink/Jade/Lacquer low-poly diorama, arena, and officer bust builders"
  :depends-on ("defreign/core")
  :serial t
  :components ((:file "src/raster")
               (:file "src/scene")
               (:file "src/harness")))

(asdf:defsystem "defreign/generix"
  :description "Generix desktop window, GLisp GPU 3D backend, readable mid-retro HUD, and evdev gamepad client"
  :depends-on ("defreign/core" "defreign/render" "generix/base")
  :serial t
  :components ((:file "src/gpu")
               (:file "client/audio")
               (:file "client/pad")
               (:file "client/window")))
