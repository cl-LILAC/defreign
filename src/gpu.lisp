;;;; GLisp EGL GPU 3D backend for DEFREIGN.
;;;; Uses GLES 3.10 VAO meshes + custom Ink, Jade & Lacquer vertex/fragment shaders
;;;; (procedural 64x64 mineral/stone/wheat/water/ice/cloth textures, celadon valley fog,
;;;; and 4x4 Bayer ordered 15-bit dithering) onto persistent 800x450 / 160x176 FBOs.
(defpackage :defreign.gpu
  (:use :cl)
  (:local-nicknames (:r :defreign.raster))
  (:export
   :gpu-ctx :gpu-available-p :make-gpu-ctx* :destroy-gpu-ctx
   :gpu-render-surface-to-sap :gpu-last-error))
(in-package :defreign.gpu)

(defparameter *gpu-last-error* nil)
(defun gpu-last-error () *gpu-last-error*)

(defun egl-fn (name)
  (let ((pkg (find-package :glisp.egl)))
    (and pkg (let ((sym (find-symbol name pkg))) (and sym (fboundp sym) sym)))))

(defun gpu-available-p ()
  (let ((avail (egl-fn "EGL-AVAILABLE-P"))
        (inst  (egl-fn "EGL-INSTANCING-P")))
    (and avail inst (funcall avail) (funcall inst))))

(defparameter *vert-glsl*
"#version 310 es
precision highp float;
layout(location = 0) in vec4 a_pos; // ndc_x, ndc_y, depth, fog
layout(location = 1) in vec4 a_col; // r, g, b, alpha
layout(location = 2) in vec4 a_uv;  // u (0..64), v (0..64), tex_id, mode

out vec4 v_col;
out vec4 v_uv;
out float v_fog;

void main() {
  // Flip Y because FBO readback writes row 0 at bottom while Generix canvas is top-down
  gl_Position = vec4(a_pos.x, -a_pos.y, 0.0, 1.0);
  v_col = a_col;
  v_uv = a_uv;
  v_fog = clamp(a_pos.w, 0.0, 1.0);
}
")

(defparameter *frag-glsl*
"#version 310 es
precision highp float;
uniform float u_time;
uniform float u_fog_r;
uniform float u_fog_g;
uniform float u_fog_b;

in vec4 v_col;
in vec4 v_uv;
in float v_fog;
out vec4 fragColor;

float hash21(vec2 p) {
  p = fract(p * vec2(123.34, 456.21));
  p += dot(p, p + 45.32);
  return fract(p.x * p.y);
}

float bayer4(ivec2 p) {
  int idx = (p.x & 3) + ((p.y & 3) << 2);
  const float m[16] = float[16](
     0.0,  8.0,  2.0, 10.0,
    12.0,  4.0, 14.0,  6.0,
     3.0, 11.0,  1.0,  9.0,
    15.0,  7.0, 13.0,  5.0
  );
  return (m[idx] / 16.0) - 0.5;
}

void main() {
  vec2 puv = floor(mod(v_uv.xy, 64.0));
  int tid = int(v_uv.z + 0.5);
  int mode = int(v_uv.w + 0.5);

  float tex = 1.0;
  float alpha = v_col.a;
  float warmth = clamp((u_fog_r - u_fog_b) * 2.4, -0.35, 0.45);
  float specBoost = 0.0;

  if (tid == 0) {
    // Mineral earth / grass with painterly sumi-ink hex contour, zenith lift & gentle drifting cloud-shadow dapple
    float n = hash21(floor(puv * 0.25));
    float grain = hash21(floor(puv * 0.5)) * 0.08;
    float rdist = length((v_uv.xy - 32.0) / 30.0);
    float edge = (rdist > 0.91) ? 0.78 : ((rdist > 0.85) ? 0.92 : 1.0);
    float lift = 1.04 - 0.08 * clamp(rdist, 0.0, 1.0);
    float cloud = 0.97 + 0.035 * sin(gl_FragCoord.x * 0.011 + u_time * 0.35) * cos(gl_FragCoord.y * 0.014 - u_time * 0.22);
    tex = (0.87 + n * 0.16 + grain) * edge * lift * cloud;
  } else if (tid == 1) {
    // Terraced golden wheat / rice rows with sunlit paddy water glints & cloud dapple
    float stripe = (mod(puv.y, 8.0) < 4.0) ? 1.14 : 0.82;
    float grain = hash21(floor(puv * 0.5)) * 0.10;
    float canal = (mod(puv.y, 16.0) < 1.0) ? 1.18 : 1.0;
    float cloud = 0.97 + 0.035 * sin(gl_FragCoord.x * 0.011 + u_time * 0.35) * cos(gl_FragCoord.y * 0.014 - u_time * 0.22);
    tex = (stripe + grain - 0.05) * canal * cloud;
  } else if (tid == 2) {
    // Coursed ashlar stone masonry
    float row = floor(puv.y / 8.0);
    bool sy = mod(puv.y, 8.0) < 1.0;
    bool sx = mod(puv.x + mod(row, 2.0) * 8.0, 16.0) < 1.0;
    float n = hash21(vec2(floor((puv.x + mod(row, 2.0) * 8.0) / 16.0), row));
    tex = (sy || sx) ? 0.60 : (0.90 + n * 0.17);
  } else if (tid == 3) {
    // Animated celadon river & sea water with coastal shoreline foam & seasonal sun/moon glints
    float w1 = sin(puv.x * 0.30 + u_time * 2.4) * 0.08;
    float w2 = cos(puv.y * 0.24 - u_time * 1.7 + puv.x * 0.10) * 0.06;
    float rdist = length((v_uv.xy - 32.0) / 30.0);
    float foam = (rdist > 0.84 && sin(puv.x * 0.5 + puv.y * 0.4 + u_time * 2.0) > -0.15) ? 0.24 : 0.0;
    float glint = (mod(puv.x + puv.y * 2.0 + floor(u_time * 4.5), 16.0) < 1.0) ? 0.20 : 0.0;
    tex = 0.94 + w1 + w2 + foam + glint;
    specBoost = glint * 0.55;
  } else if (tid == 4) {
    // Crystalline frozen winter river ice with subtle moving frost-crystal glint
    bool crack = (mod(puv.x + puv.y, 19.0) < 1.0) || (mod(puv.x - puv.y * 2.0 + 64.0, 23.0) < 1.0);
    float shimmer = (mod(puv.x * 2.0 - puv.y + floor(u_time * 3.0), 29.0) < 1.0) ? 0.16 : 0.0;
    tex = (crack ? 1.26 : (0.96 + hash21(floor(puv * 0.25)) * 0.09)) + shimmer;
    specBoost = shimmer * 0.60;
  } else if (tid == 5) {
    // Cedar timber planks
    bool seam = mod(puv.y, 6.0) < 1.0;
    tex = seam ? 0.70 : (0.94 + hash21(vec2(floor(puv.x * 0.2), floor(puv.y / 6.0))) * 0.13);
  } else if (tid == 6) {
    // Woven lacquer silk cloth + gold trim edge + subtle animated brocade fold sheen
    bool border = (puv.x < 4.0 || puv.x > 59.0 || puv.y < 4.0 || puv.y > 59.0);
    float fold = 0.045 * sin(puv.x * 0.22 + u_time * 3.2);
    tex = border ? 1.22 : (0.96 + fold + ((mod(puv.x + puv.y, 4.0) < 2.0) ? 0.04 : -0.04));
  } else if (tid == 7) {
    // Soft low-poly ink-celadon mist & warm additive lantern/torch halo
    float dist = length(v_uv.xy - vec2(32.0)) / 30.0;
    if (dist > 1.0) discard;
    float fall = (1.0 - dist);
    tex = (mode == 2) ? (1.15 + 0.35 * fall * fall) : 1.05;
    alpha = clamp(v_col.a * fall * fall, 0.0, 1.0);
  } else if (tid == 8) {
    // Sculpted skin / lamellar bust shading
    float n = hash21(floor(puv * 0.5)) * 0.06;
    tex = 0.96 + n;
  } else if (tid == 9) {
    // Craggy ink-wash mountain slate rock with diagonal sumi strata & frost-lit upper ridges
    float diag = floor((puv.x * 0.65 + puv.y * 0.35) / 5.0);
    float strata = hash21(vec2(diag, floor(puv.y / 9.0)));
    float ridge = (puv.y < 14.0) ? 1.24 : ((puv.y < 24.0) ? 1.08 : 1.0);
    float crack = (mod(puv.x * 0.7 + puv.y, 12.0) < 1.0) ? 0.70 : 1.0;
    tex = (0.78 + strata * 0.30) * ridge * crack;
  } else if (tid == 10) {
    // Scalloped dark glazed ceramic curved roof tiles with seasonal glaze ridge sheen
    bool rib = mod(puv.x, 6.0) < 1.5;
    bool tier = mod(puv.y, 8.0) < 1.5;
    float eave = (puv.y > 54.0 || puv.y < 6.0) ? 1.20 : 1.0;
    tex = (tier ? 0.70 : (rib ? 1.18 : 0.88)) * eave;
    specBoost = (rib && puv.y < 24.0) ? 0.09 : 0.0;
  } else if (tid == 11) {
    // Ink-brush pine & autumn foliage clusters with sunlit top crown
    float c1 = hash21(floor(puv * 0.35));
    float c2 = hash21(floor((puv + 3.0) * 0.5));
    float crown = (puv.y < 20.0) ? 1.12 : 0.96;
    tex = (0.80 + c1 * 0.24 + c2 * 0.10) * crown;
  } else if (tid == 12) {
    // Seamless meadow grass & packed earth (for subdivided 3D battle arenas)
    float n = hash21(floor(puv * 0.25));
    float tuft = hash21(floor(puv * 0.5)) * 0.10;
    float blade = (mod(puv.x + floor(n * 7.0), 7.0) < 1.0 && mod(puv.y, 5.0) < 2.0) ? 0.88 : 1.0;
    tex = (0.88 + n * 0.14 + tuft) * blade;
  }

  // Seasonal dynamic ambient tint: warm golden-hour cast in Summer/Autumn, crisp porcelain-moon cast in Winter
  vec3 seasonGrade = (warmth >= 0.0)
    ? vec3(1.0 + 0.09 * warmth, 1.0 + 0.03 * warmth, 1.0 - 0.08 * warmth)
    : vec3(1.0 + 0.05 * warmth, 1.0 - 0.01 * warmth, 1.0 - 0.10 * warmth);
  vec3 sheenCol = (warmth >= 0.0) ? vec3(1.0, 0.93, 0.76) : vec3(0.84, 0.94, 1.0);
  vec3 lit = clamp(v_col.rgb * tex * ((mode == 2) ? vec3(1.0) : seasonGrade) + sheenCol * specBoost, 0.0, 1.0);

  // Subtle seasonal horizon glow in distant valley fog (warm amber-parchment vs cool winter silver)
  float skyH = clamp(gl_FragCoord.y / 450.0, 0.0, 1.0);
  vec3 horTint = (warmth >= 0.0)
    ? vec3(min(1.0, u_fog_r + 0.09), min(1.0, u_fog_g + 0.05), u_fog_b * 0.92)
    : vec3(min(1.0, u_fog_r + 0.03), min(1.0, u_fog_g + 0.06), min(1.0, u_fog_b + 0.09));
  vec3 fogCol = mix(vec3(u_fog_r, u_fog_g, u_fog_b), horTint, skyH * 0.58);
  vec3 col = (mode == 2) ? (lit * (1.0 - v_fog)) : mix(lit, fogCol, v_fog);
  // Ultra-subtle early-PS2 sumi-ink corner lens framing (6% max edge falloff)
  vec2 vn = (gl_FragCoord.xy / vec2(800.0, 450.0)) - vec2(0.5);
  float vig = 1.0 - 0.14 * dot(vn, vn);
  col *= (mode == 2) ? 1.0 : clamp(vig, 0.90, 1.0);

  // Subtle early-PS2 4x4 Bayer ordered dithering (6-bit/18-bit crispness!)
  float d = bayer4(ivec2(gl_FragCoord.xy)) * (1.0 / 48.0);
  col = clamp(floor((col + d) * 48.0 + 0.5) / 48.0, 0.0, 1.0);

  fragColor = vec4(col, alpha);
}
")

(defstruct gpu-ctx
  (w 800 :type fixnum)
  (h 450 :type fixnum)
  (prog 0 :type fixnum)
  (ssbo 0 :type fixnum)
  (vao  0 :type fixnum)
  (fbo  0 :type fixnum)
  (clear-vec (vector 0f0 0f0 0f0 1f0))
  (uniforms  (list (list "u_fog_r" :float 0f0)
                   (list "u_fog_g" :float 0f0)
                   (list "u_fog_b" :float 0f0))))

(defun make-gpu-ctx* (w h &key (max-tris 20000))
  "Create a persistent GLisp EGL pipeline, VBO/SSBO, VAO mesh, and WxH FBO target."
  (setf *gpu-last-error* nil)
  (unless (gpu-available-p)
    (setf *gpu-last-error* "GLisp EGL instancing unavailable")
    (return-from make-gpu-ctx* nil))
  (let* ((compile-fn (egl-fn "EGL-COMPILE-PIPELINE"))
         (ssbo-fn    (egl-fn "EGL-CREATE-SSBO"))
         (mesh-fn    (egl-fn "EGL-CREATE-MESH"))
         (target-fn  (egl-fn "EGL-TARGET-CREATE")))
    (multiple-value-bind (prog err) (funcall compile-fn *vert-glsl* *frag-glsl*)
      (unless prog
        (setf *gpu-last-error* (format nil "Pipeline compile failed: ~a" err))
        (return-from make-gpu-ctx* nil))
      (let* ((vbytes (* max-tris 3 12 4))
             (ssbo (funcall ssbo-fn vbytes))
             (vao  (and ssbo (funcall mesh-fn
                                      (list (list :location 0 :components 4 :stride 48 :offset 0  :divisor 0 :buffer ssbo)
                                            (list :location 1 :components 4 :stride 48 :offset 16 :divisor 0 :buffer ssbo)
                                            (list :location 2 :components 4 :stride 48 :offset 32 :divisor 0 :buffer ssbo)))))
             (fbo  (and vao (funcall target-fn w h :filter :nearest :format :rgba8))))
        (if (and ssbo vao fbo)
            (make-gpu-ctx :w w :h h :prog prog :ssbo ssbo :vao vao :fbo fbo)
            (progn
              (setf *gpu-last-error* "Failed to allocate GLisp SSBO/VAO/FBO")
              nil))))))

(defun destroy-gpu-ctx (ctx)
  (when ctx
    (let ((d-mesh (egl-fn "EGL-DESTROY-MESH"))
          (d-ssbo (egl-fn "EGL-DESTROY-SSBO"))
          (d-fbo  (egl-fn "EGL-TARGET-DESTROY")))
      (when (and d-mesh (plusp (gpu-ctx-vao ctx)))  (funcall d-mesh (gpu-ctx-vao ctx)))
      (when (and d-ssbo (plusp (gpu-ctx-ssbo ctx))) (funcall d-ssbo (gpu-ctx-ssbo ctx)))
      (when (and d-fbo  (plusp (gpu-ctx-fbo ctx)))  (funcall d-fbo  (gpu-ctx-fbo ctx)))))
  nil)

(defun gpu-render-surface-to-sap (ctx surf sap stride &key (time 0f0))
  "Sort SURF's recorded triangles back-to-front, draw on GPU in one call, and readback to SAP."
  (let* ((vcount (r:sort-gpu-triangles surf))
         (upload-fn (egl-fn "EGL-UPLOAD-SSBO"))
         (draw-fn   (egl-fn "EGL-DRAW-INSTANCED"))
         (read-fn   (egl-fn "EGL-READBACK-TARGET-SAP"))
         (clr (r:surface-clear-rgb surf))
         (fog (r:surface-fog surf)))
    (when (plusp vcount)
      ;; Upload only the active slice of sorted-verts via byte-size? egl-upload-ssbo uploads full vector,
      ;; so upload a zero-alloc displaced slice or subseq? Keep a reusable upload helper!
      ;; Wait: uploading the full vector (~4MB) is ~0.3ms on Strix Halo unified memory, OR we can keep max-tris=16000 (~2MB).
      (let ((cv (gpu-ctx-clear-vec ctx))
            (uf (gpu-ctx-uniforms ctx)))
        (setf (aref cv 0) (aref clr 0)
              (aref cv 1) (aref clr 1)
              (aref cv 2) (aref clr 2)
              (aref cv 3) 1f0
              (third (first uf))  (/ (aref fog 0) 255f0)
              (third (second uf)) (/ (aref fog 1) 255f0)
              (third (third uf))  (/ (aref fog 2) 255f0))
        (funcall upload-fn (gpu-ctx-ssbo ctx) (r:surface-sorted-verts surf))
        (funcall draw-fn (gpu-ctx-prog ctx) (gpu-ctx-vao ctx) (gpu-ctx-fbo ctx)
                 vcount 1
                 :mode :triangles
                 :time (float time 1f0)
                 :clear cv
                 :blend :alpha
                 :uniforms uf)
        (funcall read-fn (gpu-ctx-fbo ctx) sap stride :format :bgra-premul)
        t))))
