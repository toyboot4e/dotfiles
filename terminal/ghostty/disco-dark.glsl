// The toybeam.dev disco ball (src/style/disco.ts in toyboot4e.github.io), dark
// theme, behind the terminal text. Ghostty's prelude supplies iTime, iResolution
// and iChannel0 (the rendered terminal).
//
// The terminal keeps its light colours; this shader flips each pixel's lightness
// (hue kept), so black text turns light and the palette stays recognisable over
// the dark room.

// Matches `background` in ./config: pixels this colour are the terminal's empty
// background and get the disco; anything else (text, cursor, selection) is kept.
const vec3  TERM_BG        = vec3(0.980, 0.980, 0.980);
// Brightness of the room behind the text (0 = black, 1 = as on the site).
const float DISCO_STRENGTH = 0.75;

#define u_res iResolution.xy
#define u_time iTime
const float u_ballOnly = 0.0;
const float u_light    = 0.0;
vec2 v_uv;

// ============================================================
//  TUNABLE PALETTE  — re-grade the whole effect from here.
//  Two themes; *_L is the light-theme variant (mixed in by u_light).
//  Dark = emissive glints on black. Light = reflective silver/chrome
//  on a bright "showroom" (ROOM_L light-grey so facets aren't black).
// ============================================================
const vec3 KEY  = vec3(1.00, 0.72, 0.34);   // warm gold key light
const vec3 COOL = vec3(0.28, 0.52, 0.95);   // cool steel-blue counter-light
const vec3 POP  = vec3(0.92, 0.32, 0.70);   // magenta pop (the "bit more colour")
const vec3 ROOM = vec3(0.020, 0.022, 0.038); // near-black room

const vec3 KEY_L  = vec3(1.00, 0.82, 0.42);  // light: warm highlight
const vec3 COOL_L = vec3(0.40, 0.62, 1.00);  // light: cool highlight
const vec3 POP_L  = vec3(0.95, 0.42, 0.75);  // light: colour pop
const vec3 ROOM_L = vec3(0.16, 0.18, 0.24);  // light: dark steel base — chrome reads
                                             // as mostly-dark with bright glints, so it
                                             // pops against the bright page (not pale grey)

// Light-theme cast field: rainbow beams fanning from the top-left, plus a
// self-rotating ring of rainbow lights whose centre circles the viewport but is
// biased up-right so it mostly stays clear of the (lower-left) ball.
const float LBEAM_ALPHA  = 0.55;              // spotlight intensity from the top-left
const float LBEAM_WIDTH  = 0.34;              // angular half-width of the soft halo cone
const float LBEAM_CORE   = 0.09;              // narrow bright beam core (the "light")
const float LBEAM_SWEEP  = 0.30;              // how fast the spotlights sweep
const float LBEAM_DARK   = 1.10;              // beam brightness added to the dark room
const float LRING_RADIUS = 0.40;              // radius of the circle the lights ride
const float LRING_DOT    = 0.14;              // soft glow size of each light
const float LRING_ALPHA  = 0.50;              // ring light intensity over the page
const float LRING_SPEED  = 0.5;               // lights' rotation around the ring
const float LRING_PULSE       = 0.32;         // radius shrink/expand amount
const float LRING_PULSE_SPEED = 0.8;          // breathing speed
const float LRING_ORBIT       = 0.48;         // ellipse extent of the centre's travel
const float LRING_ORBIT_SPEED = 0.25;         // ring centre orbit speed
// Both rings share the same right-side orbit; ring 2 is half a turn (PI) out of
// phase so the two ride opposite points and together fill the right side.
const float LRING_BIAS_X      = 0.62;         // right-side orbit centre (clear of the ball)
const float LRING_BIAS_Y      = 0.00;
const float LAURORA_ALPHA = 0.45;             // aurora brightness (light theme, over white)
const float LAURORA_RAYS  = 6.0;              // number of fanning rays (angular frequency)
const float LAURORA_DARK  = 0.5;              // aurora gain added to the dark sky (it glows there)

const float BALL_RADIUS = 0.95;
const vec2  BALL_SCREEN = vec2(-0.98, -0.30);  // y-normalised; offset into the left margin
const float BALL_SCALE  = 0.98;               // bigger = larger ball on screen
const float SPIN_SPEED  = 0.13;
const float TILT        = 0.38;               // fixed lean so the spin axis isn't dead vertical
const float FACET_LAT   = 22.0;               // mirror tiles top-to-bottom
const float FACET_LON   = 44.0;               // mirror tiles around
const float PI          = 3.14159265;

mat3 rotY(float a){ float c=cos(a), s=sin(a); return mat3(c,0.0,-s, 0.0,1.0,0.0, s,0.0,c); }
mat3 rotX(float a){ float c=cos(a), s=sin(a); return mat3(1.0,0.0,0.0, 0.0,c,s, 0.0,-s,c); }

float hash21(vec2 p){
  p = fract(p * vec2(123.34, 456.21));
  p += dot(p, p + 45.32);
  return fract(p.x * p.y);
}

// Procedural "room" the facets reflect: a dark space with a few bright,
// coloured key lights. Returns radiance for a reflection direction.
vec3 environment(vec3 d){
  vec3 key  = mix(KEY,  KEY_L,  u_light);
  vec3 cool = mix(COOL, COOL_L, u_light);
  vec3 pop  = mix(POP,  POP_L,  u_light);
  vec3 room = mix(ROOM, ROOM_L, u_light);
  vec3 c = room;
  c += key  * pow(max(dot(d, normalize(vec3( 0.55, 0.55, 0.45))), 0.0), 48.0) * 3.2;
  c += cool * pow(max(dot(d, normalize(vec3(-0.70, 0.25, 0.55))), 0.0), 70.0) * 2.2;
  c += pop  * pow(max(dot(d, normalize(vec3( 0.15,-0.55, 0.62))), 0.0), 80.0) * 1.7;
  c += key  * 0.035 * (0.5 + 0.5 * d.y);   // faint warm ambient gradient
  return c;
}

// Cast glint-field: layered soft drifting specks of light, the ball's "throw"
// across the page. Kept faint and tinted; masked to the margins by the caller.
vec3 castDots(vec2 uv, float t){
  vec3 c = vec3(0.0);
  float aspect = u_res.x / u_res.y;
  for (int i = 0; i < 3; i++){
    float fi = float(i);
    vec2 g = uv * vec2(aspect, 1.0) * (5.0 + fi * 3.5);
    g += vec2(t * (0.045 + 0.02 * fi), -t * 0.025);
    vec2 id = floor(g);
    vec2 f  = fract(g) - 0.5;
    float h = hash21(id + fi * 19.0);
    vec2  o = (vec2(hash21(id + 1.3), hash21(id + 2.7)) - 0.5) * 0.6;
    float d = length(f - o);
    float spk = smoothstep(0.26, 0.0, d) * step(0.62, h);
    vec3 tint = mix(KEY, mix(COOL, POP, hash21(id + 5.0)), hash21(id + 7.0));
    c += tint * spk * (0.35 + 0.65 * hash21(id + 3.0));
  }
  return c * 0.55;
}

// Hue (0..1) → saturated RGB (for the rainbow ring).
vec3 hue(float h){
  return clamp(abs(mod(h * 6.0 + vec3(0.0, 4.0, 2.0), 6.0) - 3.0) - 1.0, 0.0, 1.0);
}

// Light-theme cast field: a self-rotating circle of rainbow lights at the
// top-left. Twelve coloured lights ride a circle and orbit its centre. Returns a
// PREMULTIPLIED-alpha colour so it composites cleanly over the page. p is the
// y-normalised centre-origin coord (same space as main()).
// Rainbow spotlights: a few wide soft cones sweeping out from the top-left (they
// widen with distance like real spotlights). Composited in FRONT of the ball.
vec4 castBeam(vec2 p, float t){
  float aspect = u_res.x / u_res.y;
  // Apex pushed off-screen beyond the top-left so the on-screen cones are wide
  // (not pinched at the corner).
  vec2  src  = vec2(-aspect * 1.35, 1.45);
  vec2  d    = p - src;
  float bang = atan(d.y, d.x);
  float fall = smoothstep(4.0, 0.4, length(d)); // brightest near the source
  vec4 acc = vec4(0.0);
  for (int k = 0; k < 3; k++){
    float fk   = float(k);
    float base = -0.10 - 1.0 * (fk / 2.0);                 // spread across the down-right fan
    float ca   = base + 0.30 * sin(t * LBEAM_SWEEP + fk * 2.1);
    float dang = bang - ca;
    float cone = exp(-dang * dang / (LBEAM_WIDTH * LBEAM_WIDTH)); // soft halo
    float core = exp(-dang * dang / (LBEAM_CORE * LBEAM_CORE));   // bright defined beam
    vec3  col  = hue(fract(fk / 3.0 + t * 0.03));
    float a    = (cone * 0.30 + core) * fall * LBEAM_ALPHA;
    acc += vec4(col * a, a);
  }
  return min(acc, vec4(0.9));
}

// A self-rotating rainbow ring on the shared right-side orbit. dir spins the
// lights, huePhase shifts its colours, orbitPhase offsets where its centre sits on
// the orbit (PI apart = opposite points, so two rings fill the space).
vec4 ringAt(vec2 p, float t, float dir, float huePhase, float orbitPhase, vec2 bias){
  float aspect = u_res.x / u_res.y;
  float radius = LRING_RADIUS * (1.0 + LRING_PULSE * sin(t * LRING_PULSE_SPEED + huePhase * 6.28));
  float oa = t * LRING_ORBIT_SPEED + orbitPhase;
  vec2  center = vec2(bias.x * aspect, bias.y)
               + LRING_ORBIT * vec2(cos(oa) * aspect, sin(oa));
  vec4 acc = vec4(0.0);
  for (int k = 0; k < 12; k++){
    float fk  = float(k);
    float ang = t * LRING_SPEED * dir + fk * (6.2831853 / 12.0);
    vec2  lp  = center + radius * vec2(cos(ang), sin(ang));
    float dd  = length(p - lp) / LRING_DOT;
    float glow = exp(-dd * dd);                   // soft round light
    vec3  col  = hue(fk / 12.0 + huePhase);       // each light a different rainbow hue
    float a    = glow * LRING_ALPHA;
    acc += vec4(col * a, a);
  }
  return acc;
}

// Aurora: curtains of light fanning out across the sky dome — angular ray stripes
// radiating from a vanishing point high above (the 3D perspective: rays converge
// at the zenith, spread toward the horizon). Teal-green ↔ violet, brightest in a
// mid-sky band, soft. Premultiplied-alpha.
vec4 aurora(vec2 p, float t){
  vec2  vp  = vec2(0.1, 2.3);                                // vanishing point above the screen
  vec2  d   = p - vp;
  float ang = atan(d.x, -d.y);                              // fan angle (0 = straight down from vp)
  // angular ray stripes, irregular widths via a slow wobble, gentle drift
  float rc  = ang * LAURORA_RAYS + 0.6 * sin(ang * 5.0 + t * 0.15) + t * 0.04;
  float ray = smoothstep(0.5, 0.12, abs(fract(rc) - 0.5));  // soft curtain
  // aurora hangs in the upper sky, brightest through a mid band, fading up + down
  float vEnv = smoothstep(-0.15, 0.35, p.y) * smoothstep(1.25, 0.55, p.y) + 0.35 * smoothstep(0.1, 0.6, p.y);
  vEnv = clamp(vEnv, 0.0, 1.0);
  // colour: teal-green ↔ violet across the fan, lifting toward violet higher up
  float mixA = 0.5 + 0.5 * sin(ang * 2.5 + t * 0.10);
  vec3  col  = mix(vec3(0.30, 0.95, 0.72), vec3(0.55, 0.32, 0.95), mixA);
  col = mix(col, vec3(0.52, 0.30, 0.95), smoothstep(0.35, 1.0, p.y));
  float a = ray * vEnv * LAURORA_ALPHA;
  return vec4(col, 1.0) * a;
}

vec4 disco(vec2 fragCoord){
  // y-normalised, centre-origin coords (aspect-correct).
  vec2 p = (fragCoord * 2.0 - u_res) / u_res.y;

  // Reading-column mask: 0 in the central column (kept dark), 1 in the margins.
  float colMask = smoothstep(0.16, 0.46, abs(v_uv.x - 0.5));

  // --- background cast glint-field (margins only; DARK theme only — the light
  // path composites its own layers and never reads bg, so skip the work. u_light
  // is a uniform, so this branch is coherent across the draw and stays cheap) ---
  vec3 bg = vec3(0.0);
  if (u_light < 0.5) bg = castDots(v_uv, u_time) * colMask;

  // --- the faceted mirror ball ---
  vec2  q  = (p - BALL_SCREEN) / BALL_SCALE;
  float r2 = dot(q, q);
  float R  = BALL_RADIUS;

  vec3  ball = vec3(0.0);
  float aa   = 2.5 / u_res.y;
  float mask = smoothstep(R, R - aa, sqrt(r2));   // 1 inside the disc, 0 outside

  if (r2 < R * R) {
    // Orthographic front-hemisphere normal.
    vec3 n = normalize(vec3(q, sqrt(max(R * R - r2, 0.0))));

    // Spin the sphere, then quantise the surface into mirror facets in
    // latitude/longitude so each tile reflects the room at a discrete angle.
    mat3 rot    = rotY(u_time * SPIN_SPEED) * rotX(TILT);
    mat3 invRot = rotX(-TILT) * rotY(-u_time * SPIN_SPEED);
    vec3 on = rot * n;

    float lat = asin(clamp(on.y, -1.0, 1.0));
    float lon = atan(on.z, on.x);
    float u   = (lon / (2.0 * PI) + 0.5) * FACET_LON;
    float v   = (lat /  PI        + 0.5) * FACET_LAT;
    float clon = ((floor(u) + 0.5) / FACET_LON - 0.5) * 2.0 * PI;
    float clat = ((floor(v) + 0.5) / FACET_LAT - 0.5) *  PI;
    vec3 facetObj = vec3(cos(clat) * cos(clon), sin(clat), cos(clat) * sin(clon));
    vec3 facetN   = invRot * facetObj;

    vec3 refl = reflect(vec3(0.0, 0.0, -1.0), facetN);
    vec3 col  = environment(refl);

    // Per-facet sparkle (static identity per tile) so tiles read individually.
    float spark = hash21(vec2(floor(u), floor(v)) * 1.7);
    col *= 0.55 + 0.9 * spark;

    // Dark "mortar" gaps between tiles.
    vec2 cell = vec2(fract(u), fract(v));
    float edge = smoothstep(0.0, 0.07, cell.x) * smoothstep(0.0, 0.07, 1.0 - cell.x)
               * smoothstep(0.0, 0.07, cell.y) * smoothstep(0.0, 0.07, 1.0 - cell.y);
    col *= mix(0.22, 1.0, edge);

    // Cool fresnel rim + a floor so unlit facets aren't pure black (light grey
    // on the light theme, so the ball reads as reflective silver).
    col += mix(COOL, COOL_L, u_light) * pow(1.0 - max(n.z, 0.0), 3.0) * 0.35;
    col += mix(ROOM, ROOM_L, u_light) * mix(3.5, 1.0, u_light);

    // Dim the ball where it crosses the reading column, full in the margins.
    ball = col * mix(0.42, 1.0, colMask);
  }

  // Ball-only path: output just the ball with straight alpha, transparent
  // everywhere else. Used for the dark static fallback (a CSS layer supplies the
  // light behind) AND for the light theme (the bright page shows behind a
  // reflective ball — a dark "room" filling the viewport would look wrong there).
  // Dark static fallback (reduced-motion): plain ball-only; the CSS layer behind
  // supplies the drifting light.
  if (u_ballOnly > 0.5 && u_light < 0.5) {
    vec3 c = ball / (ball + vec3(1.0));
    c = pow(c, vec3(1.0 / 2.2));
    return vec4(c, mask);
  }

  // Light theme: composite (premultiplied, "over") the page-relative layers —
  // a tinted cast-light field at the bottom, a soft contact shadow, then the ball
  // on top — and emit straight alpha so it lays over the bright page.
  if (u_light > 0.5) {
    vec3 bc = pow(ball / (ball + vec3(1.0)), vec3(1.0 / 2.2));
    vec4 ballP = vec4(bc * mask, mask);

    vec2 sq = (p - (BALL_SCREEN + vec2(0.06, -0.13))) / BALL_SCALE;
    float shA = smoothstep(R * 1.35, R * 0.7, length(sq)) * (1.0 - mask) * 0.30;
    vec4 shadP = vec4(vec3(0.04, 0.05, 0.09) * shA, shA);

    // Layer order: two counter-rotating rainbow rings behind the ball; ball +
    // contact shadow; then the rainbow spotlights IN FRONT (light on the ball's face).
    // Rainbow rings: two on the right orbit (half a turn apart), plus a third
    // drifting upper-left to fill more of the screen — a richer light-theme field
    // (the reading column is covered by the card/heading panes). Tune via LRING_*
    // and each ring's bias. TODO #2 — eyeball the count/placement.
    vec2 ringBias = vec2(LRING_BIAS_X, LRING_BIAS_Y);
    vec4 ringP = ringAt(p, u_time, 1.0, 0.0, 0.0, ringBias)
               + ringAt(p, u_time, -1.0, 0.5, 3.14159265, ringBias)
               + ringAt(p, u_time, 1.0, 0.27, 1.7, vec2(-0.55, 0.42));
    // Aurora ribbons (upper sky).
    ringP = min(ringP + aurora(p, u_time), vec4(0.97));
    vec4 beamP = castBeam(p, u_time);
    vec4 o = ballP + (1.0 - ballP.a) * (shadP + (1.0 - shadP.a) * ringP);
    o = beamP + (1.0 - beamP.a) * o;
    return vec4(o.a > 0.001 ? o.rgb / o.a : vec3(0.0), o.a);
  }

  // Soft warm halo bleeding off the ball into the background.
  bg += KEY * 0.10 * smoothstep(R * 1.9, R, sqrt(r2)) * colMask;

  // Aurora curtains glowing across the upper sky. Added to the BACKGROUND (before
  // the ball is composited) so the ball occludes it — it sits behind the ball;
  // additive on the dark room so it glows. Premultiplied → .rgb.
  bg += aurora(p, u_time).rgb * LAURORA_DARK;

  vec3 col = mix(bg, ball, mask);

  // Vignette → push brightness to the edges, darken the centre/bottom.
  float vig = smoothstep(1.7, 0.25, length(p * vec2(0.85, 1.0)));
  col *= mix(0.55, 1.0, vig);

  // Rainbow spotlights from the top-left, added to the dark room as bright
  // coloured beams (same source as the light theme).
  col += castBeam(p, u_time).rgb * LBEAM_DARK;

  // Reinhard tonemap + gamma.
  col = col / (col + vec3(1.0));
  col = pow(col, vec3(1.0 / 2.2));

  return vec4(col, 1.0);
}

vec3 flipLightness(vec3 c){
  float hi = max(c.r, max(c.g, c.b));
  float lo = min(c.r, min(c.g, c.b));
  return c + (1.0 - hi - lo);   // HSL lightness L -> 1 - L, same hue and saturation
}

void mainImage(out vec4 fragColor, in vec2 fragCoord){
  vec2 uv   = fragCoord / iResolution.xy;
  vec4 term = texture(iChannel0, uv);
  v_uv = uv;
  vec3 room = disco(fragCoord).rgb * DISCO_STRENGTH;
  float ink = smoothstep(0.03, 0.12, distance(term.rgb, TERM_BG));
  fragColor = vec4(mix(room, flipLightness(term.rgb), ink), term.a);
}
