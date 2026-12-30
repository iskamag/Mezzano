// Recursive parallax starfield with shifting colors.
// Shadertoy-compatible: paste into shadertoy.com as-is.
// iMouse.xy steers the parallax while the button is held.

#define LAYERS 8.0

mat2 rot(float a) { float c = cos(a), s = sin(a); return mat2(c, -s, s, c); }

float hash21(vec2 p) {
    p = fract(p * vec2(123.34, 456.21));
    p += dot(p, p + 45.32);
    return fract(p.x * p.y);
}

// Cosine palette: smooth hue cycling
vec3 palette(float t) {
    return 0.5 + 0.5 * cos(6.28318 * (t + vec3(0.0, 0.33, 0.67)));
}

float star(vec2 uv, float flare) {
    float d = length(uv);
    float m = 0.05 / d;                         // core glow
    float rays = max(0.0, 1.0 - abs(uv.x * uv.y * 1000.0));
    m += rays * flare;                          // cross flare
    uv *= rot(0.785398);
    rays = max(0.0, 1.0 - abs(uv.x * uv.y * 1000.0));
    m += rays * 0.3 * flare;                    // diagonal flare
    m *= smoothstep(1.0, 0.2, d);               // keep it in its cell
    return m;
}

vec3 starLayer(vec2 uv, float hueShift) {
    vec3 col = vec3(0.0);
    vec2 gv = fract(uv) - 0.5;
    vec2 id = floor(uv);

    for (int y = -1; y <= 1; y++)
    for (int x = -1; x <= 1; x++) {
        vec2 o = vec2(x, y);
        float n = hash21(id + o);
        float size = fract(n * 345.32);
        vec2 p = gv - o - vec2(n, fract(n * 34.0)) + 0.5;
        float s = star(p, smoothstep(0.85, 1.0, size) * 0.6);
        vec3 c = palette(n * 0.35 + hueShift);
        c = mix(c, vec3(1.0), 0.25);            // keep stars a bit white-hot
        s *= sin(iTime * 3.0 + n * 6.2831) * 0.5 + 1.0; // twinkle
        col += s * size * c;
    }
    return col;
}

void mainImage(out vec4 fragColor, in vec2 fragCoord) {
    vec2 uv = (fragCoord - 0.5 * iResolution.xy) / iResolution.y;
    vec2 M = iMouse.z > 0.0 ? (iMouse.xy - 0.5 * iResolution.xy) / iResolution.y : vec2(0.0);

    float t = iTime * 0.06;
    uv *= rot(t * 0.6);

    vec3 col = vec3(0.0);
    for (float i = 0.0; i < 1.0; i += 1.0 / LAYERS) {
        float depth = fract(i + t);                 // layers recycle forever
        float scale = mix(18.0, 0.5, depth);
        float fade = depth * smoothstep(1.0, 0.9, depth);
        // parallax: near layers move more than far ones
        vec2 p = uv * rot(i * 2.4) * scale + i * 453.2 - M * depth * 4.0;
        col += starLayer(p, iTime * 0.05 + i + depth * 0.5) * fade;
    }

    // faint nebula haze that drifts through the palette
    float r = length(uv);
    vec3 haze = palette(iTime * 0.03 + r * 0.6 + atan(uv.y, uv.x) * 0.159);
    col += haze * 0.08 * smoothstep(1.2, 0.0, r);

    col = pow(col, vec3(0.4545));                   // gamma
    fragColor = vec4(col, 1.0);
}
