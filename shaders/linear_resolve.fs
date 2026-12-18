//
// Fragment shader for copying the linear scene-light buffer to the
// window: the light passes were summed in linear space, encode once.
// Uses the exact sRGB curve (inverse of SRGBtoLINEAR in lib_base.glsl),
// so a background color converted to linear comes back unchanged.
//
#version 120

varying vec2 uv;
uniform sampler2D LinearBuf;

vec3 LINEARtoSRGB(vec3 lin)
{
    vec3 bLess = step(vec3(0.0031308), lin);
    return mix(lin * 12.92, 1.055 * pow(lin, vec3(1.0/2.4)) - 0.055, bLess);
}

void main(void)
{
    vec3 col = clamp(texture2D(LinearBuf, uv).rgb, 0.0, 1.0);
    gl_FragColor = vec4(LINEARtoSRGB(col), 1.0);
}
