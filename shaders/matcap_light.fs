// $Id$
//
// Fragment shader for MatCap light
//
// Author: Micheus Vieira
//

#version 120

#include "lib_base.glsl"
#include "lib_normal.glsl"
#include "lib_material.glsl"

uniform mat3 ViewFromWorld;  // rotation part of the view matrix
uniform vec2 MatCapRot;      // cos and sin of the texture rotation
uniform float MatCapRadius;      // fraction of the texture radius that is sampled
uniform vec2 MatCapHue;          // cos and sin of the hue rotation
uniform float MatCapSaturation;  // 1.0 keeps the color
uniform float MatCapBrightness;  // 0.0 keeps the color
uniform float MatCapContrast;    // 1.0 keeps the color
uniform int MatCapUseMaterial;
uniform sampler2D MatCapMap;
uniform float Exposure;          // linear, set for all programs in wings_shaders

vec2 matcapRotate(vec2 v, vec2 cs)   // cs = (cos, sin)
{
    return vec2(v.x*cs.x - v.y*cs.y,
                v.x*cs.y + v.y*cs.x);
}

vec3 matcapAdjust(vec3 c)
{
    float k = MatCapHue.x;
    float s = MatCapHue.y;
    // Hue rotation around the gray axis
    c = vec3(dot(c, vec3(0.213+k*0.787-s*0.213, 0.715-k*0.715-s*0.715, 0.072-k*0.072+s*0.928)),
             dot(c, vec3(0.213-k*0.213+s*0.143, 0.715+k*0.285+s*0.140, 0.072-k*0.072-s*0.283)),
             dot(c, vec3(0.213-k*0.213-s*0.787, 0.715-k*0.715+s*0.715, 0.072+k*0.928+s*0.072)));
    float luma = dot(c, vec3(0.213, 0.715, 0.072));
    c = mix(vec3(luma), c, MatCapSaturation);
    c = (c - 0.5)*MatCapContrast + 0.5;
    return clamp(c + MatCapBrightness, 0.0, 1.0);
}

void main(void)
{
    // The view space normal selects the texel: normals facing the camera map
    // to the center of the image and the ones at the silhouette to its border.
    // MatCapRadius < 1.0 keeps the border texels from being sampled.
    vec3 n = get_normal();
    vec3 vn = normalize(ViewFromWorld * n);
    // 0.497 instead of 0.5: stay half a texel inside the image so the
    // silhouette never samples the border texels
    vec2 uv = matcapRotate(vn.xy, MatCapRot)*0.497*MatCapRadius + 0.5;

    vec4 color = texture2D(MatCapMap, uv);
    color.rgb = matcapAdjust(color.rgb);
    vec4 basecolor = get_basecolor();
    color.a = basecolor.a;
    if(MatCapUseMaterial > 0) {
        // The matcap texture is sRGB, the material values are linear
        vec3 albedo = pow(basecolor.rgb, vec3(1.0/2.2));
        vec3 emi = pow(get_emission(), vec3(1.0/2.2));
        // The matcap has no separate diffuse and specular layers, as the
        // Blender ones have (diffuse is multiplied, specular is added). A
        // fraction of it is not multiplied by the albedo, so dark materials
        // keep their shape. Metals tint the specular, so they get less of it.
        float spec = 0.2 * (1.0 - get_pbr_omr().b);
        vec3 lit = color.rgb * mix(albedo, vec3(1.0), spec);
        // Same occlusion strength as the camera light
        lit = mix(lit, lit * get_occlusion(), 0.7);
        color.rgb = lit + emi;
    }
    // Exposure is linear and the matcap is sRGB
    color.rgb *= pow(Exposure, 1.0/2.2);
    gl_FragColor = color;
}
