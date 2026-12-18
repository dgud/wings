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
uniform float MatCapRoughness;   // 0.0 keeps the texture sharp, 1.0 blurs it the most
uniform float MatCapMaxLod;      // mip level that gives the most blurred look
uniform sampler2D MatCapMap;
uniform float Exposure;          // linear, set for all programs in wings_shaders
uniform vec3 ws_eyepoint;
varying vec3 ws_position;

vec2 matcapRotate(vec2 v, vec2 cs)   // cs = (cos, sin)
{
    return vec2(v.x*cs.x - v.y*cs.y,
                v.x*cs.y + v.y*cs.x);
}

// Normal in the view frame of the pixel: x right, y up and z towards the
// viewer. The frame is built from the direction to the viewer of each pixel,
// so a surface facing the pixel maps to the center of the image, also near
// the edges of a wide perspective view.
vec3 matcapViewNormal(vec3 n)
{
    mat3 WorldFromView = transpose(ViewFromWorld);
    vec3 z = WorldFromView[2];
    // In a perspective projection (m[3][3] is 0) the direction changes per pixel
    if(gl_ProjectionMatrix[3][3] < 0.5)
        z = normalize(ws_eyepoint - ws_position);
    vec3 x = normalize(cross(WorldFromView[1], z));
    vec3 y = cross(z, x);
    return vec3(dot(x, n), dot(y, n), dot(z, n));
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
    // The view space normal selects the texel: normals facing the viewer map
    // to the center of the image and the ones at the silhouette to its border.
    // MatCapRadius < 1.0 keeps the border texels from being sampled.
    vec3 vn = matcapViewNormal(get_normal());

    // The material roughness (also from the map) picks a blurrier mip level.
    // The square root makes a slightly rough material already look blurred.
    float lod = 0.0;
    if(MatCapUseMaterial > 0)
        lod = sqrt(get_pbr_omr().g) * MatCapRoughness * MatCapMaxLod;

    // A blurry level averages texels from around the lookup point. At the
    // silhouette that reaches outside the sphere of the image, which is dark,
    // so the rim gets a dark outline. Keep the lookup away from the rim by
    // what the blur adds to one texel of the full size image. The image has
    // 2^(MatCapMaxLod+4) texels across and a texel of level lod is 2^lod
    // times larger.
    float texel = exp2(-MatCapMaxLod - 4.0);
    float blur = max(exp2(lod)*texel - texel, 0.0);
    float radius = min(MatCapRadius, (0.5 - blur)/0.497);

    // 0.497 instead of 0.5: stay half a texel inside the image so the
    // silhouette never samples the border texels
    vec2 uv = matcapRotate(vn.xy, MatCapRot)*0.497*radius + 0.5;
#ifdef GL_ARB_shader_texture_lod
    vec4 color = texture2DLod(MatCapMap, uv, lod);
#else
    vec4 color = texture2D(MatCapMap, uv);
#endif
    color.rgb = matcapAdjust(color.rgb);
    vec4 basecolor = get_basecolor();
    // The matcap texture is sRGB. The shading is done in linear space, as in
    // the other light shaders, and output_color() encodes the result.
    vec3 lin = SRGBtoLINEAR(color).rgb;
    if(MatCapUseMaterial > 0) {
        // The matcap has no separate diffuse and specular layers, as the
        // Blender ones have (diffuse is multiplied, specular is added). A
        // fraction of it is not multiplied by the albedo, so dark materials
        // keep their shape. Metals tint the specular, so they get less of it,
        // and they have no diffuse light, so they are also darker.
        float met = get_pbr_omr().b;
        float spec = 0.2 * (1.0 - met);
        // The share of white was tuned in sRGB space. Mixing it in linear
        // space washes the colors out (a pure red tint gets a 0.48 green
        // and blue instead of 0.2), so the tint is mixed in sRGB.
        vec3 tint = mix(pow(max(basecolor.rgb, vec3(0.0)), vec3(1.0/2.2)), vec3(1.0), spec);
        vec3 lit = lin * pow(tint, vec3(2.2));
        lit *= mix(1.0, 0.7, met);
        // Same occlusion strength as the camera light
        lit = mix(lit, lit * get_occlusion(), 0.7);
        lin = lit + get_emission();
    }
    lin *= Exposure;
    gl_FragColor = vec4(output_color(lin), basecolor.a);
}
