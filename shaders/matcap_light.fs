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

varying vec3 ws_position;

uniform vec3 ws_eyepoint;
uniform mat3 ViewFromWorld;  // rotation part of the view matrix
uniform vec2 MatCapRot;      // cos and sin of the texture rotation
uniform int MatCapUseDiffuse;
uniform sampler2D MatCapMap;

// The reflection vector reaches the border of the texture at the silhouette,
// where the outermost texels are the dark rim (or outside the sphere circle).
// Keep a margin so the border texels are never sampled.
const float MatCapRadius = 1.0;

vec2 matcapUV(vec3 vec)
{
    float ofs = 2.0*sqrt(vec.x*vec.x + vec.y*vec.y + (vec.z+1.0)*(vec.z+1.0));
    return vec.xy/max(ofs, 0.0001)*MatCapRadius + 0.5;
}

vec3 matcapRotate(vec3 v, vec2 cs)
{
    vec3 n = vec3(0.0, 0.0, 1.0);
    return v*cs.x + cross(n, v)*cs.y + n*dot(n, v)*(1.0 - cs.x);
}

void main(void)
{
    vec3 n = get_normal();
    vec3 v = normalize(ws_eyepoint-ws_position);  // point to camera
    vec3 r = normalize(ViewFromWorld * reflect(-v, n));  // reflection in view space
    vec3 rr = normalize(matcapRotate(r, MatCapRot));

    vec4 color = texture2D(MatCapMap, matcapUV(rr));
    if(MatCapUseDiffuse > 0) {
        // The matcap texture is sRGB, get_basecolor() is linear
        vec4 basecolor = get_basecolor();
        color = vec4(color.rgb * pow(basecolor.rgb, vec3(1.0/2.2)), basecolor.a);
    } else
        color.a = 1.0;
    gl_FragColor = color;
}
