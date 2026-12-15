//
// Vertex shader for copying the linear scene-light buffer to the
// window. The quad is given in normalized device coordinates.
//
#version 120

varying vec2 uv;

void main(void)
{
    uv = gl_Vertex.xy * 0.5 + 0.5;
    gl_Position = vec4(gl_Vertex.xy, 0.0, 1.0);
}
