#version 330

in vec2 uv;
out vec4 colour;

uniform sampler2D screen_tex;
uniform sampler2D mt;

void main() { 
  if(uv.x > 1 || uv.y > 1 || uv.x < 0 || uv.y < 0) discard;
  vec4 mtc = texture(mt, uv);
  vec2 offset = (mtc.rg - vec2(0.5, 0.5))*0.03;
  //colour = texture(mt, uv)*0.5 + texture(col, uv+offset)*0.5;
  colour = texture(screen_tex, uv+offset);
}
