// adapted from https://webgpu.github.io/webgpu-samples/?sample=wireframe#wireframe.wgsl

struct OurVertexShaderOutput {
  @builtin(position) position: vec4f,
 @location(0) normal: vec3f,
  @location(1) barycenticCoord: vec3f,
};

@group(0) @binding(0) var<uniform> camera_matrix: mat4x4f;
@group(0) @binding(1) var<storage, read> triVerts : array<i32>;
@group(0) @binding(2) var<storage, read> xyz : array<f32>;
@group(0) @binding(3) var<storage, read> normals: array<f32>;
@group(0) @binding(4) var<uniform> model_matrix: mat4x4f;

@group(0) @binding(5) var<uniform> thickness: f32;
@group(0) @binding(6) var<uniform> alphaThreshold: f32;


@vertex
fn vs_main(@builtin(vertex_index) vertex_index: u32) -> OurVertexShaderOutput {

//    var i = in_vertex_index*3u;

    let vertNdx = vertex_index % 3;

    let cornerIndex = triVerts[vertex_index];

    var vsOutput: OurVertexShaderOutput;
    var originalPosition = vec4f ( xyz[cornerIndex*3 + 0], xyz[cornerIndex*3 + 1], xyz[cornerIndex*3 + 2], 1.0);

    vsOutput.position = camera_matrix * model_matrix * originalPosition;
    let normalIndex = vertex_index / 3;
     vsOutput.normal = vec3f ( normals[normalIndex*3 + 0], normals[normalIndex*3 + 1], normals[normalIndex*3 + 2]);

  vsOutput.barycenticCoord = vec3f(0);
  vsOutput.barycenticCoord[vertNdx] = 1.0;

    return vsOutput;
}



fn edgeFactor(bary: vec3f) -> f32 {
  let d = fwidth(bary);
  let a3 = smoothstep(vec3f(0.0), d * thickness, bary);
  return min(min(a3.x, a3.y), a3.z);
}


@fragment
fn fs_main(fsInput: OurVertexShaderOutput) -> @location(0) vec4f {

  let a = 1.0 - edgeFactor(fsInput.barycenticCoord);

  if (a < alphaThreshold) {
    discard;
  }

    var color = vec4f(1.0, 1.0, 1.0, 1.0);

    var lightFactor = 1.0;

//     var lightFactor = 0.5 + 0.5*dot(normalize(fsInput.normal), normalize(vec3f(-1.75, 2.75, -3.75)));

    return vec4f(color.rgb * lightFactor, a);
}
