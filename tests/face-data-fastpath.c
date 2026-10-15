#include "renderer.h"

#include <assert.h>

int main(void) {
    ObsFaceShaderData data = {0};
    assert(!obs_face_shader_data_requires_payload(NULL));
    assert(!obs_face_shader_data_requires_payload(&data));
    data.shader_id = 1;
    assert(obs_face_shader_data_requires_payload(&data));
    data.shader_id = 0;
    data.event_kind = OBS_FACE_SHADER_EVENT_INSERT;
    assert(obs_face_shader_data_requires_payload(&data));
    data.event_kind = OBS_FACE_SHADER_EVENT_DELETE;
    assert(obs_face_shader_data_requires_payload(&data));
    return 0;
}
