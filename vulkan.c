/* See LICENSE for license details. */
// TODO(rnp)
// [ ]: pipeline destruction hazard
//   - currently we only allow one command buffer to be in flight at a time.
//     It holds the lock on the command pool while active. This allows us to
//     use the lock to prevent in flight pipelines from being destroyed while
//     they are still in use. This will not work if multiple buffers are
//     allowed in flight at once.
//   - Notably, there is still a current hazard: pipelines may end up in use
//     on different command pools at the same time. None of the code is doing
//     this but nothing is preventing it.
//   - One possible answer to this is that it is not the GPU layers responsibility to
//     deal with this.
// [ ]: what is needed for HDR? I think it makes sense to just default to it nowadays
// [ ]: once opengl is removed switch images to SRGB and/or 16 bit Float

#include "beamformer_internal.h"
#include "vulkan.h"
#include "external/glslang/glslang/Include/glslang_c_interface.h"

#define VulkanDebug BEAMFORMER_DEBUG

#define ForceSingleQueue             (0)
#define ForceStagingBuffers          (0)
#define SupportNonCoherentHostMemory (0)

#define glslang_info(s) str8("[glslang] " s)
#define vulkan_info(s)  str8("[vulkan]  " s)

#define ValidVulkanHandle(h) ((h).value[0] != 0)

#define MaxCommandBuffersInFlight  (3)
#define MaxCommandBufferTimestamps (1024)

typedef enum {
	VulkanQueueKind_Graphics,
	VulkanQueueKind_Compute,
	VulkanQueueKind_Transfer,
	VulkanQueueKind_Count,
} VulkanQueueKind;

typedef enum {
	VulkanMemoryKind_Device,
	#if ForceStagingBuffers
	VulkanMemoryKind_BAR = VulkanMemoryKind_Device,
	#else
	VulkanMemoryKind_BAR,
	#endif
	VulkanMemoryKind_Host,
	VulkanMemoryKind_Count,
} VulkanMemoryKind;

typedef struct VulkanEntity VulkanEntity;

typedef struct {
	VkDeviceMemory    memory;
	VkBuffer          buffer;
	u64               memory_size;

	void *            host_pointer;

	VulkanMemoryKind  memory_kind;

	// NOTE: only used when the buffer is backing a VulkanRenderModel.
	VkIndexType       index_type;

	// NOTE(rnp): only valid for buffer that will be written from the CPU and
	// when the system needs to use a staging buffer rather than BAR access
	VulkanEntity *next;
} VulkanBuffer;

typedef struct {
	VkDeviceMemory    memory;
	VkImage           image;
	VkImageView       view;
} VulkanImage;

typedef struct {
	VkPipeline         pipeline;
	VkPipelineLayout   layout;
	VkShaderStageFlags stage_flags;
} VulkanPipeline;

typedef struct {
	VkSemaphore semaphore;
	u64         value;
} VulkanSemaphore;

typedef struct {
	GPUTimeline timeline;
	u32         buffer_index;
	// NOTE(rnp): since there may not be QueueKind_Count queues, when putting values into this
	// array you must be careful to map through the queue_indices array in the vulkan_context.
	u64 in_flight_wait_values[VulkanQueueKind_Count];
} VulkanCommandBuffer;

typedef enum {
	VulkanEntityKind_Buffer,
	VulkanEntityKind_CommandBuffer,
	VulkanEntityKind_Image,
	VulkanEntityKind_Pipeline,
	VulkanEntityKind_RenderModel,
	VulkanEntityKind_Semaphore,
} VulkanEntityKind;

struct VulkanEntity {
	VulkanEntity *   next;
	VulkanEntityKind kind;
	union {
		VulkanBuffer        buffer;
		VulkanCommandBuffer command_buffer;
		VulkanImage         image;
		VulkanPipeline      pipeline;
		VulkanSemaphore     semaphore;
	} as;
};

typedef alignment(64) struct {
	i32 lock;

	u16     queue_family;
	u16     queue_index;
	VkQueue queue;

	VulkanSemaphore timeline_semaphore;

	VkPipelineStageFlags2 pipeline_stage_flags;
} VulkanQueue;
static_assert(alignof(VulkanQueue) == 64 && "VulkanQueue must be placed on its own cacheline");

typedef alignment(64) struct {
	i32             lock;
	u32             next_command_buffer_index;

	// NOTE(rnp): small arena for storing temporary data during submission
	Arena          *arena;

	VulkanPipeline *bound_pipeline;

	u64             last_submission_values[MaxCommandBuffersInFlight];
	u64             timestamp_counts[MaxCommandBuffersInFlight];

	VkCommandPool   handle;
	VkQueryPool     query_pool;
	VkCommandBuffer buffers[MaxCommandBuffersInFlight];
} VulkanCommandPool;

typedef struct {
	Arena            *arena;
	i32               arena_lock;

	VkInstance        handle;
	VkDevice          device;
	VkPhysicalDevice  physical_device;

	// NOTE(rnp): fallback for when a shader fails to compile
	VulkanPipeline    default_compute_pipeline;
	VulkanPipeline    default_graphics_pipeline;

	GPUInfo           gpu_info;

	struct {
		u64             max_allocation_size;
		u64             non_coherent_atom_size;
		u64             memory_heap_sizes[VulkanMemoryKind_Count];
		u8              gpu_heap_index;
		i8              memory_type_indices[VulkanMemoryKind_Count];
		b8              memory_host_coherent[VulkanMemoryKind_Count];
		static_assert(VK_MAX_MEMORY_HEAPS < I8_MAX);
		static_assert(VK_MAX_MEMORY_TYPES < U8_MAX);
	} memory_info;

	VulkanCommandPool *command_pools[GPUTimeline_Count];
	VulkanQueue       *queues[VulkanQueueKind_Count];
	// NOTE(rnp): there are a few places in the code where simply going through the queues map
	// is not sufficient. those places need to know of the unique queues which unique queue
	// is being referred to. that code uses this map instead.
	u16               queue_indices[VulkanQueueKind_Count];
	u16               unique_queues;

	VkFormat          swap_chain_image_format;
	VkFormat          depth_stencil_format;


	VulkanEntity     *entity_freelist;
	Arena            *entity_arena;
	i32               entity_lock;
} VulkanContext;

read_only char *vk_required_instance_extensions[] = {
};

#if OS_WINDOWS
#define VK_OS_REQUIRED_DEVICE_EXTENSIONS_LIST \
	X("VK_KHR_external_memory_win32") \
	X("VK_KHR_external_semaphore_win32") \

#else
#define VK_OS_REQUIRED_DEVICE_EXTENSIONS_LIST \
	X("VK_KHR_external_memory_fd") \
	X("VK_KHR_external_semaphore_fd") \

#endif

#define VK_REQUIRED_DEVICE_EXTENSIONS_LIST \
	X("VK_KHR_16bit_storage") \
	X("VK_KHR_8bit_storage") \
	X("VK_KHR_external_memory") \
	X("VK_KHR_external_semaphore") \
	X("VK_KHR_storage_buffer_storage_class") \
	X("VK_KHR_timeline_semaphore") \
	VK_OS_REQUIRED_DEVICE_EXTENSIONS_LIST

#define X(str) str8_comp(str),
read_only str8 vk_required_device_extensions[] = {VK_REQUIRED_DEVICE_EXTENSIONS_LIST};
#undef X

#define VK_OPTIONAL_DEVICE_EXTENSIONS_LIST \
	X(VK_KHR, cooperative_matrix) \

#define X(p, s, ...) str8_comp(#p "_" #s),
read_only str8 vk_optional_device_extensions[] = {VK_OPTIONAL_DEVICE_EXTENSIONS_LIST};
#undef X

#define VK_REQUIRED_PHYSICAL_FEATURES \
	X(shaderInt16) \
	X(shaderInt64) \

#define VK_REQUIRED_PHYSICAL_11_FEATURES \
	X(storageBuffer16BitAccess) \
	X(storagePushConstant16) \

#define VK_REQUIRED_PHYSICAL_12_FEATURES \
	X(bufferDeviceAddress) \
	X(shaderFloat16) \
	X(shaderInt8) \
	X(storageBuffer8BitAccess) \
	X(timelineSemaphore) \
	X(vulkanMemoryModel) \

#define VK_REQUIRED_PHYSICAL_13_FEATURES \
	X(dynamicRendering) \
	X(synchronization2) \

#define VK_DEBUG_EXTENSIONS \
	X(VK_KHR, shader_non_semantic_info) \
	X(VK_KHR, shader_relaxed_extended_instruction) \

#define X(p, s, ...) str8_comp(#p "_" #s),
read_only str8 vk_debug_extensions[] = {VK_DEBUG_EXTENSIONS};
#undef X

#define VK_INSTANCE_DEBUG_EXTENSIONS_LIST \
	X(VK_EXT, debug_utils) \

#define X(p, s, ...) str8_comp(#p "_" #s),
read_only str8 vk_instance_debug_extensions[] = {VK_INSTANCE_DEBUG_EXTENSIONS_LIST};
#undef X

#if VulkanDebug
#define VK_VALIDATION_LAYERS_LIST \
	X(KHRONOS, validation) \

#else
#define VK_VALIDATION_LAYERS_LIST
#endif

read_only str8 vk_validation_layers[] = {
	#define X(vendor, name, ...) str8_comp("VK_LAYER_" #vendor "_" #name),
	VK_VALIDATION_LAYERS_LIST
	#undef X
};

global struct {
	u32 driver_api_version;
	union {
		struct {
			#define X(_, name, ...) b8 name;
			VK_OPTIONAL_DEVICE_EXTENSIONS_LIST
			#undef X
		};
		b8 E[countof(vk_optional_device_extensions)];
	} optional;

	union {
		struct {
			#define X(_, name, ...) b8 name;
			VK_DEBUG_EXTENSIONS
			#undef X
		};
		b8 E[countof(vk_debug_extensions)];
	} debug;

	union {
		struct {
			#define X(_, name, ...) b8 name;
			VK_INSTANCE_DEBUG_EXTENSIONS_LIST
			#undef X
		};
		b8 E[countof(vk_instance_debug_extensions)];
	} instance;

	#if VulkanDebug
	struct {
		union {
			struct {
				#define X(_, name, ...) b8 name;
				VK_VALIDATION_LAYERS_LIST
				#undef X
			};
			b8 E[countof(vk_validation_layers)];
		} enabled;

		union {
			struct {
				#define X(_, name, ...) u32 name;
				VK_VALIDATION_LAYERS_LIST
				#undef X
			};
			u32 E[countof(vk_validation_layers)];
		} version;
	} layers;
	#endif
} vulkan_config;

#define MAX_ENABLED_EXTENSIONS (  countof(vk_required_device_extensions) \
                                + countof(vk_optional_device_extensions) \
                                + countof(vk_debug_extensions) \
                               )

global VulkanContext vulkan_context[1];

/* NOTE(rnp): the idea here is to set reasonable development constraints.
 * They should probably not match one to one with the maximums of the dev
 * machine's hardware. Instead these are here to cause compile time failure
 * for features which are not expected to work everywhere. */
read_only glslang_resource_t glslc_resource_constraints[1] = {{
	.max_compute_work_group_count_x = 65535,
	.max_compute_work_group_count_y = 65535,
	.max_compute_work_group_count_z = 65535,
	.max_compute_work_group_size_x  = 1024,
	.max_compute_work_group_size_y  = 1024,
	.max_compute_work_group_size_z  = 1024,

	// NOTE: taken from glslang defaults
	.max_lights = 32,
	.max_clip_planes = 6,
	.max_texture_units = 32,
	.max_texture_coords = 32,
	.max_vertex_attribs = 64,
	.max_vertex_uniform_components = 4096,
	.max_varying_floats = 64,
	.max_vertex_texture_image_units = 32,
	.max_combined_texture_image_units = 80,
	.max_texture_image_units = 32,
	.max_fragment_uniform_components = 4096,
	.max_draw_buffers = 32,
	.max_vertex_uniform_vectors = 128,
	.max_varying_vectors = 8,
	.max_fragment_uniform_vectors = 16,
	.max_vertex_output_vectors = 16,
	.max_fragment_input_vectors = 15,
	.min_program_texel_offset = -8,
	.max_program_texel_offset = 7,
	.max_clip_distances = 8,
	.max_compute_uniform_components = 1024,
	.max_compute_texture_image_units = 16,
	.max_compute_image_uniforms = 8,
	.max_compute_atomic_counters = 8,
	.max_compute_atomic_counter_buffers = 1,
	.max_varying_components = 60,
	.max_vertex_output_components = 64,
	.max_fragment_input_components = 128,
	.max_image_units = 8,
	.max_combined_image_units_and_fragment_outputs = 8,
	.max_combined_shader_output_resources = 8,
	.max_image_samples = 0,
	.max_vertex_image_uniforms = 0,
	.max_fragment_image_uniforms = 8,
	.max_combined_image_uniforms = 8,
	.max_viewports = 16,
	.max_vertex_atomic_counters = 0,
	.max_fragment_atomic_counters = 8,
	.max_combined_atomic_counters = 8,
	.max_atomic_counter_bindings = 1,
	.max_vertex_atomic_counter_buffers = 0,
	.max_fragment_atomic_counter_buffers = 1,
	.max_combined_atomic_counter_buffers = 1,
	.max_atomic_counter_buffer_size = 16384,
	.max_transform_feedback_buffers = 4,
	.max_transform_feedback_interleaved_components = 64,
	.max_cull_distances = 8,
	.max_combined_clip_and_cull_distances = 8,
	.max_samples = 4,
	.max_mesh_output_vertices_ext = 256,
	.max_mesh_output_primitives_ext = 256,
	.max_mesh_work_group_size_x_ext = 128,
	.max_mesh_work_group_size_y_ext = 128,
	.max_mesh_work_group_size_z_ext = 128,
	.max_task_work_group_size_x_ext = 128,
	.max_task_work_group_size_y_ext = 128,
	.max_task_work_group_size_z_ext = 128,
	.max_mesh_view_count_ext = 4,
	.max_dual_source_draw_buffers_ext = 1,

	.limits = {
		.non_inductive_for_loops                  = 1,
		.while_loops                              = 1,
		.do_while_loops                           = 1,
		.general_uniform_indexing                 = 1,
		.general_attribute_matrix_vector_indexing = 1,
		.general_varying_indexing                 = 1,
		.general_sampler_indexing                 = 1,
		.general_variable_indexing                = 1,
		.general_constant_matrix_vector_indexing  = 1,
	},
}};

#if BEAMFORMER_RENDERDOC_HOOKS
DEBUG_IMPORT void *
vk_renderdoc_instance_handle(void)
{
	return *((void **)vulkan_context->handle);
}
#endif

#if VulkanDebug
#define vk_label_object(k, h, label, extra) vk_label_object_(VK_OBJECT_TYPE_##k, (u64)h, label, extra)
function void
vk_label_object_(VkObjectType kind, u64 handle, str8 label, str8 extra)
{
	local_persist u8 buffer[1024];
	Stream sb = stream_from_buffer(buffer, countof(buffer));
	if (vulkan_config.instance.debug_utils && label.length > 0) {
		stream_append_str8s(&sb, label, str8(" ("), extra, str8(")"));
		stream_append_byte(&sb, 0);
		if (!sb.errors) {
			VkDebugUtilsObjectNameInfoEXT object_name_info = {
				.sType        = VK_STRUCTURE_TYPE_DEBUG_UTILS_OBJECT_NAME_INFO_EXT,
				.objectType   = kind,
				.objectHandle = handle,
				.pObjectName  = (char *)sb.data,
			};
			vkSetDebugUtilsObjectNameEXT(vulkan_context->device, &object_name_info);
		}
	}
}
#else
#define vk_label_object(...)
#define vk_label_object_(...)
#endif

function VulkanEntity *
vk_entity_allocate(VulkanEntityKind kind)
{
	VulkanEntity *result = 0;
	DeferLoop(take_lock(&vulkan_context->entity_lock, -1), release_lock(&vulkan_context->entity_lock))
	{
		result = SLLPopFreelist(vulkan_context->entity_freelist);
		if (!result) result = push_struct_no_zero(vulkan_context->entity_arena, VulkanEntity);
	}

	zero_struct(result);
	result->kind = kind;
	return result;
}

function void
vk_entity_release(VulkanEntity *entity)
{
	DeferLoop(take_lock(&vulkan_context->entity_lock, -1), release_lock(&vulkan_context->entity_lock))
	{
		SLLStackPush(vulkan_context->entity_freelist, entity, next);
	}
}

function void *
vk_entity_data(u64 handle, VulkanEntityKind kind)
{
	VulkanEntity *e = (VulkanEntity *)handle;
	assert(handle && e->kind == kind);
	return &e->as;
}

function VkCommandBuffer
vk_command_buffer(GPUCommandList h)
{
	VulkanCommandBuffer *vcb = vk_entity_data(h.value, VulkanEntityKind_CommandBuffer);
	VulkanCommandPool   *vcp = vulkan_context->command_pools[vcb->timeline];
	VkCommandBuffer result = vcp->buffers[vcb->buffer_index];
	return result;
}

#define glslang_log(a, ...) glslang_log_(a, arg_list(str8, __VA_ARGS__))
function void
glslang_log_(Arena *arena, str8 *items, u64 count)
{
	Stream sb = arena_stream(arena);
	stream_append_str8(&sb, glslang_info(""));
	stream_append_str8s_(&sb, items, count);
	if (sb.data[sb.widx - 1] != '\n') stream_append_byte(&sb, '\n');
	os_console_log(sb.data, sb.widx);
}

function str8
glsl_to_spirv(Arena *arena, u32 kind, str8 shader_text, str8 name)
{
	/* NOTE(rnp): glslang's garbage c interface doesn't expose internal usage of strings with length */
	assert(shader_text.data[shader_text.length] == 0);

	glslang_input_t input = {
		.language                          = GLSLANG_SOURCE_GLSL,
		.stage                             = kind,
		.client                            = GLSLANG_CLIENT_VULKAN,
		.client_version                    = GLSLANG_TARGET_VULKAN_1_4,
		.target_language                   = GLSLANG_TARGET_SPV,
		.target_language_version           = GLSLANG_TARGET_SPV_1_6,
		.code                              = (c8 *)shader_text.data,
		.default_version                   = 460,
		.default_profile                   = GLSLANG_NO_PROFILE,
		.force_default_version_and_profile = 0,
		.forward_compatible                = 0,
		.messages                          = GLSLANG_MSG_DEFAULT_BIT,
		.resource                          = glslc_resource_constraints,
	};
	glslang_shader_t *shader = glslang_shader_create(&input);

	str8 error = {0};
	if (glslang_shader_preprocess(shader, &input)) {
		if (!glslang_shader_parse(shader, &input))
			error = str8("parsing failed");
	} else {
		error = str8("preprocessing failed");
	}

	if (error.length) {
		glslang_log(arena, name, str8(": "), error, str8("\n"),
		            str8_from_c_str((c8 *)glslang_shader_get_info_log(shader)),
		            str8_from_c_str((c8 *)glslang_shader_get_info_debug_log(shader)));
		glslang_shader_delete(shader);
		shader = 0;
	}

	str8 result = {0};
	if (shader) {
		glslang_program_t *program = glslang_program_create();
		glslang_program_add_shader(program, shader);
		i32 messages = GLSLANG_MSG_DEBUG_INFO_BIT|GLSLANG_MSG_SPV_RULES_BIT|GLSLANG_MSG_VULKAN_RULES_BIT;
		if (glslang_program_link(program, messages)) {
			glslang_spv_options_t options = {.validate = 1,};

			if (vulkan_config.debug.shader_non_semantic_info &&
			    vulkan_config.debug.shader_relaxed_extended_instruction)
			{
				options.generate_debug_info                  = 1;
				options.emit_nonsemantic_shader_debug_info   = 1;
				options.emit_nonsemantic_shader_debug_source = 1;
			}

			glslang_program_add_source_text(program, kind, (c8 *)shader_text.data, shader_text.length);
			glslang_program_SPIRV_generate_with_options(program, kind, &options);

			u32 words     = glslang_program_SPIRV_get_size(program);
			result.data   = (u8 *)push_array_no_zero(arena, u32, words);
			result.length = words * sizeof(u32);
			glslang_program_SPIRV_get(program, (u32 *)result.data);

			str8 spirv_msg = str8_from_c_str((c8 *)glslang_program_SPIRV_get_messages(program));
			if (spirv_msg.length) glslang_log(arena, name, str8(": spirv info: "), spirv_msg);
		} else {
			glslang_log(arena, name, str8(": shader linking failed\n"),
			            str8_from_c_str((c8 *)glslang_program_get_info_log(program)),
			            str8_from_c_str((c8 *)glslang_program_get_info_debug_log(program)));
		}
		glslang_shader_delete(shader);
		glslang_program_delete(program);
	}

	return result;
}

function u32
vk_shader_kind_to_glslang_shader_kind(u32 kind)
{
	u32 result = ctz_u64(kind);
	return result;
}

function VkShaderModule
vk_compile_shader_module(Arena *arena, u32 kind, str8 text, str8 name)
{
	VkShaderModule result = {0};
	str8 spirv = glsl_to_spirv(arena, vk_shader_kind_to_glslang_shader_kind(kind), text, name);
	VkShaderModuleCreateInfo create_info = {
		.sType    = VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO,
		.codeSize = (u64)spirv.length,
		.pCode    = (u32 *)spirv.data,
	};
	if (spirv.length > 0) vkCreateShaderModule(vulkan_context->device, &create_info, 0, &result);

	return result;
}

function VkShaderStageFlags
vk_stage_flags_from_shader_kind(GPUShaderKind kind)
{
	read_only VkShaderStageFlags map[GPUShaderKind_Count + 1] = {
		[GPUShaderKind_Vertex]   = VK_SHADER_STAGE_VERTEX_BIT,
		[GPUShaderKind_Mesh]     = VK_SHADER_STAGE_MESH_BIT_EXT,
		[GPUShaderKind_Fragment] = VK_SHADER_STAGE_FRAGMENT_BIT,
		[GPUShaderKind_Compute]  = VK_SHADER_STAGE_COMPUTE_BIT,
		[GPUShaderKind_Count]    = 0,
	};
	VkShaderStageFlags result = map[Clamp((u32)kind, 0, GPUShaderKind_Count)];
	return result;
}

function VkSpecializationMapEntry *
vk_specialization_map_from_struct_id(Arena *arena, i32 struct_id)
{
	assert(struct_id >= 0);
	const MetaStructInfo   *si = meta_struct_info_by_id + struct_id;
	const MetaStructMember *sm = meta_struct_members_by_id[struct_id];
	VkSpecializationMapEntry *result = push_array(arena, VkSpecializationMapEntry, si->member_count);
	for EachIndex(si->member_count, it) {
		result[it].constantID = it;
		result[it].offset     = sm[it].offset;
		result[it].size       = meta_kind_byte_sizes[sm[it].type_id];
	}
	return result;
}

function VulkanPipeline
vk_compute_pipeline_from_info(Arena *arena, GPUShaderCreateInfo *info, u32 push_constants_size)
{
	VulkanPipeline result = {.stage_flags = VK_SHADER_STAGE_COMPUTE_BIT};
	VkShaderModule module = vk_compile_shader_module(arena, VK_SHADER_STAGE_COMPUTE_BIT, info->text, info->name);
	if (module) {
		VkPushConstantRange push_constant_range = {
			.stageFlags = VK_SHADER_STAGE_COMPUTE_BIT,
			.offset     = 0,
			.size       = push_constants_size,
		};

		VkPipelineLayoutCreateInfo pipeline_layout_create_info = {
			.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO,
			.pushConstantRangeCount = push_constants_size ? 1 : 0,
			.pPushConstantRanges    = push_constants_size ? &push_constant_range : 0,
		};

		vkCreatePipelineLayout(vulkan_context->device, &pipeline_layout_create_info, 0, &result.layout);

		VkComputePipelineCreateInfo pipeline_create_info = {
			.sType  = VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO,
			.layout = result.layout,
			.stage  = {
				.sType  = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO,
				.stage  = VK_SHADER_STAGE_COMPUTE_BIT,
				.module = module,
				.pName  = "main",
			},
		};

		VkSpecializationInfo specialization_info = {0};
		if (info->specialization_data && info->specialization_struct_id >= 0) {
			const MetaStructInfo *si = meta_struct_info_by_id + info->specialization_struct_id;
			pipeline_create_info.stage.pSpecializationInfo = &specialization_info;
			specialization_info.pMapEntries   = vk_specialization_map_from_struct_id(arena, info->specialization_struct_id);
			specialization_info.mapEntryCount = si->member_count;
			specialization_info.dataSize      = si->size;
			specialization_info.pData         = info->specialization_data;
		}

		vkCreateComputePipelines(vulkan_context->device, 0, 1, &pipeline_create_info, 0, &result.pipeline);

		vk_label_object(PIPELINE,        result.pipeline, info->name, str8("Pipeline"));
		vk_label_object(PIPELINE_LAYOUT, result.layout,   info->name, str8("Pipeline Layout"));
		vk_label_object(SHADER_MODULE,   module,          info->name, str8("Module"));

		vkDestroyShaderModule(vulkan_context->device, module, 0);
	}
	if (result.pipeline == 0) result = vulkan_context->default_compute_pipeline;

	return result;
}

function VulkanPipeline
vk_graphics_pipeline_from_infos(Arena *arena, GPUShaderCreateInfo *infos, u32 count, u32 push_constants_size)
{
	assume(count == 2);

	VulkanPipeline result = {0};
	VkShaderModule modules[2];

	modules[0] = vk_compile_shader_module(arena, vk_stage_flags_from_shader_kind(infos[0].kind),
	                                      infos[0].text, infos[0].name);
	modules[1] = vk_compile_shader_module(arena, vk_stage_flags_from_shader_kind(infos[1].kind),
	                                      infos[1].text, infos[1].name);
	if (modules[0] && modules[1]) {
		result.stage_flags = vk_stage_flags_from_shader_kind(infos[0].kind)
		                     | vk_stage_flags_from_shader_kind(infos[1].kind);

		VkPushConstantRange pcr = {
			.stageFlags = result.stage_flags,
			.offset     = 0,
			.size       = push_constants_size,
		};

		VkPipelineLayoutCreateInfo pipeline_layout_info = {
			.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO,
			.pushConstantRangeCount = push_constants_size ? 1    : 0,
			.pPushConstantRanges    = push_constants_size ? &pcr : 0,
		};

		vkCreatePipelineLayout(vulkan_context->device, &pipeline_layout_info, 0, &result.layout);

		VkPipelineShaderStageCreateInfo shader_stage_create_infos[2] = {
			{
				.sType  = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO,
				.stage  = vk_stage_flags_from_shader_kind(infos[0].kind),
				.module = modules[0],
				.pName  = "main",
			},
			{
				.sType  = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO,
				.stage  = vk_stage_flags_from_shader_kind(infos[1].kind),
				.module = modules[1],
				.pName  = "main",
			},
		};

		VkPipelineVertexInputStateCreateInfo vertex_input_info = {
			.sType = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO,
		};

		VkPipelineInputAssemblyStateCreateInfo input_assembly_info = {
			.sType    = VK_STRUCTURE_TYPE_PIPELINE_INPUT_ASSEMBLY_STATE_CREATE_INFO,
			.topology = VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST,
		};

		VkPipelineViewportStateCreateInfo viewport_info = {
			.sType         = VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO,
			.viewportCount = 1,
			.scissorCount  = 1,
		};

		VkPipelineRasterizationStateCreateInfo rasterization_info = {
			.sType       = VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO,
			.polygonMode = VK_POLYGON_MODE_FILL,
			.lineWidth   = 1.0f,
			.cullMode    = VK_CULL_MODE_BACK_BIT,
			.frontFace   = VK_FRONT_FACE_CLOCKWISE,
		};

		VkPipelineMultisampleStateCreateInfo multisampling_info = {
			.sType                = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO,
			.rasterizationSamples = vulkan_context->gpu_info.max_msaa_samples,
		};

		VkPipelineDepthStencilStateCreateInfo depth_test_create_info = {
			.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO,
			.depthTestEnable       = 1,
			.depthWriteEnable      = 1,
			.depthCompareOp        = VK_COMPARE_OP_LESS,
			.depthBoundsTestEnable = 1,
			.stencilTestEnable     = 0,
			.front                 = {0},
			.back                  = {0},
			.minDepthBounds        = 0.0f,
			.maxDepthBounds        = 1.0f,
		};

		u32 colour_mask = VK_COLOR_COMPONENT_R_BIT|VK_COLOR_COMPONENT_G_BIT|VK_COLOR_COMPONENT_B_BIT|VK_COLOR_COMPONENT_A_BIT;
		VkPipelineColorBlendAttachmentState blend_state = {
			.colorWriteMask      = colour_mask,
			.blendEnable         = 1,
			.srcColorBlendFactor = VK_BLEND_FACTOR_SRC_ALPHA,
			.dstColorBlendFactor = VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA,
			.colorBlendOp        = VK_BLEND_OP_ADD,
			.srcAlphaBlendFactor = VK_BLEND_FACTOR_ONE,
			.dstAlphaBlendFactor = VK_BLEND_FACTOR_ZERO,
			.alphaBlendOp        = VK_BLEND_OP_ADD,
		};

		VkPipelineColorBlendStateCreateInfo colour_blend_state_create = {
			.sType           = VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO,
			.logicOpEnable   = 0,
			.logicOp         = VK_LOGIC_OP_COPY,
			.attachmentCount = 1,
			.pAttachments    = &blend_state,
		};

		VkDynamicState dynamic_states[] = {
			VK_DYNAMIC_STATE_VIEWPORT,
			VK_DYNAMIC_STATE_SCISSOR,
		};

		VkPipelineDynamicStateCreateInfo dynamic_state_info = {
			.sType             = VK_STRUCTURE_TYPE_PIPELINE_DYNAMIC_STATE_CREATE_INFO,
			.dynamicStateCount = countof(dynamic_states),
			.pDynamicStates    = dynamic_states,
		};

		//VkFormat colour_attachment_format = VK_FORMAT_R8G8B8A8_SRGB;
		VkFormat colour_attachment_format = VK_FORMAT_R8G8B8A8_UNORM;
		VkPipelineRenderingCreateInfo rendering_create_info = {
			.sType                   = VK_STRUCTURE_TYPE_PIPELINE_RENDERING_CREATE_INFO,
			.colorAttachmentCount    = 1,
			.pColorAttachmentFormats = &colour_attachment_format,
			.depthAttachmentFormat   = vulkan_context->depth_stencil_format,
			.stencilAttachmentFormat = vulkan_context->depth_stencil_format,
		};

		VkGraphicsPipelineCreateInfo pci = {
			.sType               = VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO,
			.pNext               = &rendering_create_info,
			.stageCount          = countof(shader_stage_create_infos),
			.pStages             = shader_stage_create_infos,
			.pVertexInputState   = &vertex_input_info,
			.pInputAssemblyState = &input_assembly_info,
			.pViewportState      = &viewport_info,
			.pRasterizationState = &rasterization_info,
			.pMultisampleState   = &multisampling_info,
			.pDepthStencilState  = &depth_test_create_info,
			.pColorBlendState    = &colour_blend_state_create,
			.pDynamicState       = &dynamic_state_info,
			.layout              = result.layout,
		};

		vkCreateGraphicsPipelines(vulkan_context->device, 0, 1, &pci,0, &result.pipeline);

		read_only str8 extras[GPUShaderKind_Count] = {
			[GPUShaderKind_Vertex]   = str8_comp("Vertex Module"),
			[GPUShaderKind_Mesh]     = str8_comp("Mesh Module"),
			[GPUShaderKind_Fragment] = str8_comp("Fragment Module"),
		};
		assert((u64)infos[0].kind < countof(extras));
		assert((u64)infos[1].kind < countof(extras));

		vk_label_object(PIPELINE,        result.pipeline, infos[0].name, str8("Pipeline"));
		vk_label_object(PIPELINE_LAYOUT, result.layout,   infos[0].name, str8("Pipeline Layout"));
		//vk_label_object_(VK_OBJECT_TYPE_SHADER_MODULE, (u64)modules[0], infos[0].name, extras[infos[0].kind]);
		//vk_label_object_(VK_OBJECT_TYPE_SHADER_MODULE, (u64)modules[1], infos[1].name, extras[infos[1].kind]);
	}

	if (modules[0]) vkDestroyShaderModule(vulkan_context->device, modules[0], 0);
	if (modules[1]) vkDestroyShaderModule(vulkan_context->device, modules[1], 0);

	if (result.pipeline == 0) result = vulkan_context->default_graphics_pipeline;

	return result;
}

function VulkanSemaphore
vk_make_semaphore(OSHandle *export)
{
	VulkanContext *vk = vulkan_context;

	VkSemaphoreCreateInfo       sci  = {.sType = VK_STRUCTURE_TYPE_SEMAPHORE_CREATE_INFO};
	VkExportSemaphoreCreateInfo esci = {
		.sType       = VK_STRUCTURE_TYPE_EXPORT_SEMAPHORE_CREATE_INFO,
		.handleTypes = OS_WINDOWS ? VK_EXTERNAL_SEMAPHORE_HANDLE_TYPE_OPAQUE_WIN32_BIT
		                          : VK_EXTERNAL_SEMAPHORE_HANDLE_TYPE_OPAQUE_FD_BIT,
	};
	VkSemaphoreTypeCreateInfo stc = {
		.sType         = VK_STRUCTURE_TYPE_SEMAPHORE_TYPE_CREATE_INFO,
		.semaphoreType = VK_SEMAPHORE_TYPE_TIMELINE,
	};

	if (export) sci.pNext = &esci;
	else        sci.pNext = &stc;

	VulkanSemaphore result = {0};

	vkCreateSemaphore(vk->device, &sci, 0, &result.semaphore);

	if (export) {
		if (OS_WINDOWS) {
			VkSemaphoreGetWin32HandleInfoKHR ghi = {
				.sType      = VK_STRUCTURE_TYPE_SEMAPHORE_GET_WIN32_HANDLE_INFO_KHR,
				.handleType = VK_EXTERNAL_SEMAPHORE_HANDLE_TYPE_OPAQUE_WIN32_BIT,
				.semaphore  = result.semaphore,
			};
			void *handle;
			vkGetSemaphoreWin32HandleKHR(vk->device, &ghi, &handle);
			export->value[0] = (u64)handle;
		} else {
			VkSemaphoreGetFdInfoKHR ghi = {
				.sType      = VK_STRUCTURE_TYPE_SEMAPHORE_GET_FD_INFO_KHR,
				.handleType = VK_EXTERNAL_SEMAPHORE_HANDLE_TYPE_OPAQUE_FD_BIT,
				.semaphore  = result.semaphore,
			};
			i32 handle;
			vkGetSemaphoreFdKHR(vk->device, &ghi, &handle);
			export->value[0] = (u64)handle;
		}
	}

	return result;
}

function void
vk_release_memory(VkDeviceMemory memory, u64 size)
{
	VulkanContext *vk = vulkan_context;
	vkFreeMemory(vk->device, memory, 0);
	atomic_add_u64(&vk->gpu_info.gpu_heap_used, -size);
}

function b32
vk_allocate_memory(VkDeviceMemory *memory, u64 size, VulkanMemoryKind kind, VkMemoryAllocateFlags flags,
                   VkMemoryDedicatedAllocateInfo *dedicated_allocate_info, OSHandle *export)
{
	VulkanContext *vk = vulkan_context;

	VkExportMemoryAllocateInfo export_info = {
		.sType       = VK_STRUCTURE_TYPE_EXPORT_MEMORY_ALLOCATE_INFO,
		.handleTypes = OS_WINDOWS ? VK_EXTERNAL_MEMORY_HANDLE_TYPE_OPAQUE_WIN32_BIT
		                          : VK_EXTERNAL_MEMORY_HANDLE_TYPE_OPAQUE_FD_BIT,
	};

	VkMemoryAllocateFlagsInfo memory_allocate_flags_info = {
		.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_FLAGS_INFO,
		.flags = flags,
		.pNext = dedicated_allocate_info,
	};

	if (export) {
		export_info.pNext = dedicated_allocate_info;
		memory_allocate_flags_info.pNext = &export_info;
	}

	VkMemoryAllocateInfo memory_allocate_info = {
		.sType           = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO,
		.allocationSize  = size,
		.memoryTypeIndex = vk->memory_info.memory_type_indices[kind],
		.pNext           = &memory_allocate_flags_info,
	};

	b32 result = size <= vk->memory_info.memory_heap_sizes[kind] &&
	             vkAllocateMemory(vk->device, &memory_allocate_info, 0, memory) == VK_SUCCESS;
	if (result) {
		atomic_add_u64(&vk->gpu_info.gpu_heap_used, memory_allocate_info.allocationSize);

		if (export) {
			if (OS_WINDOWS) {
				VkMemoryGetWin32HandleInfoKHR handle_info = {
					.sType      = VK_STRUCTURE_TYPE_MEMORY_GET_WIN32_HANDLE_INFO_KHR,
					.memory     = *memory,
					.handleType = VK_EXTERNAL_MEMORY_HANDLE_TYPE_OPAQUE_WIN32_BIT,
				};
				void *handle;
				vkGetMemoryWin32HandleKHR(vk->device, &handle_info, &handle);
				export->value[0] = (u64)handle;
			} else {
				VkMemoryGetFdInfoKHR fd_info = {
					.sType      = VK_STRUCTURE_TYPE_MEMORY_GET_FD_INFO_KHR,
					.memory     = *memory,
					.handleType = VK_EXTERNAL_MEMORY_HANDLE_TYPE_OPAQUE_FD_BIT,
				};
				i32 fd;
				vkGetMemoryFdKHR(vk->device, &fd_info, &fd);
				export->value[0] = (u64)fd;
			}
		}
	}
	return result;
}

function u32
vk_index_size(VkIndexType type)
{
	u32 result = 0;
	switch (type) {
	case VK_INDEX_TYPE_UINT16:{ result = 2; }break;
	case VK_INDEX_TYPE_UINT32:{ result = 4; }break;
	InvalidDefaultCase;
	}
	return result;
}

typedef struct {
	GPUBuffer     *gpu_buffer;
	u64            size;
	u64            single_transfer_size;
	GPUUsageFlags  flags;
	u32            queue_family_count;
	u32            queue_family_indices[GPUTimeline_Count];
	VkIndexType    index_type;
	OSHandle      *export;
	str8           label;
} VulkanBufferAllocateInfo;

function b32
vk_buffer_allocate_common_base(VulkanBuffer *vb, VulkanBufferAllocateInfo *ai, VulkanMemoryKind memory_kind)
{
	VulkanContext *vk = vulkan_context;

	// TODO(rnp): this probably should be handled, its usually 4GB. likely
	// need to chain multiple allocations and handle it in shader code
	u64 clamp_size = vk->memory_info.max_allocation_size & ~(vk->memory_info.non_coherent_atom_size - 1);

	// NOTE(rnp): renderdoc can't handle buffers that are too close to the allocation size limit
	if (renderdoc_attached())
		clamp_size -= MB(8);

	u64 size = Min(ai->size, clamp_size);

	VkBufferCreateInfo buffer_create_info = {
		.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO,
		.usage = VK_BUFFER_USAGE_STORAGE_BUFFER_BIT,
		.size  = size,
		.queueFamilyIndexCount = ai->queue_family_count,
		.pQueueFamilyIndices   = ai->queue_family_indices,
		.sharingMode           = ai->queue_family_count > 1 ? VK_SHARING_MODE_CONCURRENT
		                                                    : VK_SHARING_MODE_EXCLUSIVE,
	};

	if (ai->gpu_buffer)
		buffer_create_info.usage |= VK_BUFFER_USAGE_SHADER_DEVICE_ADDRESS_BIT;

	if (ai->flags & (GPUUsageFlag_TransferSource|GPUUsageFlag_HostRead))
		buffer_create_info.usage |= VK_BUFFER_USAGE_TRANSFER_SRC_BIT;

	if (ai->flags & (GPUUsageFlag_TransferDestination|GPUUsageFlag_HostWrite))
		buffer_create_info.usage |= VK_BUFFER_USAGE_TRANSFER_DST_BIT;

	if (ai->index_type != VK_INDEX_TYPE_NONE_KHR)
		buffer_create_info.usage |= VK_BUFFER_USAGE_INDEX_BUFFER_BIT;

	VkExternalMemoryBufferCreateInfo external_memory_buffer_create_info = {
		.sType       = VK_STRUCTURE_TYPE_EXTERNAL_MEMORY_BUFFER_CREATE_INFO,
		.handleTypes = OS_WINDOWS ? VK_EXTERNAL_MEMORY_HANDLE_TYPE_OPAQUE_WIN32_BIT
		                          : VK_EXTERNAL_MEMORY_HANDLE_TYPE_OPAQUE_FD_BIT,
	};
	if (ai->export) buffer_create_info.pNext = &external_memory_buffer_create_info;

	vkCreateBuffer(vk->device, &buffer_create_info, 0, &vb->buffer);
	vk_label_object(BUFFER, vb->buffer, ai->label, str8("Buffer"));

	VkMemoryRequirements memory_requirements;
	vkGetBufferMemoryRequirements(vk->device, vb->buffer, &memory_requirements);

	assert((u64)size <= memory_requirements.size);
	size = memory_requirements.size;

	VkMemoryDedicatedAllocateInfo dedicated_allocate_info = {
		.sType  = VK_STRUCTURE_TYPE_MEMORY_DEDICATED_ALLOCATE_INFO,
		.buffer = vb->buffer,
	};

	b32 result = vk_allocate_memory(&vb->memory, size, memory_kind, ai->gpu_buffer ? VK_MEMORY_ALLOCATE_DEVICE_ADDRESS_BIT : 0,
	                                &dedicated_allocate_info, ai->export);
	if (result) {
		vk_label_object(DEVICE_MEMORY, vb->memory, ai->label, str8("Memory"));

		vb->memory_size = size;
		vb->memory_kind = memory_kind;
		vb->index_type  = ai->index_type;

		if (ai->flags & GPUUsageFlag_HostReadWrite)
			vkMapMemory(vk->device, vb->memory, 0, vb->memory_size, 0, &vb->host_pointer);
		vkBindBufferMemory(vk->device, vb->buffer, vb->memory, 0);

		if (ai->gpu_buffer) {
			VkBufferDeviceAddressInfo buffer_device_address_info = {
				.sType  = VK_STRUCTURE_TYPE_BUFFER_DEVICE_ADDRESS_INFO,
				.buffer = vb->buffer,
			};
			ai->gpu_buffer->gpu_pointer = vkGetBufferDeviceAddress(vk->device, &buffer_device_address_info);
			ai->gpu_buffer->size        = size;
		}
	} else {
		vkDestroyBuffer(vk->device, vb->buffer, 0);
		vb->buffer = 0;
	}
	return result;
}

function b32
vk_buffer_allocate_common(VulkanBuffer *vb, VulkanBufferAllocateInfo *ai)
{
	VulkanContext *vk = vulkan_context;

	/* NOTE(rnp): to create a CPU writable buffer:
	 * 1. try to allocate and map the entire buffer
	 *    - this may fail if the buffer is bigger than the BAR size
	 *      (unknowable from vulkan), or the memory space has become
	 *      too fragmented (unlikely)
	 * 2. if allocation or mapping fails we must chain a host buffer
	 *    for staging. If this happens in practice we should add
	 *    the ability to import an existing external allocation
	 */
	u32 host_rw_flags = (ai->flags & GPUUsageFlag_HostReadWrite);

	assert(!host_rw_flags || (host_rw_flags && ai->queue_family_count > 0));

	b32 result = 0;
	if ((ForceStagingBuffers && !host_rw_flags) || !ForceStagingBuffers)
		result = vk_buffer_allocate_common_base(vb, ai, host_rw_flags ? VulkanMemoryKind_BAR : VulkanMemoryKind_Device);

	if (!result && host_rw_flags) {
		u32 transfer_queue_family = vk->queues[VulkanQueueKind_Transfer]->queue_family;

		ai->flags &= ~GPUUsageFlag_HostReadWrite;
		ai->flags |= GPUUsageFlag_TransferDestination;

		b32 found = 0;
		for EachElement(ai->queue_family_indices, it) {
			if (ai->queue_family_indices[it] == transfer_queue_family) {
				found = 1;
				break;
			}
		}
		if (!found) ai->queue_family_indices[ai->queue_family_count++] = transfer_queue_family;

		if (vk_buffer_allocate_common_base(vb, ai, VulkanMemoryKind_Device)) {
			VulkanEntity *e   = vk_entity_allocate(VulkanEntityKind_Buffer);
			VulkanBuffer *vsb = &e->as.buffer;

			u64 host_size = ai->single_transfer_size > 0 ? ai->single_transfer_size : vb->memory_size;
			VulkanBufferAllocateInfo asi = {
				.size                    = AlignUpPowerOfTwo(host_size, vk->memory_info.non_coherent_atom_size),
				.index_type              = VK_INDEX_TYPE_NONE_KHR,
				.flags                   = host_rw_flags|GPUUsageFlag_TransferSource,
				.queue_family_count      = 1,
				.queue_family_indices[0] = vk->queues[VulkanQueueKind_Transfer]->queue_family,
			};
			Temp scratch;
			DeferLoop(take_lock(&vk->arena_lock, -1), release_lock(&vk->arena_lock))
			DeferLoop(scratch = temp_begin(vk->arena), temp_end(scratch))
			{
				asi.label = push_str8_from_parts(vk->arena, str8("_"), ai->label, str8("Staging"));
				result = vk_buffer_allocate_common_base(vsb, &asi, VulkanMemoryKind_Host);
			}

			if (result) vb->next = e;
			else        vk_entity_release(e);
		}
	}
	return result;
}

function void
vk_load_instance(Arena *arena, Stream *err)
{
	Temp scratch = temp_begin(arena);
	#define X(name, ...) name = (name##_fn *)vkGetInstanceProcAddr(0, #name);
	VkBaseProcedureList
	#undef X

	u32 enabled_validation_layers_count = 0;
	const char *enabled_validation_layers[countof(vk_validation_layers)];

	u32 enabled_instance_extensions_count = 0;
	const char *enabled_instance_extensions[countof(vk_required_instance_extensions) + countof(vk_instance_debug_extensions)];

	static_assert(countof(vk_required_instance_extensions) == 0);
	//for EachElement(vk_required_instance_extensions, it)
	//	enabled_instance_extensions[enabled_instance_extensions_count++] = vk_required_instance_extensions[it];

	#if VulkanDebug
	{
		u32 layer_count = 0;
		vkEnumerateInstanceLayerProperties(&layer_count, 0);

		VkLayerProperties *layers      = push_array(arena, VkLayerProperties, layer_count);
		str8              *layer_str8s = push_array(arena, str8,              layer_count);
		vkEnumerateInstanceLayerProperties(&layer_count, layers);

		for (u32 i = 0; i < layer_count; i++)
			layer_str8s[i] = str8_from_c_str(layers[i].layerName);

		for EachElement(vk_validation_layers, it) {
			for(u32 i = 0; i < layer_count; i++) {
				if (str8_equal(vk_validation_layers[it], layer_str8s[i])) {
					u32 index = enabled_validation_layers_count++;
					enabled_validation_layers[index]   = (char *)vk_validation_layers[it].data;
					vulkan_config.layers.enabled.E[it] = 1;
					vulkan_config.layers.version.E[it] = layers[i].specVersion;
					break;
				}
			}
		}

		if (countof(vk_validation_layers) != enabled_validation_layers_count) {
			i32 missing_count = countof(vk_validation_layers) - enabled_validation_layers_count;
			stream_append_str8s(err, vulkan_info("missing validation layer"),
			                    missing_count > 1 ? str8("s:") : str8(":"), str8("\n"));

			for EachElement(vk_validation_layers, it)
				if (vulkan_config.layers.enabled.E[it] == 0)
					stream_append_str8s(err, str8("    "), vk_validation_layers[it], str8("\n"));
		}

		u32 instance_extension_count = 0;
		vkEnumerateInstanceExtensionProperties(0, &instance_extension_count, 0);

		VkExtensionProperties *instance_extensions = push_array(arena, VkExtensionProperties, instance_extension_count);
		str8                  *instance_ext_str8s  = push_array(arena, str8,                  instance_extension_count);
		vkEnumerateInstanceExtensionProperties(0, &instance_extension_count, instance_extensions);
		for EachIndex(instance_extension_count, it)
			instance_ext_str8s[it] = str8_from_c_str(instance_extensions[it].extensionName);

		for EachElement(vk_instance_debug_extensions, it) {
			for EachIndex(instance_extension_count, i) {
				if (str8_equal(vk_instance_debug_extensions[it], instance_ext_str8s[i])) {
					u32 index = enabled_instance_extensions_count++;
					enabled_instance_extensions[index] = (char *)vk_instance_debug_extensions[it].data;
					vulkan_config.instance.E[it] = 1;
					break;
				}
			}
		}
	}
	#endif

	VkApplicationInfo app_info = {
		.sType              = VK_STRUCTURE_TYPE_APPLICATION_INFO,
		.pApplicationName   = BEAMFORMER_NAME_STRING,
		.applicationVersion = 0,
		.pEngineName        = "No Engine",
		.engineVersion      = 0,
		.apiVersion         = VK_MAKE_API_VERSION(1, 3, 0, 0),
	};

	VkInstanceCreateInfo instance_create_info = {
		.sType                   = VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO,
		.pApplicationInfo        = &app_info,
		.ppEnabledExtensionNames = enabled_instance_extensions,
		.enabledExtensionCount   = enabled_instance_extensions_count,
		.ppEnabledLayerNames     = enabled_validation_layers,
		.enabledLayerCount       = enabled_validation_layers_count,
	};

	#if 0 && VulkanDebug
	VkValidationFeatureEnableEXT validation_feature_enables[] = {
		VK_VALIDATION_FEATURE_ENABLE_GPU_ASSISTED_EXT,
		VK_VALIDATION_FEATURE_ENABLE_BEST_PRACTICES_EXT,
		VK_VALIDATION_FEATURE_ENABLE_DEBUG_PRINTF_EXT,
		VK_VALIDATION_FEATURE_ENABLE_SYNCHRONIZATION_VALIDATION_EXT,
	};

	VkValidationFeaturesEXT validation_features = {
		.sType                         = VK_STRUCTURE_TYPE_VALIDATION_FEATURES_EXT,
		.enabledValidationFeatureCount = countof(validation_feature_enables),
		.pEnabledValidationFeatures    = validation_feature_enables,
	};

	instance_create_info.pNext = &validation_features;
	#endif

	vkCreateInstance(&instance_create_info, 0, &vulkan_context->handle);

	#define X(name, ...) name = (name##_fn *)vkGetInstanceProcAddr(vulkan_context->handle, #name);
	VkInstanceProcedureList
	#undef X
	temp_end(scratch);
}

function void
vk_load_physical_device(Arena *arena, Stream *err)
{
	Temp scratch = temp_begin(arena);
	VulkanContext *vk = vulkan_context;

	u32 device_count;
	vkEnumeratePhysicalDevices(vk->handle, &device_count, 0);

	VkPhysicalDevice *devices = push_array(arena, typeof(*devices), device_count);
	vkEnumeratePhysicalDevices(vk->handle, &device_count, devices);

	i32 best_index = -1, best_score = -1;
	for (u32 i = 0; i < device_count; i++) {
		VkPhysicalDeviceProperties2 *dp = push_struct(arena, typeof(*dp));
		dp->sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2;
		vkGetPhysicalDeviceProperties2(devices[i], dp);

		i32 score = 0;
		if (dp->properties.deviceType == VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU)
			score++;

		if (score > best_score) {
			best_score = score;
			best_index = (i32)i;
		}
	}

	vk->physical_device = best_index >= 0 ? devices[best_index] : 0;
	if (!vk->physical_device)
		fatal(vulkan_info("failed to find a suitable GPU\n"));

	VkPhysicalDeviceProperties2        dp   = {.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2};
	VkPhysicalDeviceVulkan11Properties v11p = {.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_1_PROPERTIES};
	dp.pNext = &v11p;

	vkGetPhysicalDeviceProperties2(vk->physical_device, &dp);

	stream_append_str8s(err, vulkan_info("selecting device: "), str8_from_c_str(dp.properties.deviceName), str8("\n"));
	stream_append_str8(err, vulkan_info("Vulkan Version: "));
	{
		u32 dv = dp.properties.apiVersion;
		stream_appendf(err, "%u.%u.%u\n", VK_API_VERSION_MAJOR(dv), VK_API_VERSION_MINOR(dv), VK_API_VERSION_PATCH(dv));
	}

	{
		u32 extension_count = 0;
		vkEnumerateDeviceExtensionProperties(vk->physical_device, 0, &extension_count, 0);
		VkExtensionProperties *extensions = push_array(arena, VkExtensionProperties, extension_count);
		vkEnumerateDeviceExtensionProperties(vk->physical_device, 0, &extension_count, extensions);

		str8 *ext_str8s = push_array(arena, str8, extension_count);
		for (u32 index = 0; index < extension_count; index++)
			ext_str8s[index] = str8_from_c_str(extensions[index].extensionName);

		b8 *supported = push_array(arena, b8, countof(vk_required_device_extensions));
		for EachIndex(extension_count, index)
			for EachElement(vk_required_device_extensions, it)
				supported[it] |= str8_equal(vk_required_device_extensions[it], ext_str8s[index]);

		u32 supported_count = 0;
		for EachElement(vk_required_device_extensions, it)
			supported_count += supported[it];

		u32 missing_count = countof(vk_required_device_extensions) - supported_count;
		if (missing_count) {
			stream_append_str8s(err, vulkan_info("fatal error: missing required device extension"),
			                    missing_count > 1 ? str8("s") : str8(""), str8(":\n"));
			for EachElement(vk_required_device_extensions, it) {
				if (!supported[it]) {
					str8 name = vk_required_device_extensions[it];
					stream_append_str8s(err, vulkan_info("    "), name, str8("\n"));
				}
			}
			fatal(stream_to_str8(err));
		}

		for EachIndex(extension_count, index)
			for EachElement(vk_optional_device_extensions, it)
				vulkan_config.optional.E[it] |= str8_equal(vk_optional_device_extensions[it], ext_str8s[index]);

		#if VulkanDebug
		for EachIndex(extension_count, index)
			for EachElement(vk_debug_extensions, it)
				vulkan_config.debug.E[it] |= str8_equal(vk_debug_extensions[it], ext_str8s[index]);
		#endif
	}

	{
		VkPhysicalDeviceFeatures2        df   = {.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_FEATURES_2};
		VkPhysicalDeviceVulkan11Features v11f = {.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_1_FEATURES};
		VkPhysicalDeviceVulkan12Features v12f = {.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_2_FEATURES};
		VkPhysicalDeviceVulkan13Features v13f = {.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_3_FEATURES};
		df.pNext   = &v11f;
		v11f.pNext = &v12f;
		v12f.pNext = &v13f;
		vkGetPhysicalDeviceFeatures2(vk->physical_device, &df);

		{
			b32 all_supported = 1;
			#define X(name, ...) all_supported &= df.features.name;
			VK_REQUIRED_PHYSICAL_FEATURES
			#undef X

			if (!all_supported) {
				stream_append_str8(err, vulkan_info("fatal error: missing physical device features:\n"));
				#define X(name, ...) if (!df.features.name) stream_append_str8(err, str8("    " #name "\n"));
				VK_REQUIRED_PHYSICAL_FEATURES
				#undef X
				fatal(stream_to_str8(err));
			}
		}

		{
			b32 all_supported = 1;
			#define X(name, ...) all_supported &= v11f.name;
			VK_REQUIRED_PHYSICAL_11_FEATURES
			#undef X

			if (!all_supported) {
				stream_append_str8(err, vulkan_info("fatal error: missing physical device features:\n"));
				#define X(name, ...) if (!v11f.name) stream_append_str8(err, str8("    " #name "\n"));
				VK_REQUIRED_PHYSICAL_11_FEATURES
				#undef X
				fatal(stream_to_str8(err));
			}
		}

		{
			b32 all_supported = 1;
			#define X(name, ...) all_supported &= v12f.name;
			VK_REQUIRED_PHYSICAL_12_FEATURES
			#undef X

			if (!all_supported) {
				stream_append_str8(err, vulkan_info("fatal error: missing physical device features:\n"));
				#define X(name, ...) if (!v12f.name) stream_append_str8(err, str8("    " #name "\n"));
				VK_REQUIRED_PHYSICAL_12_FEATURES
				#undef X
				fatal(stream_to_str8(err));
			}
		}

		{
			b32 all_supported = 1;
			#define X(name, ...) all_supported &= v13f.name;
			VK_REQUIRED_PHYSICAL_13_FEATURES
			#undef X

			if (!all_supported) {
				stream_append_str8(err, vulkan_info("fatal error: missing physical device features:\n"));
				#define X(name, ...) if (!v13f.name) stream_append_str8(err, str8("    " #name "\n"));
				VK_REQUIRED_PHYSICAL_13_FEATURES
				#undef X
				fatal(stream_to_str8(err));
			}
		}

		if (vulkan_config.optional.cooperative_matrix) {
			u32 property_count = 0;
			vkGetPhysicalDeviceCooperativeMatrixPropertiesKHR(vk->physical_device, &property_count, 0);

			VkCooperativeMatrixPropertiesKHR *mat = push_array(arena, VkCooperativeMatrixPropertiesKHR, property_count);

			// NOTE(rnp): validation layer stupidity
			for EachIndex(property_count, it)
				mat[it].sType = VK_STRUCTURE_TYPE_COOPERATIVE_MATRIX_PROPERTIES_KHR;

			vkGetPhysicalDeviceCooperativeMatrixPropertiesKHR(vk->physical_device, &property_count, mat);
			b32 supported = 0;
			// TODO(rnp): for now the requirements are hardcoded, it is possible to support a couple
			// variations if needed.
			for EachIndex(property_count, it) {
				b32 match = 1;
				match &= mat[it].scope == VK_SCOPE_SUBGROUP_KHR;

				match &= mat[it].MSize == 16;
				match &= mat[it].NSize == 16;
				match &= mat[it].KSize == 16;

				match &= mat[it].AType == VK_COMPONENT_TYPE_FLOAT16_KHR;
				match &= mat[it].BType == VK_COMPONENT_TYPE_FLOAT16_KHR;
				match &= mat[it].CType == VK_COMPONENT_TYPE_FLOAT32_KHR;
				match &= mat[it].ResultType == VK_COMPONENT_TYPE_FLOAT32_KHR;

				supported |= match;
			}
			vk->gpu_info.cooperative_matrix = supported;
		}
	}

	VkPhysicalDeviceMemoryProperties2 mp = {.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_MEMORY_PROPERTIES_2};
	vkGetPhysicalDeviceMemoryProperties2(vk->physical_device, &mp);

	VkPhysicalDeviceMemoryProperties *bmp = &mp.memoryProperties;

	// NOTE(rnp): vulkan spec says that highest performance memory types must
	// come first. just take the first one found.

	for (u32 i = 0; i < bmp->memoryHeapCount; i++) {
		if (bmp->memoryHeaps[i].flags & VK_MEMORY_HEAP_DEVICE_LOCAL_BIT) {
			vk->memory_info.gpu_heap_index = i;
			break;
		}
	}

	for (u32 i = 0; i < bmp->memoryTypeCount; i++) {
		if (bmp->memoryTypes[i].propertyFlags & VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT) {
			u32 heap_index = bmp->memoryTypes[i].heapIndex;
			assert(heap_index == vk->memory_info.gpu_heap_index);
			vk->memory_info.memory_type_indices[VulkanMemoryKind_Device] = i;
			vk->memory_info.memory_heap_sizes[VulkanMemoryKind_Device]   = bmp->memoryHeaps[heap_index].size;
			break;
		}
	}

	i32 bar_index = -1;

	#if !ForceStagingBuffers
	u32 bar_flags = VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT|VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT;
	for (u32 i = 0; i < bmp->memoryTypeCount; i++) {
		if ((bmp->memoryTypes[i].propertyFlags & bar_flags) == bar_flags) {
			u32 heap_index = bmp->memoryTypes[i].heapIndex;
			vk->memory_info.memory_heap_sizes[VulkanMemoryKind_BAR] = bmp->memoryHeaps[heap_index].size;
			bar_index = (i32)i;
			break;
		}
	}

	vk->memory_info.memory_type_indices[VulkanMemoryKind_BAR] = bar_index;
	#endif

	vk->memory_info.memory_type_indices[VulkanMemoryKind_Host] = -1;
	for (u32 i = 0; i < bmp->memoryTypeCount; i++) {
		if ((bmp->memoryTypes[i].propertyFlags & VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT) == 0) {
			if (bmp->memoryTypes[i].propertyFlags & VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT) {
				u32 heap_index = bmp->memoryTypes[i].heapIndex;
				vk->memory_info.memory_type_indices[VulkanMemoryKind_Host] = (i8)i;
				vk->memory_info.memory_heap_sizes[VulkanMemoryKind_Host] = bmp->memoryHeaps[heap_index].size;
				break;
			}
		}
	}

	// NOTE(rnp): some devices are fully unified so the only memory type is BAR memory
	if (vk->memory_info.memory_type_indices[VulkanMemoryKind_Host] == -1 && bar_index != -1) {
		vk->memory_info.memory_type_indices[VulkanMemoryKind_Host] = bar_index;
		vk->memory_info.memory_heap_sizes[VulkanMemoryKind_Host] = vk->memory_info.memory_heap_sizes[VulkanMemoryKind_BAR];
	}

	if (vk->memory_info.memory_type_indices[VulkanMemoryKind_Host] == -1) {
		stream_append_str8(err, vulkan_info("fatal error: vulkan driver does not provide host visible memory\n"));
		fatal(stream_to_str8(err));
	}

	for EachElement(vk->memory_info.memory_type_indices, it) {
		u32 ti    = vk->memory_info.memory_type_indices[it];
		u32 flags = bmp->memoryTypes[ti].propertyFlags;
		vk->memory_info.memory_host_coherent[it] = (flags & VK_MEMORY_PROPERTY_HOST_COHERENT_BIT) != 0;
	}

	if (!SupportNonCoherentHostMemory) {
		if (!vk->memory_info.memory_host_coherent[VulkanMemoryKind_Host])
			stream_append_str8(err, vulkan_info("fatal error: host visible memory is not coherent\n"));
		if (!vk->memory_info.memory_host_coherent[VulkanMemoryKind_BAR] && !ForceStagingBuffers)
			stream_append_str8(err, vulkan_info("fatal error: BAR memory is not coherent\n"));
		if (!vk->memory_info.memory_host_coherent[VulkanMemoryKind_Host] ||
		    (!vk->memory_info.memory_host_coherent[VulkanMemoryKind_BAR] && !ForceStagingBuffers))
		{
			fatal(stream_to_str8(err));
		}
	}

	vulkan_config.driver_api_version       = dp.properties.apiVersion;
	vk->memory_info.max_allocation_size    = v11p.maxMemoryAllocationSize;
	vk->memory_info.non_coherent_atom_size = dp.properties.limits.nonCoherentAtomSize;
	vk->gpu_info.vendor                    = dp.properties.vendorID;
	vk->gpu_info.gpu_heap_size             = bmp->memoryHeaps[vk->memory_info.gpu_heap_index].size;
	vk->gpu_info.timestamp_period_ns       = dp.properties.limits.timestampPeriod;
	vk->gpu_info.max_image_dimension_2D    = dp.properties.limits.maxImageDimension2D;
	vk->gpu_info.max_image_dimension_3D    = dp.properties.limits.maxImageDimension3D;
	vk->gpu_info.max_msaa_samples          = round_down_power_of_two(dp.properties.limits.framebufferColorSampleCounts);
	vk->gpu_info.subgroup_size             = v11p.subgroupSize;
	vk->gpu_info.max_compute_shared_memory_size = dp.properties.limits.maxComputeSharedMemorySize;

	temp_end(scratch);
	// IMPORTANT(rnp): memory must only be pushed at the end of the function
	vk->gpu_info.name = push_str8(vk->arena, str8_from_c_str(dp.properties.deviceName));

	#if VulkanDebug
	{
		b32 mismatch = 0;
		for EachElement(vk_validation_layers, it) {
			u32 lv = vulkan_config.layers.version.E[it];
			u32 dv = vulkan_config.driver_api_version;
			if (lv < dv) {
				mismatch = 1;
				stream_append_str8s(err, vulkan_info("warning: validaton layer \""),
				                    vk_validation_layers[it], str8("\" version: "));
				stream_appendf(err, "%u.%u.%u", VK_API_VERSION_MAJOR(lv), VK_API_VERSION_MINOR(lv), VK_API_VERSION_PATCH(lv));
				stream_append_str8(err, str8(" lower than driver API version: "));
				stream_appendf(err, "%u.%u.%u\n", VK_API_VERSION_MAJOR(dv), VK_API_VERSION_MINOR(dv), VK_API_VERSION_PATCH(dv));
			}
		}

		if (mismatch)
			stream_append_str8(err, vulkan_info("DO NOT report any bugs without updating your validation layers!\n"));
	}
	#endif
}

function void
vk_load_queues(Arena *arena, Stream *err)
{
	///////////////////////////////////////////////////////
	// NOTE(rnp): try to allocate an appropriate queue for
	// each of the following tasks:
	//   * UI Rendering (Graphics)
	//   * Beamforming  (Compute)
	//   * Upload       (Transfer)
	// Then create a logical device ready for use

	VulkanContext *vk = vulkan_context;

	u32 queue_family_count;
	vkGetPhysicalDeviceQueueFamilyProperties(vk->physical_device, &queue_family_count, 0);

	Temp scratch = temp_begin(arena);
	VkQueueFamilyProperties *queues = push_array(arena, typeof(*queues), queue_family_count);
	vkGetPhysicalDeviceQueueFamilyProperties(vk->physical_device, &queue_family_count, queues);

	i32 queue_indices[VulkanQueueKind_Count];
	for EachElement(queue_indices, it) queue_indices[it] = -1;

	///////////////////////////////////////////////////////////////
	// NOTE(rnp): start by assigning queue families for each queue

	/* NOTE(rnp): try for exclusive transfer queue */
	#if !ForceSingleQueue
	{
		u32 mask = VK_QUEUE_GRAPHICS_BIT|VK_QUEUE_COMPUTE_BIT|VK_QUEUE_TRANSFER_BIT;
		u32 max_timestamp_bits = 0;
		for (u32 index = 0; index < queue_family_count; index++) {
			if ((queues[index].queueFlags & mask) == VK_QUEUE_TRANSFER_BIT) {
				if (queues[index].timestampValidBits > max_timestamp_bits) {
					max_timestamp_bits = queues[index].timestampValidBits;
					queue_indices[VulkanQueueKind_Transfer] = (i32)index;
				}
			}
		}
	}

	/* NOTE(rnp): try for compute separate from graphics */
	for (u32 index = 0; index < queue_family_count; index++) {
		if ((queues[index].queueFlags & VK_QUEUE_COMPUTE_BIT)  != 0 &&
		    (queues[index].queueFlags & VK_QUEUE_GRAPHICS_BIT) == 0)
		{
			queue_indices[VulkanQueueKind_Compute] = (i32)index;
			break;
		}
	}
	#endif /* !ForceSingleQueue */

	/* NOTE(rnp): find graphics family and verify it is exclusive */
	b32 multi_graphics = 0;
	for (u32 index = 0; index < queue_family_count; index++) {
		if ((queues[index].queueFlags & VK_QUEUE_GRAPHICS_BIT) != 0) {
			// TODO(rnp): check for presentation support
			multi_graphics = queue_indices[VulkanQueueKind_Graphics] != -1;
			queue_indices[VulkanQueueKind_Graphics] = (i32)index;
		}
	}

	if (multi_graphics)
		stream_append_str8(err, vulkan_info("warning: multiple queue families reported graphics support\n"));

	if (queue_indices[VulkanQueueKind_Graphics] == -1) {
		stream_append_str8(err, vulkan_info("fatal error: GPU does not support graphics presentation\n"));
		fatal(stream_to_str8(err));
	}

	if (queue_indices[VulkanQueueKind_Compute] == -1)
		if ((queues[queue_indices[VulkanQueueKind_Graphics]].queueFlags & VK_QUEUE_COMPUTE_BIT) != 0)
			queue_indices[VulkanQueueKind_Compute] = queue_indices[VulkanQueueKind_Graphics];

	if (queue_indices[VulkanQueueKind_Compute] == -1) {
		stream_append_str8(err, vulkan_info("fatal error: GPU does not support compute\n"));
		fatal(stream_to_str8(err));
	}

	if (queue_indices[VulkanQueueKind_Transfer] == -1) {
		if ((queues[queue_indices[VulkanQueueKind_Compute]].queueFlags & VK_QUEUE_TRANSFER_BIT) != 0)
			queue_indices[VulkanQueueKind_Transfer] = queue_indices[VulkanQueueKind_Compute];
		else if ((queues[queue_indices[VulkanQueueKind_Graphics]].queueFlags & VK_QUEUE_TRANSFER_BIT) != 0)
			queue_indices[VulkanQueueKind_Transfer] = queue_indices[VulkanQueueKind_Graphics];
	}

	if (queue_indices[VulkanQueueKind_Transfer] == -1) {
		stream_append_str8(err, vulkan_info("fatal error: GPU does not support data transfer\n"));
		fatal(stream_to_str8(err));
	}

	/////////////////////////////////////////////////////////////////
	// NOTE(rnp): if queues share families try to allocate subqueues

	u32 assigned_subindices[VulkanQueueKind_Count] = {0};
	i32 queue_subindices[VulkanQueueKind_Count]    = {0};

	assigned_subindices[VulkanQueueKind_Graphics] += 1;

	if (queue_indices[VulkanQueueKind_Compute] == queue_indices[VulkanQueueKind_Graphics]) {
		if (assigned_subindices[VulkanQueueKind_Graphics] < queues[queue_indices[VulkanQueueKind_Graphics]].queueCount)
			queue_subindices[VulkanQueueKind_Compute] = assigned_subindices[VulkanQueueKind_Graphics]++;
	} else {
		assigned_subindices[VulkanQueueKind_Compute] += 1;
	}

	if (queue_indices[VulkanQueueKind_Transfer] == queue_indices[VulkanQueueKind_Graphics]) {
		if (assigned_subindices[VulkanQueueKind_Graphics] < queues[queue_indices[VulkanQueueKind_Graphics]].queueCount)
			queue_subindices[VulkanQueueKind_Transfer] = assigned_subindices[VulkanQueueKind_Graphics]++;
	} else if (queue_indices[VulkanQueueKind_Transfer] == queue_indices[VulkanQueueKind_Compute]) {
		if (assigned_subindices[VulkanQueueKind_Compute] < queues[queue_indices[VulkanQueueKind_Compute]].queueCount)
			queue_subindices[VulkanQueueKind_Transfer] = assigned_subindices[VulkanQueueKind_Compute]++;
	} else {
		assigned_subindices[VulkanQueueKind_Transfer] += 1;
	}

	for EachElement(assigned_subindices, it)
		vk->unique_queues += assigned_subindices[it];

	temp_end(scratch);

	/////////////////////////////////////////////
	// NOTE(rnp): fill in info and create device

	u32 unique_queue_count = 0;
	for EachElement(vk->queues, i) {
		VulkanQueue *qp = 0;

		u32 unique_queue_index = unique_queue_count;
		for EachElement(vk->queues, j) {
			if (vk->queues[j] &&
			    vk->queues[j]->queue_family == queue_indices[i] &&
			    vk->queues[j]->queue_index  == queue_subindices[i])
			{
				qp = vk->queues[j];
				unique_queue_index = j;
				break;
			}
		}

		if (!qp) {
			qp = push_struct(vk->arena, VulkanQueue);
			qp->queue_family = queue_indices[i];
			qp->queue_index  = queue_subindices[i];
			unique_queue_count++;
		}

		vk->queues[i]        = qp;
		vk->queue_indices[i] = unique_queue_index;
	}

	for EachElement(vk->command_pools, it)
		vk->command_pools[it] = push_struct(vk->arena, VulkanCommandPool);

	VkDeviceQueueCreateInfo queue_create_infos[VulkanQueueKind_Count];

	f32 queue_priorities[VulkanQueueKind_Count][VulkanQueueKind_Count];
	for (u32 i = 0; i < VulkanQueueKind_Count; i++)
		for (u32 j = 0; j < VulkanQueueKind_Count; j++)
			queue_priorities[i][j] = 1.0f;
	queue_priorities[vk->queue_indices[VulkanQueueKind_Compute]][queue_subindices[VulkanQueueKind_Compute]] = 0.5f;

	u32 queue_create_index = 0;
	b32 queue_info_filled[VulkanQueueKind_Count] = {0};
	for EachElement(vk->queue_indices, q) {
		u32 base_q = vk->queue_indices[q];
		if (!queue_info_filled[base_q] && assigned_subindices[q] > 0) {
			queue_create_infos[queue_create_index++] = (VkDeviceQueueCreateInfo){
				.sType            = VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO,
				.queueFamilyIndex = vk->queues[base_q]->queue_family,
				.queueCount       = assigned_subindices[q],
				.pQueuePriorities = queue_priorities[q],
			};
		}
		queue_info_filled[base_q] = 1;
	}

	u32 enabled_count = 0;
	const char *enabled_extensions[MAX_ENABLED_EXTENSIONS];

	for EachElement(vk_required_device_extensions, it)
		enabled_extensions[enabled_count++] = (char *)vk_required_device_extensions[it].data;

	for EachElement(vk_optional_device_extensions, it)
		if (vulkan_config.optional.E[it])
			enabled_extensions[enabled_count++] = (char *)vk_optional_device_extensions[it].data;

	for EachElement(vk_debug_extensions, it)
		if (vulkan_config.debug.E[it])
			enabled_extensions[enabled_count++] = (char *)vk_debug_extensions[it].data;

	VkDeviceCreateInfo device_create_info = {
		.sType                   = VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO,
		.pQueueCreateInfos       = queue_create_infos,
		.queueCreateInfoCount    = queue_create_index,
		.ppEnabledExtensionNames = enabled_extensions,
		.enabledExtensionCount   = enabled_count,
	};

	VkPhysicalDeviceShaderRelaxedExtendedInstructionFeaturesKHR pdsre = {
		.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_SHADER_RELAXED_EXTENDED_INSTRUCTION_FEATURES_KHR,
		.shaderRelaxedExtendedInstruction = 1,
	};
	if (vulkan_config.debug.shader_relaxed_extended_instruction) {
		pdsre.pNext = (void *)device_create_info.pNext;
		device_create_info.pNext = &pdsre;
	}

	VkPhysicalDeviceCooperativeMatrixFeaturesKHR coop_mat_features = {
		.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_COOPERATIVE_MATRIX_FEATURES_KHR,
		.cooperativeMatrix = 1,
		.cooperativeMatrixRobustBufferAccess = 0,
	};
	if (vk->gpu_info.cooperative_matrix) {
		coop_mat_features.pNext = (void *)device_create_info.pNext;
		device_create_info.pNext = &coop_mat_features;
	}

	VkPhysicalDeviceVulkan13Features v13f = {
		.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_3_FEATURES,
		.pNext = (void *)device_create_info.pNext,
		#define X(name, ...) .name = 1,
		VK_REQUIRED_PHYSICAL_13_FEATURES
		#undef X
	};
	device_create_info.pNext = &v13f;

	VkPhysicalDeviceVulkan12Features v12f = {
		.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_2_FEATURES,
		.pNext = (void *)device_create_info.pNext,
		#define X(name, ...) .name = 1,
		VK_REQUIRED_PHYSICAL_12_FEATURES
		#undef X
	};
	device_create_info.pNext = &v12f;

	VkPhysicalDeviceVulkan11Features v11f = {
		.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_1_FEATURES,
		.pNext = (void *)device_create_info.pNext,
		#define X(name, ...) .name = 1,
		VK_REQUIRED_PHYSICAL_11_FEATURES
		#undef X
	};
	device_create_info.pNext = &v11f;

	VkPhysicalDeviceFeatures2 device_features = {
		.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_FEATURES_2,
		.pNext = (void *)device_create_info.pNext,
		.features = {
			#define X(name, ...) .name = 1,
			VK_REQUIRED_PHYSICAL_FEATURES
			#undef X
		},
	};
	device_create_info.pNext = &device_features;

	vkCreateDevice(vk->physical_device, &device_create_info, 0, &vk->device);

	#define X(name, ...) name = (name##_fn *)vkGetDeviceProcAddr(vk->device, #name);
	VkDeviceProcedureList
	#undef X

	for (u32 q = 0; q < vk->unique_queues; q++) {
		VulkanQueue *qp = vk->queues[vk->queue_indices[q]];
		vkGetDeviceQueue(vk->device, qp->queue_family, qp->queue_index, &qp->queue);
		qp->timeline_semaphore = vk_make_semaphore(0);
	}

	vk->queues[VulkanQueueKind_Graphics]->pipeline_stage_flags |= VK_PIPELINE_STAGE_2_ALL_GRAPHICS_BIT;
	vk->queues[VulkanQueueKind_Compute]->pipeline_stage_flags  |= VK_PIPELINE_STAGE_2_COMPUTE_SHADER_BIT;

	for EachElement(vk->command_pools, it) {
		VulkanCommandPool *vcp = vk->command_pools[it];

		vcp->arena = arena_create(.reserve_size = KB(64));

		VkCommandPoolCreateInfo command_pool_create_info = {
			.sType = VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO,
			.flags = VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT,
			.queueFamilyIndex = vk->queues[it]->queue_family,
		};

		vkCreateCommandPool(vk->device, &command_pool_create_info, 0, &vcp->handle);

		VkCommandBufferAllocateInfo command_buffer_allocate_info = {
			.sType              = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO,
			.commandPool        = vcp->handle,
			.level              = VK_COMMAND_BUFFER_LEVEL_PRIMARY,
			.commandBufferCount = countof(vcp->buffers),
		};
		vkAllocateCommandBuffers(vk->device, &command_buffer_allocate_info, vcp->buffers);

		VkQueryPoolCreateInfo query_pool_create_info = {
			.sType      = VK_STRUCTURE_TYPE_QUERY_POOL_CREATE_INFO,
			.queryType  = VK_QUERY_TYPE_TIMESTAMP,
			.queryCount = MaxCommandBuffersInFlight * MaxCommandBufferTimestamps,
		};
		vkCreateQueryPool(vk->device, &query_pool_create_info, 0, &vcp->query_pool);
	}
}

function void
vk_load_graphics(void)
{
	VulkanContext *vk = vulkan_context;

	// NOTE: swap chain image format
	{
	}

	// NOTE: depth/stencil format
	{
		VkFormat depth_formats[] = {
			VK_FORMAT_D32_SFLOAT_S8_UINT,
			VK_FORMAT_D24_UNORM_S8_UINT,
			VK_FORMAT_D16_UNORM_S8_UINT,
		};

		vk->depth_stencil_format = VK_FORMAT_UNDEFINED;
		for EachElement(depth_formats, it) {
			VkFormatProperties3 format_properties3 = {.sType = VK_STRUCTURE_TYPE_FORMAT_PROPERTIES_3};
			VkFormatProperties2 format_properties2 = {
				.sType = VK_STRUCTURE_TYPE_FORMAT_PROPERTIES_2,
				.pNext = &format_properties3,
			};
			vkGetPhysicalDeviceFormatProperties2(vk->physical_device, depth_formats[it], &format_properties2);
			if (format_properties3.optimalTilingFeatures & VK_FORMAT_FEATURE_2_DEPTH_STENCIL_ATTACHMENT_BIT) {
				vk->depth_stencil_format = depth_formats[it];
				break;
			}
		}
	}
}

///////////////////////
// NOTE(rnp): User API

DEBUG_IMPORT void
vk_load(OSLibrary vulkan_library_handle, Stream *err)
{
	#define X(name, ...) name = (name##_fn *)os_lookup_symbol(vulkan_library_handle, #name);
	VkLoaderProcedureList
	#undef X

	if (!vkGetInstanceProcAddr) {
		stream_append_str8(err, vulkan_info("fatal error: failed to find \"vkGetInstanceProcAddr\"\n"));
		fatal(stream_to_str8(err));
	}

	VulkanContext *vk = vulkan_context;
	vk->arena        = arena_create(.name = "Vulkan Arena");
	vk->entity_arena = arena_create(.name = "Vulkan Entity Arena");

	vk_load_instance(vk->arena, err);
	vk_load_physical_device(vk->arena, err);
	vk_load_queues(vk->arena, err);
	vk_load_graphics();

	read_only str8 default_compute_shader = str8(""
		"#version 430 core\n"
		"layout(push_constant) uniform pc { uint data[256 / 4]; };\n"
		"void main() {}\n"
		"\n");
	GPUShaderCreateInfo compute_create_info = {.text = default_compute_shader, .name = str8("error_compute_shader")};
	vk->default_compute_pipeline = vk_compute_pipeline_from_info(vk->arena, &compute_create_info, 256);

	read_only str8 default_vertex_shader = str8(""
		"#version 430 core\n"
		"layout(push_constant) uniform pc { uint data[256 / 4]; };\n"
		"void main() {gl_Position = vec4(0);}\n"
		"\n");
	read_only str8 default_fragment_shader = str8(""
		"#version 430 core\n"
		"layout(location = 0) out vec4 out_colour;"
		"layout(push_constant) uniform pc { uint data[256 / 4]; };\n"
		"void main() {out_colour = vec4(0.5f, 0.0f, 0.5f, 1.0f);}\n"
		"\n");

	GPUShaderCreateInfo pipeline_create_infos[2] = {
		{
			.kind = GPUShaderKind_Vertex,
			.text = default_vertex_shader,
			.name = str8("error_vertex_shader"),
		},
		{
			.kind = GPUShaderKind_Fragment,
			.text = default_fragment_shader,
			.name = str8("error_fragment_shader"),
		},
	};
	vk->default_graphics_pipeline = vk_graphics_pipeline_from_infos(vk->arena, pipeline_create_infos, 2, 256);

	// TODO: setup ui render pipeline

	if (err->widx > 0) {
		os_console_log(err->data, err->widx);
		stream_reset(err, 0);
	}
}

DEBUG_IMPORT GPUInfo *
gpu_info(void)
{
	return &vulkan_context->gpu_info;
}

function void
vk_vulkan_buffer_release(VulkanBuffer *vb)
{
	VulkanContext *vk = vulkan_context;
	VulkanEntity  *e  = (VulkanEntity *)((u8 *)vb - offsetof(VulkanEntity, as));
	// TODO(rnp): this happens implicitly, probably just delete this if block
	if (vb->host_pointer)
		vkUnmapMemory(vk->device, vb->memory);

	if (vb->buffer)
		vkDestroyBuffer(vk->device, vb->buffer, 0);

	vk_release_memory(vb->memory, vb->memory_kind != VulkanMemoryKind_Host ? vb->memory_size : 0);
	vk_entity_release(e);
}

DEBUG_IMPORT void
gpu_buffer_release(GPUBuffer *b)
{
	if (b->handle.value) {
		VulkanBuffer *vb = vk_entity_data(b->handle.value, VulkanEntityKind_Buffer);
		if (vb->next)
			vk_vulkan_buffer_release(vk_entity_data((u64)vb->next, VulkanEntityKind_Buffer));
		vk_vulkan_buffer_release(vb);
	}
	zero_struct(b);
}

DEBUG_IMPORT void
gpu_buffer_allocate(GPUBuffer *b, GPUBufferAllocateInfo info)
{
	VulkanContext *vk = vulkan_context;

	gpu_buffer_release(b);

	assert(info.size >= 0);

	if (info.size > 0) {
		VulkanEntity *e = vk_entity_allocate(VulkanEntityKind_Buffer);
		VulkanBufferAllocateInfo vulkan_buffer_allocate_info = {
			.gpu_buffer = b,
			.size       = (u64)info.size,
			.flags      = info.flags,
			.index_type = VK_INDEX_TYPE_NONE_KHR,
			.label      = info.label,
			.export     = info.export,
		};

		u32 queue_index_hit_count[VulkanQueueKind_Count] = {0};
		for (u32 it = 0; it < info.timeline_count; it++)
			queue_index_hit_count[vk->queue_indices[info.timelines_used[it]]]++;

		for EachElement(queue_index_hit_count, it) {
			if (queue_index_hit_count[it] > 0) {
				u32 index = vulkan_buffer_allocate_info.queue_family_count++;
				vulkan_buffer_allocate_info.queue_family_indices[index] = vk->queues[vk->queue_indices[it]]->queue_family;
			}
		}

		if (vk_buffer_allocate_common(&e->as.buffer, &vulkan_buffer_allocate_info)) {
			b->handle.value = (u64)e;
		} else {
			vk_entity_release(e);
		}
	}
}

function void
vk_command_copy_buffer(VkCommandBuffer cb, VkBuffer db, u64 destination_offset, VkBuffer sb, u64 source_offset, u64 size)
{
	VkBufferCopy2 buffer_copy = {
		.sType     = VK_STRUCTURE_TYPE_BUFFER_COPY_2,
		.srcOffset = source_offset,
		.dstOffset = destination_offset,
		.size      = size,
	};

	VkCopyBufferInfo2 copy_buffer_info = {
		.sType       = VK_STRUCTURE_TYPE_COPY_BUFFER_INFO_2,
		.srcBuffer   = sb,
		.dstBuffer   = db,
		.regionCount = 1,
		.pRegions    = &buffer_copy,
	};

	vkCmdCopyBuffer2(cb, &copy_buffer_info);
}

DEBUG_IMPORT u64
gpu_semaphore_value(GPUSemaphore semaphore)
{
	VulkanSemaphore *fs = vk_entity_data(semaphore.value, VulkanEntityKind_Semaphore);
	u64 result = fs->value;
	return result;
}

DEBUG_IMPORT void
gpu_host_signal_semaphore(GPUSemaphore semaphore, u64 value)
{
	VulkanSemaphore *vs = vk_entity_data(semaphore.value, VulkanEntityKind_Semaphore);
	assert(vs->value < value);
	VkSemaphoreSignalInfo ssi = {
		.sType     = VK_STRUCTURE_TYPE_SEMAPHORE_SIGNAL_INFO,
		.semaphore = vs->semaphore,
		.value     = value,
	};
	vs->value = value;
	vkSignalSemaphore(vulkan_context->device, &ssi);
}

DEBUG_IMPORT void *
gpu_buffer_host_pointer(GPUBuffer *b)
{
	void *result = 0;
	if (b->handle.value) {
		VulkanBuffer *vb = vk_entity_data(b->handle.value, VulkanEntityKind_Buffer);
		result = vb->next ? vb->next->as.buffer.host_pointer : vb->host_pointer;
	}
	return result;
}

DEBUG_IMPORT u64
gpu_buffer_make_visible(GPUBuffer *b, u64 offset, u64 size,
                        GPUSemaphoreSignalInfo *signal_infos, u64 signal_info_count)
{
	u64 result = 0;
	if (b->handle.value) {
		VulkanBuffer *vb = vk_entity_data(b->handle.value, VulkanEntityKind_Buffer);
		if (vb->memory_kind == VulkanMemoryKind_Device && vb->next) {
			GPUCommandList cb = gpu_command_list_begin(GPUTimeline_Transfer);
			vk_command_copy_buffer(vk_command_buffer(cb), vb->buffer, offset, vb->next->as.buffer.buffer, offset, size);
			result = gpu_command_list_end(cb, 0, 0, signal_infos, signal_info_count);
		} else {
			for EachIndex(signal_info_count, index)
				gpu_host_signal_semaphore(signal_infos[index].semaphore, signal_infos[index].value);
		}
	}
	return result;
}

DEBUG_IMPORT b32
gpu_buffer_needs_sync(GPUBuffer *b)
{
	b32 result = 0;
	if (b->handle.value) {
		VulkanBuffer *vb = vk_entity_data(b->handle.value, VulkanEntityKind_Buffer);
		result = vb->next != 0;
	}
	return result;
}

DEBUG_IMPORT u64
gpu_round_up_to_sync_size(u64 size, u64 min)
{
	i64 round  = (i64)Max(min, vulkan_context->memory_info.non_coherent_atom_size);
	u64 result = (u64)round_up_to((i64)size, round);
	return result;
}

function force_inline u64
vk_buffer_buffer_copy(VulkanBuffer *destination, VulkanBuffer *source, u64 destination_offset, u64 source_offset, u64 size, b32 non_temporal)
{
	VulkanContext *vk = vulkan_context;
	(void)vk;

	u64 result = 0;
	switch (source->memory_kind) {
	#if !ForceStagingBuffers
	case VulkanMemoryKind_BAR:
	{
		switch (destination->memory_kind) {
		case VulkanMemoryKind_Host:{
			if (destination->memory) {
				// TODO(rnp): there is likely a more efficient way of doing this in this case
				InvalidCodePath;
			} else {
				assert(source->host_pointer);
				#if SupportNonCoherentHostMemory
					b32 coherent = vk->memory_info.memory_host_coherent[source->memory_kind];
					if (!coherent) {
						u64 nca_size = vk->memory_info.non_coherent_atom_size;
						VkMappedMemoryRange mrs[1] = {{
							.sType  = VK_STRUCTURE_TYPE_MAPPED_MEMORY_RANGE,
							.memory = source->memory,
							.offset = source_offset - (source_offset % nca_size),
							.size   = gpu_round_up_to_sync_size(size, nca_size),
						}};
						vkInvalidateMappedMemoryRanges(vk->device, countof(mrs), mrs);
					}
				#else
					assert(vk->memory_info.memory_host_coherent[source->memory_kind]);
				#endif

				void *dest = (u8 *)destination->host_pointer + destination_offset;
				void *src  = (u8 *)source->host_pointer + source_offset;

				// NOTE(rnp): don't trash the CPU cache for large data stores
				if (non_temporal) memory_copy_non_temporal(dest, src, size);
				else              memory_copy(dest, src, size);
			}
		}break;
		InvalidDefaultCase;
		}
	}break;
	#endif

	case VulkanMemoryKind_Host:{
		switch (destination->memory_kind) {
		#if !ForceStagingBuffers
		case VulkanMemoryKind_BAR:{
			assert(destination->host_pointer);

			void *dest = (u8 *)destination->host_pointer + destination_offset;
			void *src  = (u8 *)source->host_pointer + source_offset;

			// NOTE(rnp): don't trash the CPU cache for large data stores
			if (non_temporal) memory_copy_non_temporal(dest, src, size);
			else              memory_copy(dest, src, size);

			#if SupportNonCoherentHostMemory
				b32 coherent = vk->memory_info.memory_host_coherent[destination->memory_kind];
				if (!coherent) {
					u64 nca_size = vk->memory_info.non_coherent_atom_size;
					VkMappedMemoryRange mrs[1] = {{
						.sType  = VK_STRUCTURE_TYPE_MAPPED_MEMORY_RANGE,
						.memory = destination->memory,
						.offset = destination_offset - (destination_offset % nca_size),
						.size   = gpu_round_up_to_sync_size(size, nca_size),
					}};
					vkFlushMappedMemoryRanges(vk->device, countof(mrs), mrs);
				}
			#else
				assert(vk->memory_info.memory_host_coherent[destination->memory_kind]);
			#endif
		}break;
		#endif

		case VulkanMemoryKind_Device:{
			VulkanBuffer *db = vk_entity_data((u64)destination->next, VulkanEntityKind_Buffer);
			assert(size <= db->memory_size);
			void *dest = (u8 *)db->host_pointer + destination_offset;
			void *src  = (u8 *)source->host_pointer + source_offset;
			// NOTE(rnp): don't trash the CPU cache for large data stores
			if (non_temporal) memory_copy_non_temporal(dest, src, size);
			else              memory_copy(dest, src, size);
			store_fence();

			GPUCommandList cb = gpu_command_list_begin(GPUTimeline_Transfer);
			vk_command_copy_buffer(vk_command_buffer(cb), destination->buffer, destination_offset, db->buffer, destination_offset, size);
			result = gpu_command_list_end(cb, 0, 0, 0, 0);
		}break;

		InvalidDefaultCase;

		}
	}break;

	case VulkanMemoryKind_Device:{
		switch (destination->memory_kind) {
		// NOTE(rnp): only host memory is allowed for destination here
		InvalidDefaultCase;
		case VulkanMemoryKind_Host:{
			VulkanBuffer *sb = vk_entity_data((u64)source->next, VulkanEntityKind_Buffer);

			assert(size <= sb->memory_size);

			GPUCommandList cb = gpu_command_list_begin(GPUTimeline_Transfer);
			vk_command_copy_buffer(vk_command_buffer(cb), sb->buffer, 0, source->buffer, source_offset, size);
			u64 wait_value = gpu_command_list_end(cb, 0, 0, 0, 0);
			// TODO(rnp): asynchronous transfers
			gpu_host_wait_timeline(GPUTimeline_Transfer, wait_value, -1ULL);

			void *dest = (u8 *)destination->host_pointer + destination_offset;
			void *src  = (u8 *)sb->host_pointer;
			// NOTE(rnp): don't trash the CPU cache for large data stores
			if (non_temporal) memory_copy_non_temporal(dest, src, size);
			else              memory_copy(dest, src, size);
		}break;
		}
	}break;

	InvalidDefaultCase;
	}

	return result;
}

DEBUG_IMPORT u64
gpu_buffer_range_upload(GPUBuffer *b, void *data, u64 offset, u64 size, b32 non_temporal)
{
	VulkanBuffer *db = vk_entity_data(b->handle.value, VulkanEntityKind_Buffer);
	VulkanBuffer  sb = {
		.host_pointer = data,
		.memory_kind  = VulkanMemoryKind_Host,
	};
	u64 result = vk_buffer_buffer_copy(db, &sb, offset, 0, size, non_temporal);
	return result;
}

DEBUG_IMPORT void
gpu_buffer_range_download(void *destination, GPUBuffer *source, u64 offset, u64 size, b32 non_temporal)
{
	VulkanBuffer *sb = vk_entity_data(source->handle.value, VulkanEntityKind_Buffer);
	VulkanBuffer  db = {
		.host_pointer = destination,
		.memory_kind  = VulkanMemoryKind_Host,
	};
	vk_buffer_buffer_copy(&db, sb, 0, offset, size, non_temporal);
}

DEBUG_IMPORT void
vk_render_model_release(GPUBuffer *model)
{
	if (model->handle.value)
		vk_vulkan_buffer_release(vk_entity_data(model->handle.value, VulkanEntityKind_RenderModel));
	zero_struct(model);
}

DEBUG_IMPORT void
vk_render_model_allocate(GPUBuffer *model, void *indices, u64 index_count, u64 model_size, str8 label)
{
	vk_render_model_release(model);

	VulkanEntity *e = vk_entity_allocate(VulkanEntityKind_RenderModel);

	assert(index_count <= U32_MAX);
	VkIndexType index_type;
	if (index_count <= U16_MAX) index_type = VK_INDEX_TYPE_UINT16;
	else                        index_type = VK_INDEX_TYPE_UINT32;

	i64 indices_size = round_up_to(vk_index_size(index_type) * index_count, 64);

	i64 size = round_up_to(model_size + indices_size, 64);
	assert(size > 0);

	VulkanBufferAllocateInfo vulkan_buffer_allocate_info = {
		.gpu_buffer              = model,
		.size                    = (u64)size,
		.flags                   = GPUUsageFlag_HostWrite,
		.index_type              = index_type,
		.label                   = label,
		.queue_family_count      = 1,
		.queue_family_indices[0] = vulkan_context->queues[VulkanQueueKind_Graphics]->queue_family,
	};
	if (vk_buffer_allocate_common(&e->as.buffer, &vulkan_buffer_allocate_info)) {
		model->handle.value = (u64)e;
		model->index_count  = index_count;
		model->gpu_pointer += indices_size;

		VulkanBuffer  sb = {
			.host_pointer = indices,
			.memory_kind  = VulkanMemoryKind_Host,
		};

		vk_buffer_buffer_copy(&e->as.buffer, &sb, 0, 0, vk_index_size(index_type) * index_count, 0);
	} else {
		vk_entity_release(e);
	}
}

DEBUG_IMPORT void
vk_render_model_range_upload(GPUBuffer *model, void *data, u64 offset, u64 size, b32 non_temporal)
{
	VulkanBuffer *db = vk_entity_data(model->handle.value, VulkanEntityKind_RenderModel);
	VulkanBuffer  sb = {
		.host_pointer = data,
		.memory_kind  = VulkanMemoryKind_Host,
	};

	offset += round_up_to(vk_index_size(db->index_type) * model->index_count, 64);

	vk_buffer_buffer_copy(db, &sb, offset, 0, size, non_temporal);
}

DEBUG_IMPORT void
vk_image_release(GPUImage *image)
{
	if ValidVulkanHandle(image->image) {
		VulkanContext *vk = vulkan_context;
		VulkanImage   *vi = vk_entity_data(image->image.value[0], VulkanEntityKind_Image);

		vkDestroyImageView(vk->device, vi->view, 0);
		vkDestroyImage(vk->device, vi->image, 0);
		vk_release_memory(vi->memory, image->memory_size);

		vk_entity_release((VulkanEntity *)image->image.value[0]);
	}
	zero_struct(image);
}

DEBUG_IMPORT void
vk_image_allocate(GPUImage *image, u32 width, u32 height, u32 mips, u32 samples,
                  VulkanImageUsage usage, GPUUsageFlags flags, OSHandle *export, str8 label)
{
	assert(IsPowerOfTwo(samples));

	vk_image_release(image);

	VulkanContext *vk = vulkan_context;
	VulkanEntity  *e  = vk_entity_allocate(VulkanEntityKind_Image);
	VulkanImage   *vi = &e->as.image;

	image->image.value[0] = (u64)e;
	image->width          = Min(width,   vk->gpu_info.max_image_dimension_2D);
	image->height         = Min(height,  vk->gpu_info.max_image_dimension_2D);
	image->mip_map_levels = Max(mips,    1);
	image->samples        = Min(samples, vk->gpu_info.max_msaa_samples);

	VkFormat usage_format_map[VulkanImageUsage_Count + 1] = {
		[VulkanImageUsage_None]         = VK_FORMAT_UNDEFINED,
		//[VulkanImageUsage_Colour]       = VK_FORMAT_R8G8B8A8_SRGB,
		[VulkanImageUsage_Colour]       = VK_FORMAT_R8G8B8A8_UNORM,
		[VulkanImageUsage_DepthStencil] = vk->depth_stencil_format,
		[VulkanImageUsage_Count]        = VK_FORMAT_UNDEFINED,
	};

	read_only VkImageUsageFlagBits usage_extra_bit_map[VulkanImageUsage_Count + 1] = {
		[VulkanImageUsage_None]         = 0,
		[VulkanImageUsage_Colour]       = VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT,
		[VulkanImageUsage_DepthStencil] = VK_IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT,
		[VulkanImageUsage_Count]        = 0,
	};

	read_only VkImageAspectFlags usage_image_aspect_map[VulkanImageUsage_Count + 1] = {
		[VulkanImageUsage_None]         = 0,
		[VulkanImageUsage_Colour]       = VK_IMAGE_ASPECT_COLOR_BIT,
		[VulkanImageUsage_DepthStencil] = VK_IMAGE_ASPECT_DEPTH_BIT|VK_IMAGE_ASPECT_STENCIL_BIT,
		[VulkanImageUsage_Count]        = 0,
	};

	usage = Clamp((u32)usage, 0, VulkanImageUsage_Count);
	VkImageUsageFlagBits usage_flags = usage_extra_bit_map[usage];

	if (flags & GPUUsageFlag_ImageSampling)       usage_flags |= VK_IMAGE_USAGE_SAMPLED_BIT;
	if (flags & GPUUsageFlag_TransferSource)      usage_flags |= VK_IMAGE_USAGE_TRANSFER_SRC_BIT;
	if (flags & GPUUsageFlag_TransferDestination) usage_flags |= VK_IMAGE_USAGE_TRANSFER_DST_BIT;

	u32 queue_family = vk->queues[VulkanQueueKind_Graphics]->queue_family;
	VkImageCreateInfo image_create_info = {
		.sType                 = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO,
		.flags                 = export ? VK_IMAGE_CREATE_MUTABLE_FORMAT_BIT : 0,
		.imageType             = VK_IMAGE_TYPE_2D,
		.format                = usage_format_map[usage],
		.extent                = {image->width, image->height, 1},
		.mipLevels             = image->mip_map_levels,
		.arrayLayers           = 1,
		.samples               = image->samples,
		.tiling                = VK_IMAGE_TILING_OPTIMAL,
		.usage                 = usage_flags,
		// NOTE(rnp): needed if multiple queue families are accessed
		.sharingMode           = VK_SHARING_MODE_EXCLUSIVE,
		.queueFamilyIndexCount = 1,
		.pQueueFamilyIndices   = &queue_family,
		.initialLayout         = VK_IMAGE_LAYOUT_UNDEFINED,
	};

	VkExternalMemoryImageCreateInfo external_memory_image_create_info = {
		.sType       = VK_STRUCTURE_TYPE_EXTERNAL_MEMORY_IMAGE_CREATE_INFO,
		.handleTypes = OS_WINDOWS ? VK_EXTERNAL_MEMORY_HANDLE_TYPE_OPAQUE_WIN32_BIT
		                          : VK_EXTERNAL_MEMORY_HANDLE_TYPE_OPAQUE_FD_BIT,
	};

	if (export) image_create_info.pNext = &external_memory_image_create_info;

	vkCreateImage(vk->device, &image_create_info, 0, &vi->image);

	VkMemoryRequirements memory_requirements;
	vkGetImageMemoryRequirements(vk->device, vi->image, &memory_requirements);

	VkMemoryDedicatedAllocateInfo dedicated_allocate_info = {
		.sType  = VK_STRUCTURE_TYPE_MEMORY_DEDICATED_ALLOCATE_INFO,
		.image  = vi->image,
	};

	if (vk_allocate_memory(&vi->memory, memory_requirements.size, VulkanMemoryKind_Device, 0, &dedicated_allocate_info, export)) {
		image->memory_size = memory_requirements.size;
		vkBindImageMemory(vk->device, vi->image, vi->memory, 0);

		VkImageViewCreateInfo image_view_info = {
			.sType      = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO,
			.image      = vi->image,
			.viewType   = VK_IMAGE_VIEW_TYPE_2D,
			.format     = usage_format_map[usage],
			.subresourceRange = {
				.aspectMask     = usage_image_aspect_map[usage],
				.baseMipLevel   = 0,
				.levelCount     = 1,
				.baseArrayLayer = 0,
				.layerCount     = 1,
			},
		};
		vkCreateImageView(vk->device, &image_view_info, 0, &vi->view);

		vk_label_object(IMAGE,         vi->image,  label, str8("Image"));
		vk_label_object(IMAGE_VIEW,    vi->view,   label, str8("Image View"));
		vk_label_object(DEVICE_MEMORY, vi->memory, label, str8("Memory"));
	} else {
		vkDestroyImage(vk->device, vi->image, 0);
		vk_entity_release(e);
		zero_struct(image);
	}
}

DEBUG_IMPORT GPUSemaphore
gpu_semaphore_create(OSHandle *export)
{
	VulkanEntity *e = vk_entity_allocate(VulkanEntityKind_Semaphore);
	e->as.semaphore = vk_make_semaphore(export);
	GPUSemaphore result = {(u64)e};
	return result;
}

DEBUG_IMPORT b32
gpu_host_wait_timeline(GPUTimeline timeline, u64 value, u64 timeout_ns)
{
	b32 result = 0;
	if Between(timeline, 0, GPUTimeline_Count - 1) {
		VulkanContext *vk = vulkan_context;
		VulkanQueue   *vq = vk->queues[timeline];
		VkSemaphoreWaitInfo semaphore_wait_info = {
			.sType          = VK_STRUCTURE_TYPE_SEMAPHORE_WAIT_INFO,
			.pSemaphores    = &vq->timeline_semaphore.semaphore,
			.semaphoreCount = 1,
			.pValues        = &value,
		};
		result = vkWaitSemaphores(vk->device, &semaphore_wait_info, timeout_ns) == VK_SUCCESS;
	}
	return result;
}

DEBUG_IMPORT u64
gpu_host_signal_timeline(GPUTimeline timeline)
{
	u64 result = -1;
	if Between(timeline, 0, GPUTimeline_Count - 1) {
		VulkanContext   *vk = vulkan_context;
		VulkanQueue     *vq = vk->queues[timeline];
		VulkanSemaphore *vs = &vq->timeline_semaphore;
		result = ++vs->value;
		VkSemaphoreSignalInfo ssi = {
			.sType     = VK_STRUCTURE_TYPE_SEMAPHORE_SIGNAL_INFO,
			.semaphore = vs->semaphore,
			.value     = result,
		};
		vkSignalSemaphore(vk->device, &ssi);
	}
	return result;
}

DEBUG_IMPORT GPUShader
gpu_shader(GPUShaderCreateInfo *infos, u32 count, u32 push_constants_size)
{
	assert(Between(count, 1, 2));
	assert(count == 2 || infos[0].kind == GPUShaderKind_Compute);

	GPUShader result = {0};
	Temp scratch;
	DeferLoop(take_lock(&vulkan_context->arena_lock, -1), release_lock(&vulkan_context->arena_lock))
	DeferLoop(scratch = temp_begin(vulkan_context->arena), temp_end(scratch))
	{
		VulkanEntity *e = vk_entity_allocate(VulkanEntityKind_Pipeline);
		result = (GPUShader){(u64)e};

		if (count == 2) e->as.pipeline = vk_graphics_pipeline_from_infos(scratch.arena, infos, count, push_constants_size);
		else            e->as.pipeline = vk_compute_pipeline_from_info(scratch.arena, infos, push_constants_size);
	}
	return result;
}

DEBUG_IMPORT b32
gpu_shader_valid(GPUShader h)
{
	b32 result = 0;
	if (h.value) {
		VulkanPipeline *vp = vk_entity_data(h.value, VulkanEntityKind_Pipeline);
		if (vp->stage_flags == VK_SHADER_STAGE_COMPUTE_BIT)
			result = vp->pipeline != vulkan_context->default_compute_pipeline.pipeline;
		else
			result = vp->pipeline != vulkan_context->default_graphics_pipeline.pipeline;
	}
	return result;
}

DEBUG_IMPORT void
gpu_shader_release(GPUShader h)
{
	if (gpu_shader_valid(h)) {
		VulkanEntity *e = (VulkanEntity *)h.value;
		GPUTimeline timeline;
		// TODO(rnp): this is not correct, compute shaders can also appear on graphics timeline
		if (e->as.pipeline.stage_flags == VK_SHADER_STAGE_COMPUTE_BIT) timeline = GPUTimeline_Compute;
		else                                                           timeline = GPUTimeline_Graphics;

		// NOTE(rnp): block more command buffers from being recorded
		VulkanCommandPool *vcp = vulkan_context->command_pools[timeline];
		DeferLoop(take_lock(&vcp->lock, -1), release_lock(&vcp->lock))
		{
			u32 index = (vcp->next_command_buffer_index - 1) % MaxCommandBuffersInFlight;
			gpu_host_wait_timeline(timeline, vcp->last_submission_values[index], -1ULL);
			vkDestroyPipeline(vulkan_context->device, e->as.pipeline.pipeline, 0);
			vkDestroyPipelineLayout(vulkan_context->device, e->as.pipeline.layout, 0);

			if (&e->as.pipeline == vcp->bound_pipeline)
				vcp->bound_pipeline = 0;
		}
		vk_entity_release(e);
	}
}

DEBUG_IMPORT GPUCommandList
gpu_command_list_begin(GPUTimeline timeline)
{
	GPUCommandList result = {0};
	if Between(timeline, 0, GPUTimeline_Count - 1) {
		VulkanContext     *vk  = vulkan_context;
		VulkanCommandPool *vcp = vk->command_pools[timeline];

		take_lock(&vcp->lock, -1);
		VulkanEntity *e = vk_entity_allocate(VulkanEntityKind_CommandBuffer);
		result.value = (u64)e;

		VulkanCommandBuffer *vcb = &e->as.command_buffer;
		vcb->timeline     = timeline;
		vcb->buffer_index = (vcp->next_command_buffer_index++) % MaxCommandBuffersInFlight;

		u32 index = vcb->buffer_index;
		// TODO(rnp): probably not the best to have this here but it will likely not be hit
		b32 wait_result = gpu_host_wait_timeline(timeline, vcp->last_submission_values[index], -1ULL);
		assert(wait_result);

		vcp->timestamp_counts[index] = 0;

		VkCommandBufferBeginInfo buffer_begin_info = {
			.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO,
			.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT,
		};

		vkBeginCommandBuffer(vcp->buffers[index], &buffer_begin_info);
		vkCmdResetQueryPool(vcp->buffers[index], vcp->query_pool, index * MaxCommandBufferTimestamps,
		                    MaxCommandBufferTimestamps);
	}
	return result;
}

function force_inline void
vk_command_bind_pipeline(GPUCommandList command, VulkanPipeline *vp, VkPipelineBindPoint bind_point)
{
	VulkanCommandBuffer *vcb = vk_entity_data(command.value, VulkanEntityKind_CommandBuffer);
	VulkanCommandPool   *vcp = vulkan_context->command_pools[vcb->timeline];
	if (vp != vcp->bound_pipeline)
		vkCmdBindPipeline(vk_command_buffer(command), bind_point, vp->pipeline);
	vcp->bound_pipeline = vp;
}

DEBUG_IMPORT void
gpu_command_pipeline_barrier(GPUCommandList command, b32 memory)
{
	if (command.value) {
		VulkanContext       *vk  = vulkan_context;
		VulkanCommandBuffer *vcb = vk_entity_data(command.value, VulkanEntityKind_CommandBuffer);
		VulkanQueue         *vq  = vk->queues[vcb->timeline];

		// TODO(rnp): this is not really specific enough
		b32 needs_memory = memory || (vq->pipeline_stage_flags != VK_PIPELINE_STAGE_2_COMPUTE_SHADER_BIT);

		VkMemoryBarrier2 memory_barrier = {
			.sType        = VK_STRUCTURE_TYPE_MEMORY_BARRIER_2,
			.srcStageMask = vq->pipeline_stage_flags,
			.dstStageMask = vq->pipeline_stage_flags,
		};

		// NOTE(rnp): COMPUTE->COMPUTE does not need memory guards. LLC is coherent on modern GPUs.
		if (needs_memory) {
			memory_barrier.srcAccessMask = VK_ACCESS_2_MEMORY_WRITE_BIT;
			memory_barrier.dstAccessMask = VK_ACCESS_2_MEMORY_READ_BIT;
		}

		VkDependencyInfo dependency_info = {
			.sType              = VK_STRUCTURE_TYPE_DEPENDENCY_INFO,
			.pMemoryBarriers    = &memory_barrier,
			.memoryBarrierCount = 1,
		};
		vkCmdPipelineBarrier2(vk_command_buffer(command), &dependency_info);
	}
}

DEBUG_IMPORT void
gpu_command_clear_buffer(GPUCommandList command, GPUBuffer *buffer, u64 offset, u64 size, u32 clear_word)
{
	assert((offset % 4) == 0);
	assert((size % 4) == 0);
	if (command.value) {
		VulkanBuffer *vb = vk_entity_data(buffer->handle.value, VulkanEntityKind_Buffer);
		VkCommandBuffer cmd = vk_command_buffer(command);
		vkCmdFillBuffer(cmd, vb->buffer, offset, size, clear_word);
	}
}

DEBUG_IMPORT void
gpu_command_dispatch_compute(GPUCommandList command, GPUShader shader, uv3 dispatch,
                             u32 push_constants_size, const void *push_constants)
{
	assert(dispatch.x <= U16_MAX);
	assert(dispatch.y <= U16_MAX);
	assert(dispatch.z <= U16_MAX);
	if (command.value && shader.value) {
		VulkanPipeline *vp = vk_entity_data(shader.value, VulkanEntityKind_Pipeline);
		assert(vp->stage_flags == VK_SHADER_STAGE_COMPUTE_BIT);

		vk_command_bind_pipeline(command, vp, VK_PIPELINE_BIND_POINT_COMPUTE);

		VkCommandBuffer cmd = vk_command_buffer(command);
		if (push_constants_size)
			vkCmdPushConstants(cmd, vp->layout, VK_SHADER_STAGE_COMPUTE_BIT, 0, push_constants_size, push_constants);
		vkCmdDispatch(cmd, dispatch.x, dispatch.y, dispatch.z);
	}
}

DEBUG_IMPORT void
gpu_command_timestamp(GPUCommandList command)
{
	if (command.value) {
		VulkanContext       *vk  = vulkan_context;
		VulkanCommandBuffer *vcb = vk_entity_data(command.value, VulkanEntityKind_CommandBuffer);
		VulkanCommandPool   *vcp = vk->command_pools[vcb->timeline];

		read_only VkPipelineStageFlags2 stage_lut[GPUTimeline_Count] = {
			[GPUTimeline_Graphics] = VK_PIPELINE_STAGE_2_ALL_GRAPHICS_BIT,
			[GPUTimeline_Compute]  = VK_PIPELINE_STAGE_2_COMPUTE_SHADER_BIT,
			[GPUTimeline_Transfer] = -1,
		};

		VkPipelineStageFlags2 stage = stage_lut[vcb->timeline];
		assert(stage != (VkPipelineStageFlags2)-1);

		if (vcp->timestamp_counts[vcb->buffer_index] < MaxCommandBufferTimestamps) {
			u64 query_index = vcp->timestamp_counts[vcb->buffer_index]++;
			vkCmdWriteTimestamp2(vk_command_buffer(command), stage, vcp->query_pool,
			                     vcb->buffer_index * MaxCommandBufferTimestamps + query_index);
		}
	}
}

DEBUG_IMPORT void
gpu_command_wait_timeline(GPUCommandList command, GPUTimeline timeline, u64 value)
{
	if (command.value && Between(timeline, 0, GPUTimeline_Count - 1)) {
		VulkanContext       *vk  = vulkan_context;
		VulkanCommandBuffer *vcb = vk_entity_data(command.value, VulkanEntityKind_CommandBuffer);

		u32 wait_index = vk->queue_indices[timeline];
		vcb->in_flight_wait_values[wait_index] = Max(value, vcb->in_flight_wait_values[wait_index]);
	}
}

DEBUG_IMPORT u64
gpu_command_list_end(GPUCommandList command, GPUSemaphoreSignalInfo *wait_infos, u64 wait_info_count,
                     GPUSemaphoreSignalInfo *signal_infos, u64 signal_info_count)
{
	u64 result = -1;
	if (command.value) {
		VulkanContext       *vk  = vulkan_context;
		VulkanCommandBuffer *vcb = vk_entity_data(command.value, VulkanEntityKind_CommandBuffer);
		VulkanCommandPool   *vcp = vk->command_pools[vcb->timeline];
		VulkanQueue         *vq  = vk->queues[vcb->timeline];
		VulkanSemaphore     *vs  = &vq->timeline_semaphore;

		vkEndCommandBuffer(vcp->buffers[vcb->buffer_index]);

		arena_clear(vcp->arena);

		DeferLoop(take_lock(&vq->lock, -1), release_lock(&vq->lock)) {
			VkCommandBufferSubmitInfo command_buffer_submit_info = {
				.sType         = VK_STRUCTURE_TYPE_COMMAND_BUFFER_SUBMIT_INFO,
				.commandBuffer = vcp->buffers[vcb->buffer_index],
			};

			result = ++vs->value;

			VkSemaphoreSubmitInfo *signal_submit_infos = push_array(vcp->arena, VkSemaphoreSubmitInfo, signal_info_count + 1);
			signal_submit_infos[0] = (VkSemaphoreSubmitInfo){
				.sType     = VK_STRUCTURE_TYPE_SEMAPHORE_SUBMIT_INFO,
				.semaphore = vs->semaphore,
				.value     = result,
				.stageMask = vq->pipeline_stage_flags,
			};

			for EachIndex(signal_info_count, index) {
				VulkanSemaphore *fs = vk_entity_data(signal_infos[index].semaphore.value, VulkanEntityKind_Semaphore);
				signal_submit_infos[index + 1] = (VkSemaphoreSubmitInfo){
					.sType     = VK_STRUCTURE_TYPE_SEMAPHORE_SUBMIT_INFO,
					.semaphore = fs->semaphore,
					.value     = signal_infos[index].value,
					.stageMask = vq->pipeline_stage_flags,
				};
				fs->value = signal_infos[index].value;
			}

			u32 wait_submit_info_count = 0;
			VkSemaphoreSubmitInfo *wait_submit_infos = push_array(vcp->arena, VkSemaphoreSubmitInfo,
			                                                      wait_info_count + VulkanQueueKind_Count + 1);
			for EachIndex(vk->unique_queues, index) {
				u32 queue_index = vk->queue_indices[index];
				if (vcb->in_flight_wait_values[queue_index] > 0) {
					VulkanQueue *q = vk->queues[queue_index];
					VkSemaphoreSubmitInfo wait_ssi = {
						.sType     = VK_STRUCTURE_TYPE_SEMAPHORE_SUBMIT_INFO,
						.semaphore = q->timeline_semaphore.semaphore,
						.value     = vcb->in_flight_wait_values[queue_index],
						.stageMask = q->pipeline_stage_flags,
					};
					wait_submit_infos[wait_submit_info_count++] = wait_ssi;
				}
			}

			for EachIndex(wait_info_count, index) {
				VulkanSemaphore *fs = vk_entity_data(wait_infos[index].semaphore.value, VulkanEntityKind_Semaphore);
				wait_submit_infos[wait_submit_info_count++] = (VkSemaphoreSubmitInfo){
					.sType     = VK_STRUCTURE_TYPE_SEMAPHORE_SUBMIT_INFO,
					.semaphore = fs->semaphore,
					.value     = wait_infos[index].value,
					.stageMask = vq->pipeline_stage_flags,
				};
			}

			VkSubmitInfo2 submit_info = {
				.sType                    = VK_STRUCTURE_TYPE_SUBMIT_INFO_2,
				.commandBufferInfoCount   = 1,
				.pCommandBufferInfos      = &command_buffer_submit_info,
				.waitSemaphoreInfoCount   = wait_submit_info_count,
				.pWaitSemaphoreInfos      = wait_submit_infos,
				.signalSemaphoreInfoCount = signal_info_count + 1,
				.pSignalSemaphoreInfos    = signal_submit_infos,
			};

			vkQueueSubmit2(vq->queue, 1, &submit_info, 0);

			vcp->bound_pipeline = 0;
			atomic_store_u64(vcp->last_submission_values + vcb->buffer_index, result);
		}

		release_lock(&vcp->lock);

		vk_entity_release((VulkanEntity *)command.value);
	}
	return result;
}

DEBUG_IMPORT void
gpu_command_begin_rendering(GPUCommandList command, GPUImage *colour, GPUImage *depth, GPUImage *resolve)
{
	if (command.value) {
		VkCommandBuffer cmd = vk_command_buffer(command);

		assert((colour->width == depth->width) && (colour->height == depth->height));

		VulkanImage *ci = vk_entity_data(colour->image.value[0], VulkanEntityKind_Image);
		VulkanImage *di = vk_entity_data(depth->image.value[0],  VulkanEntityKind_Image);
		VulkanImage *ri = 0;
		if (resolve) ri = vk_entity_data(resolve->image.value[0], VulkanEntityKind_Image);

		// NOTE: Layout Transitions
		{
			u32 image_memory_barrier_count = 2;
			VkImageMemoryBarrier2 image_memory_barriers[3] = {
				{
					.sType            = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER_2,
					.srcStageMask     = VK_PIPELINE_STAGE_2_TOP_OF_PIPE_BIT,
					.srcAccessMask    = 0,
					.dstStageMask     = VK_PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT,
					.dstAccessMask    = VK_ACCESS_2_COLOR_ATTACHMENT_READ_BIT|VK_ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT,
					.oldLayout        = VK_IMAGE_LAYOUT_UNDEFINED,
					.newLayout        = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
					.image            = ci->image,
					.subresourceRange = {
						.aspectMask     = VK_IMAGE_ASPECT_COLOR_BIT,
						.baseMipLevel   = 0,
						.levelCount     = 1,
						.baseArrayLayer = 0,
						.layerCount     = 1,
					},
				},
				{
					.sType            = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER_2,
					.srcStageMask     = VK_PIPELINE_STAGE_2_EARLY_FRAGMENT_TESTS_BIT|VK_PIPELINE_STAGE_2_LATE_FRAGMENT_TESTS_BIT,
					.srcAccessMask    = 0,
					.dstStageMask     = VK_PIPELINE_STAGE_2_EARLY_FRAGMENT_TESTS_BIT|VK_PIPELINE_STAGE_2_LATE_FRAGMENT_TESTS_BIT,
					.dstAccessMask    = VK_ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT,
					.oldLayout        = VK_IMAGE_LAYOUT_UNDEFINED,
					.newLayout        = VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL,
					.image            = di->image,
					.subresourceRange = {
						.aspectMask     = VK_IMAGE_ASPECT_DEPTH_BIT|VK_IMAGE_ASPECT_STENCIL_BIT,
						.baseMipLevel   = 0,
						.levelCount     = 1,
						.baseArrayLayer = 0,
						.layerCount     = 1,
					},
				},
			};

			if (resolve) image_memory_barriers[image_memory_barrier_count++] = (VkImageMemoryBarrier2){
				.sType            = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER_2,
				.srcStageMask     = VK_PIPELINE_STAGE_2_TOP_OF_PIPE_BIT,
				.srcAccessMask    = 0,
				.dstStageMask     = VK_PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT|VK_PIPELINE_STAGE_2_RESOLVE_BIT,
				.dstAccessMask    = VK_ACCESS_2_COLOR_ATTACHMENT_READ_BIT|VK_ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT,
				.oldLayout        = VK_IMAGE_LAYOUT_UNDEFINED,
				.newLayout        = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
				.image            = ri->image,
				.subresourceRange = {
					.aspectMask     = VK_IMAGE_ASPECT_COLOR_BIT,
					.baseMipLevel   = 0,
					.levelCount     = 1,
					.baseArrayLayer = 0,
					.layerCount     = 1,
				},
			};

			VkDependencyInfo dependency_info = {
				.sType                   = VK_STRUCTURE_TYPE_DEPENDENCY_INFO,
				.imageMemoryBarrierCount = image_memory_barrier_count,
				.pImageMemoryBarriers    = image_memory_barriers,
			};

			vkCmdPipelineBarrier2(cmd, &dependency_info);
		}

		VkRenderingAttachmentInfo colour_attachment = {
			.sType              = VK_STRUCTURE_TYPE_RENDERING_ATTACHMENT_INFO,
			.imageView          = ci->view,
			.imageLayout        = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
			.resolveMode        = ri ? VK_RESOLVE_MODE_AVERAGE_BIT : 0,
			.resolveImageView   = ri ? ri->view : 0,
			.resolveImageLayout = ri ? VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL : 0,
			.loadOp             = VK_ATTACHMENT_LOAD_OP_CLEAR,
			.storeOp            = VK_ATTACHMENT_STORE_OP_STORE,
			.clearValue         = {.color = {{0.0f, 0.0f, 0.0f, 0.0f}}},
		};

		VkRenderingAttachmentInfo depth_stencil_attachment = {
			.sType       = VK_STRUCTURE_TYPE_RENDERING_ATTACHMENT_INFO,
			.imageView   = di->view,
			.imageLayout = VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL,
			.loadOp      = VK_ATTACHMENT_LOAD_OP_CLEAR,
			.storeOp     = VK_ATTACHMENT_STORE_OP_STORE,
			.clearValue  = {.depthStencil = {1.0f, 0}},
		};

		VkRenderingInfo rendering_info = {
			.sType                = VK_STRUCTURE_TYPE_RENDERING_INFO,
			.renderArea           = {.offset = {0}, .extent = {colour->width, colour->height}},
			.layerCount           = 1,
			.colorAttachmentCount = 1,
			.pColorAttachments    = &colour_attachment,
			.pDepthAttachment     = &depth_stencil_attachment,
			.pStencilAttachment   = &depth_stencil_attachment,
		};

		vkCmdBeginRendering(cmd, &rendering_info);
	}
}

DEBUG_IMPORT void
gpu_command_draw(GPUCommandList command, GPUShader shader, GPUBuffer *model,
                 u32 push_constants_size, const void *push_constants)
{
	if (command.value && shader.value && model->handle.value) {
		VulkanPipeline *vp = vk_entity_data(shader.value, VulkanEntityKind_Pipeline);
		assert((vp->stage_flags & (VK_SHADER_STAGE_ALL_GRAPHICS|VK_SHADER_STAGE_MESH_BIT_EXT)) != 0);

		vk_command_bind_pipeline(command, vp, VK_PIPELINE_BIND_POINT_GRAPHICS);

		VkCommandBuffer cmd = vk_command_buffer(command);
		VulkanBuffer   *vb  = vk_entity_data(model->handle.value, VulkanEntityKind_RenderModel);
		if (push_constants_size)
			vkCmdPushConstants(cmd, vp->layout, vp->stage_flags, 0, push_constants_size, push_constants);
		vkCmdBindIndexBuffer2(cmd, vb->buffer, 0, vk_index_size(vb->index_type) * model->index_count, vb->index_type);
		vkCmdDrawIndexed(cmd, model->index_count, 1, 0, 0, 0);
	}
}

DEBUG_IMPORT void
gpu_command_scissor(GPUCommandList command, u32 width, u32 height, u32 x_offset, u32 y_offset)
{
	if (command.value) {
		VkCommandBuffer cmd = vk_command_buffer(command);
		VkRect2D scissor = {.offset = {x_offset, y_offset}, .extent = {width, height}};
		vkCmdSetScissor(cmd, 0, 1, &scissor);
	}
}

DEBUG_IMPORT void
gpu_command_viewport(GPUCommandList command, f32 width, f32 height, f32 x_offset, f32 y_offset, f32 min_depth, f32 max_depth)
{
	if (command.value) {
		VkCommandBuffer cmd = vk_command_buffer(command);
		VkViewport viewport = {x_offset, y_offset, width, height, min_depth, max_depth};
		vkCmdSetViewport(cmd, 0, 1, &viewport);
	}
}

DEBUG_IMPORT void
gpu_command_end_rendering(GPUCommandList command)
{
	if (command.value) vkCmdEndRendering(vk_command_buffer(command));
}

DEBUG_IMPORT void
gpu_command_copy_buffer(GPUCommandList command,
                        GPUBuffer *restrict destination, u64 destination_offset,
                        GPUBuffer *restrict source,      u64 source_offset,
                        u64 size)
{
	if (command.value && destination->handle.value && source->handle.value) {
		VulkanBuffer *db = vk_entity_data(destination->handle.value, VulkanEntityKind_Buffer);
		VulkanBuffer *sb = vk_entity_data(source->handle.value,      VulkanEntityKind_Buffer);
		vk_command_copy_buffer(vk_command_buffer(command), db->buffer, destination_offset, sb->buffer, source_offset, size);
	}
}

DEBUG_IMPORT u64 *
gpu_read_timestamps(GPUTimeline timeline, u64 *count, Arena *arena)
{
	u64 *result = 0;
	if Between(timeline, 0, GPUTimeline_Count - 1) {
		VulkanContext     *vk  = vulkan_context;
		VulkanCommandPool *vcp = vk->command_pools[timeline];
		DeferLoop(take_lock(&vcp->lock, -1), release_lock(&vcp->lock))
		{
			u32 index = (vcp->next_command_buffer_index - 1) % MaxCommandBuffersInFlight;
			*count = vcp->timestamp_counts[index];
			if (*count > 0) {
				result = push_array(arena, u64, *count);
				gpu_host_wait_timeline(timeline, vcp->last_submission_values[index], -1ULL);

				vkGetQueryPoolResults(vk->device, vcp->query_pool, index * MaxCommandBufferTimestamps, *count,
				                      *count * sizeof(u64), result, 8, VK_QUERY_RESULT_64_BIT|VK_QUERY_RESULT_WAIT_BIT);
			}
		}
	}
	return result;
}
