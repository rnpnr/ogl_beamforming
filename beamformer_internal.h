/* See LICENSE for license details. */
#ifndef BEAMFORMER_INTERNAL_H
#define BEAMFORMER_INTERNAL_H

#include "beamformer.h"

#include "util.h"
#include "opengl.h"

#include "generated/beamformer.c"
#include "generated/beamformer_core.c"
#include "generated/beamformer_shader_data.c"

#include "external/raylib/src/raylib.h"
#include "external/raylib/src/rlgl.h"

#define beamformer_info(s) str8("[info] " s "\n")

#define os_path_separator() (str8){.data = &os_system_info()->path_separator_byte, .length = 1}

typedef struct { u64 value; } GPUHandle;
typedef struct { u64 value; } GPUCommandList;
typedef struct { u64 value; } GPUSemaphore;
typedef struct { u64 value; } GPUShader;
typedef struct { u64 value; } GPUSplitBarrier;

typedef struct { u64 value[1]; } VulkanHandle;

typedef enum {
	GPUTimeline_Graphics,
	GPUTimeline_Compute,
	GPUTimeline_Transfer,
	GPUTimeline_Count,
} GPUTimeline;

typedef enum {
	GPUShaderKind_Vertex,
	GPUShaderKind_Mesh,
	GPUShaderKind_Fragment,
	GPUShaderKind_Compute,
	GPUShaderKind_Count,
} GPUShaderKind;

typedef enum {
	VulkanImageUsage_None,
	VulkanImageUsage_Colour,
	VulkanImageUsage_DepthStencil,
	VulkanImageUsage_Count,
} VulkanImageUsage;

typedef enum {
	GPUUsageFlag_ImageSampling       = 1 << 0,
	GPUUsageFlag_HostRead            = 1 << 1, // NOTE: not valid on images
	GPUUsageFlag_HostWrite           = 1 << 2, // NOTE: not valid on images
	/* NOTE: uses:
	 * - image-image copy operations
	 * - buffer-buffer copy operations
	 */
	GPUUsageFlag_TransferSource      = 1 << 3,
	GPUUsageFlag_TransferDestination = 1 << 4,

	GPUUsageFlag_HostReadWrite       = (GPUUsageFlag_HostRead|GPUUsageFlag_HostWrite),
} GPUUsageFlags;

typedef struct {
	GPUHandle handle;
	u64       gpu_pointer;
	i64       size;

	// NOTE: only used for render models
	u64       index_count;
} GPUBuffer;

typedef struct {
	VulkanHandle image;
	u32          width;
	u32          height;
	u32          samples;
	u32          mip_map_levels;
	// TODO(rnp): this is only here for importing from OpenGL, move it back into handle later
	u64          memory_size;
} GPUImage;

typedef enum {
	GPUVendor_AMD      = 0x1002,
	GPUVendor_NVIDIA   = 0x10DE,
	GPUVendor_Qualcomm = 0x5143,
	GPUVendor_Intel    = 0x8086,
} GPUVendor;

typedef struct {
	str8      name;
	GPUVendor vendor;

	f32 timestamp_period_ns;

	u32 max_compute_shared_memory_size;
	u16 max_msaa_samples;
	u16 subgroup_size;

	b32 cooperative_matrix;

	u32 max_image_dimension_2D;
	// NOTE(rnp): vulkan compute will output to a buffer so this won't be relevant
	u32 max_image_dimension_3D;

	u64 gpu_heap_size;
	u64 gpu_heap_used;
} GPUInfo;

typedef struct {
	GPUShaderKind  kind;
	i32            specialization_struct_id;
	void          *specialization_data;
	str8           text;
	str8           name;
} GPUShaderCreateInfo;

typedef struct {
	GPUUsageFlags     flags;
	i64               size;

	// NOTE(rnp): these are required if buffer will have any CPU<->GPU transfers
	u32               timeline_count;
	GPUTimeline      *timelines_used;

	OSHandle         *export;

	str8              label;
} GPUBufferAllocateInfo;

typedef struct {
	GPUSemaphore semaphore;
	// NOTE(rnp): ignored if semaphore was exported
	u64          value;
} GPUSemaphoreSignalInfo;

typedef struct {
	GPUBuffer model;
	u32       vertex_count;
	u32       normals_offset;
} RenderModel;

#include "threads.c"

///////////////////////////
// NOTE: vulkan layer API
DEBUG_IMPORT void vk_load(OSLibrary vulkan, Stream *error);

DEBUG_IMPORT GPUInfo *gpu_info(void);

DEBUG_IMPORT void gpu_buffer_allocate(GPUBuffer *, GPUBufferAllocateInfo info);
DEBUG_IMPORT void gpu_buffer_release(GPUBuffer *);
DEBUG_IMPORT u64  gpu_buffer_range_upload(GPUBuffer *, void *data, u64 offset, u64 size, b32 non_temporal);
DEBUG_IMPORT void gpu_buffer_range_download(void *output, GPUBuffer *, u64 source_offset, u64 size, b32 non_temporal);
DEBUG_IMPORT u64  gpu_round_up_to_sync_size(u64, u64 min);

// NOTE: images are 2D only, any other use case should just use a buffer and index in the shader
DEBUG_IMPORT void vk_image_allocate(GPUImage *, u32 width, u32 height, u32 mips, u32 samples, VulkanImageUsage usage, GPUUsageFlags flags, OSHandle *export, str8 label);
DEBUG_IMPORT void vk_image_release(GPUImage *);

DEBUG_IMPORT void vk_render_model_allocate(GPUBuffer *, void *indices, u64 index_count, u64 model_size, str8 label);
DEBUG_IMPORT void vk_render_model_range_upload(GPUBuffer *, void *data, u64 offset, u64 size, b32 non_temporal);
DEBUG_IMPORT void vk_render_model_release(GPUBuffer *);

/* NOTE: GPU API does not support legacy binding model. All static data
 * is passed via specialization constants, including pointers to large
 * static data. All dynamic data, including gpu pointers to input/output
 * buffers, should be passed via push constants at command issue time.
 * GPU Pointers are assumed to be supported everywhere. */
DEBUG_IMPORT GPUShader       gpu_shader(GPUShaderCreateInfo *infos, u32 count, u32 push_constants_size);
DEBUG_IMPORT b32             gpu_shader_valid(GPUShader);
DEBUG_IMPORT void            gpu_shader_release(GPUShader);

DEBUG_IMPORT GPUSemaphore    gpu_semaphore_create(OSHandle *export);
DEBUG_IMPORT u64             gpu_semaphore_value(GPUSemaphore);
DEBUG_IMPORT void            gpu_host_signal_semaphore(GPUSemaphore semaphore, u64 value);

DEBUG_IMPORT b32             gpu_buffer_needs_sync(GPUBuffer *);

DEBUG_IMPORT b32             gpu_host_wait_timeline(GPUTimeline timeline, u64 value, u64 timeout_ns);
DEBUG_IMPORT u64             gpu_host_signal_timeline(GPUTimeline timeline);

DEBUG_IMPORT GPUCommandList  gpu_command_list_begin(GPUTimeline timeline);
DEBUG_IMPORT u64             gpu_command_list_end(GPUCommandList command,
                                                  GPUSemaphoreSignalInfo *wait_infos,   u64 wait_info_count,
                                                  GPUSemaphoreSignalInfo *signal_infos, u64 signal_info_count);

DEBUG_IMPORT void            gpu_command_pipeline_barrier(GPUCommandList command, b32 memory);

DEBUG_IMPORT void            gpu_command_clear_buffer(GPUCommandList command, GPUBuffer *buffer, u64 offset, u64 size, u32 clear_word);

DEBUG_IMPORT void            gpu_command_dispatch_compute(GPUCommandList command, GPUShader shader, uv3 dispatch,
                                                          u32 push_constants_size, const void *push_constants);

DEBUG_IMPORT void            gpu_command_timestamp(GPUCommandList command);
DEBUG_IMPORT void            gpu_command_wait_timeline(GPUCommandList command, GPUTimeline timeline, u64 value);

DEBUG_IMPORT void            gpu_command_begin_rendering(GPUCommandList command, GPUImage *restrict colour, GPUImage *restrict depth, GPUImage *restrict resolve);
DEBUG_IMPORT void            gpu_command_end_rendering(GPUCommandList command);
DEBUG_IMPORT void            gpu_command_draw(GPUCommandList command, GPUShader shader, GPUBuffer *model,
                                              u32 push_constants_size, const void *push_constants);
DEBUG_IMPORT void            gpu_command_scissor(GPUCommandList command, u32 width, u32 height, u32 x_offset, u32 y_offset);
DEBUG_IMPORT void            gpu_command_viewport(GPUCommandList command, f32 width, f32 height, f32 x_offset, f32 y_offset, f32 min_depth, f32 max_depth);

DEBUG_IMPORT void            gpu_command_copy_buffer(GPUCommandList command,
                                                     GPUBuffer *restrict destination, u64 destination_offset,
                                                     GPUBuffer *restrict source,      u64 source_offset,
                                                     u64 size);

// NOTE: returns array of valid timestamps. Calling thread may stall until results available.
DEBUG_IMPORT u64 *           gpu_read_timestamps(GPUTimeline timeline, u64 *count, Arena *arena);

/////////////////////////
// NOTE(rnp): advanced buffer manipulation

// IMPORTANT: there is no guarantee that the GPU can see writes through these
// these APIs unless you call gpu_buffer_make_visible with the memory range
// that was written
// NOTE(rnp): caller is responsible for passing a buffer that was created with
// the required access (read, write, or both).
DEBUG_IMPORT void *          gpu_buffer_host_pointer(GPUBuffer *);
// NOTE(rnp): returns a value to wait on from the Transfer timeline if it
// was used (a wait value is never 0). Any passed in semaphores are always
// signaled (possibly via a host signal operation).
DEBUG_IMPORT u64             gpu_buffer_make_visible(GPUBuffer *, u64 offset, u64 size,
                                                     GPUSemaphoreSignalInfo *signal_infos,
                                                     u64 signal_info_count);

#if BEAMFORMER_RENDERDOC_HOOKS
DEBUG_IMPORT void *       vk_renderdoc_instance_handle(void);

#define RENDERDOC_GET_API_FN(name) b32 name(u32 version, void **out_api)
typedef RENDERDOC_GET_API_FN(renderdoc_get_api_fn);

#define RENDERDOC_START_FRAME_CAPTURE_FN(name) void name(void *instance_handle, i64 window_handle)
typedef RENDERDOC_START_FRAME_CAPTURE_FN(renderdoc_start_frame_capture_fn);

#define RENDERDOC_END_FRAME_CAPTURE_FN(name) b32 name(void *instance_handle, i64 window_handle)
typedef RENDERDOC_END_FRAME_CAPTURE_FN(renderdoc_end_frame_capture_fn);

typedef alignas(16) u8 RenderDocAPI[216];
#define RENDERDOC_API_FN_ADDR(a, offset) (*(i64 *)((*a) + offset))
#define RENDERDOC_START_FRAME_CAPTURE(a) (renderdoc_start_frame_capture_fn *)RENDERDOC_API_FN_ADDR(a, 152)
#define RENDERDOC_END_FRAME_CAPTURE(a)   (renderdoc_end_frame_capture_fn *)  RENDERDOC_API_FN_ADDR(a, 168)

DEBUG_IMPORT renderdoc_start_frame_capture_fn *start_frame_capture;
DEBUG_IMPORT renderdoc_end_frame_capture_fn   *end_frame_capture;
#define start_renderdoc_capture() if (start_frame_capture) start_frame_capture(vk_renderdoc_instance_handle(), 0)
#define end_renderdoc_capture()   if (end_frame_capture)   end_frame_capture(vk_renderdoc_instance_handle(), 0)
#define renderdoc_attached(...)   (start_frame_capture != 0)

#else
#define start_renderdoc_capture(...)
#define end_renderdoc_capture(...)
#define renderdoc_attached(...) (0)
#endif

#include "util_os_ui.c"

///////////////////////////////
// NOTE: CUDA Library Bindings

#define cuda_supported() (cuda_init != cuda_init_stub)
#define CUDA_INIT_FN(name) void name(u32 *input_dims, u32 *decoded_dims)
typedef CUDA_INIT_FN(cuda_init_fn);
CUDA_INIT_FN(cuda_init_stub) {}

#define CUDA_REGISTER_BUFFERS_FN(name) void name(u32 *rf_data_ssbos, u32 rf_buffer_count, u32 raw_data_ssbo)
typedef CUDA_REGISTER_BUFFERS_FN(cuda_register_buffers_fn);
CUDA_REGISTER_BUFFERS_FN(cuda_register_buffers_stub) {}

#define CUDA_HILBERT_FN(name) void name(u32 input_buffer_idx, u32 output_buffer_idx)
typedef CUDA_HILBERT_FN(cuda_hilbert_fn);
CUDA_HILBERT_FN(cuda_hilbert_stub) {}

#define CUDA_SET_CHANNEL_MAPPING_FN(name) void name(i16 *channel_mapping)
typedef CUDA_SET_CHANNEL_MAPPING_FN(cuda_set_channel_mapping_fn);
CUDA_SET_CHANNEL_MAPPING_FN(cuda_set_channel_mapping_stub) {}

#define CUDALibraryProcedureList \
	X(hilbert,             "cuda_hilbert")             \
	X(init,                "init_cuda_configuration")  \
	X(register_buffers,    "register_cuda_buffers")    \
	X(set_channel_mapping, "cuda_set_channel_mapping")

#define X(name, ...) DEBUG_IMPORT cuda_## name ##_fn *cuda_## name;
CUDALibraryProcedureList
#undef X

/////////////////////////////////////
// NOTE: Core Beamformer Definitions

#include "beamformer_compute_stats.c"
#include "beamformer_shared_memory.c"

typedef struct {
	BeamformerFilterParameters parameters;
	f32                        time_delay;
	i32                        length;
	void                      *data;
} BeamformerFilter;

typedef struct {
	uv3 layout;
	uv3 dispatch;
	u32 compile_flags;
	b32 uses_heap;
	BeamformerDataKind input_data_kind;
	BeamformerDataKind output_data_kind;
	BeamformerShaderBakeParameters bake;
} BeamformerShaderDescriptor;

typedef struct {
	BeamformerShaderKind shaders[BeamformerMaxComputeShaderStages];
	u32                  shader_count;
} BeamformerComputePipeline;

typedef struct {
	// NOTE(rnp): stores the compute plan itself and any dynamic parameters
	Arena *arena;
	u64    arena_pop_point;

	BeamformerComputePipeline pipeline;

	GPUShader shaders[BeamformerMaxComputeShaderStages];

	u32 first_image_shader_index;
	u32 raw_channel_byte_stride;

	b32 dirty_plan;
	u32 dirty_programs;

	// NOTE(rnp): used to tell the UI that the parameters in this plan have been
	// overwritten by new data from the API. It is never read by the compute thread.
	b32 ui_cleared;

	// TODO(rnp): check what this size is doing (should it be u64 now?)
	u32 rf_size;
	b32 iq_pipeline;

	u64 ui_last_voxel_transform_expected_hash;
	m4  ui_voxel_transform;
	// NOTE(rnp): voxel transform passed in from work item
	m4  last_voxel_transform;

	GPUBuffer gpu_temp_arena;

	BeamformerComputeParameters compute_parameters;
	// TODO(rnp): better way of storing this. we need to be able to call compute_plan_commit
	// after the transient data is removed from the shared memory region and get the same
	// planned pipeline out
	BeamformerDynamicComputeParameters dynamic_parameters;

	BeamformerShaderDescriptor shader_descriptors[BeamformerMaxComputeShaderStages];
	u128 shader_hashes[BeamformerMaxComputeShaderStages];
} BeamformerComputePlan;

typedef struct {
	u64 upload_complete_values[BeamformerMaxRawDataFramesInFlight];
	u64 compute_complete_values[BeamformerMaxRawDataFramesInFlight];

	GPUBuffer    buffer;
	GPUSemaphore upload_semaphore;

	u64 active_rf_size;

	u64 timestamp;

	u64 insertion_index;
	u64 compute_index;
} BeamformerRFBuffer;

typedef struct {
	BeamformerComputeStatsTable table;
	f32 average_times[BeamformerShaderKind_Count];

	u64 last_rf_timer_count;
	f32 rf_time_delta_average;

	u32 latest_frame_index;
	u32 latest_rf_index;
} ComputeShaderStats;

/* TODO(rnp): maybe this also gets used for CPU timing info as well */
typedef enum {
	ComputeTimingInfoKind_ComputeFrameBegin,
	ComputeTimingInfoKind_ComputeFrameEnd,
	ComputeTimingInfoKind_Shader,
	ComputeTimingInfoKind_RF_Data,
} ComputeTimingInfoKind;

typedef struct {
	u64 timer_count;
	ComputeTimingInfoKind kind;
	union {
		struct {
			static_assert(BeamformerShaderKind_Count <= U16_MAX, "");
			u16 shader;
			u16 shader_slot;
		};
	};
} ComputeTimingInfo;

typedef struct {
	u32 write_index;
	u32 read_index;
	b32 compute_frame_active;

	u32                  in_flight_shader_count;
	BeamformerShaderKind in_flight_shader_ids[BeamformerMaxComputeShaderStages];

	ComputeTimingInfo buffer[4096];
} ComputeTimingTable;

typedef struct {
	BeamformerRFBuffer      *rf_buffer;
	BeamformerSharedMemory  *shared_memory;
	i64                      shared_memory_size;
	ComputeTimingTable      *compute_timing_table;
	i32                     *compute_worker_sync;
} BeamformerUploadThreadContext;

typedef struct {
	u64 gpu_pointer;
	u64 timeline_valid_value;

	/* NOTE: for use when displaying either prebeamformed frames or on the current frame
	 * when we intend to recompute on the next frame */
	m4  voxel_transform;

	iv3 points;

	u32                       id;
	f32                       focus_depth;
	f32                       steering_angle;
	f32                       origin_offset;
	u16                       compound_count;
	u16                       readi_group;
	u8                        transmit_receive_orientation;
	BeamformerDataKind        data_kind:8;
	BeamformerAcquisitionKind acquisition_kind:16;
	BeamformerContrastMode    contrast_mode:8;
	BeamformerViewPlaneTag    view_plane_tag:8;

	u16                       compute_plan_index;

	static_assert(BeamformerContrastMode_Count      <= U8_MAX,  "");
	static_assert(BeamformerViewPlaneTag_Count      <= U8_MAX,  "");
	static_assert(BeamformerDataKind_Count          <= U8_MAX,  "");
	static_assert(BeamformerAcquisitionKind_Count   <= U16_MAX, "");
	static_assert(BeamformerParameterRegistersCount <= U16_MAX, "");
	static_assert(BeamformerMaxAcquisitionCount     <= U16_MAX, "");
} BeamformerFrame;

/* NOTE(rnp): backing storage for beamformed frames. The amount of backlog frames
 * is dependant on the currently requested output size. */
typedef struct {
	GPUBuffer   buffer[1];

	u64         next_offset;
	u64         counter;

	BeamformerFrame frames[BeamformerMaxBacklogFrames];
} BeamformerFrameBacklog;

typedef struct {
	BeamformerRFBuffer rf_buffer;

	// NOTE(rnp): used to ping pong data between compute stages.
	#define PING_PONG_BUFFER_SLOTS 2
	GPUBuffer ping_pong_buffer;
	OSHandle  ping_pong_export_handle;
	u32       ping_pong_input_index;

	BeamformerComputePlan *compute_plans[BeamformerParameterRegistersCount];
	u64 active_compute_plans_bitset[DivRoundUp(BeamformerParameterRegistersCount, 64)];

	BeamformerFrameBacklog backlog;
} BeamformerComputeContext;

typedef struct {
	Arena    *arena;
	iptr      user_context;
	i32       sync_variable;
	b32       awake;
	OSThread  handle;
} GLWorkerThreadContext;

typedef struct {
	str8                 name;
	BeamformerRegisters *registers;
} BeamformerCommand;

typedef struct BeamformerRegistersNode BeamformerRegistersNode;
struct BeamformerRegistersNode {
	BeamformerRegistersNode *next;
	BeamformerRegisters      v;
};

typedef struct BeamformerCommandNode BeamformerCommandNode;
struct BeamformerCommandNode {
	BeamformerCommandNode *next;
	BeamformerCommandNode *prev;
	BeamformerCommand      command;
};

typedef struct {
	BeamformerCommandNode *first;
	BeamformerCommandNode *last;
	u64                    count;
} BeamformerCommandList;

typedef enum {
	BeamformerState_Uninitialized = 0,
	BeamformerState_Running,
	BeamformerState_ShouldClose,
	BeamformerState_Terminated,
} BeamformerState;

typedef enum {
	RulerState_None,
	RulerState_Start,
	RulerState_Hold,
	RulerState_Count,
} RulerState;

typedef struct {
	v3 start;
	v3 end;
	RulerState state;
} Ruler;

typedef struct {
	f32 t;
	f32 scale;
} BeamformerUIBlinker;

#define BEAMFORMER_FRAME_VIEW_KIND_LIST \
	X(Latest,   "Latest")     \
	X(3DXPlane, "3D X-Plane") \
	X(Copy,     "Copy")       \

typedef enum {
	#define X(kind, ...) BeamformerFrameViewKind_##kind,
	BEAMFORMER_FRAME_VIEW_KIND_LIST
	#undef X
	BeamformerFrameViewKind_Count,
} BeamformerFrameViewKind;

typedef struct BeamformerFrameView BeamformerFrameView;
struct BeamformerFrameView {
	BeamformerFrameViewKind kind;
	b32 dirty;

	// NOTE(rnp): for FrameViewKindCopy
	GPUBuffer copy_buffer;

	GPUImage colour_image;
	// NOTE(rnp): temporary, on w32 we must hold onto this when importing vulkan data to OpenGL
	OSHandle export_handle;
	u32      memory_object;
	u32      texture;

	b32 log_scale;
	f32 threshold;
	f32 dynamic_range;
	f32 gamma;

	union {
		/* BeamformerFrameViewKind_Latest/BeamformerFrameViewKind_Copy */
		struct {
			b32   scale_bar_active[2];
			Ruler ruler;
			BeamformerViewPlaneTag view_plane;
			BeamformerFrame frame;
		};

		/* BeamformerFrameViewKind_3DXPlane */
		struct {
			f32 hot_t[BeamformerViewPlaneTag_Count];
			//b32 plane_active[BeamformerViewPlaneTag_Count];
			b32 plane_active[BeamformerViewPlaneTag_Count - 2];
			i32 plane_drag_index;
			f32 rotation;
			b32 demo;
			v3  hit_start_point;
			v3  hit_test_point;
		};
	};

	BeamformerFrameView *prev, *next;
};

typedef struct BeamformerUIPanel BeamformerUIPanel;
struct BeamformerUIPanel {
	BeamformerUIPanel *parent;
	BeamformerUIPanel *last_child;
	BeamformerUIPanel *first_child;
	BeamformerUIPanel *previous_sibling;
	BeamformerUIPanel *next_sibling;

	u64 child_count;

	BeamformerPanelKind kind;
	union {
		BeamformerFrameView *frame_view;

		BeamformerUIPanel *tab_focus;

		BeamformerUIBlinker compute_stats_broken_shader_blinker;
		BeamformerUIBlinker live_imaging_save_button_blinker;

		struct {
			static_assert((BeamformerParameterRegistersCount - 1) <= U8_MAX, "");
			u8 compute_plan_index;
			b8 expand_emission;
			b8 expand_coordinate[2];
		} parameter_listing;

		struct {
			Axis2 axis;
			f32   fraction;
		} split;
	} u;
};

// NOTE(rnp): data which only exists in the UI code but needs be
// consistent across all Panels which access the same compute plan
typedef struct {
	f32 beamform_plane;
} BeamformerComputePlanUIData;

typedef struct {
	BeamformerState state;

	iv2 window_size;

	Arena *arena;
	Arena *ui_arena;
	void  *ui;

	u64    frame_timestamp;
	u64    frame_index;
	Arena *frame_arenas[2];

	BeamformerUIPanel *auto_live_control_panel;
	u64                live_imaging_active_frame;
	b32                live_imaging_active;

	BeamformerRegistersNode  base_registers;
	BeamformerRegistersNode *registers;

	BeamformerCommandList command_queues[2];

	Stream error_stream;

	BeamformerSharedMemory *shared_memory;
	i64                     shared_memory_size;

	BeamformerFrame *latest_frame;

	// TODO(rnp): track elsewhere
	b32 render_shader_updated;

	/* NOTE: this will only be used when we are averaging */
	u32             averaged_frame_index;
	BeamformerFrame averaged_frames[2];

	GLWorkerThreadContext  upload_worker;
	GLWorkerThreadContext  compute_worker;

	BeamformerComputeContext compute_context;

	ComputeShaderStats compute_shader_stats[1];
	ComputeTimingTable compute_timing_table[1];

	BeamformWorkQueue  beamform_work_queue[1];

	// TODO(rnp): this should go to the UI eventually
	OSWindow main_window;
} BeamformerCtx;

typedef enum {
	BeamformerFileReloadKind_ComputeShader,
	BeamformerFileReloadKind_RenderShader,
} BeamformerFileReloadKind;

typedef struct {
	BeamformerShaderKind  kind;
	GPUShader            *shader;
} BeamformerShaderReloadData;

typedef struct {
	BeamformerShaderKind shader;
	GPUShaderKind        shader_kind;

	// NOTE(rnp): based on BakeShaders compile time value
	str8                 filename_or_data;

	BeamformerShaderDescriptor *shader_descriptor;

	u64 gpu_heap_pointer;
	uv3 layout;
} BeamformerShaderReloadInfo;

typedef struct {
	BeamformerFileReloadKind kind;
	union {
		BeamformerShaderReloadData shader_reload;
	};
} BeamformerFileReloadContext;

#define BEAMFORMER_COMPLETE_COMPUTE_FN(name) void name(BeamformerCtx *ctx, Arena *arena)
typedef BEAMFORMER_COMPLETE_COMPUTE_FN(beamformer_complete_compute_fn);

#define BEAMFORMER_RF_UPLOAD_FN(name) void name(BeamformerUploadThreadContext *ctx)
typedef BEAMFORMER_RF_UPLOAD_FN(beamformer_rf_upload_fn);

#define BEAMFORMER_DEBUG_UI_DEINIT_FN(name) void name(BeamformerCtx *ctx)
typedef BEAMFORMER_DEBUG_UI_DEINIT_FN(beamformer_debug_ui_deinit_fn);

#endif /* BEAMFORMER_INTERNAL_H */
