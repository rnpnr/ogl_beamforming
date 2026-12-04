/* See LICENSE for license details. */
#define BEAMFORMER_SHARED_MEMORY_VERSION (39UL)

#define BEAMFORMER_SHARED_MEMORY_TRANSIENT_PAGE_SIZE KB(32)
#define BEAMFORMER_SHARED_MEMORY_PARAMETER_PAGE_SIZE KB(1)

#define BEAMFORMER_RF_ALIGN 256

#define BEAMFORMER_HANDLE(kind) typedef struct {uint64_t v;} kind;

BEAMFORMER_HANDLE(BeamformerSharedMemoryAllocationHandle);

// IMPORTANT(rnp): parameter register access is done across processes. to keep
// access consistent the only member that is reliable in both processes is
// transient_handle. The only valid access is:
//   value = atomic_swap_u64(&transient_handle.v, other_value)
// if value is non-zero caller is responsible for releasing it.
typedef struct {
	u32 first_page;
	u32 page_count;

	b16 release_requested;
	b16 multi_orientation;
	u32 row_channel_count;

	BeamformerDataDescriptor data_description;

	// NOTE(rnp): core determines GPU parameter set needs uploading based presence of
	// this handle. Accesses to this field must use always use atomic_swap. If the
	// reader gets a non-zero handle they are responsible for releasing it.
	BeamformerSharedMemoryAllocationHandle transient_handle;
} BeamformerParameterRegister;

typedef struct {
	u16 *channel_mapping;
	u64 *row_receive_bitset;
	u64  size;
} BeamformerParameterRegisterData;

typedef enum {
	BeamformerSharedMemoryHandleKind_Nil,
	BeamformerSharedMemoryHandleKind_Memory,
	BeamformerSharedMemoryHandleKind_Count,
} BeamformerSharedMemoryHandleKind;

typedef struct {
	u32 page_count;
	u32 prev_page;
	u32 next_page;
} BeamformerFreePageRun;

typedef struct {
	u64 size;
	u32 align;
	u32 page_count;
} BeamformerMemoryAllocation;

// NOTE(rnp): to facilitate use in shared memory the base address for
// memory managed by allocator is stored out of band.
typedef struct {
	u32 first_free_page;
	u32 page_count;
	u64 offset;
	u64 lock;
} BeamformerPageAllocatorContext;

typedef enum {
	BeamformerWorkKind_ClearRegister,
	BeamformerWorkKind_Compute,
	BeamformerWorkKind_WaitThenCompute,
	BeamformerWorkKind_ExportBuffer,
} BeamformerWorkKind;

typedef enum {
	BeamformerExportKind_BeamformedData,
	BeamformerExportKind_Stats,
} BeamformerExportKind;

typedef struct {
	BeamformerExportKind kind;
	u32 count; /* Number of frames to export */
	BeamformerSharedMemoryAllocationHandle memory;
} BeamformerExportContext;

#define BEAMFORMER_SHARED_MEMORY_LOCKS \
	X(UploadRF)        \
	X(ExportSync)      \
	X(DispatchCompute)

#define X(name) BeamformerSharedMemoryLockKind_##name,
typedef enum {BEAMFORMER_SHARED_MEMORY_LOCKS BeamformerSharedMemoryLockKind_Count} BeamformerSharedMemoryLockKind;
#undef X

typedef struct {
	BeamformerPushParameters parameters;
	u32                      parameter_register_index;
} BeamformerComputeWorkContext;

/* NOTE: discriminated union based on type */
typedef struct {
	BeamformerWorkKind kind;
	BeamformerSharedMemoryLockKind lock;
	union {
		u32                          clear_register_index;
		BeamformerComputeWorkContext compute_context;
		BeamformerExportContext      export_context;
		BeamformerShaderKind         reload_shader;
	};
} BeamformWork;

typedef struct {
	union {
		u64 queue;
		struct {u32 widx, ridx;};
	};
	BeamformWork work_items[1 << 6];
} BeamformWorkQueue;

typedef struct {
	u32 version;

	/* NOTE(rnp): causes future library calls to fail.
	 * see note in beamformer_invalidate_shared_memory() */
	b32 invalid;

	/* NOTE(rnp): not used for locking on w32 but we can use these to peek at the status of
	 * the lock without leaving userspace. */
	i32 locks[BeamformerSharedMemoryLockKind_Count];

	/* NOTE(rnp): this feels dirty but facilitates low latency communication to the
	 * upload thread with using atomic swap. */
	BeamformerSharedMemoryAllocationHandle rf_handle;

	// NOTE(rnp): currently this cannot be directly user readable. its interpretation
	// requires beamformer implementation details
	u64 beamformed_frame_buffer_size;

	struct {
		u64 max_rf_data_size;
		b8  cuda;
		b8  hilbert;
	} capabilities;

	BeamformerLiveImagingParameters live_imaging_parameters;
	BeamformerLiveImagingDirtyFlags live_imaging_dirty_flags;

	BeamformerPageAllocatorContext transient;

	// NOTE(rnp): persistent storage is allocated in reverse to
	// avoid extra fragmentation. When the persistent area claims
	// pages it does so from the end of the transient area. The
	// free page list is still navigated in the forward direction.
	BeamformerPageAllocatorContext persistent;

	u64 parameter_registers_used_masks[DivRoundUp(BeamformerParameterRegistersCount, 64)];
	BeamformerParameterRegister parameter_registers[BeamformerParameterRegistersCount];

	BeamformWorkQueue external_work_queue;
} BeamformerSharedMemory;

function BeamformWork *
beamform_work_queue_pop(BeamformWorkQueue *q)
{
	BeamformWork *result = 0;

	static_assert(IsPowerOfTwo(countof(q->work_items)), "queue capacity must be a power of 2");
	u64 val  = atomic_load_u64(&q->queue);
	u64 mask = countof(q->work_items) - 1;
	u64 widx = val       & mask;
	u64 ridx = val >> 32 & mask;

	if (ridx != widx)
		result = q->work_items + ridx;

	return result;
}

function void
beamform_work_queue_pop_commit(BeamformWorkQueue *q)
{
	atomic_add_u64(&q->queue, 0x100000000ULL);
}

function BeamformWork *
beamform_work_queue_push(BeamformWorkQueue *q)
{
	BeamformWork *result = 0;

	static_assert(IsPowerOfTwo(countof(q->work_items)), "queue capacity must be a power of 2");
	u64 val  = atomic_load_u64(&q->queue);
	u64 mask = countof(q->work_items) - 1;
	u64 widx = val        & mask;
	u64 ridx = val >> 32  & mask;
	u64 next = (widx + 1) & mask;

	if (val & 0x80000000)
		atomic_and_u64(&q->queue, ~0x80000000);

	if (next != ridx) {
		result = q->work_items + widx;
		zero_struct(result);
	}

	return result;
}

function void
beamform_work_queue_push_commit(BeamformWorkQueue *q)
{
	atomic_add_u64(&q->queue, 1);
}

#if OS_WINDOWS
// NOTE(rnp): junk needed on w32 to watch a value across processes while yielding
// control back to the kernel. There are user level CPU instructions that allow
// this so why w32 can't do it in kernel mode sounds like shitty design to me.
DEBUG_IMPORT OSW32Semaphore os_w32_shared_memory_semaphores[countof(((BeamformerSharedMemory *)0)->locks)];
#endif

function b32
beamformer_shared_memory_take_lock(BeamformerSharedMemory *sm, i32 lock, u32 timeout_ms)
{
#if OS_WINDOWS
	b32 result = os_w32_semaphore_wait(os_w32_shared_memory_semaphores[lock], timeout_ms);
	if (result) atomic_store_u32(sm->locks + lock, 1);
#else
	b32 result = take_lock(sm->locks + lock, timeout_ms);
#endif
	return result;
}

function void
beamformer_shared_memory_release_lock(BeamformerSharedMemory *sm, i32 lock)
{
	release_lock(sm->locks + lock);
#if OS_WINDOWS
	os_w32_semaphore_release(os_w32_shared_memory_semaphores[lock], 1);
#endif
}

function void
post_sync_barrier(BeamformerSharedMemory *sm, BeamformerSharedMemoryLockKind lock)
{
	/* NOTE(rnp): debug: here it is not a bug to release the lock if it
	 * isn't held but elswhere it is */
	DEBUG_DECL(if (sm->locks[lock])) {
		beamformer_shared_memory_release_lock(sm, lock);
	}
}

function BeamformerSharedMemoryHandleKind
beamformer_shared_memory_handle_kind(u64 handle)
{
	BeamformerSharedMemoryHandleKind result = (BeamformerSharedMemoryHandleKind)(handle >> 48ull);
	return result;
}

function u64
beamformer_shared_memory_handle_payload(u64 handle)
{
	u64 result = handle & 0x0000ffffffffffffull;
	return result;
}

function b32
beamformer_parameter_register_dirty(BeamformerSharedMemory *sm, u32 register_index)
{
	BeamformerParameterRegister *set_meta = sm->parameter_registers + register_index;
	b32 result = set_meta && set_meta->transient_handle.v != 0;
	return result;
}

function void *
beamformer_shared_memory_allocation_pointer(BeamformerSharedMemory *sm, BeamformerSharedMemoryAllocationHandle handle)
{
	assert(beamformer_shared_memory_handle_kind(handle.v) == BeamformerSharedMemoryHandleKind_Memory);
	u64 page = beamformer_shared_memory_handle_payload(handle.v);
	u8 *base = (u8 *)sm + sm->transient.offset;
	BeamformerMemoryAllocation *ma = (void *)(base + page * BEAMFORMER_SHARED_MEMORY_TRANSIENT_PAGE_SIZE);
	void *result = (void *)AlignUpPowerOfTwo((u64)(ma + 1), (u64)ma->align);
	return result;
}

function u64
beamformer_shared_memory_allocation_size(BeamformerSharedMemory *sm, BeamformerSharedMemoryAllocationHandle handle)
{
	assert(beamformer_shared_memory_handle_kind(handle.v) == BeamformerSharedMemoryHandleKind_Memory);
	u64 page = beamformer_shared_memory_handle_payload(handle.v);

	u8 *base = (u8 *)sm + sm->transient.offset;
	BeamformerMemoryAllocation *ma = (void *)(base + page * BEAMFORMER_SHARED_MEMORY_TRANSIENT_PAGE_SIZE);
	u64 result = ma->size;
	return result;
}

function u32
beamformer_shared_memory_release_pages(u8 *base, u32 first_free_page, u32 page, u32 count, u32 page_size)
{
	BeamformerFreePageRun *to_free = (void *)(base + page_size * page);
	zero_struct(to_free);
	to_free->page_count = count;

	u32 result = page;
	if (first_free_page == -1u) {
		to_free->next_page = page;
		to_free->prev_page = page;
	} else {
		u32 pr_page = first_free_page;
		BeamformerFreePageRun *pr = (void *)(base + page_size * pr_page);
		while (pr->next_page != first_free_page && pr->next_page < page) {
			pr_page = pr->next_page;
			pr = (void *)(base + page_size * pr_page);
		}

		u32 next_page = pr->next_page;
		BeamformerFreePageRun *next = (void *)(base + page_size * next_page);
		if (pr_page + pr->page_count == page) {
			// NOTE(rnp): merge with previous run
			pr->page_count += count;
			if (pr_page + pr->page_count == next_page) {
				// NOTE(rnp): merge with next run
				pr->page_count += next->page_count;
				pr->next_page = next->next_page;
				BeamformerFreePageRun *next_next = (void *)(base + page_size * next->next_page);
				next_next->prev_page = pr_page;
			}
			result = first_free_page;
		} else if (page + count == pr_page) {
			// NOTE(rnp): merge with next run
			to_free->page_count += pr->page_count;
			to_free->next_page = pr->next_page;
			to_free->prev_page = pr->prev_page;

			next->prev_page = page;

			// NOTE(rnp): if run was only free run then to_free becomes only run
			if (next_page == pr_page)
				to_free->next_page = to_free->prev_page = page;

			if (next_page != first_free_page)
				result = first_free_page;
		} else {
			// NOTE(rnp): insert new run
			to_free->next_page = next_page;
			to_free->prev_page = pr_page;
			pr->next_page = next->prev_page = page;

			if (page >= first_free_page)
				result = first_free_page;
		}
	}
	return result;
}

function void
beamformer_shared_memory_allocation_release(BeamformerSharedMemory *sm, BeamformerSharedMemoryAllocationHandle handle)
{
	assert(beamformer_shared_memory_handle_kind(handle.v) == BeamformerSharedMemoryHandleKind_Memory);

	for (;;) {
		u64 expected = 0;
		if (atomic_cas_u64(&sm->transient.lock, &expected, 1))
			break;
		cpu_yield();
	}

	u64 page = beamformer_shared_memory_handle_payload(handle.v);
	u8 *base = (u8 *)sm + sm->transient.offset;
	BeamformerMemoryAllocation *ma = (void *)(base + page * BEAMFORMER_SHARED_MEMORY_TRANSIENT_PAGE_SIZE);
	u32 next_free = beamformer_shared_memory_release_pages(base, sm->transient.first_free_page,
	                                                       page, ma->page_count,
	                                                       BEAMFORMER_SHARED_MEMORY_TRANSIENT_PAGE_SIZE);
	sm->transient.first_free_page = next_free;

	store_fence();
	atomic_store_u64(&sm->transient.lock, 0);
}

function BeamformerDataDescriptor
beamformer_data_descriptor_for_compute_parameters(BeamformerComputeParameters *cp)
{
	static_assert(offsetof(BeamformerComputeParameters, emission_parameters) == 0 &&
	              offsetof(BeamformerParameterSet, emission_parameters) == 0, "go fix callers");

	BeamformerDataDescriptor result = {0};
	result.layout        = BeamformerDataLayout_ChannelEventSample;
	result.kind          = cp->data_kind;
	result.contrast_mode = cp->contrast_mode;
	result.dimensions.E[BeamformerRFDimension_Channels] = cp->data_channel_count;
	result.dimensions.E[BeamformerRFDimension_Events]   = cp->receive_event_count;
	result.dimensions.E[BeamformerRFDimension_Samples]  = cp->sample_count;
	return result;
}

function BeamformerRCAOrientation
beamformer_receive_orientation(u8 transmit_receive_orientation)
{
	BeamformerRCAOrientation result = (BeamformerRCAOrientation)(transmit_receive_orientation & 0x0Fu);
	return result;
}
