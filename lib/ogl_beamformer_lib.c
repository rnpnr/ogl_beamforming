/* See LICENSE for license details. */

// TODO(rnp): lib updates and beamformer usage notes
// VLS/TPW:
// - need to sort based on receive orientation on data intern
//   - AcquisitionCount[orientation]
//   - orientation passed in through push constants
//   - need to calculate channel offset push constant:
//     channel_offset - (channel_offset >= ChannelCount[0] ? ChannelCount[0] : 0);
//   - orientation push const set based on (channel_offset < ChannelCount[0])
//   - sum of acquisition count in each orientation is still a fixed count
// [ ]: store row_column_bitset properly
// [ ]: store row_channel_count in register
// [ ]: fix a1s2 with event repacking
// [ ]: DAS needs to have both row, column event counts for MultiOrientation
// [ ]: DAS MultiOrientation channel_offset push constant needs to get
//      reset when loop reaches column channels

#define BEAMFORMER_IMPORT static

#ifndef BASE_PLATFORM_H
#define BASE_PLATFORM_NO_MAIN 1
#define BASE_EXPORT static
#endif

#include "../util.h"

#include "../generated/beamformer.c"
#include "ogl_beamformer_lib_base.h"

#if OS_LINUX
#include "../base_linux.c"
#elif OS_WINDOWS
#include "../base_win32.c"

W32(iptr) OpenFileMappingA(u32, b32, c8 *);

#else
#error Unsupported Platform
#endif

#include "../beamformer_compute_stats.c"
#include "../beamformer_shared_memory.c"

global struct {
	BeamformerSharedMemory *bp;
	b32                     new_rf;
	i32                     timeout_ms;
	BeamformerLibErrorKind  last_error;
} g_beamformer_library_context;

#if OS_LINUX

function str8
os_open_shared_memory_area(char *name)
{
	str8 result = {0};
	i32 fd = shm_open(name, O_RDWR, S_IRUSR|S_IWUSR);
	if (fd > 0) {
		struct stat sb;
		if (fstat(fd, &sb) != -1) {
			void *new = mmap(0, sb.st_size, PROT_READ|PROT_WRITE, MAP_SHARED, fd, 0);
			if (new != MAP_FAILED) {
				result.data   = new;
				result.length = sb.st_size;
			}
		}
		close(fd);
	}
	return result;
}

function void
os_close_shared_memory_area(void *memory, i64 size)
{
	munmap(memory, size);
}

#elif OS_WINDOWS

W32(u64) VirtualQuery(void *base_address, void *memory_basic_info, u64 memory_basic_info_size);
W32(b32) UnmapViewOfFile(void *);

function b32
os_reserve_region_locks(void)
{
	u8 buffer[1024];
	Stream sb = {.data = buffer, .cap = countof(buffer)};
	stream_append_str8(&sb, str8(OS_SHARED_MEMORY_NAME "_lock_"));

	i32 start_index    = sb.widx;
	u32 reserved_count = 0;
	for EachElement(os_w32_shared_memory_semaphores, it) {
		stream_reset(&sb, start_index);
		stream_append_u64(&sb, it);
		stream_append_byte(&sb, 0);
		os_w32_shared_memory_semaphores[it] = os_w32_create_semaphore((c8 *)sb.data, 1, 1);
		if InvalidHandle(os_w32_shared_memory_semaphores[it])
			break;
		reserved_count++;
	}

	b32 result = reserved_count == countof(os_w32_shared_memory_semaphores);
	if (!result) {
		for (u32 i = 0; i < reserved_count; i++)
			CloseHandle(os_w32_shared_memory_semaphores[i].value[0]);
	}

	return result;
}

function str8
os_open_shared_memory_area(char *name)
{
	struct alignas(16) {
		void *BaseAddress;
		void *AllocationBase;
		u32   AllocationProtect;
		u32   __alignment1;
		u64   RegionSize;
		u32   State;
		u32   Protect;
		u32   Type;
		u32   __alignment2;
	} memory_basic_info;

	str8 result = {0};
	iptr h = OpenFileMappingA(FILE_MAP_ALL_ACCESS, 0, name);
	if (h != INVALID_FILE) {
		// NOTE(rnp): a size of 0 maps the whole region, we can determine its size after
		void *new = MapViewOfFile(h, FILE_MAP_ALL_ACCESS, 0, 0, 0);
		if (new &&
		    VirtualQuery(new, &memory_basic_info, sizeof(memory_basic_info)) == sizeof(memory_basic_info) &&
		    os_reserve_region_locks())
		{
			result.data   = new;
			result.length = (i64)memory_basic_info.RegionSize;
		}

		if (new && !result.data)
			UnmapViewOfFile(new);

		CloseHandle(h);
	}
	return result;
}

function void
os_close_shared_memory_area(void *memory, i64 size)
{
	UnmapViewOfFile(memory);
}

#endif

#define lib_error_check(c, e) lib_error_check_(c, BeamformerLibErrorKind_##e)
function b32
lib_error_check_(b32 condition, BeamformerLibErrorKind error_kind)
{
	b32 result = condition;
	if (!result) g_beamformer_library_context.last_error = error_kind;
	assert(result);
	return result;
}

function b32
check_shared_memory(void)
{
	b32 result = g_beamformer_library_context.bp != 0;
	if unlikely(!g_beamformer_library_context.bp) {
		str8 shared_memory = os_open_shared_memory_area(OS_SHARED_MEMORY_NAME);
		if (lib_error_check(shared_memory.data != 0, SharedMemory)) {
			BeamformerSharedMemory *bp = (BeamformerSharedMemory *)shared_memory.data;
			result = lib_error_check(bp->version == BEAMFORMER_SHARED_MEMORY_VERSION, VersionMismatch);
			if (result) {
				g_beamformer_library_context.bp = bp;
			} else {
				os_close_shared_memory_area(shared_memory.data, shared_memory.length);
			}
		}
	}

	if likely(g_beamformer_library_context.bp)
		result = lib_error_check(likely(!g_beamformer_library_context.bp->invalid), InvalidAccess);
	return result;
}

function BeamformWork *
try_push_work_queue(void)
{
	BeamformWork *result = beamform_work_queue_push(&g_beamformer_library_context.bp->external_work_queue);
	lib_error_check(result != 0, WorkQueueFull);
	return result;
}

function b32
lib_try_lock(i32 lock, i32 timeout_ms)
{
	b32 result = beamformer_shared_memory_take_lock(g_beamformer_library_context.bp, lock, (u32)timeout_ms);
	lib_error_check(result, SyncVariable);
	return result;
}

function void
lib_release_lock(i32 lock)
{
	beamformer_shared_memory_release_lock(g_beamformer_library_context.bp, lock);
}

BEAMFORMER_LIB_EXPORT u32
beamformer_get_api_version(void)
{
	return BEAMFORMER_SHARED_MEMORY_VERSION;
}

BEAMFORMER_LIB_EXPORT const char *
beamformer_error_string(BeamformerLibErrorKind kind)
{
	#define X(type, num, string) string,
	local_persist const char *error_string_table[] = {BEAMFORMER_LIB_ERRORS "invalid error kind"};
	#undef X
	return error_string_table[Min(kind, countof(error_string_table) - 1)];
}

BEAMFORMER_LIB_EXPORT BeamformerLibErrorKind
beamformer_get_last_error(void)
{
	return g_beamformer_library_context.last_error;
}

BEAMFORMER_LIB_EXPORT const char *
beamformer_get_last_error_string(void)
{
	return beamformer_error_string(beamformer_get_last_error());
}

function u64
beamformer_shared_memory_make_handle(BeamformerSharedMemoryHandleKind kind, u64 payload)
{
	static_assert(BeamformerSharedMemoryHandleKind_Count <= U16_MAX, "");
	u64 result = ((u64)kind << 48ul) | (payload & 0x0000fffffffffffful);
	return result;
}

function BeamformerFreePageRun *
beamformer_page_allocator_find_free_page_run(BeamformerPageAllocatorContext *ctx, void *memory,
                                             u32 page_size, u32 page_count, b32 reverse)
{
	BeamformerFreePageRun *result = 0;

	u8 *base = (u8 *)memory + ctx->offset;
	u32 page_run_page = ctx->first_free_page;

	BeamformerFreePageRun *pr = page_run_page != -1u ? (void *)(base + page_run_page * page_size) : 0;
	if (reverse) {
		if (pr) pr = (void *)(base + pr->prev_page * page_size);
		while (pr && pr->prev_page != page_run_page) {
			if (pr->page_count >= page_count)
				break;
			pr = (void *)(base + pr->prev_page * page_size);
		}
	} else {
		while (pr && pr->next_page != page_run_page) {
			if (pr->page_count >= page_count)
				break;
			pr = (void *)(base + pr->next_page * page_size);
		}
	}

	if (pr && pr->page_count >= page_count)
		result = pr;

	return result;
}

function BeamformerMemoryAllocation *
beamformer_page_allocate(BeamformerPageAllocatorContext *ctx, void *memory, u32 page_size,
                         b32 reverse, ArenaAllocateInfo info)
{
	for (;;) {
		u64 expected = 0;
		if (atomic_cas_u64(&ctx->lock, &expected, 1))
			break;
		cpu_yield();
	}

	u64 needed_size = AlignUpPowerOfTwo(info.size * info.count + sizeof(BeamformerMemoryAllocation), info.align);
	u32 page_count  = DivRoundUp(needed_size, page_size);

	u8 *base = (u8 *)memory + ctx->offset;
	BeamformerMemoryAllocation *result = 0;

	BeamformerFreePageRun *pr = beamformer_page_allocator_find_free_page_run(ctx, memory, page_size, page_count, reverse);
	if (pr) {
		u32 pr_page = (u32)((u8 *)pr - base) / page_size;
		u32 remaining_count = pr->page_count - page_count;

		if (reverse) {
			result = (void *)((u8 *)pr + remaining_count * page_size);
			if (remaining_count)
				pr->page_count = remaining_count;
		} else {
			result = (void *)pr;
			if (remaining_count) {
				u32 new_free_page = pr_page + page_count;

				BeamformerFreePageRun *next = (void *)(base + new_free_page * page_size);
				next->page_count = remaining_count;

				if (pr->next_page == pr_page) {
					next->prev_page = new_free_page;
					next->next_page = new_free_page;
				} else {
					BeamformerFreePageRun *prev = (void *)(base + pr->prev_page * page_size);
					BeamformerFreePageRun *nn   = (void *)(base + pr->next_page * page_size);

					next->prev_page = pr->prev_page;
					next->next_page = pr->next_page;
					prev->next_page = new_free_page;
					nn->prev_page   = new_free_page;
				}

				if (ctx->first_free_page == pr_page)
					ctx->first_free_page = new_free_page;
			}
		}

		if (!remaining_count) {
			if (pr->next_page == pr_page) {
				ctx->first_free_page = -1u;
			} else {
				BeamformerFreePageRun *next = (void *)(base + pr->next_page * page_size);
				BeamformerFreePageRun *prev = (void *)(base + pr->prev_page * page_size);

				next->prev_page = pr->prev_page;
				prev->next_page = pr->next_page;

				if (ctx->first_free_page == pr_page)
					ctx->first_free_page = pr->next_page;
			}
		}

		zero_struct(result);
		result->size       = info.size * info.count;
		result->align      = info.align;
		result->page_count = page_count;
	}

	store_fence();
	atomic_store_u64(&ctx->lock, 0);

	return result;
}

function u32
beamformer_shared_memory_persistent_alloc(BeamformerSharedMemory *sm, u64 bytes)
{
	const u32 page_size = BEAMFORMER_SHARED_MEMORY_PARAMETER_PAGE_SIZE;

	ArenaAllocateInfo info = {.align = 1, .count = 1, .size = bytes};
	BeamformerMemoryAllocation *ma = beamformer_page_allocate(&sm->persistent, sm, page_size, 1, info);
	if unlikely(!ma) {
		ma = beamformer_page_allocate(&sm->transient, sm, BEAMFORMER_SHARED_MEMORY_TRANSIENT_PAGE_SIZE, 1, info);
		if (ma) {
			u32 page_count = ma->page_count * BEAMFORMER_SHARED_MEMORY_TRANSIENT_PAGE_SIZE
			                                / BEAMFORMER_SHARED_MEMORY_PARAMETER_PAGE_SIZE;

			BeamformerFreePageRun *new_pr = (void *)ma;
			zero_struct(new_pr);
			new_pr->page_count = page_count;

			if (sm->persistent.first_free_page != -1u) {
				BeamformerFreePageRun *pr   = (void *)((u8 *)sm + sm->persistent.offset + sm->persistent.first_free_page * page_size);
				BeamformerFreePageRun *next = (void *)((u8 *)sm + sm->persistent.offset + pr->next_page * page_size);
				BeamformerFreePageRun *prev = (void *)((u8 *)sm + sm->persistent.offset + pr->prev_page * page_size);

				new_pr->prev_page = pr->prev_page;
				new_pr->next_page = pr->next_page;
				next->prev_page = 0;
				prev->next_page = 0;

				if (sm->persistent.first_free_page == 0)
					new_pr->page_count += pr->page_count;
			}
			sm->persistent.offset = (u64)((u8 *)new_pr - (u8 *)sm);
			sm->persistent.first_free_page  = 0;
			sm->persistent.page_count      += page_count;
		}
		ma = beamformer_page_allocate(&sm->persistent, sm, page_size, 1, info);
	}

	u32 result = -1u;
	if (ma) {
		u8 *end = (u8 *)sm + sm->persistent.offset + sm->persistent.page_count * page_size;
		result = (end - (u8 *)ma) / page_size - 1;
	}
	return result;
}

function b32
beamformer_lib_validate_data_descriptor(BeamformerDataDescriptor dd)
{
	if (!lib_error_check(Between(dd.kind, 0, BeamformerDataKind_Count - 1), InvalidDataKind))
		return 0;

	if (!lib_error_check(Between(dd.contrast_mode, 0, BeamformerContrastMode_Count - 1), InvalidContrastMode))
		return 0;

	return 1;
}

function b32
beamformer_parameter_set_validate(BeamformerParameterSet *ps)
{
	BeamformerDataDescriptor dd = beamformer_data_descriptor_for_compute_parameters((BeamformerComputeParameters *)ps);
	// NOTE(rnp): not an error here for contrast mode to be unknown. want ui to display "unknown"
	if (!beamformer_lib_validate_data_descriptor(dd) &&
	    g_beamformer_library_context.last_error != BeamformerLibErrorKind_InvalidContrastMode)
		return 0;

	if ((ps->reconstruction_flags & BeamformerReconstructionFlags_Demodulate) != 0 &&
	    !lib_error_check(!beamformer_data_kind_complex[dd.kind], InvalidDemodulationDataKind))
		return 0;

	// NOTE(rnp): frame size check
	{
		// TODO(rnp): this check is overly conservative, what if we are exporting something smaller than Float32Complex
		u64 buffer_size = g_beamformer_library_context.bp->beamformed_frame_buffer_size;
		u64 frame_size  = Max(1, ps->output_points.x) * Max(1, ps->output_points.y) * Max(1, ps->output_points.z)
		                  * beamformer_data_kind_byte_size[BeamformerDataKind_Float32Complex];
		if (!lib_error_check(frame_size <= buffer_size, FrameSizeOverflow))
			return 0;
	}

	// NOTE(rnp): total event count check
	{
		u32 events = dd.dimensions.E[BeamformerRFDimension_Events];
		if (!lib_error_check(events < BeamformerMaxAcquisitionCount, EventCountOverflow))
			return 0;
	}

	// NOTE(rnp): generic parameter set checks
	{
		b32 result = 1;
		result &= ps->channel_mapping       != 0;
		result &= ps->transducer_transforms != 0;

		u64 flags = beamformer_acquisition_kind_flags[ps->acquisition_kind];
		if (flags & BeamformerAcquisitionKindFlags_MultiDepth)
			result &= ps->focus_depths != 0;
		if (flags & BeamformerAcquisitionKindFlags_MultiSteering)
			result &= (ps->tilting_angles != 0 || ps->origin_offsets != 0);
		if (flags & BeamformerAcquisitionKindFlags_MultiOrientation)
			result &= ps->transmit_receive_orientations != 0;
		if (flags & BeamformerAcquisitionKindFlags_Sparse)
			result &= ps->sparse_elements != 0;

		if (!lib_error_check(result, ParameterSetInvalid))
			return 0;
	}

	return 1;
}

#define beamformer_shared_memory_transient_alloc(sm, ...) beamformer_shared_memory_transient_alloc_(sm, (ArenaAllocateInfo){.align = 8, .count = 1, __VA_ARGS__})
function BeamformerSharedMemoryAllocationHandle
beamformer_shared_memory_transient_alloc_(BeamformerSharedMemory *sm, ArenaAllocateInfo info)
{
	BeamformerMemoryAllocation *ma = beamformer_page_allocate(&sm->transient, sm, BEAMFORMER_SHARED_MEMORY_TRANSIENT_PAGE_SIZE, 0, info);
	BeamformerSharedMemoryAllocationHandle result = {0};
	if (ma) {
		u64 page = (u64)((u8 *)ma - ((u8 *)sm + sm->transient.offset)) / BEAMFORMER_SHARED_MEMORY_TRANSIENT_PAGE_SIZE;
		result.v = beamformer_shared_memory_make_handle(BeamformerSharedMemoryHandleKind_Memory, page);
	}
	return result;
}

function BeamformerRCAOrientation
beamformer_receive_orientation(u8 transmit_receive_orientation)
{
	BeamformerRCAOrientation result = (BeamformerRCAOrientation)(transmit_receive_orientation & 0x0Fu);
	return result;
}


// NOTE(rnp): this function is also used just to calculate the size.
// In that case (caller knows) the returned pointers are invalid.
function BeamformerParameterRegisterData
beamformer_parameter_register_data(BeamformerSharedMemory *sm, BeamformerParameterRegister *reg)
{
	const u64 page_size = BEAMFORMER_SHARED_MEMORY_PARAMETER_PAGE_SIZE;
	u8 *end  = (u8 *)sm + sm->persistent.offset + (sm->persistent.page_count - 1) * page_size;
	u8 *base = end - reg->first_page * page_size;

	BeamformerParameterRegisterData result = {0};
	u64 events   = reg->data_description.dimensions.E[BeamformerRFDimension_Events];
	u64 channels = reg->data_description.dimensions.E[BeamformerRFDimension_Channels];
	u64 offset = 0;
	result.channel_mapping = (void *)(base + offset);
	offset += channels * sizeof(*result.channel_mapping);

	if (reg->multi_orientation) {
		offset = AlignUpPowerOfTwo(offset, 16);
		result.event_mapping = (void *)(base + offset);
		offset += events * sizeof(*result.event_mapping);

		offset = AlignUpPowerOfTwo(offset, 16);
		result.event_visited_bitset = (void *)(base + offset);
		offset += DivRoundUp(events, 64) * sizeof(u64);
	}

	result.size = offset;
	return result;
}

function void
beamformer_shared_memory_release_persistent_pages(BeamformerSharedMemory *sm, u32 page, u32 count)
{
	BeamformerPageAllocatorContext *pa = &sm->persistent;

	// NOTE(rnp): pages in persistent set refer to pages from end but
	// beamformer_shared_memory_release_pages expects pages from start
	// so this must get reversed
	page = pa->page_count - (page + count);
	u32 free = beamformer_shared_memory_release_pages((u8 *)sm + pa->offset, pa->first_free_page,
	                                                  page, count, BEAMFORMER_SHARED_MEMORY_PARAMETER_PAGE_SIZE);

	pa->first_free_page = free;
}

function void
beamformer_map_floats_inplace(f32 *values, u16 count, u16 *mapping, u64 *temp_visited_bitset)
{
	u32 bins = DivRoundUp(count, 64);
	for EachIndex(bins, it)
		temp_visited_bitset[it] = 0;

	for EachIndex(count, it) {
		if (bitset_is_bit_set(temp_visited_bitset, bins, it))
			continue;

		u16 index = it;
		f32 temp  = values[index];
		for (;;) {
			u16 out_index = mapping[index];
			bitset_set(temp_visited_bitset, bins, index);

			if (index == out_index) {
				values[index] = temp;
				break;
			}

			values[index] = values[out_index];
			index = out_index;
		}
	}
}

function b32
beamformer_parameter_set_try_commit(BeamformerParameterSet *ps, u32 register_index)
{
	assert(register_index < BeamformerParameterRegistersCount);

	BeamformerSharedMemory *sm = g_beamformer_library_context.bp;

	u64 flags = beamformer_acquisition_kind_flags[ps->acquisition_kind];

	BeamformerDataDescriptor dd = beamformer_data_descriptor_for_compute_parameters((BeamformerComputeParameters *)ps);

	BeamformerParameterSetFlat sf[1] = {{beamformer_parameter_set_dynamic_field_init_literal}};

	static_assert(offsetof(BeamformerParameterSetFlat, readi_group_count) + sizeof(sf->readi_group_count)
	              == sizeof(BeamformerComputeParameters), "Hey Stinky!");
	memory_copy(sf, ps, sizeof(BeamformerComputeParameters));

	u32 offset = AlignUpPowerOfTwo(sizeof(BeamformerParameterSetFlat), 16);
	sf->transducer_transforms_offset = offset;
	offset += ps->transducer_tile_count[0] * ps->transducer_tile_count[1] * sizeof(*ps->transducer_transforms);

	u32 events = dd.dimensions.E[BeamformerRFDimension_Events];

	if (flags & BeamformerAcquisitionKindFlags_Sparse) {
		sf->sparse_elements_offset += AlignUpPowerOfTwo(offset, 16);
		offset += events * sizeof(*ps->sparse_elements);
	}

	if (flags & BeamformerAcquisitionKindFlags_MultiDepth) {
		sf->focus_depths_offset = AlignUpPowerOfTwo(offset, 16);
		offset += events * sizeof(*ps->focus_depths);
	}

	if (flags & BeamformerAcquisitionKindFlags_MultiSteering) {
		sf->origin_offsets_offset = AlignUpPowerOfTwo(offset, 16);
		offset += events * sizeof(*ps->origin_offsets);

		sf->tilting_angles_offset = AlignUpPowerOfTwo(offset, 16);
		offset += events * sizeof(*ps->tilting_angles);
	}

	BeamformerParameterRegister *reg = sm->parameter_registers + register_index;

	reg->multi_orientation = (beamformer_acquisition_kind_flags[sf->acquisition_kind] & BeamformerAcquisitionKindFlags_MultiOrientation) != 0;
	u64 persistent_bytes   = beamformer_parameter_register_data(sm, reg).size;

	if (reg->page_count) {
		beamformer_shared_memory_release_persistent_pages(sm, reg->first_page, reg->page_count);
		reg->first_page = -1u;
		reg->page_count = 0;
	}

	u32 persistent_page  = beamformer_shared_memory_persistent_alloc(sm, persistent_bytes);
	u32 persistent_count = DivRoundUp(persistent_bytes, BEAMFORMER_SHARED_MEMORY_PARAMETER_PAGE_SIZE);
	BeamformerSharedMemoryAllocationHandle transient_handle = {0};
	if (persistent_page != -1u)
		transient_handle = beamformer_shared_memory_transient_alloc(sm, .size = offset, .align = alignof(BeamformerParameterSetFlat));

	b32 result = transient_handle.v != 0;
	if (!transient_handle.v) {
		beamformer_shared_memory_release_persistent_pages(sm, persistent_page, persistent_count);
	} else {
		reg->first_page = persistent_page;
		reg->page_count = persistent_count;
		reg->release_requested = 0;

		reg->data_description = dd;

		////////////////////////////
		// NOTE(rnp): transient data
		{
			BeamformerParameterSetFlat *nf = beamformer_shared_memory_allocation_pointer(sm, transient_handle);
			memory_copy(nf, sf, sizeof(*nf));

			u32 events = dd.dimensions.E[BeamformerRFDimension_Events];
			u32 transducer_tile_count = ps->transducer_tile_count[0] * ps->transducer_tile_count[1];

			u32 filter_length = 0;
			if (nf->input_filter.kind == BeamformerFilterKind_Generic) {
				filter_length = sf->input_filter.generic.length;
				if (nf->input_filter.complex)
					filter_length *= 2;
			}

			beamformer_parameter_set_flat_append_dynamic_data(nf, ps, events, transducer_tile_count, filter_length);
		}

		////////////////////////////
		// NOTE(rnp): persistent data
		{
			BeamformerParameterRegisterData pd = beamformer_parameter_register_data(sm, reg);
			memory_copy(pd.channel_mapping, ps->channel_mapping, sizeof(*ps->channel_mapping) * dd.dimensions.E[BeamformerRFDimension_Channels]);

			// NOTE(rnp): build acquisition table
			if (reg->multi_orientation) {
				u32 events = dd.dimensions.E[BeamformerRFDimension_Events];

				u32 row_receive_count = 0;
				for EachIndex(events, it) {
					u8 tx_rx = ps->transmit_receive_orientations[it];
					row_receive_count += beamformer_receive_orientation(tx_rx) == BeamformerRCAOrientation_Rows;
				}

				u32 running_row_count = 0, running_col_count = 0;
				for EachIndex(events, it) {
					u8 tx_rx = ps->transmit_receive_orientations[it];
					if (beamformer_receive_orientation(tx_rx) == BeamformerRCAOrientation_Rows) {
						pd.event_mapping[it] = running_row_count++;
					} else {
						pd.event_mapping[it] = row_receive_count + running_col_count++;
					}
				}

				BeamformerDynamicComputeParameters dp = {0};
				BeamformerParameterSetFlat *fs = beamformer_shared_memory_allocation_pointer(sm, transient_handle);
				beamformer_dynamic_compute_parameter_set_assign_pointers(&dp, fs, (u8 *)fs);

				if (dp.tilting_angles) beamformer_map_floats_inplace(dp.tilting_angles, events, pd.event_mapping, pd.event_visited_bitset);
				if (dp.focus_depths)   beamformer_map_floats_inplace(dp.focus_depths,   events, pd.event_mapping, pd.event_visited_bitset);
				if (dp.origin_offsets) beamformer_map_floats_inplace(dp.origin_offsets, events, pd.event_mapping, pd.event_visited_bitset);
			}
		}

		BeamformerSharedMemoryAllocationHandle old_handle;
		old_handle.v = atomic_swap_u64(&reg->transient_handle.v, transient_handle.v);

		if (old_handle.v) beamformer_shared_memory_allocation_release(sm, old_handle);
	}
	return result;
}

BEAMFORMER_LIB_EXPORT void
beamformer_set_global_timeout(u32 timeout_ms)
{
	g_beamformer_library_context.timeout_ms = timeout_ms;
}

BEAMFORMER_LIB_EXPORT u64
beamformer_maximum_rf_data_size(void)
{
	u64 result = U64_MAX;
	if (check_shared_memory()) {
		u64 transient_size = g_beamformer_library_context.bp->transient.page_count
		                     * BEAMFORMER_SHARED_MEMORY_TRANSIENT_PAGE_SIZE;
		result = Min(transient_size, g_beamformer_library_context.bp->capabilities.max_rf_data_size);
	}
	return result;
}

BEAMFORMER_LIB_EXPORT u64
beamformer_maximum_frames_for_parameters(BeamformerParameterSet *bp)
{
	u64 result = U64_MAX;
	if (check_shared_memory() && beamformer_parameter_set_validate(bp)) {
		// TODO(rnp): overly conservative frame size check
		u64 buffer_size = g_beamformer_library_context.bp->beamformed_frame_buffer_size;
		u64 frame_size  = Max(1, bp->output_points.x) * Max(1, bp->output_points.y) * Max(1, bp->output_points.z)
		                  * beamformer_data_kind_byte_size[BeamformerDataKind_Float32Complex];
		frame_size = AlignUpPowerOfTwo(frame_size, BeamformerFrameAlignment);
		result = buffer_size / frame_size;
	}
	return result;
}

function void
beamformer_flush_commands(void)
{
	i32 lock = BeamformerSharedMemoryLockKind_DispatchCompute;
	beamformer_shared_memory_take_lock(g_beamformer_library_context.bp, lock, 0);
}

BEAMFORMER_LIB_EXPORT b32
beamformer_push_parameter_register(BeamformerParameterSet *ps, u32 register_index)
{
	b32 result = check_shared_memory();
	if (result && lib_error_check(register_index < BeamformerParameterRegistersCount, InvalidParameterRegister)) {
		BeamformerSharedMemory *sm = g_beamformer_library_context.bp;

		result = beamformer_parameter_set_validate(ps) &&
		         beamformer_parameter_set_try_commit(ps, register_index);
		if (result)
			bitset_set(sm->parameter_registers_used_masks, countof(sm->parameter_registers_used_masks), register_index);
	}
	return result;
}

BEAMFORMER_LIB_EXPORT b32
beamformer_clear_parameter_register(u32 register_index)
{
	b32 result = check_shared_memory();
	if (result && lib_error_check(register_index < BeamformerParameterRegistersCount, InvalidParameterRegister)) {
		BeamformWork *work = try_push_work_queue();
		if (work) {
			BeamformerSharedMemory *sm = g_beamformer_library_context.bp;
			work->kind = BeamformerWorkKind_ClearRegister;
			work->clear_register_index = register_index;
			beamform_work_queue_push_commit(&sm->external_work_queue);
			beamformer_flush_commands();
			result = 1;

			// TODO(rnp): may need to try and release persistent pages back into transient space
			BeamformerParameterRegister *reg = sm->parameter_registers + register_index;
			if (reg->page_count) {
				beamformer_shared_memory_release_persistent_pages(sm, reg->first_page, reg->page_count);
				reg->first_page = -1u;
				reg->page_count = 0;
			}

			BeamformerSharedMemoryAllocationHandle old_handle;
			old_handle.v = atomic_swap_u64(&reg->transient_handle.v, 0);
			if (old_handle.v) beamformer_shared_memory_allocation_release(sm, old_handle);

			bitset_clear(sm->parameter_registers_used_masks, countof(sm->parameter_registers_used_masks), register_index);
		}
	}
	return result;
}

#define BEAMFORMER_REDUCE_A1S2_CONTRAST_FN(name) void name(void *restrict output_v, \
                                                           void *restrict input_v, \
                                                           u32 sample_count)
typedef BEAMFORMER_REDUCE_A1S2_CONTRAST_FN(beamformer_reduce_a1s2_contrast_fn);

#define BEAMFORMER_REDUCE_A1S2_CONTRAST_LIST \
	X(i16) \
	X(f32) \
	X(f16) \

static_assert(BeamformerDataKind_Float16Complex == (BeamformerDataKind_Count - 1), "");

#define X(type, ...) \
function no_inline BEAMFORMER_REDUCE_A1S2_CONTRAST_FN(beamformer_reduce_a1s2_contrast_##type) \
{ \
	type *input_a = (type *)input_v + 0 * sample_count; \
	type *input_b = (type *)input_v + 1 * sample_count; \
	type *input_c = (type *)input_v + 2 * sample_count; \
	type *output  = (type *)output_v; \
	for (u32 sample = 0; sample < sample_count; sample++) \
		output[sample] = input_a[sample] - input_b[sample] - input_c[sample]; \
}
BEAMFORMER_REDUCE_A1S2_CONTRAST_LIST
#undef X

typedef struct {
	void *restrict       output;
	void *const restrict input;
	u32                  out_channel_byte_stride;
	u32                  in_channel_byte_stride;
	u32                  out_event_byte_stride;
	u32                  in_event_byte_stride;
	u32                  channel_count;
	u32                  event_count;
	u32                  row_channel_count;
	u16  *const restrict channel_mapping;
	u64  *const restrict row_column_bitset;
} BeamformerPushDataInfo;

function no_inline void
beamformer_push_data_a1s2(BeamformerPushDataInfo info, u32 flat_sample_count, BeamformerDataKind data_kind)
{
	read_only u8 reduce_a1s2_index_map[] = {
		[BeamformerDataKind_Int16]          = 0,
		[BeamformerDataKind_Int16Complex]   = 0,
		[BeamformerDataKind_Float32]        = 1,
		[BeamformerDataKind_Float32Complex] = 1,
		[BeamformerDataKind_Float16]        = 2,
		[BeamformerDataKind_Float16Complex] = 2,
	};
	static_assert(BeamformerDataKind_Float16Complex == (BeamformerDataKind_Count - 1), "");

	local_persist beamformer_reduce_a1s2_contrast_fn *reduce_a1s2_fn_table[] = {
		#define X(type, ...) beamformer_reduce_a1s2_contrast_##type,
		BEAMFORMER_REDUCE_A1S2_CONTRAST_LIST
		#undef X
	};
	beamformer_reduce_a1s2_contrast_fn *reduce = reduce_a1s2_fn_table[reduce_a1s2_index_map[data_kind]];

	for EachIndex(channel_count, channel) {
		u32 out_off = out_channel_byte_stride * channel;
		u32 in_off  = in_channel_byte_stride  * channel_mapping[channel];
		for EachIndex(event_count, event) {
			u32 out_event = event_mapping ? event_mapping[event] : event;
			void *out = (u8 *)output + out_off + out_event_byte_stride * out_event;
			void *in  = (u8 *)input  + in_off  + in_event_byte_stride  * event;
			reduce(out, in, flat_sample_count);
		}
	}
}

function no_inline void
beamformer_push_data_remap_events(BeamformerPushDataInfo info)
{
	u32 bins = DivRoundUp(info.event_count, 64);
	u32 event_counts[2] = {0};
	for EachIndex(info.channel_count, channel) {
		u8 *out_channel_data = (u8 *)info.output + info.out_channel_byte_stride * channel;
		u8 *in_channel_data  = (u8 *)info.input  + info.in_channel_byte_stride  * info.channel_mapping[channel];

		b32 is_row_channel = channel < info.row_channel_count;
		for EachIndex(info.event_count, event) {
			// NOTE(rnp): when these don't match the data is all 0 and we skip
			if (bitset_is_bit_set(info.row_column_bitset, bins, event) == is_row_channel) {
				u32 out_event = event_counts[is_row_channel]++;
				u32 out_off   = info.event_byte_stride * out_event;
				u32 in_off    = info.event_byte_stride * event;
				memory_copy(out_channel_data + out_off, in_channel_data + in_off, info.event_byte_stride);
			}
		}
	}
}

function no_inline void
beamformer_push_data_simple(BeamformerPushDataInfo info)
{
	for EachIndex(info.channel_count, channel) {
		u32 out_off = info.out_channel_byte_stride * channel;
		u32 in_off  = info.in_channel_byte_stride  * info.channel_mapping[channel];
		memory_copy((u8 *)info.output + out_off, (u8 *)info.input + in_off, info.out_channel_byte_stride);
	}
}

function u64
beamformer_data_descriptor_byte_size(BeamformerDataDescriptor dd)
{
	u32 d[countof(dd.dimensions.E)];
	for EachElement(dd.dimensions.E, it)
		d[it] = Max(1, dd.dimensions.E[it]);

	u64 result = beamformer_data_kind_byte_size[dd.kind];
	for EachElement(d, it)
		result *= d[it];

	return result;
}

function b32
beamformer_push_data_base(const void *data, BeamformerSharedMemory *sm, i32 timeout_ms,
                          const BeamformerDataDescriptor *raw_description,
                          const BeamformerDataDescriptor *flat_description,
                          BeamformerParameterRegisterData pd)
{
	b32 result = 0;
	BeamformerDataKind data_kind = raw_description->kind;

	u64 max_rf_size = sm->capabilities.max_rf_data_size;
	u64 rf_size     = beamformer_data_descriptor_byte_size(*flat_description);
	u64 raw_size    = beamformer_data_descriptor_byte_size(*raw_description);

	u32 sample_count  = flat_description->dimensions.E[BeamformerRFDimension_Samples];
	u32 event_count   = flat_description->dimensions.E[BeamformerRFDimension_Events];
	u32 channel_count = flat_description->dimensions.E[BeamformerRFDimension_Channels];

	u32 contrast_raw_sample_count = event_count * sample_count * beamformer_contrast_mode_samples[raw_description->contrast_mode];

	b32 data_size_check = rf_size <= raw_size && contrast_raw_sample_count <= raw_description->dimensions.x;

	// TODO(rnp): support multi push upload so that max_rf_size is actual limit
	if (lib_try_lock(BeamformerSharedMemoryLockKind_UploadRF, timeout_ms)) {
		BeamformerSharedMemoryAllocationHandle rf_handle = beamformer_shared_memory_transient_alloc(sm, .size = rf_size, .align = BEAMFORMER_RF_ALIGN);
		if (lib_error_check(rf_handle.v != 0, TransientSpaceOverflow) &&
		    lib_error_check(rf_size <= max_rf_size, RFDataSizeOverflow) &&
		    lib_error_check(data_size_check, DataSizeMismatch))
		{
			BeamformerPushDataInfo info = {
				.output                  = beamformer_shared_memory_allocation_pointer(sm, rf_handle),
				.input                   = data,
				.out_channel_byte_stride = sample_count * event_count    * beamformer_data_kind_byte_size[data_kind],
				.in_channel_byte_stride  = raw_description->dimensions.x * beamformer_data_kind_byte_size[data_kind],
				.out_event_byte_stride   = sample_count                  * beamformer_data_kind_byte_size[data_kind],
				.in_event_byte_stride    = sample_count * beamformer_contrast_mode_samples[raw_description->contrast_mode]
				                                                         * beamformer_data_kind_byte_size[data_kind],
				.channel_count           = channel_count,
				.event_count             = event_count,
				.row_channel_count       =
				.channel_mapping         = pd.channel_mapping,
				.row_column_bitset       = pd.row_column_bitset,
			};

			switch (raw_description->contrast_mode) {
			default:{
				if (pd.event_mapping) {
					beamformer_push_data_remap_events(info);
				} else {
					beamformer_push_data_simple(base, data, out_channel_stride, in_channel_stride,
					                            channel_count, pd.channel_mapping);
				}
			}break;

			case BeamformerContrastMode_A1S2:{
				u32 flat_sample_count = sample_count * beamformer_data_kind_element_count[data_kind];
				beamformer_push_data_a1s2(info, flat_sample_count, data_kind);
			}break;
			}

			BeamformerSharedMemoryAllocationHandle old_handle;
			old_handle.v = atomic_swap_u64(&sm->rf_handle.v, rf_handle.v);
			assert(old_handle.v == 0);

			g_beamformer_library_context.new_rf = 1;
			result = 1;
		}

		if (!result && rf_handle.v) {
			beamformer_shared_memory_allocation_release(sm, rf_handle);
			lib_release_lock(BeamformerSharedMemoryLockKind_UploadRF);
		}
	}
	return result;
}

BEAMFORMER_LIB_EXPORT b32
beamformer_push_data(const void *data, const BeamformerDataDescriptor *raw_descriptor, u32 register_index)
{
	b32 result = 0;
	if (check_shared_memory()) {
		BeamformerSharedMemory *sm = g_beamformer_library_context.bp;
		u32 timeout_ms = g_beamformer_library_context.timeout_ms;
		if (lib_error_check(register_index < BeamformerParameterRegistersCount, InvalidParameterRegister) &&
		    beamformer_lib_validate_data_descriptor(*raw_descriptor))
		{
			BeamformerParameterRegister *reg = sm->parameter_registers + register_index;
			result = beamformer_push_data_base(data, sm, timeout_ms, raw_descriptor, &reg->data_description,
			                                   beamformer_parameter_register_data(sm, reg));
		}
	}
	return result;
}

function b32
beamformer_start_compute_base(const BeamformerPushParameters *pp, BeamformerParameterRegister *reg)
{
	b32 result = 0;
	if (lib_error_check(pp->view_plane_tag < BeamformerViewPlaneTag_Count, InvalidImagePlane)) {
		BeamformWork *work = try_push_work_queue();
		if (work) {
			BeamformerSharedMemory *sm = g_beamformer_library_context.bp;
			b32 new_rf = g_beamformer_library_context.new_rf;
			g_beamformer_library_context.new_rf = 0;
			work->kind = new_rf ? BeamformerWorkKind_WaitThenCompute : BeamformerWorkKind_Compute;
			memory_copy(&work->compute_context.parameters, pp, sizeof(*pp));
			work->compute_context.parameter_register_index = (u32)(reg - sm->parameter_registers);
			beamform_work_queue_push_commit(&sm->external_work_queue);
			beamformer_flush_commands();
			result = 1;
		}
	}
	return result;
}

BEAMFORMER_LIB_EXPORT b32
beamformer_start_compute(const BeamformerPushParameters *pp, u32 register_index)
{
	b32 result = 0;
	if (check_shared_memory() &&
	    lib_error_check(register_index < BeamformerParameterRegistersCount, InvalidParameterRegister))
	{
		BeamformerSharedMemory *sm = g_beamformer_library_context.bp;
		result = beamformer_start_compute_base(pp, sm->parameter_registers + register_index);
	}
	return result;
}

BEAMFORMER_LIB_EXPORT b32
beamformer_push_data_with_compute(const void *data,
                                  const BeamformerDataDescriptor *raw_descriptor,
                                  const BeamformerPushParameters *pp,
                                  u32 register_index)
{
	b32 result = 0;
	if (check_shared_memory() &&
	    lib_error_check(register_index < BeamformerParameterRegistersCount, InvalidParameterRegister) &&
	    beamformer_lib_validate_data_descriptor(*raw_descriptor))
	{
		BeamformerSharedMemory      *sm  = g_beamformer_library_context.bp;
		BeamformerParameterRegister *reg = sm->parameter_registers + register_index;
		u32 timeout_ms = g_beamformer_library_context.timeout_ms;
		if (beamformer_push_data_base(data, sm, timeout_ms, raw_descriptor, &reg->data_description,
		                              beamformer_parameter_register_data(sm, reg)))
		{
			result = beamformer_start_compute_base(pp, reg);
		}
	}
	return result;
}

function void
beamformer_parameter_set_from_simple(BeamformerParameterSet *set, BeamformerSimpleParameters *bp)
{
	set->data_kind           = bp->data_kind;
	set->contrast_mode       = bp->contrast_mode;
	set->sample_count        = bp->sample_count;
	set->receive_event_count = bp->acquisition_count;
	set->data_channel_count  = bp->channel_count;

	set->transducer_channel_count[0] = bp->channel_count;
	set->transducer_channel_count[1] = bp->channel_count;
	set->transducer_tile_count[0] = 1;
	set->transducer_tile_count[1] = 1;
	set->transducer_element_pitch = bp->xdc_element_pitch;
	set->output_points            = bp->output_points;
	set->acquisition_kind         = bp->acquisition_kind;
	set->decode_mode              = bp->decode_mode;
	set->sampling_mode            = bp->sampling_mode;
	set->sampling_frequency       = bp->sampling_frequency;
	set->demodulation_frequency   = bp->demodulation_frequency;
	set->decimation_rate          = bp->decimation_rate;
	set->speed_of_sound           = bp->speed_of_sound;
	set->time_offset              = bp->time_offset;
	set->f_number                 = bp->f_number;
	set->interpolation_mode       = bp->interpolation_mode;
	set->readi_group_count        = bp->readi_group_count;
	set->emission_parameters      = bp->emission_parameters;
	set->input_filter             = bp->input_filter;
	set->transducer_transforms    = &bp->xdc_transform;
	set->sparse_elements          = (u16 *)bp->sparse_elements;
	set->channel_mapping          = (u16 *)bp->channel_mapping;
	set->transmit_receive_orientations = bp->transmit_receive_orientations;
	set->focus_depths             = bp->focal_depths;
	set->reconstruction_flags     = bp->reconstruction_flags;
}

function b32
beamformer_push_simple_parameters_at(BeamformerSimpleParameters *bp, u32 block)
{
	b32 result = check_shared_memory();
	if (result) {
		BeamformerParameterSet set = {0};
		beamformer_parameter_set_from_simple(&set, bp);

		f32 origin_offsets[countof(bp->focal_depths)];
		if (bp->acquisition_kind == BeamformerAcquisitionKind_RCA_VLS) {
			set.origin_offsets = origin_offsets;
			for EachIndex(bp->acquisition_count, it) {
				f32 depth = bp->focal_depths[it];
				f32 angle = bp->steering_angles[it];
				// TODO(rnp): sign?
				origin_offsets[it] = depth * tan_f32(angle * PI / 180.f);
			}
		} else if (bp->acquisition_kind == BeamformerAcquisitionKind_RCA_TPW) {
			set.tilting_angles = bp->steering_angles;
		}

		result = beamformer_push_parameter_register(&set, block);
	}
	return result;
}

b32
beamformer_push_simple_parameters(BeamformerSimpleParameters *bp)
{
	b32 result = beamformer_push_simple_parameters_at(bp, 0);
	return result;
}

function b32
beamformer_export_buffer(BeamformerExportContext export_context)
{
	BeamformWork *work = try_push_work_queue();
	b32 result = work && lib_try_lock(BeamformerSharedMemoryLockKind_ExportSync, 0);
	if (result) {
		work->export_context = export_context;
		work->kind = BeamformerWorkKind_ExportBuffer;
		beamform_work_queue_push_commit(&g_beamformer_library_context.bp->external_work_queue);
	}
	return result;
}

function b32
beamformer_export(BeamformerExportContext export, void *out, i32 timeout_ms)
{
	b32 result = 0;
	if (beamformer_export_buffer(export)) {
		/* NOTE(rnp): if this fails it just means that the work from push_data hasn't
		 * started yet. This is here to catch the other case where the work started
		 * and finished before we finished queuing the export work item */
		beamformer_flush_commands();

		if (lib_try_lock(BeamformerSharedMemoryLockKind_ExportSync, timeout_ms)) {
			BeamformerSharedMemory *sm = g_beamformer_library_context.bp;
			memory_copy(out, beamformer_shared_memory_allocation_pointer(sm, export.memory),
			            beamformer_shared_memory_allocation_size(sm, export.memory));
			lib_release_lock(BeamformerSharedMemoryLockKind_ExportSync);
			result = 1;
		}
	}
	return result;
}

BEAMFORMER_LIB_EXPORT b32
beamformer_get_last_frames(void *out_data, u64 out_data_size, u32 count)
{
	BeamformerExportContext export = {0};
	export.kind  = BeamformerExportKind_BeamformedData;
	export.count = count;
	if (out_data_size) {
		export.memory = beamformer_shared_memory_transient_alloc(g_beamformer_library_context.bp,
		                                                         .size = out_data_size, .align = 64);
	}

	b32 result = lib_error_check(export.memory.v != 0, TransientSpaceOverflow) && count;
	if (result)
		result = beamformer_export(export, out_data, g_beamformer_library_context.timeout_ms);
	if (export.memory.v)
		beamformer_shared_memory_allocation_release(g_beamformer_library_context.bp, export.memory);

	return result;
}

b32
beamformer_beamform_data(BeamformerSimpleParameters *bp, void *data, uint32_t data_size,
                         void *out_data, int32_t timeout_ms)
{
	b32 result = beamformer_push_simple_parameters(bp);
	if (result) {
		BeamformerSharedMemory *sm = g_beamformer_library_context.bp;
		beamformer_set_global_timeout(timeout_ms);

		iv3 output_points = bp->output_points.xyz;
		output_points.E[0] = Max(1, output_points.E[0]);
		output_points.E[1] = Max(1, output_points.E[1]);
		output_points.E[2] = Max(1, output_points.E[2]);

		b32 complex = (bp->reconstruction_flags & BeamformerReconstructionFlags_Demodulate) != 0;

		u64 output_size = output_points.x * output_points.y * output_points.z * sizeof(f32);
		if (complex) output_size *= 2;

		BeamformerParameterRegister *reg = sm->parameter_registers + 0;

		BeamformerDataDescriptor raw_descriptor = {
			.kind          = bp->data_kind,
			.layout        = BeamformerDataLayout_RawBuffer,
			.contrast_mode = bp->contrast_mode,
			.dimensions.x  = bp->raw_data_dimensions.x,
			.dimensions.y  = bp->raw_data_dimensions.y,
			.dimensions.z  = 1,
			.dimensions.w  = 1,
		};

		result = beamformer_push_data_base(data, sm, 0, &raw_descriptor, &reg->data_description,
		                                   beamformer_parameter_register_data(sm, reg));
		if (result) {
			BeamformerPushParameters push = {
				.focus_depth                  = bp->single_focus ? bp->focal_vector.y : bp->focal_depths[0],
				.steering_angle               = bp->single_focus ? bp->focal_vector.x : bp->steering_angles[0],
				.transmit_receive_orientation = bp->single_orientation ? bp->transmit_receive_orientation
				                                                       : bp->transmit_receive_orientations[0],
				.view_plane_tag               = 0,
			};
			memory_copy(&push.voxel_transform, &bp->das_voxel_transform, sizeof(push.voxel_transform));
			result = beamformer_start_compute_base(&push, reg);
		}

		if (result && out_data)
			result = beamformer_get_last_frames(out_data, output_size, 1);
	}
	return result;
}

function b32
beamformer_compute_timings(BeamformerComputeStatsTable *output, i32 timeout_ms)
{
	b32 result = 0;
	if (check_shared_memory()) {
		BeamformerExportContext export = {0};
		export.kind   = BeamformerExportKind_Stats;
		export.memory = beamformer_shared_memory_transient_alloc(g_beamformer_library_context.bp,
		                                                         .size  = sizeof(BeamformerComputeStatsTable),
		                                                         .align = alignof(BeamformerComputeStatsTable));
		if (lib_error_check(export.memory.v != 0, TransientSpaceOverflow)) {
			result = beamformer_export(export, output, timeout_ms);
			beamformer_shared_memory_allocation_release(g_beamformer_library_context.bp, export.memory);
		}
	}
	return result;
}

i32
beamformer_live_parameters_get_dirty_flag(void)
{
	i32 result = -1;
	if (check_shared_memory()) {
		u32 flag = ctz_u64(g_beamformer_library_context.bp->live_imaging_dirty_flags);
		if (flag != 64) {
			atomic_and_u32(&g_beamformer_library_context.bp->live_imaging_dirty_flags, ~(1u << flag));
			result = (i32)flag;
		}
	}
	return result;
}

BeamformerLiveImagingParameters *
beamformer_get_live_parameters(void)
{
	BeamformerLiveImagingParameters *result = 0;
	if (check_shared_memory()) result = &g_beamformer_library_context.bp->live_imaging_parameters;
	return result;
}

b32
beamformer_set_live_parameters(BeamformerLiveImagingParameters *new)
{
	b32 result = 0;
	if (check_shared_memory()) {
		memory_copy(&g_beamformer_library_context.bp->live_imaging_parameters, new, sizeof(*new));
		store_fence();
		result = 1;
	}
	return result;
}
