/* See LICENSE for license details. */

// GENERATED CODE

// NOTE: Constants (Integer)
#define BeamformerChunkChannelCount        (16)
#define BeamformerMaxComputeShaderStages   (16)
#define BeamformerMaxBacklogFrames         (4096)
#define BeamformerFrameAlignment           (64)
#define BeamformerMaxRawDataFramesInFlight (3)
#define BeamformerMaxAcquisitionCount      (65535)
#define BeamformerParameterRegistersCount  (256)

typedef enum {
	BeamformerDecodeMode_None     = 0,
	BeamformerDecodeMode_Hadamard = 1,
	BeamformerDecodeMode_Count,
} BeamformerDecodeMode;

typedef enum {
	BeamformerRCAOrientation_None    = 0,
	BeamformerRCAOrientation_Rows    = 1,
	BeamformerRCAOrientation_Columns = 2,
	BeamformerRCAOrientation_Count,
} BeamformerRCAOrientation;

typedef enum {
	BeamformerSamplingMode_2X = 0,
	BeamformerSamplingMode_4X = 1,
	BeamformerSamplingMode_Count,
} BeamformerSamplingMode;

typedef enum {
	BeamformerDataKind_Int16          = 0,
	BeamformerDataKind_Int16Complex   = 1,
	BeamformerDataKind_Float32        = 2,
	BeamformerDataKind_Float32Complex = 3,
	BeamformerDataKind_Float16        = 4,
	BeamformerDataKind_Float16Complex = 5,
	BeamformerDataKind_Count,
} BeamformerDataKind;

typedef enum {
	BeamformerRFDimension_Channels = 0,
	BeamformerRFDimension_Events   = 1,
	BeamformerRFDimension_Samples  = 2,
	BeamformerRFDimension_Count,
} BeamformerRFDimension;

typedef enum {
	BeamformerDataLayout_ChannelEventSample = 0,
	BeamformerDataLayout_ChannelSampleEvent = 1,
	BeamformerDataLayout_EventChannelSample = 2,
	BeamformerDataLayout_SampleChannelEvent = 3,
	BeamformerDataLayout_RawBuffer          = 4,
	BeamformerDataLayout_Image              = 5,
	BeamformerDataLayout_Count,
} BeamformerDataLayout;

typedef enum {
	BeamformerContrastMode_None = 0,
	BeamformerContrastMode_A1S2 = 1,
	BeamformerContrastMode_Count,
} BeamformerContrastMode;

typedef enum {
	BeamformerEmissionKind_Sine  = 0,
	BeamformerEmissionKind_Chirp = 1,
	BeamformerEmissionKind_Count,
} BeamformerEmissionKind;

typedef enum {
	BeamformerInterpolationMode_Nearest = 0,
	BeamformerInterpolationMode_Linear  = 1,
	BeamformerInterpolationMode_Cubic   = 2,
	BeamformerInterpolationMode_Count,
} BeamformerInterpolationMode;

typedef enum {
	BeamformerViewPlaneTag_XZ        = 0,
	BeamformerViewPlaneTag_YZ        = 1,
	BeamformerViewPlaneTag_XY        = 2,
	BeamformerViewPlaneTag_Arbitrary = 3,
	BeamformerViewPlaneTag_Count,
} BeamformerViewPlaneTag;

typedef enum {
	BeamformerAcquisitionKind_FORCES         = 0,
	BeamformerAcquisitionKind_UFORCES        = 1,
	BeamformerAcquisitionKind_HERCULES       = 2,
	BeamformerAcquisitionKind_RCA_VLS        = 3,
	BeamformerAcquisitionKind_RCA_TPW        = 4,
	BeamformerAcquisitionKind_UHERCULES      = 5,
	BeamformerAcquisitionKind_RACES          = 6,
	BeamformerAcquisitionKind_EPIC_FORCES    = 7,
	BeamformerAcquisitionKind_EPIC_UFORCES   = 8,
	BeamformerAcquisitionKind_EPIC_UHERCULES = 9,
	BeamformerAcquisitionKind_Flash          = 10,
	BeamformerAcquisitionKind_HERO_PA        = 11,
	BeamformerAcquisitionKind_ULM            = 12,
	BeamformerAcquisitionKind_Count,
} BeamformerAcquisitionKind;

typedef enum {
	BeamformerFilterKind_None         = 0,
	BeamformerFilterKind_Generic      = 1,
	BeamformerFilterKind_Kaiser       = 2,
	BeamformerFilterKind_MatchedChirp = 3,
	BeamformerFilterKind_Count,
} BeamformerFilterKind;

typedef enum {
	BeamformerLiveFeedbackFlags_ImagePlaneOffsets = 0,
	BeamformerLiveFeedbackFlags_TransmitPower     = 1,
	BeamformerLiveFeedbackFlags_TGCControlPoints  = 2,
	BeamformerLiveFeedbackFlags_SaveData          = 3,
	BeamformerLiveFeedbackFlags_SaveNameTag       = 4,
	BeamformerLiveFeedbackFlags_StopImaging       = 5,
	BeamformerLiveFeedbackFlags_AcquisitionKind   = 6,
	BeamformerLiveFeedbackFlags_Count,
} BeamformerLiveFeedbackFlags;

typedef enum {
	BeamformerReconstructionFlags_Demodulate         = 1 << 0,
	BeamformerReconstructionFlags_DAS                = 1 << 1,
	BeamformerReconstructionFlags_CoherencyWeighting = 1 << 2,
} BeamformerReconstructionFlags;

typedef enum {
	BeamformerAcquisitionKindFlags_FixedTransmits   = 1 << 0,
	BeamformerAcquisitionKindFlags_MultiOrientation = 1 << 1,
	BeamformerAcquisitionKindFlags_MultiDepth       = 1 << 2,
	BeamformerAcquisitionKindFlags_MultiSteering    = 1 << 3,
	BeamformerAcquisitionKindFlags_Sparse           = 1 << 4,
} BeamformerAcquisitionKindFlags;

typedef enum {
	BeamformerLiveImagingDirtyFlags_ImagePlaneOffsets = 1 << 0,
	BeamformerLiveImagingDirtyFlags_TransmitPower     = 1 << 1,
	BeamformerLiveImagingDirtyFlags_TGCControlPoints  = 1 << 2,
	BeamformerLiveImagingDirtyFlags_SaveData          = 1 << 3,
	BeamformerLiveImagingDirtyFlags_SaveNameTag       = 1 << 4,
	BeamformerLiveImagingDirtyFlags_StopImaging       = 1 << 5,
	BeamformerLiveImagingDirtyFlags_AcquisitionKind   = 1 << 6,
} BeamformerLiveImagingDirtyFlags;

typedef enum {
	BeamformerDecodeCompileFlags_CooperativeMatrix = 1 << 0,
	BeamformerDecodeCompileFlags_UseSharedMemory   = 1 << 1,
} BeamformerDecodeCompileFlags;

typedef enum {
	BeamformerFilterCompileFlags_ComplexFilter = 1 << 0,
	BeamformerFilterCompileFlags_Demodulate    = 1 << 1,
} BeamformerFilterCompileFlags;

typedef enum {
	BeamformerDASCompileFlags_CoherencyWeighting = 1 << 0,
	BeamformerDASCompileFlags_Sparse             = 1 << 1,
} BeamformerDASCompileFlags;

typedef enum {
	BeamformerReshapeCompileFlags_Deinterleave = 1 << 0,
	BeamformerReshapeCompileFlags_Interleave   = 1 << 1,
} BeamformerReshapeCompileFlags;

typedef enum {
	BeamformerShaderKind_Decode             = 0,
	BeamformerShaderKind_Filter             = 1,
	BeamformerShaderKind_Demodulate         = 2,
	BeamformerShaderKind_DAS                = 3,
	BeamformerShaderKind_Hilbert            = 4,
	BeamformerShaderKind_CoherencyWeighting = 5,
	BeamformerShaderKind_Reshape            = 6,
	BeamformerShaderKind_MinMax             = 7,
	BeamformerShaderKind_Sum                = 8,
	BeamformerShaderKind_RenderBeamformed   = 9,
	BeamformerShaderKind_Count,

	BeamformerShaderKind_ComputeFirst        = BeamformerShaderKind_Decode,
	BeamformerShaderKind_ComputeLast         = BeamformerShaderKind_Hilbert,
	BeamformerShaderKind_ComputeCount        = 5,
	BeamformerShaderKind_ComputeHelpersFirst = BeamformerShaderKind_CoherencyWeighting,
	BeamformerShaderKind_ComputeHelpersLast  = BeamformerShaderKind_Sum,
	BeamformerShaderKind_ComputeHelpersCount = 4,
	BeamformerShaderKind_RenderFirst         = BeamformerShaderKind_RenderBeamformed,
	BeamformerShaderKind_RenderLast          = BeamformerShaderKind_RenderBeamformed,
	BeamformerShaderKind_RenderCount         = 1,
} BeamformerShaderKind;

typedef struct {
	u32 Hadamard;
	u32 DecodeMode;
	u32 OutputChannelStride;
	u32 OutputSampleStride;
	u32 OutputTransmitStride;
	u32 ToProcess;
	u32 TransmitCount;
	u32 ChunkChannelCount;
	u32 CooperativeMatrixM;
	u32 CooperativeMatrixN;
	u32 CooperativeMatrixK;
} BeamformerDecodeBakeParameters;

typedef struct {
	u32 FilterCoefficients;
	u32 FilterLength;
	f32 SamplesPerWave;
	u32 DecimationRate;
	u32 SampleCount;
	u32 BatchSampleCount;
	u32 InputChannelStride;
	u32 InputSampleStride;
	u32 InputTransmitStride;
	u32 OutputChannelStride;
	u32 OutputSampleStride;
	u32 OutputTransmitStride;
} BeamformerFilterBakeParameters;

typedef struct {
	u32 Hadamard;
	u32 IncoherentFrame;
	u32 SparseElements;
	u32 TransmitReceiveOrientations;
	u32 TransducerTransforms;
	u32 FocusDepths;
	u32 OriginOffsets;
	u32 TiltingAngles;
	u32 AcquisitionByteStride;
	u32 ChannelByteStride;
	i32 SampleCount;
	u32 AcquisitionKind;
	u16 InterpolationMode;
	u16 RowReceiveCount;
	u16 ColumnReceiveCount;
	u16 ChunkChannelCount;
	u16 RowChannelCount;
	u16 ColumnChannelCount;
	u16 RowTileCount;
	u16 ColumnTileCount;
	u32 ReadiGroupCount;
	f32 SamplingFrequency;
	f32 SamplesPerWave;
	f32 SpeedOfSound;
	f32 TimeOffset;
	f32 FNumber;
	u32 OutputSizeX;
	u32 OutputSizeY;
	u32 OutputSizeZ;
} BeamformerDASBakeParameters;

typedef struct {
	u32 IncoherentSum;
	f32 Scale;
	u32 OutputVoxels;
} BeamformerCoherencyWeightingBakeParameters;

typedef struct {
	u32 SizeX;
	u32 SizeY;
	u32 SizeZ;
	u32 InputStrideX;
	u32 InputStrideY;
	u32 InputStrideZ;
	u32 OutputStrideX;
	u32 OutputStrideY;
	u32 OutputStrideZ;
} BeamformerReshapeBakeParameters;

typedef struct {
	u64 rf_buffer;
	u64 output_buffer;
} BeamformerDecodePushConstants;

typedef struct {
	u64 input_buffer;
	u64 output_buffer;
} BeamformerFilterPushConstants;

typedef struct {
	m4  voxel_transform;
	v2  xdc_element_pitch;
	u64 rf_data;
	u64 output_frame;
	u32 channel_offset;
	f32 focus_depth;
	f32 tilting_angle;
	f32 origin_offset;
	u16 tx_rx_orientation;
	u16 readi_group;
} BeamformerDASPushConstants;

typedef struct {
	u64 coherent_sum;
} BeamformerCoherencyWeightingPushConstants;

typedef struct {
	u64 output_buffer;
	u64 left_input_buffer;
	u64 right_input_buffer;
} BeamformerReshapePushConstants;

typedef struct {
	u64 output_data;
	u64 input_data;
	u32 image_elements;
	f32 scale;
} BeamformerSumPushConstants;

typedef struct {
	m4  mvp_matrix;
	u64 positions;
	u64 normals;
	v4  bounding_box_colour;
	f32 bounding_box_fraction;
	f32 db_cutoff;
	f32 threshold;
	f32 gamma;
	u64 input_data;
	u32 input_size_x;
	u32 input_size_y;
	u32 input_size_z;
	u32 data_kind;
} BeamformerRenderBeamformedPushConstants;

typedef struct {
	f32 cycles;
	f32 frequency;
} BeamformerSineParameters;

typedef struct {
	f32 duration;
	f32 min_frequency;
	f32 max_frequency;
} BeamformerChirpParameters;

typedef struct {
	BeamformerEmissionKind kind;
	union {
		BeamformerSineParameters  sine;
		BeamformerChirpParameters chirp;
	};
} BeamformerEmissionParameters;

typedef struct {
	u32 length;
	f32 cutoff_frequency;
	f32 beta;
} BeamformerKaiserFilterParameters;

typedef struct {
	f32 duration;
	f32 min_frequency;
	f32 max_frequency;
} BeamformerMatchedChirpFilterParameters;

typedef struct {
	u32 length;
} BeamformerGenericFilterParameters;

typedef struct {
	BeamformerFilterKind kind;
	f32                  sampling_frequency;
	b32                  complex;
	union {
		BeamformerKaiserFilterParameters       kaiser;
		BeamformerMatchedChirpFilterParameters matched_chirp;
		BeamformerGenericFilterParameters      generic;
	};
} BeamformerFilterParameters;

typedef struct {
	BeamformerDataLayout   layout;
	BeamformerDataKind     kind;
	BeamformerContrastMode contrast_mode;
	uv4                    dimensions;
} BeamformerDataDescriptor;

typedef struct {
	BeamformerEmissionParameters  emission_parameters;
	BeamformerFilterParameters    input_filter;
	iv4                           output_points;
	u16                           transducer_channel_count[2];
	u16                           transducer_tile_count[2];
	v2                            transducer_element_pitch;
	BeamformerDataKind            data_kind;
	BeamformerContrastMode        contrast_mode;
	u32                           data_channel_count;
	u32                           receive_event_count;
	u32                           sample_count;
	BeamformerReconstructionFlags reconstruction_flags;
	BeamformerAcquisitionKind     acquisition_kind;
	BeamformerDecodeMode          decode_mode;
	BeamformerSamplingMode        sampling_mode;
	f32                           sampling_frequency;
	f32                           demodulation_frequency;
	u32                           decimation_rate;
	f32                           speed_of_sound;
	f32                           time_offset;
	f32                           f_number;
	BeamformerInterpolationMode   interpolation_mode;
	u32                           readi_group_count;
} BeamformerLibraryComputeParameters;

typedef struct {
	BeamformerEmissionParameters  emission_parameters;
	BeamformerFilterParameters    input_filter;
	iv4                           output_points;
	u16                           transducer_channel_count[2];
	u16                           transducer_tile_count[2];
	v2                            transducer_element_pitch;
	BeamformerDataKind            data_kind;
	BeamformerContrastMode        contrast_mode;
	u32                           data_channel_count;
	u32                           receive_event_count;
	u32                           sample_count;
	BeamformerReconstructionFlags reconstruction_flags;
	BeamformerAcquisitionKind     acquisition_kind;
	BeamformerDecodeMode          decode_mode;
	BeamformerSamplingMode        sampling_mode;
	f32                           sampling_frequency;
	f32                           demodulation_frequency;
	u32                           decimation_rate;
	f32                           speed_of_sound;
	f32                           time_offset;
	f32                           f_number;
	BeamformerInterpolationMode   interpolation_mode;
	u32                           readi_group_count;
	u16                           row_receive_count;
	u16                           multi_orientation;
} BeamformerComputeParameters;

typedef struct {
	m4  *transducer_transforms;
	u16 *sparse_elements;
	f32 *focus_depths;
	f32 *tilting_angles;
	f32 *origin_offsets;
	u8  *transmit_receive_orientations;
	f32 *input_filter_generic_weights;
} BeamformerDynamicComputeParameters;

typedef struct {
	BeamformerEmissionParameters   emission_parameters;
	BeamformerFilterParameters     input_filter;
	iv4                            output_points;
	u16                            transducer_channel_count[2];
	u16                            transducer_tile_count[2];
	v2                             transducer_element_pitch;
	BeamformerDataKind             data_kind;
	BeamformerContrastMode         contrast_mode;
	u32                            data_channel_count;
	u32                            receive_event_count;
	u32                            sample_count;
	BeamformerReconstructionFlags  reconstruction_flags;
	BeamformerAcquisitionKind      acquisition_kind;
	BeamformerDecodeMode           decode_mode;
	BeamformerSamplingMode         sampling_mode;
	f32                            sampling_frequency;
	f32                            demodulation_frequency;
	u32                            decimation_rate;
	f32                            speed_of_sound;
	f32                            time_offset;
	f32                            f_number;
	BeamformerInterpolationMode    interpolation_mode;
	u32                            readi_group_count;
	m4                            *transducer_transforms;
	u16                           *sparse_elements;
	f32                           *focus_depths;
	f32                           *tilting_angles;
	f32                           *origin_offsets;
	u8                            *transmit_receive_orientations;
	f32                           *input_filter_generic_weights;
	u16                           *channel_mapping;
} BeamformerParameterSet;

typedef struct {
	BeamformerEmissionParameters  emission_parameters;
	BeamformerFilterParameters    input_filter;
	iv4                           output_points;
	u16                           transducer_channel_count[2];
	u16                           transducer_tile_count[2];
	v2                            transducer_element_pitch;
	BeamformerDataKind            data_kind;
	BeamformerContrastMode        contrast_mode;
	u32                           data_channel_count;
	u32                           receive_event_count;
	u32                           sample_count;
	BeamformerReconstructionFlags reconstruction_flags;
	BeamformerAcquisitionKind     acquisition_kind;
	BeamformerDecodeMode          decode_mode;
	BeamformerSamplingMode        sampling_mode;
	f32                           sampling_frequency;
	f32                           demodulation_frequency;
	u32                           decimation_rate;
	f32                           speed_of_sound;
	f32                           time_offset;
	f32                           f_number;
	BeamformerInterpolationMode   interpolation_mode;
	u32                           readi_group_count;
	u16                           row_receive_count;
	u16                           multi_orientation;
	u32                           transducer_transforms_offset;
	u32                           sparse_elements_offset;
	u32                           focus_depths_offset;
	u32                           tilting_angles_offset;
	u32                           origin_offsets_offset;
	u32                           transmit_receive_orientations_offset;
	u32                           input_filter_generic_weights_offset;
} BeamformerParameterSetFlat;

typedef struct {
	m4                     voxel_transform;
	f32                    focus_depth;
	f32                    steering_angle;
	f32                    origin_offset;
	u16                    transmit_receive_orientation;
	u16                    readi_group;
	BeamformerViewPlaneTag view_plane_tag;
} BeamformerPushParameters;

typedef struct {
	m4                            das_voxel_transform;
	m4                            xdc_transform;
	v2                            xdc_element_pitch;
	uv2                           raw_data_dimensions;
	v2                            focal_vector;
	u32                           transmit_receive_orientation;
	BeamformerReconstructionFlags reconstruction_flags;
	u32                           sample_count;
	u32                           channel_count;
	u32                           acquisition_count;
	BeamformerAcquisitionKind     acquisition_kind;
	BeamformerDecodeMode          decode_mode;
	BeamformerSamplingMode        sampling_mode;
	f32                           time_offset;
	b32                           single_focus;
	b32                           single_orientation;
	iv4                           output_points;
	f32                           sampling_frequency;
	f32                           demodulation_frequency;
	f32                           speed_of_sound;
	f32                           f_number;
	BeamformerInterpolationMode   interpolation_mode;
	u32                           decimation_rate;
	BeamformerContrastMode        contrast_mode;
	BeamformerEmissionParameters  emission_parameters;
	BeamformerFilterParameters    input_filter;
	u32                           readi_group_count;
	u32                           readi_group;
	i16                           channel_mapping[256];
	i16                           sparse_elements[256];
	u8                            transmit_receive_orientations[256];
	f32                           steering_angles[256];
	f32                           focal_depths[256];
	BeamformerDataKind            data_kind;
} BeamformerSimpleParameters;

typedef struct {
	u32 active;
	u32 save_enabled;
	u32 save_active;
	u32 acquisition_kind;
	u64 acquisition_kind_enabled_flags;
	f32 transmit_power;
	f32 image_plane_offsets[BeamformerViewPlaneTag_Count];
	f32 tgc_control_points[8];
	i32 save_name_tag_length;
	u8  save_name_tag[128];
} BeamformerLiveImagingParameters;

typedef union {
	BeamformerDecodeBakeParameters             Decode;
	BeamformerFilterBakeParameters             Filter;
	BeamformerDASBakeParameters                DAS;
	BeamformerCoherencyWeightingBakeParameters CoherencyWeighting;
	BeamformerReshapeBakeParameters            Reshape;
} BeamformerShaderBakeParameters;

typedef enum {
	BeamformerStructKind_DecodeBakeParameters             = 0,
	BeamformerStructKind_FilterBakeParameters             = 1,
	BeamformerStructKind_DASBakeParameters                = 2,
	BeamformerStructKind_CoherencyWeightingBakeParameters = 3,
	BeamformerStructKind_ReshapeBakeParameters            = 4,
	BeamformerStructKind_Count,
} BeamformerStructKind;

read_only MetaStructMember *meta_struct_members_by_id[] = {
	(MetaStructMember []){
		{18, 0,  1, 0},
		{18, 4,  1, 0},
		{18, 8,  1, 0},
		{18, 12, 1, 0},
		{18, 16, 1, 0},
		{18, 20, 1, 0},
		{18, 24, 1, 0},
		{18, 28, 1, 0},
		{18, 32, 1, 0},
		{18, 36, 1, 0},
		{18, 40, 1, 0},
	},
	(MetaStructMember []){
		{18, 0,  1, 0},
		{18, 4,  1, 0},
		{8,  8,  1, 0},
		{18, 12, 1, 0},
		{18, 16, 1, 0},
		{18, 20, 1, 0},
		{18, 24, 1, 0},
		{18, 28, 1, 0},
		{18, 32, 1, 0},
		{18, 36, 1, 0},
		{18, 40, 1, 0},
		{18, 44, 1, 0},
	},
	(MetaStructMember []){
		{18, 0,  1, 0},
		{18, 4,  1, 0},
		{18, 8,  1, 0},
		{18, 12, 1, 0},
		{18, 16, 1, 0},
		{18, 20, 1, 0},
		{18, 24, 1, 0},
		{18, 28, 1, 0},
		{18, 32, 1, 0},
		{18, 36, 1, 0},
		{10, 40, 1, 0},
		{18, 44, 1, 0},
		{19, 48, 1, 0},
		{19, 50, 1, 0},
		{19, 52, 1, 0},
		{19, 54, 1, 0},
		{19, 56, 1, 0},
		{19, 58, 1, 0},
		{19, 60, 1, 0},
		{19, 62, 1, 0},
		{18, 64, 1, 0},
		{8,  68, 1, 0},
		{8,  72, 1, 0},
		{8,  76, 1, 0},
		{8,  80, 1, 0},
		{8,  84, 1, 0},
		{18, 88, 1, 0},
		{18, 92, 1, 0},
		{18, 96, 1, 0},
	},
	(MetaStructMember []){
		{18, 0, 1, 0},
		{8,  4, 1, 0},
		{18, 8, 1, 0},
	},
	(MetaStructMember []){
		{18, 0,  1, 0},
		{18, 4,  1, 0},
		{18, 8,  1, 0},
		{18, 12, 1, 0},
		{18, 16, 1, 0},
		{18, 20, 1, 0},
		{18, 24, 1, 0},
		{18, 28, 1, 0},
		{18, 32, 1, 0},
	},
};

read_only str8 *meta_struct_member_names_by_id[] = {
	(str8 []){
		str8_comp("Hadamard"),
		str8_comp("DecodeMode"),
		str8_comp("OutputChannelStride"),
		str8_comp("OutputSampleStride"),
		str8_comp("OutputTransmitStride"),
		str8_comp("ToProcess"),
		str8_comp("TransmitCount"),
		str8_comp("ChunkChannelCount"),
		str8_comp("CooperativeMatrixM"),
		str8_comp("CooperativeMatrixN"),
		str8_comp("CooperativeMatrixK"),
	},
	(str8 []){
		str8_comp("FilterCoefficients"),
		str8_comp("FilterLength"),
		str8_comp("SamplesPerWave"),
		str8_comp("DecimationRate"),
		str8_comp("SampleCount"),
		str8_comp("BatchSampleCount"),
		str8_comp("InputChannelStride"),
		str8_comp("InputSampleStride"),
		str8_comp("InputTransmitStride"),
		str8_comp("OutputChannelStride"),
		str8_comp("OutputSampleStride"),
		str8_comp("OutputTransmitStride"),
	},
	(str8 []){
		str8_comp("Hadamard"),
		str8_comp("IncoherentFrame"),
		str8_comp("SparseElements"),
		str8_comp("TransmitReceiveOrientations"),
		str8_comp("TransducerTransforms"),
		str8_comp("FocusDepths"),
		str8_comp("OriginOffsets"),
		str8_comp("TiltingAngles"),
		str8_comp("AcquisitionByteStride"),
		str8_comp("ChannelByteStride"),
		str8_comp("SampleCount"),
		str8_comp("AcquisitionKind"),
		str8_comp("InterpolationMode"),
		str8_comp("RowReceiveCount"),
		str8_comp("ColumnReceiveCount"),
		str8_comp("ChunkChannelCount"),
		str8_comp("RowChannelCount"),
		str8_comp("ColumnChannelCount"),
		str8_comp("RowTileCount"),
		str8_comp("ColumnTileCount"),
		str8_comp("ReadiGroupCount"),
		str8_comp("SamplingFrequency"),
		str8_comp("SamplesPerWave"),
		str8_comp("SpeedOfSound"),
		str8_comp("TimeOffset"),
		str8_comp("FNumber"),
		str8_comp("OutputSizeX"),
		str8_comp("OutputSizeY"),
		str8_comp("OutputSizeZ"),
	},
	(str8 []){
		str8_comp("IncoherentSum"),
		str8_comp("Scale"),
		str8_comp("OutputVoxels"),
	},
	(str8 []){
		str8_comp("SizeX"),
		str8_comp("SizeY"),
		str8_comp("SizeZ"),
		str8_comp("InputStrideX"),
		str8_comp("InputStrideY"),
		str8_comp("InputStrideZ"),
		str8_comp("OutputStrideX"),
		str8_comp("OutputStrideY"),
		str8_comp("OutputStrideZ"),
	},
};

read_only MetaStructInfo meta_struct_info_by_id[] = {
	{str8_comp("DecodeBakeParameters"),             11, 44,  0},
	{str8_comp("FilterBakeParameters"),             12, 48,  0},
	{str8_comp("DASBakeParameters"),                29, 100, 0},
	{str8_comp("CoherencyWeightingBakeParameters"), 3,  12,  0},
	{str8_comp("ReshapeBakeParameters"),            9,  36,  0},
};

read_only str8 beamformer_shader_names[] = {
	str8_comp("Decode"),
	str8_comp("Filter"),
	str8_comp("Demodulate"),
	str8_comp("DAS"),
	str8_comp("Hilbert"),
	str8_comp("CoherencyWeighting"),
	str8_comp("Reshape"),
	str8_comp("MinMax"),
	str8_comp("Sum"),
	str8_comp("RenderBeamformed"),
};

read_only BeamformerShaderKind beamformer_reloadable_shader_kinds[] = {
	BeamformerShaderKind_Decode,
	BeamformerShaderKind_Filter,
	BeamformerShaderKind_DAS,
	BeamformerShaderKind_CoherencyWeighting,
	BeamformerShaderKind_Reshape,
	BeamformerShaderKind_MinMax,
	BeamformerShaderKind_Sum,
	BeamformerShaderKind_RenderBeamformed,
};

read_only str8 *beamformer_reloadable_shader_files[] = {
	(str8 []){str8_comp("decode.glsl")},
	(str8 []){str8_comp("filter.glsl")},
	(str8 []){str8_comp("das.glsl")},
	(str8 []){str8_comp("coherency_weighting.glsl")},
	(str8 []){str8_comp("reshape.glsl")},
	(str8 []){str8_comp("min_max.glsl")},
	(str8 []){str8_comp("sum.glsl")},
	(str8 []){str8_comp("render_3d.vert.glsl"), str8_comp("render_3d.frag.glsl")},
};

read_only i32 beamformer_shader_reloadable_index_by_shader[] = {
	0,
	1,
	1,
	2,
	-1,
	3,
	4,
	5,
	6,
	7,
};

read_only i32 beamformer_reloadable_compute_shader_info_indices[] = {
	0,
	1,
	2,
};

read_only i32 beamformer_reloadable_compute_helpers_shader_info_indices[] = {
	3,
	4,
	5,
	6,
};

read_only i32 beamformer_reloadable_render_shader_info_indices[] = {
	7,
};

read_only str8 beamformer_shader_global_header_strings[] = {
	str8_comp(""
	"#define DecodeMode_None     0\n"
	"#define DecodeMode_Hadamard 1\n"
	"\n"),
	str8_comp(""
	"#define CooperativeMatrix ((CompileFlags & (1 << 0)) != 0)\n"
	"#define UseSharedMemory   ((CompileFlags & (1 << 1)) != 0)\n"
	"\n"),
	str8_comp(""
	"layout(push_constant, std430) uniform PushConstants {\n"
	"  uint64_t rf_buffer;\n"
	"  uint64_t output_buffer;\n"
	"} pc;\n"
	"\n"),
	str8_comp(""
	"#define ComplexFilter ((CompileFlags & (1 << 0)) != 0)\n"
	"#define Demodulate    ((CompileFlags & (1 << 1)) != 0)\n"
	"\n"),
	str8_comp(""
	"layout(push_constant, std430) uniform PushConstants {\n"
	"  uint64_t input_buffer;\n"
	"  uint64_t output_buffer;\n"
	"} pc;\n"
	"\n"),
	str8_comp(""
	"#define AcquisitionKind_FORCES         0\n"
	"#define AcquisitionKind_UFORCES        1\n"
	"#define AcquisitionKind_HERCULES       2\n"
	"#define AcquisitionKind_RCA_VLS        3\n"
	"#define AcquisitionKind_RCA_TPW        4\n"
	"#define AcquisitionKind_UHERCULES      5\n"
	"#define AcquisitionKind_RACES          6\n"
	"#define AcquisitionKind_EPIC_FORCES    7\n"
	"#define AcquisitionKind_EPIC_UFORCES   8\n"
	"#define AcquisitionKind_EPIC_UHERCULES 9\n"
	"#define AcquisitionKind_Flash          10\n"
	"#define AcquisitionKind_HERO_PA        11\n"
	"#define AcquisitionKind_ULM            12\n"
	"\n"),
	str8_comp(""
	"#define InterpolationMode_Nearest 0\n"
	"#define InterpolationMode_Linear  1\n"
	"#define InterpolationMode_Cubic   2\n"
	"\n"),
	str8_comp(""
	"#define RCAOrientation_None    0\n"
	"#define RCAOrientation_Rows    1\n"
	"#define RCAOrientation_Columns 2\n"
	"\n"),
	str8_comp(""
	"#define CoherencyWeighting ((CompileFlags & (1 << 0)) != 0)\n"
	"#define Sparse             ((CompileFlags & (1 << 1)) != 0)\n"
	"\n"),
	str8_comp(""
	"layout(push_constant, std430) uniform PushConstants {\n"
	"  f32mat4   voxel_transform;\n"
	"  f32vec2   xdc_element_pitch;\n"
	"  uint64_t  rf_data;\n"
	"  uint64_t  output_frame;\n"
	"  uint32_t  channel_offset;\n"
	"  float32_t focus_depth;\n"
	"  float32_t tilting_angle;\n"
	"  float32_t origin_offset;\n"
	"  uint16_t  tx_rx_orientation;\n"
	"  uint16_t  readi_group;\n"
	"} pc;\n"
	"\n"),
	str8_comp(""
	"layout(push_constant, std430) uniform PushConstants {\n"
	"  uint64_t coherent_sum;\n"
	"} pc;\n"
	"\n"),
	str8_comp(""
	"#define Deinterleave ((CompileFlags & (1 << 0)) != 0)\n"
	"#define Interleave   ((CompileFlags & (1 << 1)) != 0)\n"
	"\n"),
	str8_comp(""
	"layout(push_constant, std430) uniform PushConstants {\n"
	"  uint64_t output_buffer;\n"
	"  uint64_t left_input_buffer;\n"
	"  uint64_t right_input_buffer;\n"
	"} pc;\n"
	"\n"),
	str8_comp(""
	"layout(push_constant, std430) uniform PushConstants {\n"
	"  uint64_t  output_data;\n"
	"  uint64_t  input_data;\n"
	"  uint32_t  image_elements;\n"
	"  float32_t scale;\n"
	"} pc;\n"
	"\n"),
	str8_comp(""
	"layout(push_constant, std430) uniform PushConstants {\n"
	"  f32mat4   mvp_matrix;\n"
	"  uint64_t  positions;\n"
	"  uint64_t  normals;\n"
	"  f32vec4   bounding_box_colour;\n"
	"  float32_t bounding_box_fraction;\n"
	"  float32_t db_cutoff;\n"
	"  float32_t threshold;\n"
	"  float32_t gamma;\n"
	"  uint64_t  input_data;\n"
	"  uint32_t  input_size_x;\n"
	"  uint32_t  input_size_y;\n"
	"  uint32_t  input_size_z;\n"
	"  uint32_t  data_kind;\n"
	"} pc;\n"
	"\n"),
};

read_only b8 beamformer_shader_has_primitive[] = {
	0,
	0,
	0,
	0,
	0,
	0,
	0,
	1,
};

read_only b8 beamformer_shader_primitive_is_vertex[] = {
	0,
	0,
	0,
	0,
	0,
	0,
	0,
	1,
};

read_only i32 *beamformer_shader_header_vectors[] = {
	(i32 []){0, 1, 2},
	(i32 []){3, 4},
	(i32 []){5, 6, 7, 8, 9},
	(i32 []){10},
	(i32 []){11, 12},
	0,
	(i32 []){13},
	(i32 []){14},
};

read_only i32 beamformer_shader_header_vector_lengths[] = {
	3,
	2,
	5,
	1,
	2,
	0,
	1,
	1,
};

read_only str8 *beamformer_shader_compile_flag_names[] = {
	(str8 []){
		str8_comp("CooperativeMatrix"),
		str8_comp("UseSharedMemory"),
	},
	(str8 []){
		str8_comp("ComplexFilter"),
		str8_comp("Demodulate"),
	},
	(str8 []){
		str8_comp("CoherencyWeighting"),
		str8_comp("Sparse"),
	},
	0,
	(str8 []){
		str8_comp("Deinterleave"),
		str8_comp("Interleave"),
	},
	0,
	0,
	0,
};

read_only u8 beamformer_shader_compile_flag_counts[] = {
	2,
	2,
	2,
	0,
	2,
	0,
	0,
	0,
};

read_only i32 beamformer_base_shader_to_bake_struct_id[] = {
	0,
	1,
	2,
	3,
	4,
	-1,
	-1,
	-1,
};

read_only u8 beamformer_shader_push_constant_sizes[] = {
	sizeof(BeamformerDecodePushConstants),
	sizeof(BeamformerFilterPushConstants),
	sizeof(BeamformerDASPushConstants),
	sizeof(BeamformerCoherencyWeightingPushConstants),
	sizeof(BeamformerReshapePushConstants),
	0,
	sizeof(BeamformerSumPushConstants),
	sizeof(BeamformerRenderBeamformedPushConstants),
};

#define beamformer_parameter_set_dynamic_field_init_literal \
	.transducer_transforms_offset         = -1u, \
	.sparse_elements_offset               = -1u, \
	.focus_depths_offset                  = -1u, \
	.tilting_angles_offset                = -1u, \
	.origin_offsets_offset                = -1u, \
	.transmit_receive_orientations_offset = -1u, \
	.input_filter_generic_weights_offset  = -1u, \

function void
beamformer_parameter_set_flat_append_dynamic_data(BeamformerParameterSetFlat *f,
                                                  BeamformerParameterSet *ps,
                                                  u32 events, u32 transducer_tile_count, u32 filter_length)
{
	if (f->transducer_transforms_offset != -1u)         memory_copy((u8 *)f + f->transducer_transforms_offset,         ps->transducer_transforms,         transducer_tile_count * sizeof(*ps->transducer_transforms));
	if (f->sparse_elements_offset != -1u)               memory_copy((u8 *)f + f->sparse_elements_offset,               ps->sparse_elements,               events * sizeof(*ps->sparse_elements));
	if (f->focus_depths_offset != -1u)                  memory_copy((u8 *)f + f->focus_depths_offset,                  ps->focus_depths,                  events * sizeof(*ps->focus_depths));
	if (f->tilting_angles_offset != -1u)                memory_copy((u8 *)f + f->tilting_angles_offset,                ps->tilting_angles,                events * sizeof(*ps->tilting_angles));
	if (f->origin_offsets_offset != -1u)                memory_copy((u8 *)f + f->origin_offsets_offset,                ps->origin_offsets,                events * sizeof(*ps->origin_offsets));
	if (f->transmit_receive_orientations_offset != -1u) memory_copy((u8 *)f + f->transmit_receive_orientations_offset, ps->transmit_receive_orientations, events * sizeof(*ps->transmit_receive_orientations));
	if (f->input_filter_generic_weights_offset != -1u)  memory_copy((u8 *)f + f->input_filter_generic_weights_offset,  ps->input_filter_generic_weights,  filter_length * sizeof(*ps->input_filter_generic_weights));
}

function void
beamformer_dynamic_compute_parameter_set_assign_pointers(BeamformerDynamicComputeParameters *dp,
                                                         BeamformerParameterSetFlat *f, u8 *base)
{
	if (f->transducer_transforms_offset != -1u)         dp->transducer_transforms         = (void *)(base + f->transducer_transforms_offset);
	if (f->sparse_elements_offset != -1u)               dp->sparse_elements               = (void *)(base + f->sparse_elements_offset);
	if (f->focus_depths_offset != -1u)                  dp->focus_depths                  = (void *)(base + f->focus_depths_offset);
	if (f->tilting_angles_offset != -1u)                dp->tilting_angles                = (void *)(base + f->tilting_angles_offset);
	if (f->origin_offsets_offset != -1u)                dp->origin_offsets                = (void *)(base + f->origin_offsets_offset);
	if (f->transmit_receive_orientations_offset != -1u) dp->transmit_receive_orientations = (void *)(base + f->transmit_receive_orientations_offset);
	if (f->input_filter_generic_weights_offset != -1u)  dp->input_filter_generic_weights  = (void *)(base + f->input_filter_generic_weights_offset);
}

read_only u8 beamformer_data_kind_element_size[] = {
	2,
	2,
	4,
	4,
	2,
	2,
};

read_only u8 beamformer_data_kind_element_count[] = {
	1,
	2,
	1,
	2,
	1,
	2,
};

read_only u8 beamformer_data_kind_byte_size[] = {
	2 * 1,
	2 * 2,
	4 * 1,
	4 * 2,
	2 * 1,
	2 * 2,
};

read_only b8 beamformer_data_kind_complex[] = {
	0,
	1,
	0,
	1,
	0,
	1,
};

read_only str8 beamformer_data_kind_glsl_type[] = {
	str8_comp("int16_t"),
	str8_comp("i16vec2"),
	str8_comp("float32_t"),
	str8_comp("f32vec2"),
	str8_comp("float16_t"),
	str8_comp("f16vec2"),
};

read_only str8 beamformer_data_kind_str8[] = {
	str8_comp("Int16"),
	str8_comp("Int16Complex"),
	str8_comp("Float32"),
	str8_comp("Float32Complex"),
	str8_comp("Float16"),
	str8_comp("Float16Complex"),
};

read_only f32 beamformer_sampling_mode_samples_per_wave[] = {
	2,
	4,
};

read_only u32 beamformer_acquisition_kind_flags[] = {
	(1*BeamformerAcquisitionKindFlags_FixedTransmits)|(0*BeamformerAcquisitionKindFlags_Sparse)|(0*BeamformerAcquisitionKindFlags_MultiOrientation)|(0*BeamformerAcquisitionKindFlags_MultiDepth)|(0*BeamformerAcquisitionKindFlags_MultiSteering),
	(0*BeamformerAcquisitionKindFlags_FixedTransmits)|(1*BeamformerAcquisitionKindFlags_Sparse)|(0*BeamformerAcquisitionKindFlags_MultiOrientation)|(0*BeamformerAcquisitionKindFlags_MultiDepth)|(0*BeamformerAcquisitionKindFlags_MultiSteering),
	(1*BeamformerAcquisitionKindFlags_FixedTransmits)|(0*BeamformerAcquisitionKindFlags_Sparse)|(0*BeamformerAcquisitionKindFlags_MultiOrientation)|(0*BeamformerAcquisitionKindFlags_MultiDepth)|(0*BeamformerAcquisitionKindFlags_MultiSteering),
	(0*BeamformerAcquisitionKindFlags_FixedTransmits)|(0*BeamformerAcquisitionKindFlags_Sparse)|(1*BeamformerAcquisitionKindFlags_MultiOrientation)|(1*BeamformerAcquisitionKindFlags_MultiDepth)|(1*BeamformerAcquisitionKindFlags_MultiSteering),
	(0*BeamformerAcquisitionKindFlags_FixedTransmits)|(0*BeamformerAcquisitionKindFlags_Sparse)|(1*BeamformerAcquisitionKindFlags_MultiOrientation)|(0*BeamformerAcquisitionKindFlags_MultiDepth)|(1*BeamformerAcquisitionKindFlags_MultiSteering),
	(0*BeamformerAcquisitionKindFlags_FixedTransmits)|(1*BeamformerAcquisitionKindFlags_Sparse)|(0*BeamformerAcquisitionKindFlags_MultiOrientation)|(0*BeamformerAcquisitionKindFlags_MultiDepth)|(0*BeamformerAcquisitionKindFlags_MultiSteering),
	(1*BeamformerAcquisitionKindFlags_FixedTransmits)|(0*BeamformerAcquisitionKindFlags_Sparse)|(0*BeamformerAcquisitionKindFlags_MultiOrientation)|(0*BeamformerAcquisitionKindFlags_MultiDepth)|(0*BeamformerAcquisitionKindFlags_MultiSteering),
	(1*BeamformerAcquisitionKindFlags_FixedTransmits)|(0*BeamformerAcquisitionKindFlags_Sparse)|(0*BeamformerAcquisitionKindFlags_MultiOrientation)|(0*BeamformerAcquisitionKindFlags_MultiDepth)|(0*BeamformerAcquisitionKindFlags_MultiSteering),
	(0*BeamformerAcquisitionKindFlags_FixedTransmits)|(1*BeamformerAcquisitionKindFlags_Sparse)|(0*BeamformerAcquisitionKindFlags_MultiOrientation)|(0*BeamformerAcquisitionKindFlags_MultiDepth)|(0*BeamformerAcquisitionKindFlags_MultiSteering),
	(0*BeamformerAcquisitionKindFlags_FixedTransmits)|(1*BeamformerAcquisitionKindFlags_Sparse)|(0*BeamformerAcquisitionKindFlags_MultiOrientation)|(0*BeamformerAcquisitionKindFlags_MultiDepth)|(0*BeamformerAcquisitionKindFlags_MultiSteering),
	(0*BeamformerAcquisitionKindFlags_FixedTransmits)|(0*BeamformerAcquisitionKindFlags_Sparse)|(1*BeamformerAcquisitionKindFlags_MultiOrientation)|(1*BeamformerAcquisitionKindFlags_MultiDepth)|(1*BeamformerAcquisitionKindFlags_MultiSteering),
	(0*BeamformerAcquisitionKindFlags_FixedTransmits)|(0*BeamformerAcquisitionKindFlags_Sparse)|(0*BeamformerAcquisitionKindFlags_MultiOrientation)|(0*BeamformerAcquisitionKindFlags_MultiDepth)|(0*BeamformerAcquisitionKindFlags_MultiSteering),
	(0*BeamformerAcquisitionKindFlags_FixedTransmits)|(0*BeamformerAcquisitionKindFlags_Sparse)|(0*BeamformerAcquisitionKindFlags_MultiOrientation)|(0*BeamformerAcquisitionKindFlags_MultiDepth)|(0*BeamformerAcquisitionKindFlags_MultiSteering),
};

read_only str8 beamformer_acquisition_kind_strings[] = {
	str8_comp("FORCES"),
	str8_comp("UFORCES"),
	str8_comp("HERCULES"),
	str8_comp("VLS"),
	str8_comp("TPW"),
	str8_comp("UHERCULES"),
	str8_comp("RACES"),
	str8_comp("EPIC-FORCES"),
	str8_comp("EPIC-UFORCES"),
	str8_comp("EPIC-UHERCULES"),
	str8_comp("Flash"),
	str8_comp("HERO-PA"),
	str8_comp("ULM"),
};

read_only u8 beamformer_contrast_mode_samples[] = {
	1,
	3,
};

read_only str8 beamformer_contrast_mode_strings[] = {
	str8_comp("None"),
	str8_comp("A1S2"),
};

read_only str8 beamformer_view_plane_tag_strings[] = {
	str8_comp("XZ"),
	str8_comp("YZ"),
	str8_comp("XY"),
	str8_comp("Arbitrary"),
};

read_only str8 beamformer_emission_kind_strings[] = {
	str8_comp("Sine"),
	str8_comp("Chirp"),
};

read_only str8 beamformer_interpolation_mode_strings[] = {
	str8_comp("Nearest"),
	str8_comp("Linear"),
	str8_comp("Cubic"),
};

read_only u8 beamformer_data_stride_indices[BeamformerDataLayout_Count][3] = {
	[BeamformerDataLayout_ChannelEventSample] = {BeamformerRFDimension_Channels, BeamformerRFDimension_Events,   BeamformerRFDimension_Samples},
	[BeamformerDataLayout_ChannelSampleEvent] = {BeamformerRFDimension_Channels, BeamformerRFDimension_Samples,  BeamformerRFDimension_Events},
	[BeamformerDataLayout_EventChannelSample] = {BeamformerRFDimension_Events,   BeamformerRFDimension_Channels, BeamformerRFDimension_Samples},
	[BeamformerDataLayout_SampleChannelEvent] = {BeamformerRFDimension_Samples,  BeamformerRFDimension_Channels, BeamformerRFDimension_Events},
};

