/* See LICENSE for license details. */

typedef struct {
	str8     *data;
	da_count  count;
	da_count  capacity;
} str8_list;

function str8
str8_chop(str8 *in, i64 count)
{
	count = Clamp(count, 0, in->length);
	str8 result = {.data = in->data, .length = count};
	in->data   += count;
	in->length -= count;
	return result;
}

function void
str8_split(str8 str, str8 *left, str8 *right, u8 byte)
{
	i64 i;
	for (i = 0; i < str.length; i++) if (str.data[i] == byte) break;

	if (left) *left = (str8){.data = str.data, .length = i};
	if (right) {
		right->data   = str.data + i + 1;
		right->length = Max(0, str.length - (i + 1));
	}
}

function str8
str8_trim(str8 in)
{
	str8 result = in;
	for (i64 i = 0; i < in.length && *result.data == ' '; i++) result.data++;
	result.length -= result.data - in.data;
	for (; result.length > 0 && result.data[result.length - 1] == ' '; result.length--);
	return result;
}

/////////////////////////
// META FILE LOADER

#define META_CURRENT_LOCATION (MetaLocation){__LINE__, 0}
typedef struct { u32 line, column; } MetaLocation;

typedef struct { da_count value; } MetaEntityID;

typedef struct {
	da_count *data;
	da_count  count;
	da_count  capacity;
} MetaIDList;

typedef enum {
	MetaExpansionPartKind_Alignment,
	MetaExpansionPartKind_Conditional,
	MetaExpansionPartKind_EvalKind,
	MetaExpansionPartKind_EvalKindCount,
	MetaExpansionPartKind_Reference,
	MetaExpansionPartKind_String,
} MetaExpansionPartKind;

typedef enum {
	MetaExpansionConditionalArgumentKind_Invalid,
	MetaExpansionConditionalArgumentKind_Number,
	MetaExpansionConditionalArgumentKind_Evaluation,
	MetaExpansionConditionalArgumentKind_Reference,
} MetaExpansionConditionalArgumentKind;

typedef struct {
	MetaExpansionConditionalArgumentKind kind;
	union {
		str8 *strings;
		i64 number;
	};
} MetaExpansionConditionalArgument;

typedef enum {
	MetaExpansionOperation_Invalid,
	MetaExpansionOperation_LessThan,
	MetaExpansionOperation_GreaterThan,
} MetaExpansionOperation;

typedef struct {
	MetaExpansionConditionalArgument lhs;
	MetaExpansionConditionalArgument rhs;
	MetaExpansionOperation           op;
	u32 instruction_skip;
} MetaExpansionConditional;

typedef struct {
	MetaExpansionPartKind kind;
	union {
		str8  string;
		str8 *strings;
		MetaExpansionConditional conditional;
	};
} MetaExpansionPart;
DA_STRUCT(MetaExpansionPart, MetaExpansionPart);

typedef enum {
	MetaEmitOperationKind_Expand,
	MetaEmitOperationKind_FileBytes,
	MetaEmitOperationKind_String,
} MetaEmitOperationKind;

typedef struct {
	MetaExpansionPart *parts;
	u32      part_count;
	da_count table_entity_id;
} MetaEmitOperationExpansion;

typedef struct {
	union {
		str8 string;
		MetaEmitOperationExpansion expansion_operation;
	};
	MetaEmitOperationKind kind;
	MetaLocation          location;
} MetaEmitOperation;

typedef struct {
	MetaEmitOperation *data;
	da_count count;
	da_count capacity;

	str8 filename;
} MetaEmitOperationList;

typedef struct {
	MetaEmitOperationList *data;
	da_count count;
	da_count capacity;
} MetaEmitOperationListSet;

typedef enum {
	MetaShaderKind_Alias,
	MetaShaderKind_Compute,
	MetaShaderKind_Render,
	MetaShaderKind_Count,
} MetaShaderKind;

typedef enum {
	MetaShaderPrimitiveKind_Mesh,
	MetaShaderPrimitiveKind_Vertex,
	MetaShaderPrimitiveKind_Count,
} MetaShaderPrimitiveKind;

typedef struct {
	MetaShaderPrimitiveKind kind;
} MetaRenderShader;

typedef struct {
	MetaShaderKind kind;
	MetaIDList     entity_reference_ids;
	str8           files[2];
	union {
		MetaEntityID      alias_parent_id;
		MetaRenderShader  render;
	};
} MetaShader;

#define META_STRUCT_FIELDS \
	X(Name,     name) \
	X(Type,     type) \
	X(Elements, elements) \

#define X(id, ...) MetaStructField_##id,
typedef enum {META_STRUCT_FIELDS} MetaStructFields;
#undef X

typedef struct {
	str8  *fields;
	str8 **entries;
	u32    field_count;
	u32    entry_count;
	union {
		i32 struct_info_id;
	};
} MetaTable;

typedef enum {
	MetaConstantKind_Integer,
	MetaConstantKind_Float,
	MetaConstantKind_Count,
} MetaConstantKind;

typedef struct {
	MetaConstantKind kind;
	u32 name_id;
	union {
		u64 U64;
		f64 F64;
	};
} MetaConstant;

typedef struct {
	str8         reference_name;
	MetaEntityID resolved_id;
	da_count     reference_count;

	// NOTE: only used for namespacing MATLAB unions
	str8         scope_name;
} MetaEntityReference;

// X(name, is_table, is_struct, struct_reference_target)
#define META_ENTITY_KIND_LIST \
	X(Nil,                0, 0, 0) \
	X(List,               0, 0, 0) \
	X(BakeParameters,     1, 1, 0) \
	X(Constant,           0, 0, 0) \
	X(Enumeration,        1, 0, 1) \
	X(Flags,              1, 0, 1) \
	X(PushConstants,      1, 1, 0) \
	X(Reference,          0, 0, 0) \
	X(ReferenceReference, 0, 0, 0) \
	X(Shader,             0, 0, 0) \
	X(ShaderGroup,        0, 0, 0) \
	X(Struct,             1, 1, 1) \
	X(Table,              1, 0, 0) \
	X(Union,              1, 1, 1) \

// X(EntityKind, AllowReferences, Emit)
#define META_STRUCT_MAP_LIST \
	X(BakeParameters, 0, 1) \
	X(PushConstants,  0, 1) \
	X(Struct,         1, 1) \
	X(Union,          1, 0) \

// X(EntityKind, ...)
#define META_ENUM_KIND_LIST \
	X(Enumeration) \
	X(Flags) \

typedef enum {
	#define X(name, ...) MetaEntityKind_ ##name,
	META_ENTITY_KIND_LIST
	#undef X
	MetaEntityKind_Count,
} MetaEntityKind;

typedef struct {
	MetaEntityKind kind;
	MetaEntityID   parent;
	MetaEntityID   first_child;
	MetaEntityID   next_sibling;
	MetaEntityID   previous_sibling;
	MetaLocation   location;
	union {
		MetaConstant        constant;
		MetaEntityReference reference;
		MetaShader          shader;
		MetaTable           table;
	};
} MetaEntity;
DA_STRUCT(MetaEntity, MetaEntity);

typedef enum {
	MetaBuildStructMemberFlag_ReferenceType     = 1 << 0,
	MetaBuildStructMemberFlag_ReferenceElements = 1 << 1,
	MetaBuildStructMemberFlag_EnumerationCount  = 1 << 2,
} MetaBuildStructMemberFlags;

typedef struct {
	MetaStructInfo info;

	str8 *members;
	i32  *type_ids;
	i32  *elements;

	MetaBuildStructMemberFlags *member_flags;

	MetaEntityID entity;
	MetaLocation location;
} MetaStruct;

#define META_EMIT_LANG_LIST \
	X(C)        \
	X(CLibrary) \
	X(MATLAB)

typedef enum {
	#define X(k, ...) MetaEmitLang_## k,
	META_EMIT_LANG_LIST
	#undef X
	MetaEmitLang_Count,
} MetaEmitLang;

typedef struct {
	Arena *arena, *scratch;

	str8 filename;
	str8 directory;
	str8 fullpath;

	MetaEntityID                 library_entity;
	MetaEntityID                 matlab_entity;

	// NOTE(rnp): arrays of entity ids sorted by kind and counted by entity_kind_counts
	da_count                    *entity_kind_ids[MetaEntityKind_Count];

	da_count                     entity_kind_counts[MetaEntityKind_Count];
	str8_list                    entity_names;
	MetaEntityList               entities;

	// NOTE(rnp): list of all entities referenced by shaders. needed for header string baking
	MetaIDList                   shader_entity_references;

	// NOTE(rnp): fully resolved structs
	MetaStruct                  *struct_infos;
	u32                          struct_infos_count;

	// NOTE(rnp): dumb jank to support treating CudaHilbert/CudaDecode as shaders and
	// allowing shader names to alias.
	da_count                     base_shader_count;
	da_count                    *base_shader_ids;
	// NOTE(rnp): map index in the entity_kind_ids[MetaEntityKind_Shader] to base_shader_ids index
	da_count                    *base_shader_id_map;

	MetaEmitOperationListSet     emit_sets[MetaEmitLang_Count];
} MetaContext;

#define META_ENTRY_KIND_LIST \
	X(Invalid) \
	X(Array) \
	X(Bake) \
	X(BeginScope) \
	X(Constant) \
	X(Embed) \
	X(Emit) \
	X(EndScope) \
	X(Enumeration) \
	X(Expand) \
	X(Flags) \
	X(FragmentShader) \
	X(Library) \
	X(MATLAB) \
	X(PushConstants) \
	X(RenderShader) \
	X(Shader) \
	X(ShaderAlias) \
	X(ShaderGroup) \
	X(String) \
	X(Struct) \
	X(Table) \
	X(Union) \
	X(VertexShader) \

typedef enum {
	#define X(k, ...) MetaEntryKind_## k,
	META_ENTRY_KIND_LIST
	#undef X
	MetaEntryKind_Count,
} MetaEntryKind;

#define X(k, ...) #k,
read_only char *meta_entry_kind_strings[] = {META_ENTRY_KIND_LIST};
#undef X

#define X(name, ...) str8_comp(#name),
read_only str8 meta_entity_kind_names[] = {META_ENTITY_KIND_LIST};
#undef X
#define X(_n, table, ...) table,
read_only b8 meta_entity_kind_is_table[] = {META_ENTITY_KIND_LIST};
#undef X
#define X(_n, _t, s, ...) s,
read_only b8 meta_entity_kind_is_struct[] = {META_ENTITY_KIND_LIST};
#undef X
#define X(_n, _t, _s, srt, ...) srt,
read_only b8 meta_entity_kind_struct_reference_target[] = {META_ENTITY_KIND_LIST};
#undef X

#define X(k, ...) MetaEntityKind_##k,
read_only MetaEntityKind meta_struct_entity_kinds[] = {META_STRUCT_MAP_LIST};
#undef X
#define X(_k, allow, ...) allow,
read_only b8 meta_struct_allow_references[] = {META_STRUCT_MAP_LIST};
#undef X
#define X(_k, _a, emit, ...) emit,
read_only b8 meta_struct_emit[] = {META_STRUCT_MAP_LIST};
#undef X

#define X(k, ...) str8_comp(#k),
read_only str8 meta_kind_meta_types[] = {META_KIND_LIST};
#undef X

#define X(k, ...) MetaEntityKind_##k,
read_only MetaEntityKind meta_enum_entity_kinds[] = {META_ENUM_KIND_LIST};
#undef X

#define META_ENTRY_ARGUMENT_KIND_LIST \
	X(None)   \
	X(String) \
	X(Array)

#define X(k, ...) MetaEntryArgumentKind_## k,
typedef enum {META_ENTRY_ARGUMENT_KIND_LIST} MetaEntryArgumentKind;
#undef X

typedef struct {
	MetaEntryArgumentKind kind;
	MetaLocation          location;
	union {
		str8 string;
		struct {
			str8 *strings;
			u64   count;
		};
	};
} MetaEntryArgument;

typedef struct {
	MetaEntryKind      kind;
	u32                argument_count;
	MetaEntryArgument *arguments;
	str8               name;
	MetaLocation       location;
} MetaEntry;

typedef struct {
	MetaEntry *data;
	da_count   count;
	da_count   capacity;
	str8       raw;
} MetaEntryStack;

#define META_PARSE_TOKEN_LIST \
	X('@', Entry)      \
	X('`', RawString)  \
	X('(', BeginArgs)  \
	X(')', EndArgs)    \
	X('[', BeginArray) \
	X(']', EndArray)   \
	X('{', BeginScope) \
	X('}', EndScope)

typedef enum {
	MetaParseToken_EOF,
	MetaParseToken_String,
	#define X(__1, kind, ...) MetaParseToken_## kind,
	META_PARSE_TOKEN_LIST
	#undef X
	MetaParseToken_Count,
} MetaParseToken;

typedef union {
	MetaEntryKind kind;
	str8          string;
} MetaParseUnion;

typedef struct {
	str8 s;
	MetaLocation location;
} MetaParsePoint;

typedef struct {
	MetaParsePoint p;
	MetaParseUnion u;
	MetaParsePoint save_point;
} MetaParser;

global char    *compiler_file;
global jmp_buf  compiler_jmp_buf;

#define meta_parser_save(v)    (v)->save_point = (v)->p
#define meta_parser_restore(v) swap((v)->p, (v)->save_point)
#define meta_parser_commit(v)  meta_parser_restore(v)

#define meta_compiler_message(format, ...) \
	fprintf(stderr, format, ##__VA_ARGS__)

#define meta_compiler_error_message(loc, format, ...) \
	fprintf(stderr, "%s:%u:%u: error: "format, compiler_file, \
	        loc.line + 1, loc.column + 1, ##__VA_ARGS__)

#define meta_compiler_error(loc, format, ...) do { \
	meta_compiler_error_message(loc, format, ##__VA_ARGS__); \
	meta_error(); \
} while (0)

#define meta_entry_error(e, ...) meta_entry_error_column((e), (i32)(e)->location.column, __VA_ARGS__)
#define meta_entry_error_column(e, column, ...) do { \
	meta_compiler_error_message((e)->location, __VA_ARGS__); \
	meta_entry_print((e), 2 * (column), 0); \
	meta_error(); \
} while(0)

#define meta_entry_pair_error(e, prefix, base_kind) \
	meta_entry_error(e, prefix"@%s() in @%s()\n", \
	                 meta_entry_kind_strings[(e)->kind], \
	                 meta_entry_kind_strings[(base_kind)])

#define meta_entry_nesting_error(e, base_kind) meta_entry_pair_error(e, "invalid nesting: ", base_kind)

#define meta_entry_error_location(e, loc, ...) do { \
	meta_compiler_error_message((loc), __VA_ARGS__); \
	meta_entry_print((e), 1, (i32)(loc).column); \
	meta_error(); \
} while (0)

function no_return void
meta_error(void)
{
	assert(0);
	longjmp(compiler_jmp_buf, 1);
}

function void
meta_entry_print(MetaEntry *e, i32 indent, i32 caret)
{
	const char *kind = meta_entry_kind_strings[e->kind];
	if (e->kind == MetaEntryKind_BeginScope) kind = "{";
	if (e->kind == MetaEntryKind_EndScope)   kind = "}";

	fprintf(stderr, "%*s@%s", indent, "", kind);

	if (e->argument_count) {
		fprintf(stderr, "(");
		for (u32 i = 0; i < e->argument_count; i++) {
			MetaEntryArgument *a = e->arguments + i;
			if (i != 0) fprintf(stderr, " ");
			if (a->kind == MetaEntryArgumentKind_Array) {
				fprintf(stderr, "[");
				for (u64 j = 0; j < a->count; j++) {
					if (j != 0) fprintf(stderr, " ");
					fprintf(stderr, "%.*s", (i32)a->strings[j].length, a->strings[j].data);
				}
				fprintf(stderr, "]");
			} else {
				fprintf(stderr, "%.*s", (i32)a->string.length, a->string.data);
			}
		}
		fprintf(stderr, ")");
	}
	if (e->name.length) fprintf(stderr, " %.*s", (i32)e->name.length, e->name.data);

	if (caret >= 0) fprintf(stderr, "\n%*s^", indent + caret, "");

	fprintf(stderr, "\n");
}

function i64
meta_lookup_string_slow(const str8 *strings, i64 string_count, str8 s)
{
	// TODO(rnp): obviously this is slow
	i64 result = -1;
	for (i64 i = 0; i < string_count; i++) {
		if (str8_equal(s, strings[i])) {
			result = i;
			break;
		}
	}
	return result;
}

function MetaEntryKind
meta_entry_kind_from_string(str8 s)
{
	#define X(k, ...) str8_comp(#k),
	read_only str8 kinds[] = {META_ENTRY_KIND_LIST};
	#undef X
	MetaEntryKind result = MetaEntryKind_Invalid;
	i64 id = meta_lookup_string_slow(kinds + 1, countof(kinds) - 1, s);
	if (id > 0) result = (MetaEntryKind)(id + 1);
	return result;
}

function void
meta_parser_trim(MetaParser *p)
{
	u8 *s, *end = p->p.s.data + p->p.s.length;
	b32 done    = 0;
	b32 comment = 0;
	for (s = p->p.s.data; !done && s != end;) {
		switch (*s) {
		case '\r': case '\t': case ' ':
		{
			p->p.location.column++;
		}break;
		case '\n':{ p->p.location.line++; p->p.location.column = 0; comment = 0; }break;
		case '/':{
			comment |= ((s + 1) != end && s[1] == '/');
			if (comment) s++;
		} /* FALLTHROUGH */
		default:{done = !comment;}break;
		}
		if (!done) s++;
	}
	p->p.s.data   = s;
	p->p.s.length = end - s;
}

function str8
meta_parser_extract_raw_string(MetaParser *p)
{
	str8 result = {.data = p->p.s.data};
	for (; result.length < p->p.s.length; result.length++) {
		u8 byte = p->p.s.data[result.length];
		p->p.location.column++;
		if (byte == '`') {
			break;
		} else if (byte == '\n') {
			p->p.location.column = 0;
			p->p.location.line++;
		}
	}
	p->p.s.data   += (result.length + 1);
	p->p.s.length -= (result.length + 1);
	return result;
}

function str8
meta_parser_extract_string(MetaParser *p)
{
	str8 result = {.data = p->p.s.data};
	for (; result.length < p->p.s.length; result.length++) {
		b32 done = 0;
		switch (p->p.s.data[result.length]) {
		#define X(t, ...) case t:
		META_PARSE_TOKEN_LIST
		#undef X
		case ' ': case '\n': case '\r': case '\t':
		{done = 1;}break;
		case '/':{
			done = (result.length + 1 < p->p.s.length) && (p->p.s.data[result.length + 1] == '/');
		}break;
		default:{}break;
		}
		if (done) break;
	}
	p->p.location.column += (u32)result.length;
	p->p.s.data          += result.length;
	p->p.s.length        -= result.length;
	return result;
}

function str8
meta_parser_token_name(MetaParser *p, MetaParseToken t)
{
	str8 result = str8("\"invalid\"");
	read_only str8 names[MetaParseToken_Count] = {
		[MetaParseToken_EOF] = str8_comp("\"EOF\""),
		#define X(k, v, ...) [MetaParseToken_## v] = str8_comp(#k),
		META_PARSE_TOKEN_LIST
		#undef X
	};
	if (t >= 0 && t < countof(names))  result = names[t];
	if (t == MetaParseToken_String)    result = p->u.string;
	if (t == MetaParseToken_RawString) result = (str8){.data = p->u.string.data - 1, .length = p->u.string.length + 1};
	return result;
}

function MetaParseToken
meta_parser_token(MetaParser *p)
{
	MetaParseToken result = MetaParseToken_EOF;
	meta_parser_save(p);
	if (p->p.s.length > 0) {
		b32 chop = 1;
		switch (p->p.s.data[0]) {
		#define X(t, kind, ...) case t:{ result = MetaParseToken_## kind; }break;
		META_PARSE_TOKEN_LIST
		#undef X
		default:{ result = MetaParseToken_String; chop = 0; }break;
		}
		if (chop) { str8_chop(&p->p.s, 1); p->p.location.column++; }

		if (result != MetaParseToken_RawString) meta_parser_trim(p);
		switch (result) {
		case MetaParseToken_RawString:{ p->u.string = meta_parser_extract_raw_string(p); }break;
		case MetaParseToken_String:{    p->u.string = meta_parser_extract_string(p);     }break;

		/* NOTE(rnp): '{' and '}' are shorthand for @BeginScope and @EndScope */
		case MetaParseToken_BeginScope:{ p->u.kind = MetaEntryKind_BeginScope; }break;
		case MetaParseToken_EndScope:{   p->u.kind = MetaEntryKind_EndScope;   }break;

		/* NOTE(rnp): loose '[' implies implicit @Array() */
		case MetaParseToken_BeginArray:{ p->u.kind = MetaEntryKind_Array; }break;

		case MetaParseToken_Entry:{
			str8 kind = meta_parser_extract_string(p);
			p->u.kind = meta_entry_kind_from_string(kind);
			if (p->u.kind == MetaEntryKind_Invalid) {
				meta_compiler_error(p->p.location, "invalid keyword: @%.*s\n", (i32)kind.length, kind.data);
			}
		}break;
		default:{}break;
		}
		meta_parser_trim(p);
	}

	return result;
}

function MetaParseToken
meta_parser_peek_token(MetaParser *p)
{
	MetaParseToken result = meta_parser_token(p);
	meta_parser_restore(p);
	return result;
}

function void
meta_parser_unexpected_token(MetaParser *p, MetaParseToken t)
{
	meta_parser_restore(p);
	str8 token_name = meta_parser_token_name(p, t);
	meta_compiler_error(p->p.location, "unexpected token: %.*s\n", (i32)token_name.length, token_name.data);
}

function void
meta_parser_fill_argument_array(MetaParser *p, MetaEntryArgument *array, Arena *arena)
{
	str8_list strings = {0};
	array->kind     = MetaEntryArgumentKind_Array;
	array->location = p->p.location;
	for (MetaParseToken token = meta_parser_token(p);
	     token != MetaParseToken_EndArray;
	     token = meta_parser_token(p))
	{
		switch (token) {
		case MetaParseToken_RawString:
		case MetaParseToken_String:
		{
			*da_push(arena, &strings) = p->u.string;
		}break;
		default:{ meta_parser_unexpected_token(p, token); }break;
		}
	}
	array->strings = strings.data;
	array->count   = strings.count;
	arena_pop(arena, (strings.capacity - strings.count) * sizeof(*strings.data));
}

function void
meta_parser_arguments(MetaParser *p, MetaEntry *e, Arena *arena)
{
	if (meta_parser_peek_token(p) == MetaParseToken_BeginArgs) {
		meta_parser_commit(p);

		struct {
			MetaEntryArgument *data;
			da_count count;
			da_count capacity;
		} arguments = {0};

		for (MetaParseToken token = meta_parser_token(p);
		     token != MetaParseToken_EndArgs;
		     token = meta_parser_token(p))
		{
			MetaEntryArgument *arg = da_push(arena, &arguments);
			switch (token) {
			case MetaParseToken_RawString:
			case MetaParseToken_String:
			{
				arg->kind     = MetaEntryArgumentKind_String;
				arg->string   = p->u.string;
				arg->location = p->p.location;
			}break;
			case MetaParseToken_BeginArray:{
				meta_parser_fill_argument_array(p, arg, arena);
			}break;
			default:{ meta_parser_unexpected_token(p, token); }break;
			}
		}
		e->arguments      = arguments.data;
		e->argument_count = arguments.count;
		// TODO(rnp): we should count arguments first so that we don't need to leave a hole
		//arena_pop(arena, (arguments.capacity - arguments.count) * sizeof(*arguments.data));
	}
}

typedef struct {
	MetaEntry *start;
	MetaEntry *one_past_last;
	i64 consumed;
} MetaEntryScope;

function MetaEntryScope
meta_entry_extract_scope(MetaEntry *base, i64 entry_count)
{
	assert(base->kind != MetaEntryKind_BeginScope && base->kind != MetaEntryKind_EndScope);
	assert(entry_count > 0);

	MetaEntryScope result = {.start = base + 1, .consumed = 1};
	i64 sub_scope = 0;
	for (MetaEntry *e = result.start; result.consumed < entry_count; result.consumed++, e++) {
		switch (e->kind) {
		case MetaEntryKind_BeginScope:{ sub_scope++; }break;
		case MetaEntryKind_EndScope:{   sub_scope--; }break;
		default:{}break;
		}
		if (sub_scope == 0) break;
	}

	if (sub_scope != 0)
		meta_entry_error(base, "unclosed scope for entry\n");

	result.one_past_last = base + result.consumed;
	if (result.start->kind == MetaEntryKind_BeginScope) result.start++;
	if (result.one_past_last == result.start) result.one_past_last++;

	return result;
}

function MetaEntryStack
meta_entry_stack_from_file(Arena *arena, char *file)
{
	MetaParser     parser = {.p.s = os_read_entire_file(arena, file)};
	MetaEntryStack result = {.raw = parser.p.s};

	compiler_file = file;

	meta_parser_trim(&parser);

	for (MetaParseToken token = meta_parser_token(&parser);
	     token != MetaParseToken_EOF;
	     token = meta_parser_token(&parser))
	{
		MetaEntry *e = da_push(arena, &result);
		switch (token) {
		case MetaParseToken_String:
		case MetaParseToken_RawString:
		{
			e->kind     = MetaEntryKind_String;
			e->location = parser.save_point.location;
			e->name     = parser.u.string;
		}break;

		case MetaParseToken_BeginScope:
		case MetaParseToken_EndScope:
		{
			e->kind     = parser.u.kind;
			e->location = parser.save_point.location;
		}break;

		case MetaParseToken_BeginArray:
		case MetaParseToken_Entry:
		{
			e->kind     = parser.u.kind;
			e->location = parser.save_point.location;

			if (token == MetaParseToken_Entry)
				meta_parser_arguments(&parser, e, arena);

			if (token == MetaParseToken_BeginArray) {
				MetaEntryArgument *a = e->arguments = push_struct(arena, MetaEntryArgument);
				e->argument_count = 1;
				meta_parser_fill_argument_array(&parser, a, arena);
			}

			if (meta_parser_peek_token(&parser) == MetaParseToken_String) {
				meta_parser_commit(&parser);
				e->name = parser.u.string;
			}
		}break;

		default:{ meta_parser_unexpected_token(&parser, token); }break;
		}
	}

	return result;
}

#define meta_entry_argument_expected(e, ...) \
	meta_entry_argument_expected_((e), arg_list(str8, __VA_ARGS__))
function void
meta_entry_argument_expected_(MetaEntry *e, str8 *args, u64 count)
{
	if (e->argument_count != count) {
		meta_compiler_error_message(e->location, "incorrect argument count for entry %s() got: %u expected: %u\n",
		                            meta_entry_kind_strings[e->kind], e->argument_count, (u32)count);
		fprintf(stderr, "  format: @%s(", meta_entry_kind_strings[e->kind]);
		for EachIndex(count, it) {
			if (it != 0) fprintf(stderr, ", ");
			fprintf(stderr, "%.*s", (i32)args[it].length, args[it].data);
		}
		fprintf(stderr, ")\n");
		meta_error();
	}
}

function MetaEntryArgument
meta_entry_argument_expect(MetaEntry *e, u32 index, MetaEntryArgumentKind kind)
{
	#define X(k, ...) #k,
	read_only char *kinds[] = {META_ENTRY_ARGUMENT_KIND_LIST};
	#undef X

	assert(e->argument_count > index);
	MetaEntryArgument result = e->arguments[index];

	if (result.kind != kind) {
		meta_entry_error_location(e, result.location, "unexpected argument kind: expected %s but got: %s\n",
		                          kinds[kind], kinds[result.kind]);
	}

	if (kind == MetaEntryArgumentKind_Array && result.count == 0)
		meta_entry_error_location(e, result.location, "array arguments must have at least 1 element\n");

	return result;
}

function MetaEntityID
meta_root_entity_id(MetaContext *ctx)
{
	MetaEntityID result = {0};
	return result;
}

function da_count
meta_lookup_id_slow(da_count *v, da_count count, da_count id)
{
	// TODO(rnp): obviously this is slow
	da_count result = -1;
	for (da_count i = 0; i < count; i++) {
		if (id == v[i]) {
			result = i;
			break;
		}
	}
	return result;
}

function da_count
meta_intern_string(MetaContext *ctx, str8_list *sv, str8 s)
{
	da_count result = meta_lookup_string_slow(sv->data, sv->count, s);
	if (result < 0) {
		*da_push(ctx->arena, sv) = s;
		result = sv->count - 1;
	}
	return result;
}

function da_count
meta_intern_id(MetaContext *ctx, MetaIDList *v, da_count id)
{
	da_count result = meta_lookup_id_slow(v->data, v->count, id);
	if (result < 0) {
		*da_push(ctx->arena, v) = id;
		result = v->count - 1;
	}
	return result;
}

function MetaEntity *
meta_entity(MetaContext *ctx, MetaEntityID id)
{
	assert(id.value != 0 && id.value < ctx->entities.count);
	MetaEntity *result = ctx->entities.data + id.value;
	return result;
}

function MetaEntityID
meta_intern_entity(MetaContext *ctx, str8 name, MetaEntityKind kind, MetaEntityID parent,
                   MetaLocation location, b32 allow_existing)
{
	MetaEntityID result = {0};
	assert(ctx->entities.data[0].kind == MetaEntityKind_Nil);
	assert(Between(kind, MetaEntityKind_Nil + 1, MetaEntityKind_Count - 1));

	da_count name_id = meta_intern_string(ctx, &ctx->entity_names, name);
	if (name_id < ctx->entities.count && ctx->entities.data[name_id].kind != kind) {
		str8 old_kind = meta_entity_kind_names[ctx->entities.data[name_id].kind];
		str8 new_kind = meta_entity_kind_names[kind];
		meta_compiler_error_message(location, "attempting to redefine %.*s as kind %.*s\n",
		                            (i32)name.length, name.data, (i32)new_kind.length, new_kind.data);
		meta_compiler_error_message(ctx->entities.data[name_id].location, "previously defined as kind %.*s\n",
		                            (i32)old_kind.length, old_kind.data);
		meta_error();
	} else if (name_id < ctx->entities.count && !allow_existing) {
		meta_compiler_error_message(location, "redefinition of %.*s\n", (i32)name.length, name.data);
		meta_compiler_error_message(ctx->entities.data[name_id].location, "previously defined here\n");
		meta_error();
	} else {
		if (name_id < ctx->entities.count) {
			result.value = name_id;
		} else {
			ctx->entity_kind_counts[kind]++;
			MetaEntity *new = da_push(ctx->arena, &ctx->entities);
			new->location = location;
			result.value = da_index(new, &ctx->entities);
		}

		MetaEntity *e = ctx->entities.data + result.value;
		e->kind       = kind;
		e->parent     = parent;

		MetaEntity *p = ctx->entities.data + parent.value;
		e->next_sibling = p->first_child;
		p->first_child = result;

		if (e->next_sibling.value == 0)
			e->next_sibling = p->first_child;

		e->previous_sibling = ctx->entities.data[e->next_sibling.value].previous_sibling;
		ctx->entities.data[e->next_sibling.value].previous_sibling = result;
		ctx->entities.data[e->previous_sibling.value].next_sibling = result;
	}

	return result;
}

function void
meta_pack_constant(MetaContext *ctx, MetaEntry *e)
{
	assert(e->kind == MetaEntryKind_Constant);

	MetaEntityID entity_id = meta_intern_entity(ctx, e->name, MetaEntityKind_Constant,
	                                            meta_root_entity_id(ctx), e->location, 0);

	meta_entry_argument_expected(e, str8("value"));
	str8 value = meta_entry_argument_expect(e, 0, MetaEntryArgumentKind_String).string;

	NumberConversion number = number_from_str8(value);
	if (number.result != NumberConversionResult_Success || number.unparsed.length != 0) {
		meta_compiler_error(e->location, "Invalid integer in definition of Constant '%.*s': %.*s\n",
		                    (i32)e->name.length, e->name.data, (i32)value.length, value.data);
	}

	MetaEntity *entity = meta_entity(ctx, entity_id);
	if (number.kind == NumberConversionKind_Float) {
		entity->constant.kind = MetaConstantKind_Float;
		entity->constant.F64  = number.F64;
	} else {
		entity->constant.kind = MetaConstantKind_Integer;
		entity->constant.U64  = number.U64;
	}
}


function void
meta_entity_resolve_references(MetaContext *ctx, da_count *ids, u64 id_count)
{
	for EachIndex(id_count, it) {
		MetaEntity *e = meta_entity(ctx, (MetaEntityID){ids[it]});
		switch (e->kind) {
		InvalidDefaultCase;
		case MetaEntityKind_ReferenceReference:{
			MetaEntity *r = meta_entity(ctx, e->reference.resolved_id);
			ids[it] = r->reference.resolved_id.value;
		}break;
		}
	}
}

function MetaEmitLang
meta_map_emit_lang(str8 lang, MetaEntry *e)
{
	#define X(k, ...) str8_comp(#k),
	read_only str8 meta_lang_strings[] = {META_EMIT_LANG_LIST};
	#undef X

	i64 id = meta_lookup_string_slow(meta_lang_strings, MetaEmitLang_Count, lang);
	if (id < 0) {
		#define X(k, ...) #k ", "
		meta_entry_error(e, "Unknown Emit Language: '%.*s'\nPossible Values: "
		                 META_EMIT_LANG_LIST "\n", (i32)lang.length, lang.data);
		#undef X
	}
	MetaEmitLang result = (MetaEmitLang)id;
	return result;
}

function da_count
meta_expand_table_entity_id(MetaContext *ctx, MetaEntry *e)
{
	assert(e->kind == MetaEntryKind_Expand);

	/* TODO(rnp): for now this requires that the @Table came first */
	meta_entry_argument_expected(e, str8("table_name"));
	str8 table_name = meta_entry_argument_expect(e, 0, MetaEntryArgumentKind_String).string;

	da_count result = meta_lookup_string_slow(ctx->entity_names.data, ctx->entity_names.count, table_name);

	if (result < 0) meta_entry_error(e, "undefined table %.*s\n", (i32)table_name.length, table_name.data);

	MetaEntity *table = ctx->entities.data + result;
	if (!meta_entity_kind_is_table[table->kind]) {
		str8 old_kind    = meta_entity_kind_names[table->kind];
		str8 wanted_kind = meta_entity_kind_names[MetaEntityKind_Table];
		meta_entry_error(e, "%.*s previously defined as %.*s but should be %.*s\n",
		                 (i32)table_name.length,  table_name.data,
		                 (i32)old_kind.length,    old_kind.data,
		                 (i32)wanted_kind.length, wanted_kind.data);
	}

	return result;
}

function void
meta_expansion_string_split(str8 string, str8 *left, str8 *inner, str8 *remainder, MetaLocation loc)
{
	b32 found = 0;
	for (u8 *s = string.data, *e = s + string.length; (s + 1) != e; s++) {
		u32 val  = (u32)'$'  << 8u | (u32)'(';
		u32 test = (u32)s[0] << 8u | s[1];
		if (test == val) {
			if (left) {
				left->data   = string.data;
				left->length = s - string.data;
			}

			u8 *start = s + 2;
			while (s != e && *s != ')') s++;
			if (s == e) {
				meta_compiler_error_message(loc, "unterminated expansion in raw string:\n  %.*s\n",
				                            (i32)string.length, string.data);
				fprintf(stderr, "  %.*s^\n", (i32)(start - string.data), "");
				meta_error();
			}

			if (inner) {
				inner->data   = start;
				inner->length = s - start;
			}

			if (remainder) {
				remainder->data   = s + 1;
				remainder->length = string.length - (remainder->data - string.data);
			}
			found = 1;
			break;
		}
	}
	if (!found) {
		if (left)      *left      = string;
		if (inner)     *inner     = (str8){0};
		if (remainder) *remainder = (str8){0};
	}
}

function MetaExpansionPart *
meta_push_expansion_part(MetaContext *ctx, Arena *arena, MetaExpansionPartList *parts,
                         MetaExpansionPartKind kind, str8 string, MetaEntity *table, MetaLocation loc)
{
	MetaExpansionPart *result = da_push(arena, parts);

	result->kind = kind;
	switch (kind) {
	case MetaExpansionPartKind_Alignment:
	case MetaExpansionPartKind_Conditional:
	{}break;

	case MetaExpansionPartKind_EvalKind:
	case MetaExpansionPartKind_EvalKindCount:
	case MetaExpansionPartKind_Reference:
	{
		assert(meta_entity_kind_is_table[table->kind]);
		MetaTable *t = &table->table;

		da_count index = meta_lookup_string_slow(t->fields, t->field_count, string);
		result->strings = t->entries[index];
		if (index < 0) {
			/* TODO(rnp): fix this location to point directly at the field in the string */
			str8 table_name = ctx->entity_names.data[da_index(table, &ctx->entities)];
			meta_compiler_error(loc, "table \"%.*s\" does not contain member: %.*s\n",
			                    (i32)table_name.length, table_name.data, (i32)string.length, string.data);
		}
	}break;

	case MetaExpansionPartKind_String:{ result->string = string; }break;
	InvalidDefaultCase;
	}
	return result;
}

typedef	struct {
	str8 s;
	union {
		i64  number;
		str8 string;
	};
	str8 save;
	MetaLocation loc;
} MetaExpansionParser;

#define meta_expansion_save(v)    (v)->save = (v)->s
#define meta_expansion_restore(v) swap((v)->s, (v)->save)
#define meta_expansion_commit(v)  meta_expansion_restore(v)

#define meta_expansion_expected(loc, e, g) \
	meta_compiler_error(loc, "invalid expansion string: expected %.*s after %.*s\n", \
	                    (i32)meta_expansion_token_strings[e].length, meta_expansion_token_strings[e].data, \
	                    (i32)meta_expansion_token_strings[g].length, meta_expansion_token_strings[g].data)

#define META_EXPANSION_TOKEN_LIST \
	X('|', Alignment) \
	X('%', TypeEval) \
	X('#', TypeEvalElements) \
	X('"', Quote) \
	X('-', Dash) \
	X('>', GreaterThan) \
	X('<', LessThan) \

typedef enum {
	MetaExpansionToken_EOF,
	MetaExpansionToken_Identifier,
	MetaExpansionToken_Number,
	MetaExpansionToken_String,
	#define X(__1, kind, ...) MetaExpansionToken_## kind,
	META_EXPANSION_TOKEN_LIST
	#undef X
	MetaExpansionToken_Count,
} MetaExpansionToken;

read_only str8 meta_expansion_token_strings[] = {
	str8_comp("EOF"),
	str8_comp("Indentifier"),
	str8_comp("Number"),
	str8_comp("String"),
	#define X(s, kind, ...) str8_comp(#s),
	META_EXPANSION_TOKEN_LIST
	#undef X
};

function str8
meta_expansion_extract_string(MetaExpansionParser *p)
{
	str8 result = {.data = p->s.data};
	for (; result.length < p->s.length; result.length++) {
		b32 done = 0;
		switch (p->s.data[result.length]) {
		#define X(t, ...) case t:
		META_EXPANSION_TOKEN_LIST
		#undef X
		case ' ':
		{done = 1;}break;
		default:{}break;
		}
		if (done) break;
	}
	p->s.data   += result.length;
	p->s.length -= result.length;
	return result;
}

function MetaExpansionToken
meta_expansion_token(MetaExpansionParser *p)
{
	MetaExpansionToken result = MetaExpansionToken_EOF;
	meta_expansion_save(p);
	if (p->s.length > 0) {
		b32 chop = 1;
		switch (p->s.data[0]) {
		#define X(t, kind, ...) case t:{ result = MetaExpansionToken_## kind; }break;
		META_EXPANSION_TOKEN_LIST
		#undef X
		default:{
			chop = 0;
			if (Between(p->s.data[0], '0', '9')) result = MetaExpansionToken_Number;
			else                                 result = MetaExpansionToken_Identifier;
		}break;
		}
		if (chop) {
			str8_chop(&p->s, 1);
			p->s = str8_trim(p->s);
		}

		switch (result) {
		case MetaExpansionToken_Number:{
			NumberConversion integer = integer_from_str8(p->s);
			if (integer.result != NumberConversionResult_Success) {
				/* TODO(rnp): point at start */
				meta_compiler_error(p->loc, "invalid integer in expansion string\n");
			}
			p->number = integer.S64;
			p->s      = integer.unparsed;
		}break;
		case MetaExpansionToken_Identifier:{ p->string = meta_expansion_extract_string(p); }break;
		default:{}break;
		}
		p->s = str8_trim(p->s);
	}
	return result;
}

function MetaExpansionPart *
meta_expansion_start_conditional(MetaContext *ctx, Arena *arena, MetaExpansionPartList *ops,
                                 MetaExpansionParser *p, MetaExpansionToken token, b32 negate)
{
	MetaExpansionPart *result = meta_push_expansion_part(ctx, arena, ops, MetaExpansionPartKind_Conditional,
	                                                     str8(""), 0, p->loc);
	switch (token) {
	case MetaExpansionToken_Number:{
		result->conditional.lhs.kind   = MetaExpansionConditionalArgumentKind_Number;
		result->conditional.lhs.number = negate ? -p->number : p->number;
	}break;
	default:{}break;
	}
	return result;
}

function void
meta_expansion_end_conditional(MetaExpansionPart *ep, MetaExpansionParser *p, MetaExpansionToken token, b32 negate)
{
	if (ep->conditional.rhs.kind != MetaExpansionConditionalArgumentKind_Invalid) {
		meta_compiler_error(p->loc, "invalid expansion conditional: duplicate right hand expression: '%.*s'\n",
		                    (i32)p->save.length, p->save.data);
	}
	switch (token) {
	case MetaExpansionToken_Number:{
		ep->conditional.rhs.kind   = MetaExpansionConditionalArgumentKind_Number;
		ep->conditional.rhs.number = negate ? -p->number : p->number;
	}break;
	default:{}break;
	}
}

function MetaExpansionPartList
meta_generate_expansion_set(MetaContext *ctx, Arena *arena, str8 expansion_string, MetaEntity *table, MetaLocation loc)
{
	MetaExpansionPartList result = {0};
	str8 left = {0}, inner, remainder = expansion_string;
	do {
		meta_expansion_string_split(remainder, &left, &inner, &remainder, loc);
		if (left.length)  meta_push_expansion_part(ctx, arena, &result, MetaExpansionPartKind_String, left, table, loc);
		if (inner.length) {
			MetaExpansionParser p[1] = {{.s = inner, .loc = loc}};

			MetaExpansionPart *test_part = 0;
			b32 count_test_parts = 0;

			for (MetaExpansionToken token = meta_expansion_token(p);
			     token != MetaExpansionToken_EOF;
			     token = meta_expansion_token(p))
			{
				if (count_test_parts) test_part->conditional.instruction_skip++;
				switch (token) {
				case MetaExpansionToken_Alignment:{
					meta_push_expansion_part(ctx, arena, &result, MetaExpansionPartKind_Alignment, p->s, table, loc);
				}break;

				case MetaExpansionToken_Identifier:{
					meta_push_expansion_part(ctx, arena, &result, MetaExpansionPartKind_Reference, p->string, table, loc);
				}break;

				case MetaExpansionToken_TypeEval:
				case MetaExpansionToken_TypeEvalElements:
				{
					if (meta_expansion_token(p) != MetaExpansionToken_Identifier) {
						loc.column += (u32)(p->save.data - expansion_string.data);
						meta_expansion_expected(loc, MetaExpansionToken_Identifier, token);
					}
					MetaExpansionPartKind kind = token == MetaExpansionToken_TypeEval ?
					                                      MetaExpansionPartKind_EvalKind :
					                                      MetaExpansionPartKind_EvalKindCount;
					meta_push_expansion_part(ctx, arena, &result, kind, p->string, table, loc);
				}break;

				case MetaExpansionToken_Quote:{
					u8 *point = p->s.data;
					str8 string = meta_expansion_extract_string(p);
					token = meta_expansion_token(p);
					if (token != MetaExpansionToken_Quote) {
						loc.column += (u32)(point - expansion_string.data);
						/* TODO(rnp): point at start */
						meta_compiler_error(loc, "unterminated string in expansion\n");
					}
					meta_push_expansion_part(ctx, arena, &result, MetaExpansionPartKind_String, string, table, loc);
				}break;

				case MetaExpansionToken_Dash:{
					token = meta_expansion_token(p);
					switch (token) {
					case MetaExpansionToken_GreaterThan:{
						if (!test_part) goto error;
						if (test_part->conditional.lhs.kind == MetaExpansionConditionalArgumentKind_Invalid ||
						    test_part->conditional.rhs.kind == MetaExpansionConditionalArgumentKind_Invalid)
						{
							b32 lhs = test_part->conditional.lhs.kind == MetaExpansionConditionalArgumentKind_Invalid;
							b32 rhs = test_part->conditional.rhs.kind == MetaExpansionConditionalArgumentKind_Invalid;
							if (lhs && rhs)
								meta_compiler_error(loc, "expansion string test terminated without arguments\n");
							meta_compiler_error(loc, "expansion string test terminated without %s argument\n",
							                    lhs? "left" : "right");
						}
						count_test_parts = 1;
					}break;
					case MetaExpansionToken_Number:{
						if (test_part) meta_expansion_end_conditional(test_part, p, token, 1);
						else           test_part = meta_expansion_start_conditional(ctx, arena, &result, p, token, 1);
					}break;
					default:{ goto error; }break;
					}
				}break;

				case MetaExpansionToken_Number:{
					if (test_part) meta_expansion_end_conditional(test_part, p, token, 0);
					else           test_part = meta_expansion_start_conditional(ctx, arena, &result, p, token, 0);
				}break;

				case MetaExpansionToken_GreaterThan:
				case MetaExpansionToken_LessThan:
				{
					if (test_part && test_part->conditional.op != MetaExpansionOperation_Invalid) goto error;
					if (!test_part) {
						if (result.count == 0) {
							meta_compiler_error(p->loc, "invalid expansion conditional: missing left hand side\n");
						}

						str8 *strings = result.data[result.count - 1].strings;
						MetaExpansionPartKind last_kind = result.data[result.count - 1].kind;
						if (last_kind != MetaExpansionPartKind_EvalKindCount &&
						    last_kind != MetaExpansionPartKind_Reference)
						{
							meta_compiler_error(p->loc, "invalid expansion conditional: left hand side not numeric\n");
						}
						result.count--;
						test_part = meta_expansion_start_conditional(ctx, arena, &result, p, token, 0);
						if (last_kind == MetaExpansionPartKind_EvalKindCount) {
							test_part->conditional.lhs.kind = MetaExpansionConditionalArgumentKind_Evaluation;
						} else {
							test_part->conditional.lhs.kind = MetaExpansionConditionalArgumentKind_Reference;
						}
						test_part->conditional.lhs.strings = strings;
					}
					test_part->conditional.op = token == MetaExpansionToken_LessThan ?
					                                     MetaExpansionOperation_LessThan :
					                                     MetaExpansionOperation_GreaterThan;
				}break;

				error:
				default:
				{
					meta_compiler_error(loc, "invalid nested %.*s in expansion string\n",
					                    (i32)meta_expansion_token_strings[token].length,
					                    meta_expansion_token_strings[token].data);
				}break;
				}
			}
		}
	} while (remainder.length);
	return result;
}

function void
meta_pack_table_begin(MetaEntry *e, MetaTable *t)
{
	switch (e->kind) {

	case MetaEntryKind_Enumeration:
	case MetaEntryKind_Flags:
	{
		read_only str8 enumeration_fields[] = {str8_comp("name")};
		t->fields      = (str8 *)enumeration_fields;
		t->field_count = countof(enumeration_fields);
	}break;

	case MetaEntryKind_Bake:
	case MetaEntryKind_PushConstants:
	case MetaEntryKind_Struct:
	case MetaEntryKind_Union:
	{
		meta_entry_argument_expected_(e, 0, 0);
		#define X(_i, name, ...) str8_comp(#name),
		read_only str8 struct_fields[] = {META_STRUCT_FIELDS};
		#undef X
		t->fields      = (str8 *)struct_fields;
		t->field_count = countof(struct_fields);
	}break;

	case MetaEntryKind_Table:{
		meta_entry_argument_expected(e, str8("[field ...]"));
		MetaEntryArgument fields = meta_entry_argument_expect(e, 0, MetaEntryArgumentKind_Array);
		t->fields      = fields.strings;
		t->field_count = (u32)fields.count;
	}break;

	InvalidDefaultCase;
	}
}

function str8
meta_expand_parts_to_str8_at_index(MetaContext *ctx, u64 table_index, MetaExpansionPartList parts)
{
	Stream sb = arena_stream(ctx->arena);
	for EachIndex((u64)parts.count, part) {
		MetaExpansionPart *p = parts.data + part;
		u32 index = 0;
		if (p->kind == MetaExpansionPartKind_Reference) index = table_index;
		stream_append_str8(&sb, p->kind == MetaExpansionPartKind_String ? p->string : p->strings[index]);
	}
	str8 result = arena_stream_commit(ctx->arena, &sb);
	return result;
}

function str8 *
meta_expand_to_str8_array(MetaContext *ctx, str8 expand, MetaEntity *table, MetaLocation location)
{
	str8 *result = 0;
	Temp scratch;
	DeferLoop(scratch = temp_begin(ctx->scratch), temp_end(scratch))
	{
		MetaExpansionPartList parts = meta_generate_expansion_set(ctx, ctx->scratch, expand, table, location);
		result = push_array(ctx->arena, str8, table->table.entry_count);
		for EachIndex(table->table.entry_count, expansion)
			result[expansion] = meta_expand_parts_to_str8_at_index(ctx, expansion, parts);
	}
	return result;
}

function MetaEntityID
meta_entity_reference(MetaContext *ctx, str8 name, MetaLocation location)
{
	MetaEntityID result = {0};
	Temp scratch;
	DeferLoop(scratch = temp_begin(ctx->scratch), temp_end(scratch)) {
		str8 ref_name = push_str8_from_parts(ctx->scratch, str8(""), str8("R"), name);
		result = meta_intern_entity(ctx, ref_name, MetaEntityKind_Reference,
		                            meta_root_entity_id(ctx), location, 1);
		MetaEntity *r = meta_entity(ctx, result);
		if (r->reference.reference_count == 0)
			ctx->entity_names.data[result.value] = push_str8(ctx->arena, ref_name);
		r->reference.reference_count++;
		r->reference.reference_name = name;
	}
	return result;
}

function MetaEntityID
meta_entity_reference_reference(MetaContext *ctx, str8 name, str8 scope_name, MetaLocation location,
                                MetaEntityID parent, str8 prefix)
{
	MetaEntityID result = {0};
	// NOTE(rnp): base reference
	MetaEntityID ref_id = meta_entity_reference(ctx, name, location);

	Temp scratch;
	DeferLoop(scratch = temp_begin(ctx->scratch), temp_end(scratch)) {
		str8 refref_name = push_str8_from_parts(ctx->scratch, str8(""), prefix, str8("RR"), name);
		result = meta_intern_entity(ctx, refref_name, MetaEntityKind_ReferenceReference,
		                            parent, location, 1);

		MetaEntity *rr = meta_entity(ctx, result);
		if (rr->reference.reference_count == 0)
			ctx->entity_names.data[result.value] = push_str8(ctx->arena, refref_name);
		rr->reference.reference_count++;
		rr->reference.reference_name = name;
		rr->reference.resolved_id    = ref_id;
		rr->reference.scope_name     = scope_name;
	}
	return result;
}

function i64
meta_pack_references(MetaContext *ctx, MetaEntry *entries, i64 entry_count, MetaEntityID parent,
                     str8 scope_name, str8 prefix)
{
	MetaEntryScope scope = meta_entry_extract_scope(entries, entry_count);
	for (MetaEntry *e = scope.start; e < scope.one_past_last; e++) {
		switch (e->kind) {
		case MetaEntryKind_Flags:
		case MetaEntryKind_Struct:
		case MetaEntryKind_Union:
		{
			meta_entity_reference_reference(ctx, e->name, scope_name, e->location, parent, prefix);
		}break;
		default:{meta_entry_nesting_error(e, entries->kind);}break;
		}
	}
	return scope.consumed;
}

function i64
meta_expand(MetaContext *ctx, MetaEntry *e, i64 entry_count, MetaEmitOperationList *ops)
{
	assert(e->kind == MetaEntryKind_Expand);

	MetaEntity *table = ctx->entities.data + meta_expand_table_entity_id(ctx, e);
	str8 table_name = ctx->entity_names.data[da_index(table, &ctx->entities)];

	MetaEntryScope scope = meta_entry_extract_scope(e, entry_count);
	for (MetaEntry *row = scope.start; row != scope.one_past_last; row++) {
		switch (row->kind) {
		case MetaEntryKind_String:{
			if (!ops) goto error;

			MetaExpansionPartList parts = meta_generate_expansion_set(ctx, ctx->arena, row->name, table, row->location);

			MetaEmitOperation *op = da_push(ctx->arena, ops);
			op->kind     = MetaEmitOperationKind_Expand;
			op->location = row->location;
			op->expansion_operation.parts           = parts.data;
			op->expansion_operation.part_count      = (u32)parts.count;
			op->expansion_operation.table_entity_id = da_index(table, &ctx->entities);
		}break;

		case MetaEntryKind_Enumeration:
		case MetaEntryKind_Flags:
		{
			if (ops) meta_entry_nesting_error(row, MetaEntryKind_Emit);

			meta_entry_argument_expected(row, str8("`raw_string`"));
			str8 expand = meta_entry_argument_expect(row, 0, MetaEntryArgumentKind_String).string;

			MetaEntityKind entity_kind = row->kind == MetaEntryKind_Flags ? MetaEntityKind_Flags : MetaEntityKind_Enumeration;
			MetaEntityID entity_id = meta_intern_entity(ctx, row->name, entity_kind, meta_root_entity_id(ctx),
			                                            row->location, 0);
			MetaEntry entry = {.kind = row->kind};
			MetaEntity *new = ctx->entities.data + entity_id.value;
			meta_pack_table_begin(&entry, &new->table);
			new->table.entries     = push_array(ctx->arena, str8 *, new->table.field_count);
			new->table.entry_count = table->table.entry_count;
			new->table.entries[0]  = meta_expand_to_str8_array(ctx, expand, table, row->location);
		}break;

		case MetaEntryKind_Struct:
		case MetaEntryKind_Union:
		{
			if (ops) meta_entry_nesting_error(row, MetaEntryKind_Emit);
			MetaEntryArgument fields = meta_entry_argument_expect(row, 0, MetaEntryArgumentKind_Array);
			if (fields.count != 2 && fields.count != 3) {
				meta_compiler_error(row->location, "Invalid arguments in table expansion: '%.*s'\n"
				                                   "Union expansion requires field names for member names, type names, "
				                                   "and optionally element counts.\n", (i32)table_name.length, table_name.data);
			}

			MetaEntityKind entity_kind = row->kind == MetaEntryKind_Struct ? MetaEntityKind_Struct : MetaEntityKind_Union;
			MetaEntityID   entity_id   = meta_intern_entity(ctx, row->name, entity_kind,
			                                                meta_root_entity_id(ctx), row->location, 0);
			MetaEntry entry = {.kind = row->kind};
			MetaEntity *new = ctx->entities.data + entity_id.value;
			meta_pack_table_begin(&entry, &new->table);
			new->table.entries     = push_array(ctx->arena, str8 *, new->table.field_count);
			new->table.entry_count = table->table.entry_count;
			new->table.entries[MetaStructField_Name] = meta_expand_to_str8_array(ctx, fields.strings[0],
			                                                                     table, row->location);
			new->table.entries[MetaStructField_Type] = meta_expand_to_str8_array(ctx, fields.strings[1],
			                                                                     table, row->location);
			if (fields.count == 3) {
				new->table.entries[MetaStructField_Elements] = meta_expand_to_str8_array(ctx, fields.strings[2],
				                                                                         table, row->location);
			} else {
				new->table.entries[MetaStructField_Elements] = push_array(ctx->arena, str8, table->table.entry_count);
				for EachIndex(new->table.entry_count, entry)
					new->table.entries[MetaStructField_Elements][entry] = str8("1");
			}
		}break;

		error:
		default:
		{
			meta_entry_nesting_error(row, MetaEntryKind_Expand);
		}break;
		}
	}
	return scope.consumed;
}

function i64
meta_pack_emit(MetaContext *ctx, MetaEntry *e, i64 entry_count)
{
	assert(e->kind == MetaEntryKind_Emit);

	MetaEmitLang lang = MetaEmitLang_C;
	if (e->argument_count) {
		meta_entry_argument_expected(e, str8("emit_language"));
		str8 name = meta_entry_argument_expect(e, 0, MetaEntryArgumentKind_String).string;
		lang = meta_map_emit_lang(name, e);
	}

	MetaEmitOperationList *ops = da_push(ctx->arena, ctx->emit_sets + lang);
	/* TODO(rnp): probably we should check this is unique */
	ops->filename = e->name;

	MetaEntryScope scope = meta_entry_extract_scope(e, entry_count);
	for (MetaEntry *row = scope.start; row != scope.one_past_last; row++) {
		switch (row->kind) {
		case MetaEntryKind_String:{
			MetaEmitOperation *op = da_push(ctx->arena, ops);
			op->kind     = MetaEmitOperationKind_String;
			op->string   = row->name;
			op->location = row->location;
		}break;
		case MetaEntryKind_Expand:{
			row += meta_expand(ctx, row, entry_count - (row - e), ops);
		}break;
		default:{ meta_entry_nesting_error(row, MetaEntryKind_Emit); }break;
		}
	}
	return scope.consumed;
}

function void
meta_embed(MetaContext *ctx, MetaEntry *e, i64 entry_count)
{
	assert(e->kind == MetaEntryKind_Embed);

	meta_entry_argument_expected(e, str8("filename"));
	str8 filename = meta_entry_argument_expect(e, 0, MetaEntryArgumentKind_String).string;

	MetaEmitOperationList *ops = da_push(ctx->arena, ctx->emit_sets + MetaEmitLang_C);
	if (e->name.length == 0) meta_entry_error(e, "name must be provided for output array");

	MetaEmitOperation *op;
	op = da_push(ctx->arena, ops);
	op->kind   = MetaEmitOperationKind_String;
	op->string = push_str8_from_parts(ctx->arena, str8(""), str8("read_only u8 "), e->name, str8("[] = {"));

	op = da_push(ctx->arena, ops);
	op->kind   = MetaEmitOperationKind_FileBytes;
	op->string = filename;

	op = da_push(ctx->arena, ops);
	op->kind   = MetaEmitOperationKind_String;
	op->string = str8("};");
}

function i64
meta_pack_table_entity(MetaContext *ctx, MetaEntry *e, i64 entry_count, str8 name, MetaEntityID parent)
{
	MetaEntityKind entity_kind = MetaEntityKind_Nil;
	switch (e->kind) {
	case MetaEntryKind_Bake:{         entity_kind = MetaEntityKind_BakeParameters;}break;
	case MetaEntryKind_Enumeration:{  entity_kind = MetaEntityKind_Enumeration;   }break;
	case MetaEntryKind_Flags:{        entity_kind = MetaEntityKind_Flags;         }break;
	case MetaEntryKind_PushConstants:{entity_kind = MetaEntityKind_PushConstants; }break;
	case MetaEntryKind_Struct:{       entity_kind = MetaEntityKind_Struct;        }break;
	case MetaEntryKind_Table:{        entity_kind = MetaEntityKind_Table;         }break;
	case MetaEntryKind_Union:{        entity_kind = MetaEntityKind_Union;         }break;
	InvalidDefaultCase;
	}

	MetaEntityID entity_id = meta_intern_entity(ctx, name, entity_kind, parent, e->location, 0);

	MetaTable table = {0}, *t = &table;
	meta_pack_table_begin(e, t);

	b32 structure = e->kind == MetaEntryKind_Struct ||
	                e->kind == MetaEntryKind_Bake ||
	                e->kind == MetaEntryKind_PushConstants ||
	                e->kind == MetaEntryKind_Union;

	MetaEntryScope scope = meta_entry_extract_scope(e, entry_count);
	Temp scratch;
	if (scope.consumed > 1)
	DeferLoop(scratch = temp_begin(ctx->scratch), temp_end(scratch))
	{
		// NOTE(rnp): count expands
		i64 expand_count = 0;
		for (MetaEntry *row = scope.start; row != scope.one_past_last; row++)
			if (row->kind == MetaEntryKind_Expand)
				expand_count++;

		// NOTE(rnp): extract expand tables
		da_count *table_ids = 0;
		i64 table_id_index = 0;
		if (expand_count > 0) {
			table_ids = push_array(ctx->scratch, da_count, expand_count);
			for (MetaEntry *row = scope.start; row != scope.one_past_last; row++)
				if (row->kind == MetaEntryKind_Expand)
					table_ids[table_id_index++] = meta_expand_table_entity_id(ctx, row);
		}

		table_id_index = 0;
		for (MetaEntry *row = scope.start; row != scope.one_past_last; row++) {
			if ((row->kind != MetaEntryKind_Array &&
			     row->kind != MetaEntryKind_Expand &&
			     row->kind != MetaEntryKind_Union &&
			     row->kind != MetaEntryKind_String) ||
			    (row->kind == MetaEntryKind_Union && !structure))
			{
				meta_entry_nesting_error(row, e->kind);
			}

			MetaEntryArgument entries = {.count = 1};

			if (row->kind == MetaEntryKind_Expand) {
				if (row + 1 == scope.one_past_last || (
				    row[1].kind != MetaEntryKind_Array &&
				    row[1].kind != MetaEntryKind_String))
				{
					meta_entry_nesting_error(row + 1, row->kind);
				}

				if (row[1].kind == MetaEntryKind_Array)
					entries.count = meta_entry_argument_expect(row + 1, 0, MetaEntryArgumentKind_Array).count;
			}

			if (row->kind == MetaEntryKind_Union) {
				if (row->argument_count > 1) {
					const char *name = meta_entry_kind_strings[row->kind];
					meta_compiler_error_message(row->location, "invalid nested @%s: got: ", name);
					meta_entry_print(row, 0, -1);
					fprintf(stderr, "  expected: '@%s %.*s' or '@%s(array_count) %.*s'\n",
					        name, (i32)row->name.length, row->name.data, name, (i32)row->name.length, row->name.data);
					meta_error();
				}
				entries.count = 2;
			}

			if (row->kind == MetaEntryKind_Array)
				entries.count = meta_entry_argument_expect(row, 0, MetaEntryArgumentKind_Array).count;

			if (structure && entries.count != 2 && entries.count != 3) {
				meta_compiler_error(row->location, "incorrect field count for @%s entry got: %zu expected: "
				                    "[name type (elements)]\n", meta_entry_kind_strings[e->kind],
				                    (size_t)entries.count);
			} else if (!structure && entries.count != t->field_count) {
				meta_compiler_error_message(row->location, "incorrect field count for @%s entry got: %zu expected: %u\n",
				                            meta_entry_kind_strings[e->kind], (size_t)entries.count, t->field_count);
				fprintf(stderr, "  fields: [");
				for (u64 i = 0; i < t->field_count; i++) {
					if (i != 0) fprintf(stderr, " ");
					fprintf(stderr, "%.*s", (i32)t->fields[i].length, t->fields[i].data);
				}
				fprintf(stderr, "]\n");
				meta_error();
			}

			if (row->kind == MetaEntryKind_Expand) {
				t->entry_count += ctx->entities.data[table_ids[table_id_index++]].table.entry_count;
				// NOTE(rnp): skip expand argument
				row++;
			} else {
				t->entry_count++;
			}
		}

		t->entries = push_array(ctx->arena, str8 *, t->field_count);
		for (u32 field = 0; field < t->field_count; field++)
			t->entries[field] = push_array(ctx->arena, str8, t->entry_count);

		u32 row_index = 0;
		table_id_index = 0;
		for (MetaEntry *row = scope.start; row != scope.one_past_last; row++) {
			switch (row->kind) {
			case MetaEntryKind_Expand:{
				row++;
				u64 argument_count = row->arguments ? row->arguments->count : 1;

				MetaEntity *table = ctx->entities.data + table_ids[table_id_index++];

				u32 working_row_index = row_index;
				for EachIndex(argument_count, it) {
					working_row_index = row_index;
					str8 expand = row->arguments ? row->arguments->strings[it] : row->name;
					MetaExpansionPartList parts = meta_generate_expansion_set(ctx, ctx->scratch, expand, table, row->location);
					for EachIndex(table->table.entry_count, entry_index)
						t->entries[it][working_row_index++] = meta_expand_parts_to_str8_at_index(ctx, entry_index, parts);
				}

				for (; row_index < working_row_index; row_index++)
					if (structure && argument_count == 2)
						t->entries[MetaStructField_Elements][row_index] = str8("1");

			}break;

			case MetaEntryKind_Union:{
				// NOTE(rnp): anonymous union (named union already covered by standard table syntax)
				t->entries[MetaStructField_Name][row_index]     = str8("");
				t->entries[MetaStructField_Type][row_index]     = row->name;
				t->entries[MetaStructField_Elements][row_index] = row->argument_count ? row->arguments->string
				                                                                      : str8("1");
			}break;

			default:{
				str8 *fs = &row->name;
				u64 argument_count = row->arguments ? row->arguments->count : 1;
				if (row->arguments)
					fs = row->arguments->strings;

				for (u32 field = 0; field < t->field_count; field++)
					t->entries[field][row_index] = fs[field];

				// NOTE(rnp): if we are filling out a struct the array element count is optional
				// and defaults to 1. fill this out here for uniformity elsewhere in the code
				if (structure && argument_count == 2)
					t->entries[MetaStructField_Elements][row_index] = str8("1");
				row_index++;
			}break;
			}
		}
	}

	MetaEntity *entity = meta_entity(ctx, entity_id);
	entity->table = table;

	switch (e->kind) {
	case MetaEntryKind_Bake:
	case MetaEntryKind_Enumeration:
	case MetaEntryKind_Flags:
	case MetaEntryKind_PushConstants:
	case MetaEntryKind_Struct:
	case MetaEntryKind_Table:
	case MetaEntryKind_Union:
	{}break;

	InvalidDefaultCase;
	}

	return scope.consumed;
}

function i64
meta_pack_shader_common(MetaContext *ctx, MetaEntityID shader_id, MetaEntry *e, i64 entry_count, MetaEntityID group_entity_id)
{
	assert(ctx->entities.data[shader_id.value].kind == MetaEntityKind_Shader);
	i64 result = 0;

	switch(e->kind) {

	case MetaEntryKind_Bake:{
		e->name = push_str8_from_parts(ctx->arena, str8(""), ctx->entity_names.data[shader_id.value], str8("BakeParameters"));
		result  = meta_pack_table_entity(ctx, e, entry_count, e->name, shader_id);
	}break;

	case MetaEntryKind_Flags:{
		e->name = push_str8_from_parts(ctx->arena, str8(""), ctx->entity_names.data[shader_id.value], str8("CompileFlags"));
		result  = meta_pack_table_entity(ctx, e, entry_count, e->name, shader_id);
		goto reference;
	}break;

	case MetaEntryKind_PushConstants:{
		e->name = push_str8_from_parts(ctx->arena, str8(""), ctx->entity_names.data[shader_id.value], str8("PushConstants"));
		result  = meta_pack_table_entity(ctx, e, entry_count, e->name, shader_id);
		goto reference;
	}break;

	case MetaEntryKind_ShaderAlias:{
		MetaEntityID alias_id = meta_intern_entity(ctx, e->name, MetaEntityKind_Shader, group_entity_id,
		                                           e->location, 0);
		meta_entity(ctx, alias_id)->shader.kind            = MetaShaderKind_Alias;
		meta_entity(ctx, alias_id)->shader.alias_parent_id = shader_id;
	}break;

	case MetaEntryKind_Enumeration:
	case MetaEntryKind_Constant:
	case MetaEntryKind_Struct:
	reference:
	{
		meta_entry_argument_expected(e);
		// TODO(rnp): MetaIDList.data should be of type MetaEntityID
		MetaEntityID  ref_id = meta_entity_reference(ctx, e->name, e->location);
		meta_intern_id(ctx, &meta_entity(ctx, shader_id)->shader.entity_reference_ids, ref_id.value);
	}break;

	default:{ meta_entry_nesting_error(e, MetaEntryKind_Shader); }break;
	}

	return result;
}

function i64
meta_pack_render_shader(MetaContext *ctx, MetaEntry *entries, i64 entry_count, MetaEntityID group_entity_id)
{
	assert(entries[0].kind == MetaEntryKind_RenderShader);

	MetaEntityID entity_id = meta_intern_entity(ctx, entries->name, MetaEntityKind_Shader,
	                                            group_entity_id, entries->location, 0);
	meta_entity(ctx, entity_id)->shader.kind = MetaShaderKind_Render;

	meta_entry_argument_expected(entries);

	MetaEntryScope scope = meta_entry_extract_scope(entries, entry_count);
	if (scope.consumed > 1) {
		for (MetaEntry *e = scope.start; e < scope.one_past_last; e++) {
			switch (e->kind) {

			case MetaEntryKind_VertexShader:{
				if (meta_entity(ctx, entity_id)->shader.files[0].length)
					meta_entry_error(e, "primitive shader file redefined\n");
				meta_entity(ctx, entity_id)->shader.files[0] = meta_entry_argument_expect(e, 0, MetaEntryArgumentKind_String).string;
				meta_entity(ctx, entity_id)->shader.render.kind = MetaShaderPrimitiveKind_Vertex;
			}break;

			case MetaEntryKind_FragmentShader:{
				if (meta_entity(ctx, entity_id)->shader.files[1].length)
					meta_entry_error(e, "fragment shader file redefined\n");
				meta_entity(ctx, entity_id)->shader.files[1] = meta_entry_argument_expect(e, 0, MetaEntryArgumentKind_String).string;
			}break;

			default:{
				e += meta_pack_shader_common(ctx, entity_id, e, scope.one_past_last - e, group_entity_id);
			}break;
			}
		}
	}
	return scope.consumed;
}

function i64
meta_pack_compute_shader(MetaContext *ctx, MetaEntry *entries, i64 entry_count, MetaEntityID group_entity_id)
{
	assert(entries[0].kind == MetaEntryKind_Shader);

	MetaEntityID entity_id = meta_intern_entity(ctx, entries->name, MetaEntityKind_Shader, group_entity_id,
	                                        entries->location, 0);
	meta_entity(ctx, entity_id)->shader.kind = MetaShaderKind_Compute;

	if (entries->argument_count > 1) {
		meta_entry_argument_expected(entries, str8("[file_name]"));
	} else if (entries->argument_count == 1) {
		str8 shader_file = meta_entry_argument_expect(entries, 0, MetaEntryArgumentKind_String).string;
		meta_entity(ctx, entity_id)->shader.files[0] = shader_file;
	}

	MetaEntryScope scope = meta_entry_extract_scope(entries, entry_count);
	if (scope.consumed > 1) {
		for (MetaEntry *e = scope.start; e < scope.one_past_last; e++)
			e += meta_pack_shader_common(ctx, entity_id, e, scope.one_past_last - e, group_entity_id);
	} else {
		assert(scope.consumed == 1);
		// TODO(rnp): some functions (@Expand) expect no scope and that the next entry
		// is treated as in scope; here we do not want that behaviour.
		scope.consumed = 0;
	}
	return scope.consumed;
}


function i64
meta_pack_shader_group(MetaContext *ctx, MetaEntry *entries, i64 entry_count)
{
	assert(entries->kind == MetaEntryKind_ShaderGroup);

	MetaEntityID entity_id = meta_intern_entity(ctx, entries->name, MetaEntityKind_ShaderGroup,
	                                            meta_root_entity_id(ctx), entries->location, 0);

	MetaEntryScope scope = meta_entry_extract_scope(entries, entry_count);
	if (scope.consumed > 1) {
		for (MetaEntry *e = scope.start; e < scope.one_past_last; e++) {
			switch (e->kind) {
			case MetaEntryKind_RenderShader:{
				e += meta_pack_render_shader(ctx, e, scope.one_past_last - e, entity_id);
			}break;
			case MetaEntryKind_Shader:{
				e += meta_pack_compute_shader(ctx, e, scope.one_past_last - e, entity_id);
			}break;
			default:{meta_entry_nesting_error(e, MetaEntryKind_ShaderGroup);}break;
			}
		}
	}
	return scope.consumed;
}

function i32
meta_struct_member_elements(MetaContext *ctx, MetaStruct *s, u32 member)
{
	assert(member < s->info.member_count);
	i32 result = s->elements[member];
	if (s->member_flags[member] & MetaBuildStructMemberFlag_ReferenceElements)
		result = (i32)meta_entity(ctx, (MetaEntityID){result})->constant.U64;
	if (s->member_flags[member] & MetaBuildStructMemberFlag_EnumerationCount)
		result = (i32)meta_entity(ctx, (MetaEntityID){result})->table.entry_count;
	return result;
}

function MetaContext *
meta_load_context(Arena *arena, char *filename)
{
	if (setjmp(compiler_jmp_buf)) {
		/* NOTE(rnp): compiler error */
		return 0;
	}

	MetaContext *ctx = push_struct(arena, MetaContext);
	ctx->scratch     = arena_create(.commit_size = MB(1));
	ctx->arena       = arena;

	// NOTE(rnp): nil entity
	*da_push(ctx->arena, &ctx->entity_names) = str8("Nil");
	da_push(ctx->arena, &ctx->entities);

	MetaContext *result = ctx;

	ctx->filename  = push_str8(ctx->arena, str8_from_c_str(filename));
	ctx->directory = str8_chop(&ctx->filename, str8_scan_backwards(ctx->filename, OS_PATH_SEPARATOR_CHAR));
	ctx->fullpath  = str8_from_c_str((c8 *)ctx->directory.data);
	if (ctx->directory.length > 0) str8_chop(&ctx->filename, 1);
	if (ctx->directory.length <= 0) {
		ctx->directory = str8(".");
		ctx->fullpath = push_str8_from_parts(ctx->arena, str8(""), ctx->directory,
		                                     str8(OS_PATH_SEPARATOR), ctx->filename);
	}

	MetaEntryStack entries = meta_entry_stack_from_file(ctx->arena, filename);

	for (i64 i = 0; i < entries.count; i++) {
		MetaEntry *e = entries.data + i;

		switch (e->kind) {
		case MetaEntryKind_Constant:{
			meta_pack_constant(ctx, e);
		}break;

		case MetaEntryKind_Emit:{
			i += meta_pack_emit(ctx, e, entries.count - i);
		}break;

		case MetaEntryKind_Embed:{
			meta_embed(ctx, e, entries.count - i);
		}break;

		case MetaEntryKind_Expand:{
			i += meta_expand(ctx, e, entries.count - i, 0);
		}break;

		case MetaEntryKind_Library:
		case MetaEntryKind_MATLAB:
		{
			if (e->kind == MetaEntryKind_Library && ctx->library_entity.value == 0) {
				ctx->library_entity = meta_intern_entity(ctx, str8("LibraryEntity"), MetaEntityKind_List,
				                                         meta_root_entity_id(ctx), (MetaLocation){0}, 0);
			}

			if (e->kind == MetaEntryKind_MATLAB && ctx->matlab_entity.value == 0) {
				ctx->matlab_entity = meta_intern_entity(ctx, str8("MATLABEntity"), MetaEntityKind_List,
				                                        meta_root_entity_id(ctx), (MetaLocation){0}, 0);
			}

			MetaEntityID parent = e->kind == MetaEntryKind_Library ? ctx->library_entity : ctx->matlab_entity;
			str8 prefix     = e->kind == MetaEntryKind_Library ? str8("Library") : str8("MATLAB");
			str8 scope_name = str8("");
			if (e->argument_count > 0)
				scope_name = meta_entry_argument_expect(e, 0, MetaEntryArgumentKind_String).string;
			i += meta_pack_references(ctx, e, entries.count - i, parent, scope_name, prefix);
		}break;

		case MetaEntryKind_ShaderGroup:{
			i += meta_pack_shader_group(ctx, e, entries.count - i);
		}break;

		case MetaEntryKind_Enumeration:
		case MetaEntryKind_Flags:
		case MetaEntryKind_Struct:
		case MetaEntryKind_Table:
		case MetaEntryKind_Union:
		{
			i += meta_pack_table_entity(ctx, e, entries.count - i, e->name, meta_root_entity_id(ctx));
		}break;

		default:
		{
			meta_entry_error(e, "invalid @%s() in global scope\n", meta_entry_kind_strings[e->kind]);
		}break;
		}
	}

	// NOTE(rnp): sort enitity ids into sub arrays
	{
		assert(ctx->entity_kind_counts[MetaEntityKind_Nil] == 0);

		for EachNonZeroEnumValue(MetaEntityKind, it) {
			if (ctx->entity_kind_counts[it]) {
				ctx->entity_kind_ids[it] = push_array(ctx->arena, typeof(*ctx->entity_kind_ids[it]), ctx->entity_kind_counts[it]);
			}
		}

		da_count entity_counts[MetaEntityKind_Count] = {0};
		for (da_count entity = 1; entity < ctx->entities.count; entity++) {
			MetaEntity *e = ctx->entities.data + entity;
			da_count index = entity_counts[e->kind]++;
			ctx->entity_kind_ids[e->kind][index] = da_index(e, &ctx->entities);
		}
	}

	// NOTE(rnp): resolve reference entities
	{
		for (da_count entity = 0; entity < ctx->entity_kind_counts[MetaEntityKind_Reference]; entity++) {
			MetaEntity *e = ctx->entities.data + ctx->entity_kind_ids[MetaEntityKind_Reference][entity];
			da_count reference_id = meta_lookup_string_slow(ctx->entity_names.data, ctx->entity_names.count, e->reference.reference_name);
			if (reference_id >= 0)
				e->reference.resolved_id.value = reference_id;
		}

		b32 error = 0;
		for (da_count entity = 0; entity < ctx->entity_kind_counts[MetaEntityKind_Reference]; entity++) {
			MetaEntity          *e = ctx->entities.data + ctx->entity_kind_ids[MetaEntityKind_Reference][entity];
			MetaEntityReference *r = &e->reference;
			if (e->reference.resolved_id.value == 0) {
				meta_compiler_error_message(e->location, "undefined reference%s to '%.*s'\n",
				                            r->reference_count > 1? "s" : "",
				                            (i32)r->reference_name.length, r->reference_name.data);
				if (r->reference_count > 1)
					meta_compiler_message("  referenced in %d other places\n", r->reference_count - 1);
				error = 1;
			}
		}
		if (error) meta_error();
	}

	// NOTE(rnp): extract entities referenced by shaders
	{
		for (da_count shader = 0; shader < ctx->entity_kind_counts[MetaEntityKind_Shader]; shader++) {
			da_count    id = ctx->entity_kind_ids[MetaEntityKind_Shader][shader];
			MetaShader *s  = &ctx->entities.data[id].shader;
			for (da_count ref = 0; ref < s->entity_reference_ids.count; ref++) {
				MetaEntityReference *r = &ctx->entities.data[s->entity_reference_ids.data[ref]].reference;
				meta_intern_id(ctx, &ctx->shader_entity_references, r->resolved_id.value);
			}
		}
	}

	// NOTE(rnp): finalize struct info
	{
		da_count struct_infos_count = 0;
		for EachElement(meta_struct_entity_kinds, kind_it)
			struct_infos_count += ctx->entity_kind_counts[meta_struct_entity_kinds[kind_it]];

		ctx->struct_infos_count = struct_infos_count;
		ctx->struct_infos       = push_array(ctx->arena, MetaStruct, struct_infos_count);

		da_count struct_info_index = 0;
		for EachElement(meta_struct_entity_kinds, kind_it) {
			for (da_count it = 0; it < ctx->entity_kind_counts[meta_struct_entity_kinds[kind_it]]; it++) {
				da_count entity = ctx->entity_kind_ids[meta_struct_entity_kinds[kind_it]][it];
				MetaEntity *e = ctx->entities.data + entity;
				e->table.struct_info_id = struct_info_index++;

				MetaStruct *s        = ctx->struct_infos + e->table.struct_info_id;
				s->info.name         = ctx->entity_names.data[entity];
				s->info.member_count = e->table.entry_count;
				s->info.size         = (u32)-1;
				s->members           = e->table.entries[MetaStructField_Name];
				s->location          = e->location;
				s->entity            = (MetaEntityID){entity};
				if (meta_struct_entity_kinds[kind_it] == MetaEntityKind_Union)
					s->info.flags = MetaStructFlag_Union;

				s->member_flags = push_array(ctx->arena, MetaBuildStructMemberFlags, s->info.member_count);
				s->elements     = push_array_no_zero(ctx->arena, i32, s->info.member_count);
				s->type_ids     = push_array_no_zero(ctx->arena, i32, s->info.member_count);
				memory_clear(s->type_ids, -1, sizeof(*s->type_ids) * s->info.member_count);
				memory_clear(s->elements, -1, sizeof(*s->elements) * s->info.member_count);
			}
		}

		// NOTE(rnp): resolve types
		for EachElement(meta_struct_entity_kinds, kind_it) {
			for (da_count it = 0; it < ctx->entity_kind_counts[meta_struct_entity_kinds[kind_it]]; it++) {
				da_count entity = ctx->entity_kind_ids[meta_struct_entity_kinds[kind_it]][it];
				MetaEntity *e = ctx->entities.data + entity;
				MetaStruct *s = ctx->struct_infos + e->table.struct_info_id;

				str8 *types = e->table.entries[MetaStructField_Type];
				for EachIndex(s->info.member_count, member) {
					s->type_ids[member] = meta_lookup_string_slow(meta_kind_meta_types, MetaKind_Count, types[member]);

					if (s->type_ids[member] == -1 && meta_struct_allow_references[kind_it]) {
						s->member_flags[member] = MetaBuildStructMemberFlag_ReferenceType;
						i64 id = meta_lookup_string_slow(ctx->entity_names.data, ctx->entity_names.count, types[member]);
						if (id >= 0) {
							MetaEntityKind kind = ctx->entities.data[id].kind;
							if (!meta_entity_kind_struct_reference_target[kind]) {
								meta_compiler_error(e->location, "struct '%.*s' references entity '%.*s' which is not a valid struct member\n",
								                    (i32)s->info.name.length, s->info.name.data, (i32)types[member].length, types[member].data);
							}
							if (ctx->entities.data[id].kind == MetaEntityKind_Union)
								s->info.flags |= MetaStructFlag_ContainsUnion;
							s->type_ids[member] = id;
						}
					}

					if (s->type_ids[member] == -1) {
						meta_compiler_error(e->location, "struct '%.*s' references undefined type '%.*s'\n",
						                    (i32)s->info.name.length, s->info.name.data, (i32)types[member].length, types[member].data);
					}
				}
			}
		}

		// NOTE(rnp): resolve element counts
		for EachElement(meta_struct_entity_kinds, kind_it) {
			for (da_count it = 0; it < ctx->entity_kind_counts[meta_struct_entity_kinds[kind_it]]; it++) {
				da_count entity = ctx->entity_kind_ids[meta_struct_entity_kinds[kind_it]][it];
				MetaEntity *e = ctx->entities.data + entity;
				MetaStruct *s = ctx->struct_infos + e->table.struct_info_id;

				str8 *elements = e->table.entries[MetaStructField_Elements];
				for EachIndex(s->info.member_count, member) {
					NumberConversion integer = integer_from_str8(elements[member]);
					if (integer.result == NumberConversionResult_Success) {
						s->elements[member] = integer.U64;
					} else {
						str8 ref_name = elements[member];
						if (ref_name.data[0] == '#') {
							s->member_flags[member] |= MetaBuildStructMemberFlag_EnumerationCount;
							str8_chop(&ref_name, 1);
						} else {
							s->member_flags[member] |= MetaBuildStructMemberFlag_ReferenceElements;
						}

						i64 id = meta_lookup_string_slow(ctx->entity_names.data, ctx->entity_names.count, ref_name);
						if (id >= 0) {
							MetaEntity *ee = ctx->entities.data + id;
							b32 valid = ee->kind == MetaEntityKind_Enumeration ||
							           (ee->kind == MetaEntityKind_Constant && ee->constant.kind == MetaConstantKind_Integer);
							if (!valid) {
								// TODO(rnp): point at correct member
								meta_compiler_error(e->location, "struct '%.*s': element count for field '%.*s'"
								                                 "references '%.*s' which is not an integer constant\n",
								                    (i32)s->info.name.length, s->info.name.data,
								                    (i32)s->members[member].length, s->members[member].data,
								                    (i32)elements[member].length, elements[member].data);
							}
							s->elements[member] = id;
						}
					}

					if (s->elements[member] == 0)
						s->info.flags |= MetaStructFlag_ContainsPointer;

					if (s->elements[member] == -1) {
						meta_compiler_error(e->location, "struct '%.*s': element count for field '%.*s' could not be determined\n",
						                    (i32)s->info.name.length, s->info.name.data,
						                    (i32)s->members[member].length, s->members[member].data);
					}
				}
			}
		}

		// NOTE(rnp): resolve size
		// TODO(rnp): depth could be predetermined
		b32 all_done = 0;
		for (u32 iterations = 0; !all_done && iterations < 16; iterations++) {
			for EachIndex(ctx->struct_infos_count, structure) {
				MetaStruct *s = ctx->struct_infos + structure;
				u32 size = 0;
				b32 is_union = (s->info.flags & MetaStructFlag_Union) != 0;
				for EachIndex(s->info.member_count, member) {
					b32 type_reference = (s->member_flags[member] & MetaStructMemberFlag_ReferenceType) != 0;
					u32 elements       = meta_struct_member_elements(ctx, s, member);

					u32 member_size = 0;
					if (type_reference) {
						MetaEntity *ref = ctx->entities.data + s->type_ids[member];
						if (ref->kind == MetaEntityKind_Enumeration || ref->kind == MetaEntityKind_Flags) {
							i64 limit = ref->kind == MetaEntityKind_Flags ? 32 : U32_MAX;
							if (ref->table.entry_count < limit) member_size = sizeof(u32);
							else                                member_size = sizeof(u64);
						} else {
							MetaStruct *sub_struct = ctx->struct_infos + ref->table.struct_info_id;
							if (sub_struct->info.size != (u32)-1) {
								member_size = elements ? sub_struct->info.size * elements : 8;
							} else {
								size = (u32)-1;
								break;
							}
						}
					} else {
						member_size = elements ? meta_kind_byte_sizes[s->type_ids[member]] * elements : 8;
					}
					size = is_union ? Max(size, member_size) : size + member_size;
				}
				if (size != (u32)-1)
					s->info.size = size;
			}

			all_done = 1;
			for EachIndex(ctx->struct_infos_count, structure)
				all_done &= ctx->struct_infos[structure].info.size != (u32)-1;
		}

		if (!all_done) {
			for EachIndex(ctx->struct_infos_count, structure) {
				MetaStruct *s = ctx->struct_infos + structure;
				if (s->info.size == (u32)-1) {
					meta_compiler_error(s->location, "storage size for struct '%.*s' could not be determined\n",
					                    (i32)s->info.name.length, s->info.name.data);
				}
			}
		}
	}

	// NOTE(rnp): finalize base shader nonsense
	{
		for (da_count shader = 0; shader < ctx->entity_kind_counts[MetaEntityKind_Shader]; shader++) {
			MetaEntity *e = ctx->entities.data + ctx->entity_kind_ids[MetaEntityKind_Shader][shader];
			if (e->shader.files[0].length > 0)
				ctx->base_shader_count++;
		}

		ctx->base_shader_ids    = push_array(ctx->arena, da_count, ctx->base_shader_count);
		ctx->base_shader_id_map = push_array(ctx->arena, da_count, ctx->entity_kind_counts[MetaEntityKind_Shader]);

		da_count base_shader_ids_index = 0;
		for (da_count shader = 0; shader < ctx->entity_kind_counts[MetaEntityKind_Shader]; shader++) {
			da_count id = ctx->entity_kind_ids[MetaEntityKind_Shader][shader];
			if (ctx->entities.data[id].shader.files[0].length > 0)
				ctx->base_shader_ids[base_shader_ids_index++] = id;
		}

		// NOTE(rnp): first pass to resolve real shaders
		for (da_count shader = 0; shader < ctx->entity_kind_counts[MetaEntityKind_Shader]; shader++) {
			da_count id = ctx->entity_kind_ids[MetaEntityKind_Shader][shader];
			if (ctx->entities.data[id].shader.files[0].length > 0) {
				ctx->base_shader_id_map[shader] = meta_lookup_id_slow(ctx->base_shader_ids,
				                                                      ctx->base_shader_count,
				                                                      id);
			} else {
				ctx->base_shader_id_map[shader] = -1;
			}
		}

		// NOTE(rnp): second pass to resolve aliases
		for (da_count shader = 0; shader < ctx->entity_kind_counts[MetaEntityKind_Shader]; shader++) {
			da_count id = ctx->entity_kind_ids[MetaEntityKind_Shader][shader];
			if (ctx->base_shader_id_map[shader] == -1) {
				if (ctx->entities.data[id].shader.kind == MetaShaderKind_Alias) {
					ctx->base_shader_id_map[shader] = meta_lookup_id_slow(ctx->base_shader_ids,
					                                                      ctx->base_shader_count,
					                                                      ctx->entities.data[id].shader.alias_parent_id.value);
					assert(ctx->base_shader_id_map[shader] != -1);
				}
			}
		}
	}

	arena_clear(ctx->scratch);
	result->arena = 0;
	return result;
}
