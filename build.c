/* See LICENSE for license details. */
/* NOTE: inspired by nob: https://github.com/tsoding/nob.h */

/* TODO(rnp):
 * [ ]: refactor: allow @Expand to come before the table definition
 * [ ]: cross compile/override baked compiler
 * [ ]: msvc build doesn't detect out of date files correctly
 * [ ]: seperate dwarf debug info
 * [ ]: bug: need to account for member alignment in structs (eg. u64 in bake parameters)
 */

#define BEAMFORMER_IMPORT function
#define BASE_EXPORT       function
#define BASE_IMPORT       function

#include "util.h"

#define BUILD_DEPS_LIST \
	X("base_compiler.h") \
	X("base_linux.c") \
	X("base_platform.h") \
	X("base_types.h") \
	X("base_win32.c") \
	X("meta.c") \
	X("meta.h") \
	X("util.c") \
	X("util.h") \

#include <stdarg.h>
#include <setjmp.h>
#include <stdio.h>

global char *g_argv0;

#define META_NAMESPACE_UPPER "Beamformer"
#define META_NAMESPACE_LOWER "beamformer"

#define OUTDIR    "out"
#define OUTPUT(s) OUTDIR OS_PATH_SEPARATOR s

#if COMPILER_MSVC
  #define COMMON_CFLAGS    "-std:c11"
  #define COMMON_FLAGS     "-nologo", "-Fo:" OUTDIR "\\", "-Z7", "-Zo"
  #define DEBUG_FLAGS      "-Od", "-D_DEBUG"
  #define OPTIMIZED_FLAGS  "-O2"
  #define EXTRA_FLAGS      ""
#else
  #define COMMON_CFLAGS    "-std=c11"
  #define COMMON_FLAGS     "-pipe", "-Wall"
  #define DEBUG_FLAGS      "-O0", "-D_DEBUG", "-Wno-unused-function"
  #define OPTIMIZED_FLAGS  "-O3"
  #define EXTRA_FLAGS_BASE "-Werror", "-Wextra", "-Wno-unused-parameter", \
                           "-Wno-error=unused-function", "-fno-builtin"
  #if COMPILER_GCC
    #define EXTRA_FLAGS EXTRA_FLAGS_BASE, "-Wno-unused-variable"
  #else
    #define EXTRA_FLAGS EXTRA_FLAGS_BASE
  #endif
#endif

#define is_aarch64  ARCH_ARM64
#define is_amd64    ARCH_X64
#define is_unix     OS_LINUX
#define is_w32      OS_WINDOWS
#define is_clang    COMPILER_CLANG
#define is_gcc      COMPILER_GCC
#define is_msvc     COMPILER_MSVC
#define is_abi_msvc ABI_MSVC
#ifdef __MINGW32__
  #define is_mingw 1
#else
  #define is_mingw 0
#endif

#if OS_LINUX

  #include <dirent.h>
  #include <errno.h>
  #include <string.h>
  #include <sys/select.h>
  #include <sys/wait.h>

  #include "base_linux.c"

  #define W32_DECL(x)

  #define OS_SHARED_LINK_LIB(s) "lib" s ".so"
  #define OS_SHARED_LIB(s)      s ".so"
  #define OS_STATIC_LIB(s)      s ".a"
  #define OS_MAIN "main_linux.c"

#elif OS_WINDOWS

  #include <string.h>

  #include "base_win32.c"

  #define W32_DECL(x) x

  #define OS_SHARED_LINK_LIB(s) s ".dll"
  #define OS_SHARED_LIB(s)      s ".dll"
  #define OS_STATIC_LIB(s)      s ".lib"
  #define OS_MAIN "main_w32.c"

#else
  #error Unsupported Platform
#endif

#if COMPILER_CLANG
  #define COMPILER     "clang"
  #define CPP_COMPILER "clang++"
  #define PREPROCESSOR "clang", "-E", "-P"
#elif COMPILER_MSVC
  #define COMPILER     "cl"
  #define CPP_COMPILER "cl"
  #define PREPROCESSOR "cl", "/EP"
#else
  #define COMPILER     "cc"
  #define CPP_COMPILER "c++"
  #define PREPROCESSOR "cc", "-E", "-P"
#endif

#if COMPILER_MSVC
  #define LINK_LIB(name)             name ".lib"
  #define OBJECT(name)               name ".obj"
  #define OUTPUT_DLL(name)           "/LD", "/Fe:", name
  #define OUTPUT_LIB(name)           "/out:" OUTPUT(name)
  #define OUTPUT_EXE(name)           "/Fe:", name
  #define COMPILER_OUTPUT            "/Fo:"
  #define STATIC_LIBRARY_BEGIN(name) "lib", "/nologo", name
#else
  #define LINK_LIB(name)             "-l" name
  #define OBJECT(name)               name ".o"
  #if OS_WINDOWS
  	#define OUTPUT_DLL(name)           "-shared", "-o", name
  #else
  	#define OUTPUT_DLL(name)           "-fPIC", "-shared", "-o", name
  #endif
  #define OUTPUT_LIB(name)           OUTPUT(name)
  #define OUTPUT_EXE(name)           "-o", name
  #define COMPILER_OUTPUT            "-o"
  #define STATIC_LIBRARY_BEGIN(name) "ar", "rc", name
#endif

#include "meta.c"

#define shift(list, count) ((count)--, *(list)++)

#define cmd_append_count da_append_count
#define cmd_append(a, s, ...) da_append_count(a, s, ((char *[]){__VA_ARGS__}), \
                                              (i64)(sizeof((char *[]){__VA_ARGS__}) / sizeof(char *)))

DA_STRUCT(char *, Command);

typedef struct {
	b32   bake_shaders;
	b32   debug;
	b32   generic;
	b32   sanitize;
	b32   tests;
	b32   time;
} Config;
global Config config;

read_only str8 c_file_header = str8_comp(""
	"/* See LICENSE for license details. */\n\n"
	"// GENERATED CODE\n\n"
);

#define BUILD_LOG_KINDS \
	X(Error,    "\x1B[31m[ERROR]\x1B[0m    ") \
	X(Warning,  "\x1B[33m[WARNING]\x1B[0m  ") \
	X(Generate, "\x1B[32m[GENERATE]\x1B[0m ") \
	X(Info,     "\x1B[33m[INFO]\x1B[0m     ") \
	X(Command,  "\x1B[36m[COMMAND]\x1B[0m  ")
#define X(t, ...) BuildLogKind_##t,
typedef enum {BUILD_LOG_KINDS BuildLogKind_Count} BuildLogKind;
#undef X

function void
build_log_base(BuildLogKind kind, char *format, va_list args)
{
	#define X(t, pre) pre,
	read_only char *prefixes[BuildLogKind_Count + 1] = {BUILD_LOG_KINDS "[INVALID] "};
	#undef X
	FILE *out = kind == BuildLogKind_Error? stderr : stdout;
	fputs(prefixes[Min(kind, BuildLogKind_Count)], out);
	vfprintf(out, format, args);
	fputc('\n', out);
}

#define build_log_failure(format, ...) build_log(BuildLogKind_Error, \
                                                 "failed to build: " format, ##__VA_ARGS__)
#define build_log_error(...)    build_log(BuildLogKind_Error,    ##__VA_ARGS__)
#define build_log_generate(...) build_log(BuildLogKind_Generate, ##__VA_ARGS__)
#define build_log_info(...)     build_log(BuildLogKind_Info,     ##__VA_ARGS__)
#define build_log_command(...)  build_log(BuildLogKind_Command,  ##__VA_ARGS__)
#define build_log_warning(...)  build_log(BuildLogKind_Warning,  ##__VA_ARGS__)

function print_format(2, 3) void
build_log(BuildLogKind kind, char *format, ...)
{
	va_list ap;
	va_start(ap, format);
	build_log_base(kind, format, ap);
	va_end(ap);
}

#define build_fatal(fmt, ...) build_fatal_("%s: " fmt, __FUNCTION__, ##__VA_ARGS__)
function no_return print_format(1, 2) void
build_fatal_(char *format, ...)
{
	va_list ap;
	va_start(ap, format);
	build_log_base(BuildLogKind_Error, format, ap);
	va_end(ap);
	os_exit(1);
}

function b32
str8_contains(str8 s, u8 byte)
{
	b32 result = 0;
	for (i64 i = 0 ; !result && i < s.length; i++)
		result |= s.data[i] == byte;
	return result;
}

function void
stream_push_command(Stream *s, CommandList *c)
{
	if (!s->errors) {
		for (i64 i = 0; i < c->count; i++) {
			str8 item = str8_from_c_str(c->data[i]);
			if (item.length) {
				b32 escape = str8_contains(item, ' ') || str8_contains(item, '"');
				if (escape) stream_append_byte(s, '\'');
				stream_append_str8(s, item);
				if (escape) stream_append_byte(s, '\'');
				if (i != c->count - 1) stream_append_byte(s, ' ');
			}
		}
	}
}

function print_format(1, 2) char *
temp_sprintf(char *format, ...)
{
	local_persist char buffer[4096];
	va_list ap;
	va_start(ap, format);
	vsnprintf(buffer, countof(buffer), format, ap);
	va_end(ap);
	return buffer;
}

#if OS_LINUX

function b32
os_rename_file(char *name, char *new)
{
	b32 result = rename(name, new) != -1;
	return result;
}

function b32
os_remove_file(char *name)
{
	b32 result = remove(name) != -1;
	return result;
}

function void
os_make_directory(char *name)
{
	mkdir(name, 0770);
}

#define os_remove_directory(arena, f) os_remove_directory_(AT_FDCWD, (f))
function b32
os_remove_directory_(i32 base_fd, char *name)
{
	/* POSix sucks */
	#ifndef DT_DIR
	enum {DT_DIR = 4, DT_REG = 8, DT_LNK = 10};
	#endif

	i32 dir_fd = openat(base_fd, name, O_DIRECTORY);
	b32 result = dir_fd != -1 || errno == ENOTDIR || errno == ENOENT;
	DIR *dir;
	if (dir_fd != -1 && (dir = fdopendir(dir_fd))) {
		struct dirent *dp;
		while ((dp = readdir(dir))) {
			switch (dp->d_type) {
			case DT_LNK:
			case DT_REG:
			{
				unlinkat(dir_fd, dp->d_name, 0);
			}break;
			case DT_DIR:{
				str8 dir_name = str8_from_c_str(dp->d_name);
				if (!str8_equal(str8("."), dir_name) && !str8_equal(str8(".."), dir_name))
					os_remove_directory_(dir_fd, dp->d_name);
			}break;
			default:{
				build_log_warning("\"%s\": unknown directory entry kind: %d", dp->d_name, dp->d_type);
			}break;
			}
		}

		closedir(dir);
		result = unlinkat(base_fd, name, AT_REMOVEDIR) == 0;
	}
	return result;
}

function u64
os_get_filetime(char *file)
{
	struct stat sb;
	u64 result = (u64)-1;
	if (stat(file, &sb) != -1)
		result = (u64)sb.st_mtim.tv_sec;
	return result;
}

function iptr
os_spawn_process(CommandList *cmd, Stream sb)
{
	pid_t result = fork();
	switch (result) {
	case -1: build_fatal("failed to fork command: %s: %s", cmd->data[0], strerror(errno)); break;
	case  0: {
		if (execvp(cmd->data[0], cmd->data) == -1)
			build_fatal("failed to exec command: %s: %s", cmd->data[0], strerror(errno));
		unreachable();
	} break;
	}
	return (iptr)result;
}

function b32
os_wait_close_process(iptr handle)
{
	b32 result = 0;
	for (;;) {
		i32   status;
		iptr wait_pid = (iptr)waitpid((i32)handle, &status, 0);
		if (wait_pid == -1)
			build_fatal("failed to wait on child process: %s", strerror(errno));
		if (wait_pid == handle) {
			if (WIFEXITED(status)) {
				status = WEXITSTATUS(status);
				/* TODO(rnp): logging */
				result = status == 0;
				break;
			}
			if (WIFSIGNALED(status)) {
				/* TODO(rnp): logging */
				result = 0;
				break;
			}
		} else {
			/* TODO(rnp): handle multiple children */
			InvalidCodePath;
		}
	}
	return result;
}

#elif OS_WINDOWS

enum {
	MOVEFILE_REPLACE_EXISTING = 0x01,

	FILE_ATTRIBUTE_DIRECTORY  = 0x10,

	ERROR_FILE_NOT_FOUND = 0x02,
	ERROR_PATH_NOT_FOUND = 0x03,
};

#pragma pack(push, 1)
typedef struct {
  u32 file_attributes;
  u64 creation_time;
  u64 last_access_time;
  u64 last_write_time;
  u64 file_size;
  u64 reserved;
  c8  file_name[260];
  c8  alternate_file_name[14];
  u32 file_type;
  u32 creator_type;
  u16 finder_flag;
} w32_find_data;
#pragma pack(pop)

W32(b32)  CreateDirectoryA(c8 *, void *);
W32(b32)  CreateProcessA(u8 *, u8 *, iptr, iptr, b32, u32, iptr, u8 *, iptr, iptr);
W32(b32)  FindClose(iptr);
W32(iptr) FindFirstFileA(c8 *, w32_find_data *);
W32(b32)  FindNextFileA(iptr, w32_find_data *);
W32(b32)  GetExitCodeProcess(iptr, u32 *);
W32(b32)  GetFileTime(iptr, iptr, iptr, iptr);
W32(b32)  MoveFileExA(c8 *, c8 *, u32);
W32(b32)  RemoveDirectoryA(c8 *);

function void
os_make_directory(char *name)
{
	CreateDirectoryA(name, 0);
}

function b32
os_remove_directory(Arena *arena, char *name)
{
	w32_find_data find_data[1];
	char *search = temp_sprintf(".\\%s\\*", name);
	iptr  handle = FindFirstFileA(search, find_data);
	b32   result = 1;
	if (handle != INVALID_FILE) {
		do {
			str8 file_name = str8_from_c_str(find_data->file_name);
			if (!str8_equal(str8("."), file_name) && !str8_equal(str8(".."), file_name)) {
				char *full_path = temp_sprintf("%s" OS_PATH_SEPARATOR "%s", name, find_data->file_name);
				if (find_data->file_attributes & FILE_ATTRIBUTE_DIRECTORY) {
					str8 recursive_path = push_str8(arena, str8_from_c_str(full_path));
					os_remove_directory(arena, (char *)recursive_path.data);
				} else {
					DeleteFileA(full_path);
				}
			}
		} while (FindNextFileA(handle, find_data));
		FindClose(handle);
	} else {
		i32 error = GetLastError();
		result = error == ERROR_FILE_NOT_FOUND || error == ERROR_PATH_NOT_FOUND;
	}
	RemoveDirectoryA(name);
	return result;
}

function b32
os_rename_file(char *name, char *new)
{
	b32 result = MoveFileExA(name, new, MOVEFILE_REPLACE_EXISTING) != 0;
	return result;
}

function b32
os_remove_file(char *name)
{
	b32 result = DeleteFileA(name);
	return result;
}

function u64
os_get_filetime(char *file)
{
	u64 result = (u64)-1;
	iptr h = CreateFileA(file, 0, 0, 0, OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, 0);
	if (h != INVALID_FILE) {
		union { struct { u32 low, high; }; u64 U64; } w32_filetime;
		GetFileTime(h, 0, 0, (iptr)&w32_filetime);
		result = w32_filetime.U64;
		CloseHandle(h);
	}
	return result;
}

function iptr
os_spawn_process(CommandList *cmd, Stream sb)
{
	struct {
		u32 cb;
		u8 *reserved, *desktop, *title;
		u32 x, y, x_size, y_size, x_count_chars, y_count_chars;
		u32 fill_attr, flags;
		u16 show_window, reserved_2;
		u8 *reserved_3;
		iptr std_input, std_output, std_error;
	} w32_startup_info = {
		.cb = sizeof(w32_startup_info),
		.flags = 0x100,
		.std_input  = GetStdHandle(STD_INPUT_HANDLE),
		.std_output = GetStdHandle(STD_OUTPUT_HANDLE),
		.std_error  = GetStdHandle(STD_ERROR_HANDLE),
	};

	struct {
		iptr phandle, thandle;
		u32  pid, tid;
	} w32_process_info = {0};

	/* TODO(rnp): warn if we need to clamp last string */
	sb.widx = Min(sb.widx, (i32)(KB(32) - 1));
	if (sb.widx < sb.cap) sb.data[sb.widx]     = 0;
	else                  sb.data[sb.widx - 1] = 0;

	iptr result = INVALID_FILE;
	if (CreateProcessA(0, sb.data, 0, 0, 1, 0, 0, 0, (iptr)&w32_startup_info,
	                   (iptr)&w32_process_info))
	{
		CloseHandle(w32_process_info.thandle);
		result = w32_process_info.phandle;
	}
	return result;
}

function b32
os_wait_close_process(iptr handle)
{
	b32 result = WaitForSingleObject(handle, (u32)-1) != 0xFFFFFFFFUL;
	if (result) {
		u32 status;
		GetExitCodeProcess(handle, &status);
		result = status == 0;
	}
	CloseHandle(handle);
	return result;
}

#endif

#define needs_rebuild(b, ...) needs_rebuild_(b, ((char *[]){__VA_ARGS__}), \
                                             (sizeof((char *[]){__VA_ARGS__}) / sizeof(char *)))
function b32
needs_rebuild_(char *binary, char *deps[], i64 deps_count)
{
	u64 binary_filetime = os_get_filetime(binary);
	u64 argv0_filetime  = os_get_filetime(g_argv0);
	b32 result = (binary_filetime == (u64)-1) | (argv0_filetime > binary_filetime);
	for (i64 i = 0; i < deps_count; i++) {
		u64 filetime = os_get_filetime(deps[i]);
		result |= (filetime == (u64)-1) | (filetime > binary_filetime);
	}
	return result;
}

function b32
run_synchronous(Arena *a, CommandList *command)
{
	Stream sb = arena_stream(a);
	stream_push_command(&sb, command);
	build_log_command("%.*s", (i32)sb.widx, sb.data);
	return os_wait_close_process(os_spawn_process(command, sb));
}

function b32
use_sanitization(void)
{
	return config.sanitize && !is_msvc && !(is_w32 && is_gcc);
}

function void
cmd_base(Arena *a, CommandList *c, b32 cpp, b32 debug)
{
	Config *o = &config;

	cmd_append(a, c, cpp ? CPP_COMPILER : COMPILER);

	if (!is_msvc) {
		/* TODO(rnp): support cross compiling with clang */
		if (!o->generic)     cmd_append(a, c, "-march=native");
		else if (is_amd64)   cmd_append(a, c, "-march=x86-64-v3", "-msse4.1");
		else if (is_aarch64) cmd_append(a, c, "-march=armv8");
	}

	if (!cpp) cmd_append(a, c, COMMON_CFLAGS);
	cmd_append(a, c, COMMON_FLAGS);
	if (debug) cmd_append(a, c, DEBUG_FLAGS);
	else       cmd_append(a, c, OPTIMIZED_FLAGS);

	/* NOTE: ancient gcc bug: https://gcc.gnu.org/bugzilla/show_bug.cgi?id=80454 */
	if (is_gcc) cmd_append(a, c, "-Wno-missing-braces");

	if (!is_msvc) cmd_append(a, c, "-fms-extensions");

	if (debug && (is_unix || is_mingw)) cmd_append(a, c, "-gdwarf-4");

	/* NOTE(rnp): need to avoid w32-gcc for ci */
	b32 sanitize = use_sanitization();
	if (sanitize) cmd_append(a, c, "-fsanitize=address,undefined");
	if (!sanitize && o->sanitize) build_log_warning("santizers not supported with this compiler");
}

function void
check_rebuild_self(Arena *arena, i32 argc, char *argv[])
{
	char *binary = shift(argv, argc);
	#define X(file, ...) file,
	char *deps[] = {__FILE__, BUILD_DEPS_LIST};
	#undef X
	if (needs_rebuild_(binary, deps, countof(deps))) {
		Stream name_buffer = arena_stream(arena);
		stream_append_str8s(&name_buffer, str8_from_c_str(binary), str8(".old"));
		char *old_name = (char *)arena_stream_commit_zero(arena, &name_buffer).data;

		if (!os_rename_file(binary, old_name))
			build_fatal("failed to move: %s -> %s", binary, old_name);

		CommandList c = {0};
		cmd_base(arena, &c, 0, 0);
		cmd_append(arena, &c, EXTRA_FLAGS);
		if (!is_msvc) cmd_append(arena, &c, "-Wno-unused-function");
		cmd_append(arena, &c, __FILE__, OUTPUT_EXE(binary));
		if (is_msvc) cmd_append(arena, &c, "/link", "-incremental:no", "-opt:ref");
		cmd_append(arena, &c, (void *)0);
		if (!run_synchronous(arena, &c)) {
			os_rename_file(old_name, binary);
			build_fatal("failed to rebuild self");
		}
		os_remove_file(old_name);

		c.count = 0;
		cmd_append(arena, &c, binary);
		cmd_append_count(arena, &c, argv, argc);
		cmd_append(arena, &c, (void *)0);
		if (!run_synchronous(arena, &c))
			os_exit(1);

		os_exit(0);
	}
}

function void
usage(char *argv0)
{
	printf("%s [--bake-shaders] [--debug] [--sanitize] [--time]\n"
	       "    --debug:       dynamically link and build with debug symbols\n"
	       "    --generic:     compile for a generic target (x86-64-v3 or armv8 with NEON)\n"
	       "    --sanitize:    build with ASAN and UBSAN\n"
	       "    --tests:       also build programs in tests/\n"
	       "    --time:        print build time\n"
	       , argv0);
	os_exit(0);
}

function void
parse_config(i32 argc, char *argv[])
{
	char *argv0 = shift(argv, argc);
	while (argc > 0) {
		char *arg = shift(argv, argc);
		str8 str   = str8_from_c_str(arg);
		if (str8_equal(str, str8("--bake-shaders"))) {
			config.bake_shaders = 1;
		} else if (str8_equal(str, str8("--debug"))) {
			config.debug = 1;
		} else if (str8_equal(str, str8("--generic"))) {
			config.generic = 1;
		} else if (str8_equal(str, str8("--sanitize"))) {
			config.sanitize = 1;
		} else if (str8_equal(str, str8("--tests"))) {
			config.tests = 1;
		} else if (str8_equal(str, str8("--time"))) {
			config.time = 1;
		} else {
			usage(argv0);
		}
	}
}

/* NOTE(rnp): produce pdbs on w32 */
function void
cmd_pdb(Arena *a, CommandList *cmd, char *name)
{
	if (is_w32 && is_clang && !is_mingw) {
		Stream sb = arena_stream(a);
		stream_append_str8s(&sb, str8("-Wl,/pdb:"), str8_from_c_str(name), str8(".pdb"));
		char *pdb = (char *)arena_stream_commit_zero(a, &sb).data;
		cmd_append(a, cmd, "-fuse-ld=lld", "-g", pdb);
	} else if (is_msvc) {
		Stream sb = arena_stream(a);
		stream_append_str8s(&sb, str8("-PDB:"), str8_from_c_str(name), str8(".pdb"));
		char *pdb = (char *)arena_stream_commit_zero(a, &sb).data;
		cmd_append(a, cmd, "/link", "-incremental:no", "-opt:ref", "-DEBUG", pdb);
	}
}

function void
git_submodule_update(Arena *a, char *name)
{
	Stream sb = arena_stream(a);
	stream_append_str8s(&sb, str8_from_c_str(name), str8(OS_PATH_SEPARATOR), str8(".git"));
	arena_stream_commit_zero(a, &sb);

	CommandList git = {0};
	/* NOTE(rnp): cryptic bs needed to get a simple exit code if name is dirty */
	cmd_append(a, &git, "git", "diff-index", "--quiet", "HEAD", "--", name, (void *)0);
	if (!os_file_exists((c8 *)sb.data) || !run_synchronous(a, &git)) {
		git.count = 1;
		cmd_append(a, &git, "submodule", "update", "--init", "--depth=1", name, (void *)0);
		if (!run_synchronous(a, &git))
			build_fatal("failed to clone required module: %s", name);
	}
}

function b32
build_shared_library(Arena *a, CommandList cc, char *name, char *output, char **libs, i64 libs_count, char **srcs, i64 srcs_count)
{
	cmd_append_count(a, &cc, srcs, srcs_count);
	cmd_append(a, &cc, OUTPUT_DLL(output));
	cmd_pdb(a, &cc, name);
	cmd_append_count(a, &cc, libs, libs_count);
	cmd_append(a, &cc, (void *)0);
	b32 result = run_synchronous(a, &cc);
	if (!result) build_log_failure("%s", output);
	return result;
}

function b32
cc_single_file(Arena *a, CommandList cc, char *exe, char *src, char *dest, char **tail, i64 tail_count)
{
	char *executable[] = {src, is_msvc? "/Fe:" : "-o", dest};
	char *object[]     = {is_msvc? "/c" : "-c", src, is_msvc? "/Fo:" : "-o", dest};

	cmd_append_count(a, &cc, exe? executable : object,
	                 exe? countof(executable) : countof(object));
	if (exe) cmd_pdb(a, &cc, exe);
	cmd_append_count(a, &cc, tail, tail_count);
	cmd_append(a, &cc, (void *)0);
	b32 result = run_synchronous(a, &cc);
	if (!result) build_log_failure("%s", dest);
	return result;
}

function b32
build_static_library_from_objects(Arena *a, char *name, char **flags, i64 flags_count, char **objects, i64 count)
{
	CommandList ar = {0};
	cmd_append(a, &ar, STATIC_LIBRARY_BEGIN(name));
	cmd_append_count(a, &ar, flags, flags_count);
	cmd_append_count(a, &ar, objects, count);
	cmd_append(a, &ar, (void *)0);
	b32 result = run_synchronous(a, &ar);
	if (!result) build_log_failure("%s", name);
	return result;
}

function b32
build_static_library(Arena *a, CommandList cc, char *name, char **deps, char **outputs, i64 count)
{
	/* TODO(rnp): refactor to not need outputs */
	b32 result = 1;
	for (i64 i = 0; i < count; i++)
		result &= cc_single_file(a, cc, 0, deps[i], outputs[i], 0, 0);
	if (result) result = build_static_library_from_objects(a, name, 0, 0, outputs, count);
	return result;
}

function b32
build_raylib(Arena *a)
{
	b32 result = 1, shared = config.debug;
	char *libraylib = shared ? OS_SHARED_LINK_LIB("raylib") : OUTPUT_LIB(OS_STATIC_LIB("raylib"));
	if (needs_rebuild(libraylib, "external/raylib")) {
		git_submodule_update(a, "external/raylib");

		CommandList cc = {0};
		cmd_base(a, &cc, 0, config.debug);
		if (is_unix) cmd_append(a, &cc, "-D_GLFW_X11");
		cmd_append(a, &cc, "-DPLATFORM_DESKTOP_GLFW");
		if (!is_msvc) cmd_append(a, &cc, "-Wno-unused-but-set-variable", "-Wno-unused-function");
		if (is_w32 && is_clang && !is_mingw) cmd_append(a, &cc, "-D_CRT_SECURE_NO_WARNINGS");
		cmd_append(a, &cc, "-Iexternal/include", "-Iexternal/raylib/src", "-Iexternal/raylib/src/external/glfw/include");
		#define RAYLIB_SOURCES \
			X(rglfw)     \
			X(rshapes)   \
			X(rtext)     \
			X(rtextures) \
			X(utils)
		#define X(name) "external/raylib/src/" #name ".c",
		char *srcs[] = {"external/rcore_extended.c", RAYLIB_SOURCES};
		#undef X
		#define X(name) OUTPUT(OBJECT(#name)),
		char *outs[] = {OUTPUT(OBJECT("rcore_extended")), RAYLIB_SOURCES};
		#undef X

		if (shared) {
			char *libs[] = {LINK_LIB("user32"), LINK_LIB("shell32"), LINK_LIB("gdi32"), LINK_LIB("winmm")};
			i64 libs_count = is_w32 ? countof(libs) : 0;
			cmd_append(a, &cc, "-DBUILD_LIBTYPE_SHARED", "-D_GLFW_BUILD_DLL");
			result = build_shared_library(a, cc, "raylib", libraylib, libs, libs_count, srcs, countof(srcs));
		} else {
			result = build_static_library(a, cc, libraylib, srcs, outs, countof(srcs));
		}
	}
	return result;
}

function b32
build_glslang(Arena *a)
{
	b32 result = 1;
	char *lib = OUTPUT_LIB(OS_STATIC_LIB("glslang"));
	if (needs_rebuild(lib, "external/glslang", "external/glslang_local/glslang.cpp")) {
		git_submodule_update(a, "external/glslang");

		// NOTE(rnp): do not build this with debug symbols. The size explodes because c++
		CommandList cc = {0};
		cmd_base(a, &cc, 1, 0);
		cmd_append(a, &cc, "-std=c++17", "-fno-rtti", "-fno-exceptions", "-Wno-unused-but-set-variable");
		cmd_append(a, &cc, "-Iexternal/glslang_local", "-Iexternal/glslang");

		#if OS_WINDOWS
		  #define GLSLANG_SOURCES_OS X(ossource, "glslang/glslang/OSDependent/Windows/")
		#else
		  #define GLSLANG_SOURCES_OS
		#endif

		#define GLSLANG_SOURCES_COMMON \
			X(glslang,           "glslang_local/") \
			X(spirv_c_interface, "glslang/SPIRV/CInterface/") \

		#define GLSLANG_SOURCES \
			GLSLANG_SOURCES_COMMON \
			GLSLANG_SOURCES_OS \

		#define X(name, extra) "external/" extra #name ".cpp",
		char *srcs[] = {GLSLANG_SOURCES};
		#undef X
		#define X(name, ...) OUTPUT(OBJECT(#name)),
		char *outs[] = {GLSLANG_SOURCES};
		#undef X

		result = build_static_library(a, cc, lib, srcs, outs, countof(srcs));
	}
	return result;
}

function b32
build_helper_library(Arena *arena)
{
	CommandList cc = {0};
	cmd_base(arena, &cc, 0, 0);
	cmd_append(arena, &cc, EXTRA_FLAGS);
	if (!is_msvc) cmd_append(arena, &cc, "-Wno-unused-function");
	if (!is_w32)  cmd_append(arena, &cc, "-fPIC");

	/////////////
	// object
	char *object = OUTPUT(OBJECT("ogl_beamformer_lib"));
	b32 result = cc_single_file(arena, cc, 0, "lib/ogl_beamformer_lib.c", object, 0, 0);

	/////////////
	// shared library
	if (result) {
		char *library = OUTPUT(OS_SHARED_LIB("ogl_beamformer_lib"));
		char *libs[]  = {LINK_LIB("Synchronization")};
		i64 libs_count = is_w32 ? countof(libs) : 0;
		result = build_shared_library(arena, cc, "ogl_beamformer_lib", library, libs, libs_count, &object, 1);
	}

	/////////////
	// static library
	if (result) {
		char *library = OUTPUT_LIB(OS_STATIC_LIB("ogl_beamformer_lib_static"));
		result = build_static_library_from_objects(arena, library, 0, 0, &object, 1);
	}

	return result;
}

function void
cmd_beamformer_base(Arena *a, CommandList *c)
{
	cmd_base(a, c, 0, config.debug);
	if (is_clang && is_abi_msvc) cmd_append(a, c, "-std=c23");
	cmd_append(a, c, "-Iexternal/include");
	cmd_append(a, c, EXTRA_FLAGS);
	cmd_append(a, c, config.bake_shaders? "-DBakeShaders=1" : "-DBakeShaders=0");
	if (config.debug) cmd_append(a, c, "-DBEAMFORMER_DEBUG", "-DBEAMFORMER_RENDERDOC_HOOKS");

	/* NOTE(rnp): impossible to autodetect on GCC versions < 14 (ci has 13) */
	cmd_append(a, c, use_sanitization() ? "-DASAN_ACTIVE=1" : "-DASAN_ACTIVE=0");
}

function b32
build_beamformer_main(Arena *arena)
{
	CommandList c = {0};
	cmd_beamformer_base(arena, &c);

	cmd_append(arena, &c, OS_MAIN, OUTPUT_EXE(is_w32 ? "ogl.exe" : "ogl"));
	cmd_pdb(arena, &c, "ogl");
	if (config.debug) {
		if (!is_w32)  cmd_append(arena, &c, "-Wl,--export-dynamic", "-Wl,-rpath,.");
		if (!is_msvc) cmd_append(arena, &c, "-L.");
		cmd_append(arena, &c, LINK_LIB("raylib"));
	} else {
		if (!is_msvc) cmd_append(arena, &c, "-flto");
		cmd_append(arena, &c, OUTPUT(OS_STATIC_LIB("raylib")));
	}
	// TODO(rnp): not sure how to do this with msvc. we don't want a runtime dependence on libc++
	cmd_append(arena, &c, OUTPUT(OS_STATIC_LIB("glslang")));
	if (!(is_w32 && is_clang && !is_mingw)) cmd_append(arena, &c, "-Wl,-Bstatic", "-lstdc++", "-Wl,-Bdynamic");

	if (is_unix)  cmd_append(arena, &c, "-lm");
	if (is_unix)  cmd_append(arena, &c, "-lGL");

	if (is_w32) {
		cmd_append(arena, &c, LINK_LIB("user32"), LINK_LIB("shell32"), LINK_LIB("gdi32"),
		           LINK_LIB("opengl32"), LINK_LIB("winmm"), LINK_LIB("Synchronization"));
		if (is_clang && !is_mingw) cmd_append(arena, &c, "-Wl,/implib:" OUTPUT(OS_STATIC_LIB("main")));
		else if (!is_msvc) cmd_append(arena, &c, "-Wl,--out-implib," OUTPUT(OS_STATIC_LIB("main")));
	}

	cmd_append(arena, &c, (void *)0);

	return run_synchronous(arena, &c);
}

function b32
build_beamformer_as_library(Arena *arena)
{
	CommandList cc = {0};
	cmd_beamformer_base(arena, &cc);

	if (is_msvc) {
		build_static_library_from_objects(arena, OUTPUT_LIB(OS_STATIC_LIB("main")),
		                                  arg_list(char *, "/def", "/name:ogl.exe"),
		                                  arg_list(char *, OUTPUT(OBJECT("main_w32"))));
	}

	char *library = OS_SHARED_LIB("beamformer");
	char *libs[]  = {!is_msvc? "-L." : "", LINK_LIB("raylib"), LINK_LIB("gdi32"),
	                 LINK_LIB("shell32"), LINK_LIB("user32"), LINK_LIB("opengl32"),
	                 LINK_LIB("winmm"), LINK_LIB("Synchronization"), OUTPUT("main.lib")};
	i64 libs_count = is_w32 ? countof(libs) : 0;
	cmd_append(arena, &cc, "-D_BEAMFORMER_DLL");
	b32 result = build_shared_library(arena, cc, "beamformer", library,
	                                  libs, libs_count, arg_list(char *, "beamformer_core.c"));
	return result;
}

function b32
build_tests(Arena *arena)
{
	CommandList cc = {0};
	cmd_base(arena, &cc, 0, config.debug);
	cmd_append(arena, &cc, EXTRA_FLAGS);

	#define TEST_PROGRAMS \
		X("throughput", LINK_LIB("m"), LINK_LIB("zstd"), W32_DECL(LINK_LIB("Synchronization"))) \
		X("decode", LINK_LIB("m"), W32_DECL(LINK_LIB("Synchronization"))) \

	os_make_directory(OUTPUT("tests"));
	if (!is_msvc) cmd_append(arena, &cc, "-Wno-unused-function");
	cmd_append(arena, &cc, "-I.", "-Ilib");

	b32 result = 1;
	i64 cc_count = cc.count;
	#define X(prog, ...) \
		result &= cc_single_file(arena, cc, prog, "tests" OS_PATH_SEPARATOR prog ".c", \
		                         OUTPUT("tests" OS_PATH_SEPARATOR prog), \
		                         arg_list(char *, ##__VA_ARGS__)); \
		cc.count = cc_count;
	TEST_PROGRAMS
	#undef X
	return result;
}

typedef struct {
	Stream  stream;
	Arena  *scratch;
	i32     indentation_level;
} MetaprogramContext;

function b32
meta_write_and_reset(MetaprogramContext *m, char *file)
{
	b32 result = os_write_new_file(file, stream_to_str8(&m->stream));
	if (!result) build_log_failure("%s", file);
	m->stream.widx       = 0;
	m->indentation_level = 0;
	return result;
}

#define meta_push(m, ...) meta_push_(m, arg_list(str8, __VA_ARGS__))
function void
meta_push_(MetaprogramContext *m, str8 *items, i64 count)
{
	stream_append_str8s_(&m->stream, items, count);
}

#define meta_pad(m, b, n)                stream_pad(&(m)->stream, (b), (n))
#define meta_indent(m)                   meta_pad((m), '\t', (m)->indentation_level)
#define meta_begin_line(m, ...)          meta_indent(m), meta_push(m, __VA_ARGS__)
#define meta_end_line(m, ...)                            meta_push(m, ##__VA_ARGS__, str8("\n"))
#define meta_push_line(m, ...)           meta_indent(m), meta_push(m, ##__VA_ARGS__, str8("\n"))
#define meta_begin_scope(m, ...)         meta_push_line(m, __VA_ARGS__), (m)->indentation_level++
#define meta_end_scope(m, ...)           (m)->indentation_level--, meta_push_line(m, __VA_ARGS__)
#define meta_push_f64(m, n)              stream_append_f64(&(m)->stream, (n), 1000000)
#define meta_push_u64(m, n)              stream_append_u64(&(m)->stream, (n))
#define meta_push_i64(m, n)              stream_append_i64(&(m)->stream, (n))
#define meta_push_u64_hex(m, n)          stream_append_hex_u64(&(m)->stream, (n))
#define meta_push_u64_hex_width(m, n, w) stream_append_hex_u64_width(&(m)->stream, (n), (w))

#define MATLAB_NAMESPACE "OGL"

#define meta_begin_matlab_class_cracker(_1, _2, FN, ...) FN
#define meta_begin_matlab_class_1(m, name) meta_begin_scope(m, str8("classdef " name))
#define meta_begin_matlab_class_2(m, name, type) \
  meta_begin_scope(m, str8("classdef " name " < " type))

#define meta_begin_matlab_class(m, ...) \
  meta_begin_matlab_class_cracker(__VA_ARGS__, \
                                  meta_begin_matlab_class_2, \
                                  meta_begin_matlab_class_1)(m, __VA_ARGS__)

function b32
meta_end_and_write_matlab(MetaprogramContext *m, char *path)
{
	while (m->indentation_level > 0) meta_end_scope(m, str8("end"));
	b32 result = meta_write_and_reset(m, path);
	return result;
}

read_only u8 meta_kind_elements[] = {
	#define X(_k, _c, _g, _b, _m, _by, elements, ...) elements,
	META_KIND_LIST
	#undef X
};

read_only str8 meta_kind_matlab_types[] = {
	#define X(_k, _c, _g, _b, m, ...) str8_comp(#m),
	META_KIND_LIST
	#undef X
};

read_only str8 meta_kind_base_c_types[] = {
	#define X(_k, _c, _g, base, ...) str8_comp(#base),
	META_KIND_LIST
	#undef X
};

read_only str8 meta_kind_c_types[] = {
	#define X(_k, c, ...) str8_comp(#c),
	META_KIND_LIST
	#undef X
};

function da_count
meta_entity_children_count(MetaContext *ctx, MetaEntityID entity_id)
{
	MetaEntityID child = ctx->entities.data[entity_id.value].first_child;
	da_count result = 0;
	if (child.value != 0) {
		do {
			result++;
			child = ctx->entities.data[child.value].next_sibling;
		} while (child.value != ctx->entities.data[entity_id.value].first_child.value);
	}
	return result;
}

function da_count *
meta_entity_extract_children(MetaContext *ctx, MetaEntityID entity_id, da_count *children_count, Arena *arena)
{
	*children_count  = meta_entity_children_count(ctx, entity_id);
	da_count *result = push_array_no_zero(arena, da_count, *children_count);

	// NOTE(rnp): children are pushed in LIFO order
	MetaEntity *e = ctx->entities.data + entity_id.value;
	da_count index = 0;
	MetaEntityID child = e->first_child;
	do {
		child = ctx->entities.data[child.value].previous_sibling;
		result[index++] = child.value;
	} while (child.value != e->first_child.value);

	return result;
}

function MetaEntityID
meta_entity_first_child_of_kind(MetaContext *ctx, MetaEntity *e, MetaEntityKind kind)
{
	MetaEntityID result = {0};
	MetaEntityID child  = e->first_child;
	if (child.value) do {
		if (ctx->entities.data[child.value].kind == kind) {
			result = child;
			break;
		}
		child = ctx->entities.data[child.value].next_sibling;
	} while (child.value != e->first_child.value);
	return result;
}

function MetaKind
meta_map_kind(str8 kind, str8 table_name, MetaLocation location)
{
	i64 id = meta_lookup_string_slow(meta_kind_meta_types, MetaKind_Count, kind);
	if (id < 0) {
		meta_compiler_error(location, "Invalid Kind in '%.*s' table expansion: %.*s\n",
		                    (i32)table_name.length, table_name.data, (i32)kind.length, kind.data);
	}
	MetaKind result = (MetaKind)id;
	return result;
}

function CommandList
meta_extract_emit_file_dependencies(MetaContext *ctx, Arena *arena)
{
	CommandList result = {0};
	for (i64 set = 0; set < ctx->emit_sets[MetaEmitLang_C].count; set++) {
		MetaEmitOperationList *ops = ctx->emit_sets[MetaEmitLang_C].data + set;
		for (i64 opcode = 0; opcode < ops->count; opcode++) {
			MetaEmitOperation *op = ops->data + opcode;
			switch (op->kind) {
			case MetaEmitOperationKind_FileBytes:{
				str8 filename = push_str8_from_parts(arena, str8(OS_PATH_SEPARATOR), ctx->directory, op->string);
				*da_push(arena, &result) = (c8 *)filename.data;
			}break;
			default:{}break;
			}
		}
	}
	return result;
}

function void
metagen_push_byte_array(MetaprogramContext *m, str8 bytes)
{
	for (i64 i = 0; i < bytes.length; i++) {
		b32 end_line = (i != 0) && (i % 16) == 0;
		if (i != 0) meta_push(m, end_line ? str8(",") : str8(", "));
		if (end_line) meta_end_line(m);
		if ((i % 16) == 0) meta_indent(m);
		meta_push(m, str8("0x"));
		meta_push_u64_hex(m, bytes.data[i]);
	}
	meta_end_line(m);
}

function void
metagen_push_table(MetaprogramContext *m, str8 row_start, str8 row_end, str8 **column_strings, u64 rows, u64 columns)
{
	Temp scratch;
	DeferLoop(scratch = temp_begin(m->scratch), temp_end(scratch))
	{
		u32 *column_widths = 0;
		if (columns > 1) {
			column_widths = push_array(m->scratch, u32, columns - 1);
			for (u64 column = 0; column < columns - 1; column++) {
				str8 *strings = column_strings[column];
				for (u64 row = 0; row < rows; row++)
					column_widths[column] = Max(column_widths[column], (u32)strings[row].length);
			}
		}

		for (u64 row = 0; row < rows; row++) {
			meta_begin_line(m, row_start);
			for (u64 column = 0; column < columns; column++) {
				str8 text = column_strings[column][row];
				meta_push(m, text);
				i32 pad = columns > 1 ? 1 : 0;
				if (column_widths && column < columns - 1)
					pad += (i32)column_widths[column] - (i32)text.length;
				if (column < columns - 1) meta_pad(m, ' ', pad);
			}
			meta_end_line(m, row_end);
		}
	}
}

function i64
meta_expansion_part_conditional_argument(MetaExpansionConditionalArgument a, u32 entry,
                                         str8 table_name, MetaLocation loc)
{
	i64 result = 0;
	switch (a.kind) {
	case MetaExpansionConditionalArgumentKind_Number:{
		result = a.number;
	}break;

	case MetaExpansionConditionalArgumentKind_Evaluation:
	{
		str8 string   = a.strings[entry];
		MetaKind kind = meta_map_kind(string, table_name, loc);
		result        = meta_kind_elements[kind];
	}break;

	case MetaExpansionConditionalArgumentKind_Reference:{
		str8 string = a.strings[entry];
		NumberConversion integer = integer_from_str8(string);
		if (integer.result != NumberConversionResult_Success) {
			meta_compiler_error(loc, "Invalid integer in '%.*s' table expansion: %.*s\n",
			                    (i32)table_name.length, table_name.data, (i32)string.length, string.data);
		}
		result = integer.S64;
	}break;

	InvalidDefaultCase;
	}

	return result;
}

function b32
meta_expansion_part_conditional(MetaExpansionPart *p, u32 entry, str8 table_name, MetaLocation loc)
{
	assert(p->kind == MetaExpansionPartKind_Conditional);
	b32 result = 0;
	i64 lhs = meta_expansion_part_conditional_argument(p->conditional.lhs, entry, table_name, loc);
	i64 rhs = meta_expansion_part_conditional_argument(p->conditional.rhs, entry, table_name, loc);
	switch (p->conditional.op) {
	case MetaExpansionOperation_LessThan:{    result = lhs < rhs; }break;
	case MetaExpansionOperation_GreaterThan:{ result = lhs > rhs; }break;
	InvalidDefaultCase;
	}
	return result;
}

function void
metagen_run_emit(MetaprogramContext *m, MetaContext *ctx, MetaEmitOperationList *ops, const str8 *evaluation_table)
{
	for (i64 opcode = 0; opcode < ops->count; opcode++) {
		MetaEmitOperation *op = ops->data + opcode;
		switch (op->kind) {
		case MetaEmitOperationKind_String:{ meta_push_line(m, op->string); }break;
		case MetaEmitOperationKind_FileBytes:{
			Temp scratch;
			DeferLoop(scratch = temp_begin(m->scratch), temp_end(scratch))
			{
				str8 filename = push_str8_from_parts(m->scratch, str8(OS_PATH_SEPARATOR), ctx->directory, op->string);
				str8 file     = os_read_entire_file(m->scratch, (c8 *)filename.data);
				m->indentation_level++;
				metagen_push_byte_array(m, file);
				m->indentation_level--;
			}
		}break;
		case MetaEmitOperationKind_Expand:{
			Temp scratch;
			DeferLoop(scratch = temp_begin(m->scratch), temp_end(scratch))
			{
				MetaEmitOperationExpansion *eop = &op->expansion_operation;
				MetaTable *t = &ctx->entities.data[eop->table_entity_id].table;
				str8 table_name = ctx->entity_names.data[eop->table_entity_id];

				u32 alignment_count  = 1;
				u32 evaluation_count = 0;
				for (u32 part = 0; part < eop->part_count; part++) {
					if (eop->parts[part].kind == MetaExpansionPartKind_Alignment)
						alignment_count++;
					if (eop->parts[part].kind == MetaExpansionPartKind_EvalKind ||
					    eop->parts[part].kind == MetaExpansionPartKind_EvalKindCount)
						evaluation_count++;
				}

				MetaKind **evaluation_columns = push_array(m->scratch, MetaKind *, evaluation_count);
				for (u32 column = 0; column < evaluation_count; column++)
					evaluation_columns[column] = push_array(m->scratch, MetaKind, t->entry_count);

				for (u32 part = 0; part < eop->part_count; part++) {
					u32 eval_column = 0;
					MetaExpansionPart *p = eop->parts + part;
					if (p->kind == MetaExpansionPartKind_EvalKind) {
						for (u32 entry = 0; entry < t->entry_count; entry++) {
							evaluation_columns[eval_column][entry] = meta_map_kind(p->strings[entry],
							                                                       table_name, op->location);
						}
						eval_column++;
					}
				}

				str8 **columns = push_array(m->scratch, str8 *, alignment_count);
				for (u32 column = 0; column < alignment_count; column++)
					columns[column] = push_array(m->scratch, str8, t->entry_count);

				Stream sb = arena_stream(m->scratch);
				for (u32 entry = 0; entry < t->entry_count; entry++) {
					u32 column      = 0;
					u32 eval_column = 0;
					for (u32 part = 0; part < eop->part_count; part++) {
						MetaExpansionPart *p = eop->parts + part;
						switch (p->kind) {
						case MetaExpansionPartKind_Alignment:{
							columns[column][entry] = arena_stream_commit_and_reset(m->scratch, &sb);
							column++;
						}break;

						case MetaExpansionPartKind_Conditional:{
							if (!meta_expansion_part_conditional(p, entry, table_name, op->location))
								part += p->conditional.instruction_skip;
						}break;

						case MetaExpansionPartKind_EvalKind:{
							str8 kind = evaluation_table[evaluation_columns[eval_column][entry]];
							stream_append_str8(&sb, kind);
						}break;

						case MetaExpansionPartKind_EvalKindCount:{
							stream_append_u64(&sb, meta_kind_elements[evaluation_columns[eval_column][entry]]);
						}break;

						case MetaExpansionPartKind_Reference:
						case MetaExpansionPartKind_String:
						{
							str8 string = p->kind == MetaExpansionPartKind_Reference ? p->strings[entry] : p->string;
							stream_append_str8(&sb, string);
						}break;
						}
					}

					columns[column][entry] = arena_stream_commit_and_reset(m->scratch, &sb);
				}
				metagen_push_table(m, str8(""), str8(""), columns, t->entry_count, alignment_count);
			}
		}break;
		InvalidDefaultCase;
		}
	}
	meta_end_line(m);
}

function void
metagen_run_emit_set(MetaprogramContext *m, MetaContext *ctx, MetaEmitOperationListSet *emit_set,
                     const str8 *evaluation_table)
{
	for (i64 set = 0; set < emit_set->count; set++) {
		MetaEmitOperationList *ops = emit_set->data + set;
		metagen_run_emit(m, ctx, ops, evaluation_table);
	}
}

function void
metagen_push_counted_enum_body(MetaprogramContext *m, str8 kind, str8 prefix, str8 mid, str8 suffix,
                               str8 *ids, i64 ids_count)
{
	i64 max_id_length = 0;
	for (i64 id = 0; id < ids_count; id++)
		max_id_length = Max(max_id_length, ids[id].length);

	for (i64 id = 0; id < ids_count; id++) {
		meta_begin_line(m, prefix, kind, ids[id]);
		meta_pad(m, ' ', 1 + (i32)(max_id_length - ids[id].length));
		meta_push(m, mid);
		meta_push_u64(m, (u64)id);
		meta_end_line(m, suffix);
	}
}

function void
metagen_push_counted_enum_body_from_ids(MetaprogramContext *m, str8 kind, str8 prefix, str8 mid, str8 suffix,
                                        da_count *ids, str8 *id_names, da_count ids_count)
{
	i64 max_id_length = 0;
	for (i64 id = 0; id < ids_count; id++)
		max_id_length = Max(max_id_length, id_names[ids[id]].length);

	for (i64 id = 0; id < ids_count; id++) {
		meta_begin_line(m, prefix, kind, id_names[ids[id]]);
		meta_pad(m, ' ', 1 + (i32)(max_id_length - id_names[ids[id]].length));
		meta_push(m, mid);
		meta_push_i64(m, id);
		meta_end_line(m, suffix);
	}
}

function void
metagen_push_c_enum(MetaprogramContext *m, str8 kind, b32 flags, str8 *ids, i64 ids_count)
{
	str8 kind_full = push_str8_from_parts(m->scratch, str8(""), kind, str8("_"));
	meta_begin_scope(m, str8("typedef enum {"));
	metagen_push_counted_enum_body(m, kind_full, str8(""), flags ? str8("= 1 << ") : str8("= "), str8(","), ids, ids_count);
	if (!flags) meta_push_line(m, kind_full, str8("Count,"));
	meta_end_scope(m, str8("} "), kind, str8(";\n"));
}

typedef enum {
	MetaPushStructStyle_C,
	MetaPushStructStyle_MATLAB,
	MetaPushStructStyle_Count,
} MetaPushStructStyle;

typedef struct {
	MetaPushStructStyle layout_style;
	MetaPushStructStyle union_style;
	MetaPushStructStyle element_count_style;
	str8 *base_types;
	u8   *base_type_element_count_scales;
	str8  prefix;
	str8  suffix;
	str8  str_element_prefix;
} MetaPushStructParameters;

function void
meta_push_struct_body(MetaContext *ctx, MetaprogramContext *m, MetaEntity *struct_entity,
                      MetaPushStructParameters p)
{
	struct stack_item {MetaEntity *se; u32 member_offset;} init[16];
	struct {
		struct stack_item *data;
		da_count count;
		da_count capacity;
	} stack = {init, 0, countof(init)};

	Temp scratch = temp_begin(m->scratch);

	u32 max_member_count = 0;
	*da_push(m->scratch, &stack) = (struct stack_item){struct_entity, 0};
	while (stack.count > 0) {
		stack.count--;
		MetaEntity *se = stack.data[stack.count].se;
		MetaStruct *s  = ctx->struct_infos + se->table.struct_info_id;
		max_member_count = Max(s->info.member_count, max_member_count);

		u32 member = stack.data[stack.count].member_offset;
		while (member < s->info.member_count) {
			if (s->members[member].length == 0) {
				assert(s->member_flags[member] & MetaStructMemberFlag_ReferenceType);
				*da_push(ctx->scratch, &stack) = (struct stack_item){se, member + 1};
				*da_push(ctx->scratch, &stack) = (struct stack_item){ctx->entities.data + s->type_ids[member], 0};
				break;
			}
			member++;
		}
	}

	str8 *columns[2];
	columns[0] = push_array(m->scratch, str8, max_member_count);
	columns[1] = push_array(m->scratch, str8, max_member_count);

	u32 row = 0, scope = 0;
	*da_push(m->scratch, &stack) = (struct stack_item){struct_entity, 0};
	while (stack.count > 0) {
		stack.count--;
		MetaEntity *se = stack.data[stack.count].se;
		MetaStruct *s  = ctx->struct_infos + se->table.struct_info_id;
		u32 member     = stack.data[stack.count].member_offset;

		while (member < s->info.member_count) {
			b32  type_reference = (s->member_flags[member] & MetaStructMemberFlag_ReferenceType) != 0;
			i32  type_id        = s->type_ids[member];
			str8 member_name    = s->members[member];

			// TODO(rnp): this should get refeactored to build a MetaStructMember then use
			// some common function for printing that instead. If we need another print style
			// this is going to be quite a mess

			assert(member_name.length != 0 || type_reference);

			if (s->members[member].length == 0 &&
			    (p.union_style != MetaPushStructStyle_MATLAB || ctx->entities.data[type_id].kind != MetaEntityKind_Union))
			{
				*da_push(m->scratch, &stack) = (struct stack_item){se, member + 1};
				*da_push(m->scratch, &stack) = (struct stack_item){ctx->entities.data + type_id, 0};

				MetaStruct *ss = ctx->struct_infos + ctx->entities.data[type_id].table.struct_info_id;
				if (p.layout_style == MetaPushStructStyle_C && ss->info.flags & MetaStructFlag_Union) {
					metagen_push_table(m, p.prefix, p.suffix, columns, row, 2);
					meta_begin_scope(m, str8("union {"));
					row = 0;
					scope++;
				}

				break;
			} else {
				Stream sb = arena_stream(m->scratch);

				b32 enum_count         = (s->member_flags[member] & MetaBuildStructMemberFlag_EnumerationCount) != 0;
				b32 elements_reference = enum_count || (s->member_flags[member] & MetaBuildStructMemberFlag_ReferenceElements) != 0;

				u32 resolved_element_count = meta_struct_member_elements(ctx, s, member);

				// NOTE(rnp): member name column
				{
					read_only str8 elements_count_open[MetaPushStructStyle_Count] = {
						[MetaPushStructStyle_C]      = str8_comp("["),
						[MetaPushStructStyle_MATLAB] = str8_comp("("),
					};
					read_only str8 elements_count_close[MetaPushStructStyle_Count] = {
						[MetaPushStructStyle_C]      = str8_comp("]"),
						[MetaPushStructStyle_MATLAB] = str8_comp(")"),
					};
					read_only i32 name_column[MetaPushStructStyle_Count] = {
						[MetaPushStructStyle_C]      = 1,
						[MetaPushStructStyle_MATLAB] = 0,
					};

					if (type_reference && p.union_style == MetaPushStructStyle_MATLAB) {
						MetaEntity *re = ctx->entities.data + type_id;
						MetaStruct *rs = ctx->struct_infos + re->table.struct_info_id;
						if (member_name.length == 0) {
							assert(rs->info.flags & MetaStructFlag_Union);
							member_name = str8("data");
						}
						if (rs->info.flags & MetaStructFlag_Union)
							resolved_element_count *= rs->info.size;
					} else if (!type_reference && p.base_type_element_count_scales) {
						resolved_element_count *= p.base_type_element_count_scales[type_id];
					}

					if (resolved_element_count > 1 || p.element_count_style == MetaPushStructStyle_MATLAB) {
						if ((s->info.flags & MetaStructFlag_ContainsPointer) && p.layout_style == MetaPushStructStyle_C)
							stream_append_str8(&sb, resolved_element_count == 0 ? str8("*") : str8(" "));

						stream_append_str8s(&sb, member_name, elements_count_open[p.layout_style]);
						if (elements_reference && p.element_count_style != MetaPushStructStyle_MATLAB) {
							stream_append_str8s(&sb, p.str_element_prefix, ctx->entity_names.data[s->elements[member]]);
							if (enum_count) stream_append_str8(&sb, str8("_Count"));
						} else {
							if (p.element_count_style == MetaPushStructStyle_MATLAB)
								stream_append_str8(&sb, resolved_element_count ? str8("1, ") : str8("1, :"));
							if (resolved_element_count) stream_append_u64(&sb, resolved_element_count);
						}
						stream_append_str8(&sb, elements_count_close[p.layout_style]);
					} else {
						if ((s->info.flags & MetaStructFlag_ContainsPointer) && p.layout_style == MetaPushStructStyle_C)
							stream_append_str8(&sb, resolved_element_count == 0 ? str8("*") : str8(" "));
						stream_append_str8(&sb, member_name);
					}

					columns[name_column[p.layout_style]][row] = arena_stream_commit_and_reset(m->scratch, &sb);
				}

				// NOTE(rnp): type column
				{
					read_only i32 type_column[MetaPushStructStyle_Count] = {
						[MetaPushStructStyle_C]      = 0,
						[MetaPushStructStyle_MATLAB] = 1,
					};

					if (type_reference) {
						MetaEntity *re = ctx->entities.data + type_id;
						MetaStruct *rs = 0;

						if (meta_entity_kind_is_struct[re->kind])
							rs = ctx->struct_infos + re->table.struct_info_id;

						if (rs && (rs->info.flags & MetaStructFlag_Union) && p.union_style == MetaPushStructStyle_MATLAB) {
							stream_append_str8(&sb, p.base_types[MetaKind_U8]);
							if (p.layout_style == MetaPushStructStyle_MATLAB)
								stream_append_str8(&sb, str8("  % +"));
						} else if ((re->kind == MetaEntityKind_Enumeration || re-> kind == MetaEntityKind_Flags) 
							&& p.layout_style == MetaPushStructStyle_MATLAB) {
							// NOTE(rnp): matlab enumerations are int32 if we make this uint32
							// MATLAB won't fuck up the type when the field is assigned
							stream_append_str8(&sb, p.base_types[MetaKind_U32]);
							if (p.layout_style == MetaPushStructStyle_MATLAB)
								stream_append_str8(&sb, str8(" % "));
						} else {
							if (p.layout_style == MetaPushStructStyle_MATLAB) {
								// NOTE(rnp): matlab has really broken requirements around sub structures
								// we can only use an opaque struct here
								stream_append_str8(&sb, str8("struct % "));
							} else {
								str8 name = rs ? rs->info.name : ctx->entity_names.data[type_id];
								stream_append_str8s(&sb, p.str_element_prefix, name);
							}
						}

						if (p.layout_style == MetaPushStructStyle_MATLAB) {
							stream_append_str8s(&sb, p.str_element_prefix,
							                    rs ? rs->info.name : ctx->entity_names.data[type_id]);
						}
					} else {
						stream_append_str8(&sb, p.base_types[type_id]);
					}

					columns[type_column[p.layout_style]][row] = arena_stream_commit_and_reset(m->scratch, &sb);
				}

				row++;
				member++;
			}
		}

		if (member == s->info.member_count && s->info.flags & MetaStructFlag_Union && p.layout_style == MetaPushStructStyle_C) {
			metagen_push_table(m, p.prefix, p.suffix, columns, row, 2);
			while (scope > 0) {
				meta_end_scope(m, str8("};"));
				scope--;
			}
			row = 0;
		}
	}
	metagen_push_table(m, p.prefix, p.suffix, columns, row, 2);

	temp_end(scratch);
}

function void
meta_push_matlab_properties(MetaprogramContext *m, MetaContext *ctx, MetaStruct *meta_struct)
{

	DeferLoop(meta_begin_scope(m, str8("properties")), meta_end_scope(m, str8("end")))
	{
		meta_push_struct_body(ctx, m, meta_entity(ctx, meta_struct->entity), (MetaPushStructParameters){
			.layout_style        = MetaPushStructStyle_MATLAB,
			.union_style         = MetaPushStructStyle_MATLAB,
			.element_count_style = MetaPushStructStyle_MATLAB,
			.base_types          = (str8 *)meta_kind_matlab_types,
			.suffix              = str8(""),
			.str_element_prefix  = str8(MATLAB_NAMESPACE META_NAMESPACE_UPPER),
			.base_type_element_count_scales = (u8 *)meta_kind_elements,
		});
	}
}

function void
meta_push_shader_reload_info(MetaprogramContext *m, MetaContext *ctx)
{
	if (!ctx->base_shader_count)
		return;

	///////////////////////////////
	// NOTE(rnp): reloadable infos
	meta_begin_scope(m, str8("read_only " META_NAMESPACE_UPPER "ShaderKind " META_NAMESPACE_LOWER "_reloadable_shader_kinds[] = {"));
	{
		for (da_count shader = 0; shader < ctx->base_shader_count; shader++) {
			da_count id = ctx->base_shader_ids[shader];
			meta_push_line(m, str8(META_NAMESPACE_UPPER "ShaderKind_"), ctx->entity_names.data[id], str8(","));
		}
	} meta_end_scope(m, str8("};\n"));

	meta_begin_scope(m, str8("read_only str8 *" META_NAMESPACE_LOWER "_reloadable_shader_files[] = {"));
	{
		for (da_count shader = 0; shader < ctx->base_shader_count; shader++) {
			da_count    id = ctx->base_shader_ids[shader];
			MetaShader *s  = &ctx->entities.data[id].shader;
			meta_begin_line(m, str8("(str8 []){str8_comp(\""), s->files[0], str8("\")"));
			if (s->files[1].length)
				meta_push(m, str8(", str8_comp(\""), s->files[1], str8("\")"));
			meta_end_line(m, str8("},"));
		}
	} meta_end_scope(m, str8("};\n"));

	meta_begin_scope(m, str8("read_only i32 " META_NAMESPACE_LOWER "_shader_reloadable_index_by_shader[] = {"));
	{
		for (da_count shader = 0; shader < ctx->entity_kind_counts[MetaEntityKind_Shader]; shader++) {
			meta_indent(m);
			meta_push_i64(m, ctx->base_shader_id_map[shader]);
			meta_end_line(m, str8(","));
		}
	} meta_end_scope(m, str8("};\n"));

	{
		u32 info_index = 0;
		for (da_count group = 0; group < ctx->entity_kind_counts[MetaEntityKind_ShaderGroup]; group++) {
			da_count id   = ctx->entity_kind_ids[MetaEntityKind_ShaderGroup][group];
			str8     name = ctx->entity_names.data[id];
			meta_begin_line(m, str8("read_only i32 " META_NAMESPACE_LOWER "_reloadable"));
			for (i64 i = 0; i < name.length; i++) {
				if IsUpper(name.data[i])
					stream_append_byte(&m->stream, '_');
				stream_append_byte(&m->stream, ToLower(name.data[i]));
			}

			meta_begin_scope(m, str8("_shader_info_indices[] = {")); {
				MetaEntityID child = ctx->entities.data[id].first_child;
				do {
					/* TODO(rnp): store base shader list in a better format */
					for (da_count bs = 0; bs < ctx->base_shader_count; bs++) {
						if (ctx->base_shader_ids[bs] == child.value) {
							meta_indent(m);
							meta_push_u64(m, info_index++);
							meta_end_line(m, str8(","));
							break;
						}
					}
					child = ctx->entities.data[child.value].next_sibling;
				} while (child.value != ctx->entities.data[id].first_child.value);
			} meta_end_scope(m, str8("};\n"));
		}
	}

	////////////////////////////////////
	// NOTE(rnp): shader header strings
	Temp scratch;
	DeferLoop(scratch = temp_begin(m->scratch), temp_end(scratch))
	DeferLoop(meta_begin_scope(m, str8("read_only str8 " META_NAMESPACE_LOWER
	                                   "_shader_global_header_strings[] = {")),
	          meta_end_scope(m, str8("};\n")))
	{
		for (da_count ref = 0; ref < ctx->shader_entity_references.count; ref++) {
			da_count    entity_id   = ctx->shader_entity_references.data[ref];
			str8        entity_name = ctx->entity_names.data[entity_id];
			MetaEntity *e           = ctx->entities.data + entity_id;

			switch (e->kind) {

			case MetaEntityKind_Constant:{
				meta_begin_line(m, str8("str8_comp(\"#define "), entity_name, str8(" ("));
				switch(e->constant.kind) {
				case MetaConstantKind_Integer:{ meta_push_u64(m, e->constant.U64); }break;
				case MetaConstantKind_Float:{   meta_push_f64(m, e->constant.F64); }break;
				InvalidDefaultCase;
				}
				meta_end_line(m, str8(")\\n\\n\"),"));
			}break;

			case MetaEntityKind_Struct:{
				meta_push_line(m, str8("str8_comp(\"\""));
				meta_push_line(m, str8("\"struct "), entity_name, str8(" {\\n\""));
				meta_push_struct_body(ctx, m, e, (MetaPushStructParameters){
					.layout_style        = MetaPushStructStyle_C,
					.union_style         = MetaPushStructStyle_C,
					.element_count_style = MetaPushStructStyle_C,
					.base_types          = (str8 *)meta_kind_glsl_types,
					.prefix              = str8("\"  "),
					.suffix              = str8(";\\n\""),
				});
				meta_push_line(m, str8("\"};\\n\""));
				meta_push_line(m, str8("\"layout(std430, buffer_reference) buffer "), entity_name, str8("Reference {\\n\""));
				meta_push_struct_body(ctx, m, e, (MetaPushStructParameters){
					.layout_style        = MetaPushStructStyle_C,
					.union_style         = MetaPushStructStyle_C,
					.element_count_style = MetaPushStructStyle_C,
					.base_types          = (str8 *)meta_kind_glsl_types,
					.prefix              = str8("\"  "),
					.suffix              = str8(";\\n\""),
				});
				meta_push_line(m, str8("\"};\\n\""));
				meta_push_line(m, str8("\"\\n\"),"));
			}break;

			case MetaEntityKind_PushConstants:{
				meta_push_line(m, str8("str8_comp(\"\""));
				meta_push_line(m, str8("\"layout(push_constant, std430) uniform PushConstants {\\n\""));
				meta_push_struct_body(ctx, m, e, (MetaPushStructParameters){
					.layout_style        = MetaPushStructStyle_C,
					.union_style         = MetaPushStructStyle_C,
					.element_count_style = MetaPushStructStyle_C,
					.base_types          = (str8 *)meta_kind_glsl_types,
					.prefix              = str8("\"  "),
					.suffix              = str8(";\\n\""),
				});
				meta_push_line(m, str8("\"} pc;\\n\""));
				meta_push_line(m, str8("\"\\n\"),"));
			}break;

			case MetaEntityKind_Flags:{
				meta_push_line(m, str8("str8_comp(\"\""));
				metagen_push_counted_enum_body(m, str8(""), str8("\"#define "), str8("((CompileFlags & (1 << "),
				                               str8(")) != 0)\\n\""), e->table.entries[0], e->table.entry_count);
				meta_push_line(m, str8("\"\\n\"),"));
			}break;

			case MetaEntityKind_Enumeration:{
				str8 kind_name = push_str8_from_parts(m->scratch, str8(""), entity_name, str8("_"));
				meta_push_line(m, str8("str8_comp(\"\""));
				metagen_push_counted_enum_body(m, kind_name, str8("\"#define "), str8(""), str8("\\n\""),
				                               e->table.entries[0], e->table.entry_count);
				meta_push_line(m, str8("\"\\n\"),"));
			}break;

			InvalidDefaultCase;
			}
		}
	}

	meta_begin_scope(m, str8("read_only b8 " META_NAMESPACE_LOWER "_shader_has_primitive[] = {"));
	for (da_count bs = 0; bs < ctx->base_shader_count; bs++) {
		MetaShader *s = &ctx->entities.data[ctx->base_shader_ids[bs]].shader;
		meta_push_line(m, s->kind == MetaShaderKind_Render ? str8("1,") : str8("0,"));
	}
	meta_end_scope(m, str8("};\n"));

	meta_begin_scope(m, str8("read_only b8 " META_NAMESPACE_LOWER "_shader_primitive_is_vertex[] = {"));
	for (da_count bs = 0; bs < ctx->base_shader_count; bs++) {
		MetaShader *s = &ctx->entities.data[ctx->base_shader_ids[bs]].shader;
		b8 vertex = s->kind == MetaShaderKind_Render && s->render.kind == MetaShaderPrimitiveKind_Vertex;
		meta_push_line(m, vertex ? str8("1,") : str8("0,"));
	}
	meta_end_scope(m, str8("};\n"));
}

function void
meta_push_shader_bake(MetaprogramContext *m, MetaContext *ctx)
{
	for (da_count bs = 0; bs < ctx->base_shader_count; bs++) {
		MetaShader *s = &ctx->entities.data[ctx->base_shader_ids[bs]].shader;

		str8 shader_name = ctx->entity_names.data[ctx->base_shader_ids[bs]];

		for EachElement(s->files, it) {
			if (s->files[it].length > 0) {
				meta_begin_line(m, str8("read_only u8 " META_NAMESPACE_LOWER  "_shader_"));
				for (i64 i = 0; i < shader_name.length; i++)
					stream_append_byte(&m->stream, ToLower(shader_name.data[i]));

				if (s->kind == MetaShaderKind_Render)
					meta_push(m, it == 0 ? str8("_primitive") : str8("_fragment"));

				Temp scratch;
				DeferLoop(meta_begin_scope(m, str8("_bytes[] = {")), meta_end_scope(m, str8("};\n")))
				DeferLoop(scratch = temp_begin(m->scratch), temp_end(scratch))
				{
					str8 filename = push_str8_from_parts(m->scratch, str8(OS_PATH_SEPARATOR), str8("shaders"), s->files[it]);
					str8 file     = os_read_entire_file(m->scratch, (c8 *)filename.data);
					metagen_push_byte_array(m, file);
				}
			}
		}
	}

	meta_begin_scope(m, str8("read_only str8 *" META_NAMESPACE_LOWER "_shader_data[] = {")); {
		for (da_count bs = 0; bs < ctx->base_shader_count; bs++) {
			MetaShader *s = &ctx->entities.data[ctx->base_shader_ids[bs]].shader;

			str8 shader_name = ctx->entity_names.data[ctx->base_shader_ids[bs]];

			if (s->kind == MetaShaderKind_Render) {
				meta_begin_scope(m, str8("(str8 []){"));
				meta_indent(m);
			} else {
				meta_begin_line(m,  str8("(str8 []){"));
			}

			meta_push(m, str8("{.data = (u8 *)" META_NAMESPACE_LOWER "_shader_"));
			for (i64 i = 0; i < shader_name.length; i++)
				stream_append_byte(&m->stream, ToLower(shader_name.data[i]));

			if (s->kind == MetaShaderKind_Render)
				meta_push(m, str8("_primitive"));

			meta_push(m, str8("_bytes, .length = countof(" META_NAMESPACE_LOWER "_shader_"));
			for (i64 i = 0; i < shader_name.length; i++)
				stream_append_byte(&m->stream, ToLower(shader_name.data[i]));

			if (s->kind == MetaShaderKind_Render)
				meta_push(m, str8("_primitive"));
			meta_push(m, str8("_bytes)}"));

			if (s->kind == MetaShaderKind_Render) {
				meta_end_line(m, str8(","));
				meta_begin_line(m, str8("{.data = (u8 *)" META_NAMESPACE_LOWER "_shader_"));
				for (i64 i = 0; i < shader_name.length; i++)
					stream_append_byte(&m->stream, ToLower(shader_name.data[i]));

				meta_push(m, str8("_fragment_bytes, .length = countof(" META_NAMESPACE_LOWER "_shader_"));
				for (i64 i = 0; i < shader_name.length; i++)
					stream_append_byte(&m->stream, ToLower(shader_name.data[i]));
				meta_end_line(m, str8("_fragment_bytes)}"));
			}

			if (s->kind == MetaShaderKind_Render) meta_end_scope(m, str8("},"));
			else                                  meta_end_line(m,  str8("},"));
		}
	} meta_end_scope(m, str8("};\n"));
}

function void
metagen_emit_c_str8_list(MetaprogramContext *m, str8 *strs, u32 count)
{
	meta_begin_scope(m, str8("(str8 []){"));
	for (u32 index = 0; index < count; index++)
		meta_push_line(m, str8("str8_comp(\""), strs[index], str8("\"),"));
	meta_end_scope(m, str8("},"));
}

function b32
metagen_emit_c_code(MetaContext *ctx, Arena *arena)
{
	char *out, *out_shaders;
	{
		str8 basename;
		str8_split(ctx->filename, &basename, 0, '.');

		Stream sb = arena_stream(arena);
		stream_append_str8s(&sb, ctx->directory, str8(OS_PATH_SEPARATOR), str8("generated"));
		stream_append_byte(&sb, 0);
		os_make_directory((c8 *)sb.data);
		stream_reset(&sb, sb.widx - 1);

		stream_append_str8s(&sb, str8(OS_PATH_SEPARATOR), basename, str8(".c"));
		stream_append_byte(&sb, 0);

		out = (c8 *)arena_stream_commit_and_reset(arena, &sb).data;

		stream_append_str8s(&sb, ctx->directory, str8(OS_PATH_SEPARATOR), str8("generated"));
		stream_append_str8s(&sb, str8(OS_PATH_SEPARATOR), basename, str8("_shader_data.c"));
		stream_append_byte(&sb, 0);

		out_shaders = (c8 *)arena_stream_commit_zero(arena, &sb).data;
	}

	MetaprogramContext m[1] = {{.stream = arena_stream(arena), .scratch = ctx->scratch}};

	arena_clear(m->scratch);

	if (setjmp(compiler_jmp_buf)) {
		build_fatal("Failed to generate C Code");
	}

	b32 result = 1;

	////////////////////////////
	// NOTE(rnp): shader baking
	if (ctx->base_shader_count) {
		char **deps = push_array(m->scratch, char *, 2 * ctx->base_shader_count);
		u32 dep_count = 0;
		for (da_count bs = 0; bs < ctx->base_shader_count; bs++) {
			MetaShader *s = &ctx->entities.data[ctx->base_shader_ids[bs]].shader;
			deps[dep_count++] = (c8 *)push_str8_from_parts(m->scratch, str8(OS_PATH_SEPARATOR),
			                                               str8("shaders"), s->files[0]).data;
			if (s->files[1].length > 0)
				deps[dep_count++] = (c8 *)push_str8_from_parts(m->scratch, str8(OS_PATH_SEPARATOR),
				                                               str8("shaders"), s->files[1]).data;
		}

		if (needs_rebuild_(out_shaders, deps, dep_count)) {
			build_log_generate("%.*s: baking shaders", (i32)ctx->filename.length, ctx->filename.data);
			meta_push(m, c_file_header);
			meta_push_shader_bake(m, ctx);
			result &= meta_write_and_reset(m, out_shaders);
		}
	}

	arena_clear(m->scratch);

	{
		CommandList deps = meta_extract_emit_file_dependencies(ctx, m->scratch);
		*da_push(m->scratch, &deps) = (c8 *)ctx->fullpath.data;
		if (!needs_rebuild_(out, deps.data, deps.count))
			return result;
	}

	arena_clear(m->scratch);

	build_log_generate("%.*s: C Code", (i32)ctx->filename.length, ctx->filename.data);

	meta_push(m, c_file_header);

	/////////////////////////
	// NOTE(rnp): constants
	{
		u32 integers = 0;
		u32 floats   = 0;

		for (da_count constant = 0; constant < ctx->entity_kind_counts[MetaEntityKind_Constant]; constant++) {
			da_count    id = ctx->entity_kind_ids[MetaEntityKind_Constant][constant];
			MetaEntity *e  = ctx->entities.data + id;
			if (e->constant.kind == MetaConstantKind_Integer) integers++;
			if (e->constant.kind == MetaConstantKind_Float)   floats++;
		}

		u32 row_alloc_count = Max(integers, floats);
		str8 *columns[2];
		columns[0] = push_array(m->scratch, str8, row_alloc_count);
		columns[1] = push_array(m->scratch, str8, row_alloc_count);

		u32 row_count;

		row_count = 0;
		if (integers) meta_push_line(m, str8("// NOTE: Constants (Integer)"));
		for (da_count constant = 0; constant < ctx->entity_kind_counts[MetaEntityKind_Constant]; constant++) {
			da_count    id = ctx->entity_kind_ids[MetaEntityKind_Constant][constant];
			MetaEntity *e  = ctx->entities.data + id;
			if (e->constant.kind == MetaConstantKind_Integer) {
				Stream sb = arena_stream(m->scratch);
				stream_append_str8(&sb, str8("("));
				stream_append_u64(&sb, e->constant.U64);
				columns[0][row_count] = ctx->entity_names.data[id];
				columns[1][row_count] = arena_stream_commit(m->scratch, &sb);
				row_count++;
			}
		}
		metagen_push_table(m, str8("#define " META_NAMESPACE_UPPER), str8(")"), columns, row_count, 2);

		row_count = 0;
		if (floats) meta_push_line(m, str8("\n// NOTE: Constants (Float)"));
		for (da_count constant = 0; constant < ctx->entity_kind_counts[MetaEntityKind_Constant]; constant++) {
			da_count    id = ctx->entity_kind_ids[MetaEntityKind_Constant][constant];
			MetaEntity *e  = ctx->entities.data + id;
			if (e->constant.kind == MetaConstantKind_Float) {
				Stream sb = arena_stream(m->scratch);
				stream_append_str8(&sb, str8("("));
				stream_append_f64(&sb, e->constant.F64, 1000000);
				columns[0][row_count] = ctx->entity_names.data[id];
				columns[1][row_count] = arena_stream_commit(m->scratch, &sb);
				row_count++;
			}
		}
		metagen_push_table(m, str8("#define " META_NAMESPACE_UPPER), str8(")"), columns, row_count, 2);

		if (integers || floats) meta_push(m, str8("\n"));
	}

	arena_clear(m->scratch);

	/////////////////////////
	// NOTE(rnp): enumerants
	for EachElement(meta_enum_entity_kinds, it) {
		b32 flags = meta_enum_entity_kinds[it] == MetaEntityKind_Flags;
		for EachIndex((u64)ctx->entity_kind_counts[meta_enum_entity_kinds[it]], kind) {
			da_count    id = ctx->entity_kind_ids[meta_enum_entity_kinds[it]][kind];
			MetaEntity *e  = ctx->entities.data + id;

			str8 enum_name = push_str8_from_parts(m->scratch, str8(""), str8(META_NAMESPACE_UPPER),
			                                      ctx->entity_names.data[id]);
			metagen_push_c_enum(m, enum_name, flags, e->table.entries[0], e->table.entry_count);
		}
	}

	arena_clear(m->scratch);

	// TODO(rnp): technically this needs to be namespaced to the file they are coming from
	if (ctx->entity_kind_counts[MetaEntityKind_Shader]) {
		str8 kind      = str8(META_NAMESPACE_UPPER "ShaderKind");
		str8 kind_full = str8(META_NAMESPACE_UPPER "ShaderKind_");
		meta_begin_scope(m, str8("typedef enum {"));
		metagen_push_counted_enum_body_from_ids(m, kind_full, str8(""), str8("= "), str8(","),
		                                        ctx->entity_kind_ids[MetaEntityKind_Shader], ctx->entity_names.data,
		                                        ctx->entity_kind_counts[MetaEntityKind_Shader]);
		meta_push_line(m, kind_full, str8("Count,\n"));

		str8 *columns[2];
		columns[0] = push_array(m->scratch, str8, ctx->entity_kind_counts[MetaEntityKind_ShaderGroup] * 3);
		columns[1] = push_array(m->scratch, str8, ctx->entity_kind_counts[MetaEntityKind_ShaderGroup] * 3);

		u32 rows = 0;
		for (da_count group = 0; group < ctx->entity_kind_counts[MetaEntityKind_ShaderGroup]; group++) {
			da_count     id    = ctx->entity_kind_ids[MetaEntityKind_ShaderGroup][group];
			MetaEntityID child = ctx->entities.data[id].first_child;
			str8         name  = ctx->entity_names.data[id];

			da_count shader_count = meta_entity_children_count(ctx, (MetaEntityID){.value = id});

			if (child.value != 0) {
				// NOTE(rnp): childen pushed in LIFO order
				str8 first_name = ctx->entity_names.data[ctx->entities.data[child.value].previous_sibling.value];
				str8 last_name  = ctx->entity_names.data[child.value];

				columns[0][3 * group + 0] = push_str8_from_parts(m->scratch, str8(""), kind, str8("_"), name, str8("First"));
				columns[1][3 * group + 0] = push_str8_from_parts(m->scratch, str8(""), str8("= "), kind, str8("_"), first_name);

				columns[0][3 * group + 1] = push_str8_from_parts(m->scratch, str8(""), kind, str8("_"), name, str8("Last"));
				columns[1][3 * group + 1] = push_str8_from_parts(m->scratch, str8(""),str8("= "), kind, str8("_"), last_name);

				columns[0][3 * group + 2] = push_str8_from_parts(m->scratch, str8(""), kind, str8("_"), name, str8("Count"));
				Stream sb = arena_stream(m->scratch);
				stream_append_str8(&sb, str8("= "));
				stream_append_i64(&sb, shader_count);
				columns[1][3 * group + 2] = arena_stream_commit(m->scratch, &sb);

				rows += 3;
			}
		}
		metagen_push_table(m, str8(""), str8(","), columns, rows, 2);

		meta_end_scope(m, str8("} "), kind, str8(";\n"));
	}

	arena_clear(m->scratch);

	//////////////////////
	// NOTE(rnp): structs
	{
		for EachElement(meta_struct_entity_kinds, kind_it) {
			if (meta_struct_emit[kind_it]) {
				for (da_count it = 0; it < ctx->entity_kind_counts[meta_struct_entity_kinds[kind_it]]; it++) {
					da_count entity = ctx->entity_kind_ids[meta_struct_entity_kinds[kind_it]][it];

					meta_begin_scope(m, str8("typedef struct {")); {
						meta_push_struct_body(ctx, m, ctx->entities.data + entity, (MetaPushStructParameters){
							.layout_style        = MetaPushStructStyle_C,
							.union_style         = MetaPushStructStyle_C,
							.element_count_style = MetaPushStructStyle_C,
							.base_types          = (str8 *)meta_kind_c_types,
							.suffix              = str8(";"),
							.str_element_prefix  = str8(META_NAMESPACE_UPPER),
						});
					} meta_end_scope(m, str8("} " META_NAMESPACE_UPPER), ctx->entity_names.data[entity], str8(";"));
					meta_push(m, str8("\n"));
				}
			}
		}
	}

	// NOTE: shader bake parameter union
	if (ctx->entity_kind_counts[MetaEntityKind_BakeParameters])
	DeferLoop(meta_begin_scope(m, str8("typedef union {")),
	          meta_end_scope(m, str8("} " META_NAMESPACE_UPPER "ShaderBakeParameters;\n")))
	{
		str8 *columns[2];
		columns[0] = push_array(m->scratch, str8, ctx->entity_kind_counts[MetaEntityKind_BakeParameters]);
		columns[1] = push_array(m->scratch, str8, ctx->entity_kind_counts[MetaEntityKind_BakeParameters]);

		for (da_count bake = 0; bake < ctx->entity_kind_counts[MetaEntityKind_BakeParameters]; bake++) {
			da_count id = ctx->entity_kind_ids[MetaEntityKind_BakeParameters][bake];

			str8 bake_name   = ctx->entity_names.data[id];
			str8 shader_name = {.data = bake_name.data, .length = bake_name.length - str8("BakeParameters").length};

			columns[0][bake] = push_str8_from_parts(m->scratch, str8(""), str8(META_NAMESPACE_UPPER), bake_name);
			columns[1][bake] = shader_name;
		}
		metagen_push_table(m, str8(""), str8(";"), columns,
		                   ctx->entity_kind_counts[MetaEntityKind_BakeParameters], 2);

		arena_clear(m->scratch);
	}

	// TODO(rnp): we may want this to include more than just the bake structs
	if (ctx->base_shader_count)
	DeferLoop(meta_begin_scope(m, str8("typedef enum {")),
	          meta_end_scope(m, str8("} " META_NAMESPACE_UPPER "StructKind;\n")))
	{
		str8 kind_full = str8(META_NAMESPACE_UPPER "StructKind_");
		metagen_push_counted_enum_body_from_ids(m, kind_full, str8(""), str8("= "), str8(","),
		                                        ctx->entity_kind_ids[MetaEntityKind_BakeParameters],
		                                        ctx->entity_names.data,
		                                        ctx->entity_kind_counts[MetaEntityKind_BakeParameters]);
		meta_push_line(m, kind_full, str8("Count,"));
	}

	// TODO(rnp): we may want this to include more than just the bake structs
	if (ctx->base_shader_count)
	DeferLoop(meta_begin_scope(m, str8("read_only MetaStructMember *meta_struct_members_by_id[] = {")),
	          meta_end_scope(m, str8("};\n")))
	{
		for EachIndex((u64)ctx->entity_kind_counts[MetaEntityKind_BakeParameters], id) {
			MetaTable  *t = &ctx->entities.data[ctx->entity_kind_ids[MetaEntityKind_BakeParameters][id]].table;
			MetaStruct *s = ctx->struct_infos + t->struct_info_id;

			str8 *columns[4];
			for EachElement(columns, it)
				columns[it] = push_array(m->scratch, str8, s->info.member_count);

			u32 offset = 0;
			for EachIndex((u64)s->info.member_count, member) {
				// TODO(rnp): for now we only handle bake structs which must only have base types
				assert((s->member_flags[member] & MetaStructMemberFlag_ReferenceType) == 0);

				Stream sb = arena_stream(m->scratch);
				stream_append_u64(&sb, s->type_ids[member]); stream_append_byte(&sb, ',');
				columns[0][member] = arena_stream_commit_and_reset(m->scratch, &sb);

				stream_append_u64(&sb, offset); stream_append_byte(&sb, ',');
				columns[1][member] = arena_stream_commit_and_reset(m->scratch, &sb);

				stream_append_u64(&sb, s->elements[member]); stream_append_byte(&sb, ',');
				columns[2][member] = arena_stream_commit_and_reset(m->scratch, &sb);

				columns[3][member] = str8("0"); // TODO(rnp): reference type flag

				offset += meta_kind_byte_sizes[s->type_ids[member]];
			}

			DeferLoop(meta_begin_scope(m, str8("(MetaStructMember []){")), meta_end_scope(m, str8("},")))
				metagen_push_table(m, str8("{"), str8("},"), columns, s->info.member_count, countof(columns));

			arena_clear(m->scratch);
		}
	}

	if (ctx->base_shader_count)
	DeferLoop(meta_begin_scope(m, str8("read_only str8 *meta_struct_member_names_by_id[] = {")),
	          meta_end_scope(m, str8("};\n")))
	{
		for EachIndex((u64)ctx->entity_kind_counts[MetaEntityKind_BakeParameters], id) {
			MetaTable  *t = &ctx->entities.data[ctx->entity_kind_ids[MetaEntityKind_BakeParameters][id]].table;
			MetaStruct *s = ctx->struct_infos + t->struct_info_id;

			DeferLoop(meta_begin_scope(m, str8("(str8 []){")), meta_end_scope(m, str8("},")))
			for EachIndex((u64)s->info.member_count, member)
				meta_push_line(m, str8("str8_comp(\""), s->members[member], str8("\"),"));
		}
	}

	if (ctx->base_shader_count)
	DeferLoop(meta_begin_scope(m, str8("read_only MetaStructInfo meta_struct_info_by_id[] = {")),
	          meta_end_scope(m, str8("};\n")))
	{
		str8 *columns[4];
		for EachElement(columns, it)
			columns[it] = push_array(m->scratch, str8, ctx->entity_kind_counts[MetaEntityKind_BakeParameters]);

		for EachIndex((u64)ctx->entity_kind_counts[MetaEntityKind_BakeParameters], id) {
			da_count entity = ctx->entity_kind_ids[MetaEntityKind_BakeParameters][id];
			MetaTable  *t = &ctx->entities.data[entity].table;
			MetaStruct *s = ctx->struct_infos + t->struct_info_id;

			columns[0][id] = push_str8_from_parts(m->scratch, str8(""), ctx->entity_names.data[entity], str8("\"),"));

			Stream sb = arena_stream(m->scratch);
			stream_append_u64(&sb, s->info.member_count); stream_append_byte(&sb, ',');
			columns[1][id] = arena_stream_commit_and_reset(m->scratch, &sb);

			stream_append_u64(&sb, s->info.size); stream_append_byte(&sb, ',');
			columns[2][id] = arena_stream_commit_and_reset(m->scratch, &sb);

			columns[3][id] = str8("0"); // TODO(rnp): union flags
		}

		metagen_push_table(m, str8("{str8_comp(\""), str8("},"), columns,
		                   ctx->entity_kind_counts[MetaEntityKind_BakeParameters], countof(columns));

		arena_clear(m->scratch);
	}

	/////////////////////////////////
	// NOTE(rnp): shader info tables
	if (ctx->entity_kind_counts[MetaEntityKind_Shader])
	DeferLoop(meta_begin_scope(m, str8("read_only str8 " META_NAMESPACE_LOWER "_shader_names[] = {")),
	          meta_end_scope(m, str8("};\n")))
	{
		for (da_count shader = 0; shader < ctx->entity_kind_counts[MetaEntityKind_Shader]; shader++) {
			da_count id = ctx->entity_kind_ids[MetaEntityKind_Shader][shader];
			meta_push_line(m, str8("str8_comp(\""), ctx->entity_names.data[id], str8("\"),"));
		}
	}

	meta_push_shader_reload_info(m, ctx);

	if (ctx->base_shader_count)
	DeferLoop(meta_begin_scope(m, str8("read_only i32 *" META_NAMESPACE_LOWER "_shader_header_vectors[] = {")),
	          meta_end_scope(m, str8("};\n")))
	{
		for (da_count bs = 0; bs < ctx->base_shader_count; bs++) {
			da_count    id = ctx->base_shader_ids[bs];
			MetaShader *s  = &ctx->entities.data[id].shader;
			if (s->entity_reference_ids.count) {
				meta_begin_line(m, str8("(i32 []){"));
				for (da_count ref_id = 0; ref_id < s->entity_reference_ids.count; ref_id++) {
					if (ref_id != 0) meta_push(m, str8(", "));
					MetaEntityReference *r = &ctx->entities.data[s->entity_reference_ids.data[ref_id]].reference;
					meta_push_i64(m, meta_lookup_id_slow(ctx->shader_entity_references.data,
					                                     ctx->shader_entity_references.count,
					                                     r->resolved_id.value));
				}
				meta_end_line(m, str8("},"));
			} else {
				meta_push_line(m, str8("0,"));
			}
		}
	}

	if (ctx->base_shader_count)
	DeferLoop(meta_begin_scope(m, str8("read_only i32 " META_NAMESPACE_LOWER "_shader_header_vector_lengths[] = {")),
	          meta_end_scope(m, str8("};\n")))
	{
		for (da_count bs= 0; bs < ctx->base_shader_count; bs++) {
			da_count    id = ctx->base_shader_ids[bs];
			MetaShader *s  = &ctx->entities.data[id].shader;
			meta_indent(m);
			meta_push_i64(m, s->entity_reference_ids.count);
			meta_end_line(m, str8(","));
		}
	}

	if (ctx->base_shader_count)
	DeferLoop(meta_begin_scope(m, str8("read_only str8 *" META_NAMESPACE_LOWER "_shader_compile_flag_names[] = {")),
	          meta_end_scope(m, str8("};\n")))
	{
		for (da_count bs = 0; bs < ctx->base_shader_count; bs++) {
			da_count    id = ctx->base_shader_ids[bs];
			MetaEntity *e  = ctx->entities.data + id;
			MetaEntityID fid = meta_entity_first_child_of_kind(ctx, e, MetaEntityKind_Flags);
			if (fid.value != 0) {
				MetaEntity *flags = meta_entity(ctx, fid);
				metagen_emit_c_str8_list(m, flags->table.entries[MetaStructField_Name], flags->table.entry_count);
			} else {
				meta_push_line(m, str8("0,"));
			}
		}
	}

	if (ctx->base_shader_count)
	DeferLoop(meta_begin_scope(m, str8("read_only u8 " META_NAMESPACE_LOWER "_shader_compile_flag_counts[] = {")),
	          meta_end_scope(m, str8("};\n")))
	{
		for (da_count bs = 0; bs < ctx->base_shader_count; bs++) {
			da_count    id = ctx->base_shader_ids[bs];
			MetaEntity *e  = ctx->entities.data + id;
			MetaEntityID fid = meta_entity_first_child_of_kind(ctx, e, MetaEntityKind_Flags);
			meta_indent(m);
			meta_push_u64(m, ctx->entities.data[fid.value].table.entry_count);
			meta_end_line(m, str8(","));
		}
	}

	if (ctx->base_shader_count)
	DeferLoop(meta_begin_scope(m, str8("read_only i32 "
	                                   META_NAMESPACE_LOWER "_base_shader_to_bake_struct_id[] = {")),
	          meta_end_scope(m, str8("};\n")))
	{
		for (da_count bs = 0; bs < ctx->base_shader_count; bs++) {
			da_count    id = ctx->base_shader_ids[bs];
			MetaEntity *e  = ctx->entities.data + id;
			MetaEntityID bp_id = meta_entity_first_child_of_kind(ctx, e, MetaEntityKind_BakeParameters);
			i64 index = meta_lookup_id_slow(ctx->entity_kind_ids[MetaEntityKind_BakeParameters],
			                                ctx->entity_kind_counts[MetaEntityKind_BakeParameters],
			                                bp_id.value);
			meta_indent(m); meta_push_i64(m, index); meta_end_line(m, str8(","));
		}
	}

	if (ctx->base_shader_count)
	DeferLoop(meta_begin_scope(m, str8("read_only u8 " META_NAMESPACE_LOWER "_shader_push_constant_sizes[] = {")),
	          meta_end_scope(m, str8("};\n")))
	{
		for (da_count bs = 0; bs < ctx->base_shader_count; bs++) {
			da_count    id = ctx->base_shader_ids[bs];
			MetaEntity *e  = ctx->entities.data + id;
			MetaEntityID pc_id = meta_entity_first_child_of_kind(ctx, e, MetaEntityKind_PushConstants);
			if (pc_id.value != 0) {
				meta_push_line(m, str8("sizeof(" META_NAMESPACE_UPPER), ctx->entity_names.data[id], str8("PushConstants),"));
			} else {
				meta_push_line(m, str8("0,"));
			}
		}
	}

	metagen_run_emit_set(m, ctx, ctx->emit_sets + MetaEmitLang_C, meta_kind_c_types);

	result = meta_write_and_reset(m, out);

	arena_clear(m->scratch);

	return result;
}

read_only str8 matlab_file_header = str8_comp(""
	"% See LICENSE for license details.\n\n"
	"% GENERATED CODE\n"
);

function b32
metagen_matlab_union(MetaprogramContext *m, MetaContext *ctx, MetaStruct *u, str8 outdir, str8 namespace)
{
	b32 result = 1;

	Temp scratch;
	DeferLoop(scratch = temp_begin(m->scratch), temp_end(scratch))
	{
		str8 outfile = push_str8_from_parts(m->scratch, str8(OS_PATH_SEPARATOR), outdir, str8("Base.m"));
		meta_push_line(m, matlab_file_header);
		meta_begin_scope(m, str8("classdef Base"));
		{
			meta_begin_scope(m, str8("properties (Constant)"));
			{
				meta_begin_line(m, str8("byteSize(1,1) uint32 = "));
				meta_push_u64(m, u->info.size);
				meta_end_line(m);
			} meta_end_scope(m, str8("end"));
		} meta_end_scope(m, str8("end"));
		result &= meta_end_and_write_matlab(m, (c8 *)outfile.data);
	}

	for EachIndex(u->info.member_count, union_member) {
		if ((u->member_flags[union_member] & MetaStructMemberFlag_ReferenceType) == 0) {
			str8 type_name = meta_kind_c_types[u->type_ids[union_member]];
			str8 name      = u->members[union_member];
			build_log_failure("%.*s:%u:%u: error: base type in MATLAB union:\n"
			                  "%.*s %.*s\n"
			                  "MATLAB unions only support Struct and Union members\n",
			                  (i32)ctx->filename.length, ctx->filename.data, u->location.line, u->location.column,
			                  (i32)name.length, name.data, (i32)type_name.length, type_name.data);
			result = 0;
			break;
		}

		DeferLoop(scratch = temp_begin(m->scratch), temp_end(scratch))
		{
			MetaStruct *s = ctx->struct_infos + ctx->entities.data[u->type_ids[union_member]].table.struct_info_id;
			str8 sub_name = u->members[union_member];
			str8 outfile  = push_str8_from_parts(m->scratch, str8(""), outdir, str8(OS_PATH_SEPARATOR), sub_name, str8(".m"));

			meta_push_line(m, matlab_file_header);
			DeferLoop(meta_begin_scope(m, str8("classdef "), sub_name, str8(" < " MATLAB_NAMESPACE META_NAMESPACE_UPPER),
			                           namespace, str8(".Base")),
			          meta_end_scope(m, str8("end")))
			{
				meta_push_matlab_properties(m, ctx, s);

				meta_push(m, str8("\n"));

				DeferLoop(meta_begin_scope(m, str8("methods")), meta_end_scope(m, str8("end")))
				{
					DeferLoop(meta_begin_scope(m, str8("function bytes = toBytes(obj)")),
					          meta_end_scope(m, str8("end")))
					{
						meta_begin_scope(m, str8("arguments (Output)"));
						{
							meta_push_line(m, str8("bytes uint8"));
						} meta_end_scope(m, str8("end"));
						meta_push_line(m, str8("bytes = zeros(1, obj.byteSize, 'uint8');"));

						str8 *columns[3];
						columns[0] = push_array(m->scratch, str8, s->info.member_count);
						columns[1] = push_array(m->scratch, str8, s->info.member_count);
						columns[2] = push_array(m->scratch, str8, s->info.member_count);

						u32 offset = 1;
						for EachIndex(s->info.member_count, member) {
							Stream sb = arena_stream(m->scratch);

							i32 type_id = s->type_ids[member];

							u32 member_size = 0;
							if (s->member_flags[member] & MetaStructMemberFlag_ReferenceType) {
								MetaStruct *ref = ctx->struct_infos + ctx->entities.data[type_id].table.struct_info_id;
								member_size = ref->info.size;
								// TODO(rnp): arrays of structs
								// - calculate member count with element count multiplied in for struct members
								// - do a sub loop for struct arrays calling toBytes method on each struct array element
								if (meta_struct_member_elements(ctx, s, member) != 1) {
									str8 name = s->members[member];
									build_log_failure("%.*s:%u:%u: error: array of structs present in struct referenced by MATLAB union:\n"
									                  "%.*s %.*s\n"
									                  "MATLAB unions do not currently support array of structs\n",
									                  (i32)ctx->filename.length, ctx->filename.data, u->location.line, u->location.column,
									                  (i32)name.length, name.data, (i32)ref->info.name.length, ref->info.name.data);
								}
							} else {
								member_size = meta_kind_byte_sizes[type_id];
							}

							stream_append_u64(&sb, offset);
							stream_append_byte(&sb, ':');
							stream_append_u64(&sb, offset - 1 + member_size);
							stream_append_byte(&sb, ')');
							offset += member_size;

							columns[0][member] = arena_stream_commit_and_reset(m->scratch, &sb);

							stream_append_str8s(&sb, str8("= typecast(obj."), s->members[member]);
							if (s->member_flags[member] & MetaStructMemberFlag_ReferenceType) {
								// TODO(rnp): arrays of structs
								// - calculate member count with element count multiplied in for struct members
								// - do a sub loop for struct arrays calling toBytes method on each struct array element
								// lookup subtype, if union replace with byte array, else reference sub type
								MetaStruct *ref = ctx->struct_infos + ctx->entities.data[type_id].table.struct_info_id;
								if ((ref->info.flags & MetaStructFlag_Union) == 0) {
									stream_append_str8(&sb, str8(".toBytes()"));
								}
							} else {
								stream_append_str8(&sb, str8("(:)"));
							}
							stream_append_byte(&sb, ',');

							columns[1][member] = arena_stream_commit_and_reset(m->scratch, &sb);
							columns[2][member] = str8("'uint8');");
						}

						metagen_push_table(m, str8("bytes("), str8(""), columns, s->info.member_count, 3);
					}
				}
			}
			result &= meta_end_and_write_matlab(m, (c8 *)outfile.data);
		}
	}

	return result;
}

function b32
metagen_matlab_enumeration(MetaprogramContext *m, MetaTable *t, b32 flags, str8 name)
{
	str8 output = push_str8_from_parts(m->scratch, str8(""), str8(OUTPUT("matlab")), str8(OS_PATH_SEPARATOR),
	                                   str8(MATLAB_NAMESPACE META_NAMESPACE_UPPER), name, str8(".m"));

	str8 *kinds = t->entries[0];
	meta_push_line(m, matlab_file_header);
	meta_begin_scope(m, str8("classdef " MATLAB_NAMESPACE META_NAMESPACE_UPPER), name, str8(" < int32"));
	meta_begin_scope(m, str8("enumeration"));
	str8 prefix = str8("");
	if (t->entry_count > 0 && IsDigit(kinds[0].data[0])) prefix = str8("m");
	metagen_push_counted_enum_body(m, str8(""), prefix, flags ? str8("(bitshift(1,") : str8("("),
	                               flags ? str8("))") : str8(")"), kinds, t->entry_count);
	b32 result = meta_end_and_write_matlab(m, (c8 *)output.data);
	return result;
}

function b32
metagen_emit_matlab_code(MetaContext *ctx, Arena *arena)
{
	b32 result = 1;
	if (!needs_rebuild(OUTPUT("matlab/OGLBeamformerShaderStage.m"), "beamformer.meta"))
		return result;

	build_log_generate("MATLAB Bindings");
	char *base_directory = OUTPUT("matlab");
	if (!os_remove_directory(arena, base_directory))
		build_fatal("failed to remove directory: %s", base_directory);

	if (setjmp(compiler_jmp_buf)) {
		os_remove_directory(arena, base_directory);
		build_log_error("Failed to generate MATLAB Bindings");
		return 0;
	}

	os_make_directory(base_directory);

	MetaprogramContext m[1] = {{.stream = arena_stream(arena), .scratch = ctx->scratch}};

	arena_clear(m->scratch);

	meta_begin_matlab_class(m, "OGLBeamformerShaderStage", "int32");
	meta_begin_scope(m, str8("enumeration"));
	{
		da_count group_id = -1;
		for (da_count group = 0; group < ctx->entity_kind_counts[MetaEntityKind_ShaderGroup]; group++) {
			da_count id = ctx->entity_kind_ids[MetaEntityKind_ShaderGroup][group];
			str8 group_name = ctx->entity_names.data[id];
			if (str8_equal(group_name, str8("Compute"))) {
				group_id = id;
				break;
			}
		}
		if (group_id != -1) {
			da_count children;
			da_count *ids = meta_entity_extract_children(ctx, (MetaEntityID){.value = group_id},
			                                             &children, m->scratch);
			if (children > 0) {
				metagen_push_counted_enum_body_from_ids(m, str8(""), str8(""), str8("("), str8(")"), ids,
				                                        ctx->entity_names.data, children);
			}
			arena_clear(m->scratch);
		} else {
			build_log_failure("failed to find Compute shader group in meta info\n");
		}
		result &= group_id != -1;
	}
	result &= meta_end_and_write_matlab(m, OUTPUT("matlab/OGLBeamformerShaderStage.m"));

	/////////////////////////
	// NOTE(rnp): enumerants
	for EachElement(meta_enum_entity_kinds, it) {
		b32 flags = meta_enum_entity_kinds[it] == MetaEntityKind_Flags;

		// NOTE(rnp): only emit Flags entities for MATLAB that were explicitly marked
		if (flags) continue;

		for (da_count kind = 0; kind < ctx->entity_kind_counts[meta_enum_entity_kinds[it]]; kind++) {
			da_count id = ctx->entity_kind_ids[meta_enum_entity_kinds[it]][kind];
			result &= metagen_matlab_enumeration(m, &ctx->entities.data[id].table, flags, ctx->entity_names.data[id]);
			arena_clear(m->scratch);
		}
	}

	////////////////////
	// NOTE: emit files
	{
		MetaEmitOperationListSet *emit_set = ctx->emit_sets + MetaEmitLang_MATLAB;
		for (da_count list = 0; list < emit_set->count; list++) {
			MetaEmitOperationList *ops = emit_set->data + list;
			str8 output = push_str8_from_parts(m->scratch, str8(""),
			                                   str8(OUTPUT("matlab") OS_PATH_SEPARATOR "OGLBeamformer"),
			                                   ops->filename, str8(".m"));
			meta_push_line(m, matlab_file_header);
			metagen_run_emit(m, ctx, ops, meta_kind_matlab_types);
			result &= meta_write_and_reset(m, (c8 *)output.data);

			arena_clear(m->scratch);
		}
	}

	/////////////////////////
	// NOTE(rnp): entities marked @MATLAB
	{
		da_count  children;
		da_count *ids = meta_entity_extract_children(ctx, ctx->matlab_entity, &children, m->scratch);

		for EachIndex((u64)children, it) {
			MetaEntity *rr  = ctx->entities.data + ids[it];
			da_count ref_id = ctx->entities.data[rr->reference.resolved_id.value].reference.resolved_id.value;
			MetaEntity *re  = ctx->entities.data + ref_id;

			switch (re->kind) {
			InvalidDefaultCase;

			case MetaEntityKind_Flags:{
				Temp scratch;
				DeferLoop(scratch = temp_begin(m->scratch), temp_end(scratch))
				{
					str8 name = (rr->reference.scope_name.length > 0) ? rr->reference.scope_name : ctx->entity_names.data[ref_id];
					result &= metagen_matlab_enumeration(m, &re->table, 1, name);
				}
			}break;

			case MetaEntityKind_Union:{
				Temp scratch;
				DeferLoop(scratch = temp_begin(m->scratch), temp_end(scratch))
				{
					MetaStruct *s = ctx->struct_infos + re->table.struct_info_id;
					str8 name   = (rr->reference.scope_name.length > 0) ? rr->reference.scope_name : s->info.name;
					str8 outdir = push_str8_from_parts(m->scratch, str8(""), str8(OUTPUT("matlab") OS_PATH_SEPARATOR),
					                                   str8("+" MATLAB_NAMESPACE META_NAMESPACE_UPPER), name);
					os_make_directory((c8 *)outdir.data);
					result &= metagen_matlab_union(m, ctx, s, outdir, name);
				}
			}break;

			case MetaEntityKind_Struct:{
				MetaStruct *s = ctx->struct_infos + re->table.struct_info_id;
				str8 name    = (rr->reference.scope_name.length > 0) ? rr->reference.scope_name : s->info.name;
				str8 outfile = push_str8_from_parts(m->scratch, str8(""), str8(OUTPUT("matlab") OS_PATH_SEPARATOR),
				                                    str8(MATLAB_NAMESPACE META_NAMESPACE_UPPER), name, str8(".m"));
				meta_push_line(m, matlab_file_header);
				meta_begin_scope(m, str8("classdef " MATLAB_NAMESPACE META_NAMESPACE_UPPER), name);
				{
					meta_push_matlab_properties(m, ctx, s);
				} meta_end_scope(m, str8("end"));
				result &= meta_end_and_write_matlab(m, (c8 *)outfile.data);
			}break;

			}
		}
	}

	arena_clear(m->scratch);

	return result;
}

function void
meta_push_helper_library_header_base(MetaprogramContext *m, MetaContext *ctx)
{
	meta_push(m, c_file_header);
	meta_push_line(m, str8("#include <stdint.h>\n"));

	/////////////////////////
	// NOTE(rnp): Constants
	{
		u32 integers = 0;
		for (da_count constant = 0; constant < ctx->entity_kind_counts[MetaEntityKind_Constant]; constant++) {
			da_count    id = ctx->entity_kind_ids[MetaEntityKind_Constant][constant];
			MetaEntity *e  = ctx->entities.data + id;
			if (e->constant.kind == MetaConstantKind_Integer) integers++;
		}

		str8 *columns[2];
		columns[0] = push_array(m->scratch, str8, integers);
		columns[1] = push_array(m->scratch, str8, integers);

		u32 row_count = 0;
		meta_push_line(m, str8("// NOTE: Constants (Integer)"));
		for (da_count constant = 0; constant < ctx->entity_kind_counts[MetaEntityKind_Constant]; constant++) {
			da_count    id = ctx->entity_kind_ids[MetaEntityKind_Constant][constant];
			MetaEntity *e  = ctx->entities.data + id;
			if (e->constant.kind == MetaConstantKind_Integer) {
				Stream sb = arena_stream(m->scratch);
				stream_append_str8(&sb, str8("("));
				stream_append_u64(&sb, e->constant.U64);
				columns[0][row_count] = ctx->entity_names.data[id];
				columns[1][row_count] = arena_stream_commit(m->scratch, &sb);
				row_count++;
			}
		}
		metagen_push_table(m, str8("#define " META_NAMESPACE_UPPER), str8(")"), columns, row_count, 2);
		meta_push(m, str8("\n"));
	}

	arena_clear(m->scratch);

	/////////////////////////
	// NOTE(rnp): enumerants
	for EachElement(meta_enum_entity_kinds, it) {
		b32 flags = meta_enum_entity_kinds[it] == MetaEntityKind_Flags;

		// NOTE(rnp): only emit Flags entities for Library that were explicitly marked
		if (flags) continue;

		for EachIndex((u64)ctx->entity_kind_counts[meta_enum_entity_kinds[it]], kind) {
			da_count    id = ctx->entity_kind_ids[meta_enum_entity_kinds[it]][kind];
			MetaEntity *e  = ctx->entities.data + id;

			str8 enum_name = push_str8_from_parts(m->scratch, str8(""), str8(META_NAMESPACE_UPPER),
			                                      ctx->entity_names.data[id]);
			metagen_push_c_enum(m, enum_name, flags, e->table.entries[0], e->table.entry_count);
			arena_clear(m->scratch);
		}
	}

	{
		da_count group_id = -1;
		for (da_count group = 0; group < ctx->entity_kind_counts[MetaEntityKind_ShaderGroup]; group++) {
			da_count id = ctx->entity_kind_ids[MetaEntityKind_ShaderGroup][group];
			str8 group_name = ctx->entity_names.data[id];
			if (str8_equal(group_name, str8("Compute"))) {
				group_id = id;
				break;
			}
		}

		if (group_id != -1) {
			da_count children;
			da_count *ids = meta_entity_extract_children(ctx, (MetaEntityID){.value = group_id},
			                                             &children, m->scratch);
			if (children > 0) {
				str8 kind      = str8(META_NAMESPACE_UPPER "ShaderKind");
				str8 kind_full = str8(META_NAMESPACE_UPPER "ShaderKind_");
				meta_begin_scope(m, str8("typedef enum {"));
				{
					metagen_push_counted_enum_body_from_ids(m, kind_full, str8(""), str8("= "), str8(","), ids,
					                                        ctx->entity_names.data, children);
					meta_push_line(m, kind_full, str8("Count,"));
				} meta_end_scope(m, str8("} "), kind, str8(";\n"));

				meta_begin_line(m, str8("#define "), kind_full, str8("ComputeCount ("));
				meta_push_i64(m, children);
				meta_end_line(m, str8(")\n"));
			}

			arena_clear(m->scratch);
		} else {
			build_log_failure("failed to find Compute shader group in meta info\n");
		}
	}
}

function b32
metagen_emit_helper_library_header(MetaContext *ctx, Arena *arena)
{
	b32 result = 1;
	char *out = OUTPUT("ogl_beamformer_lib.h");
	if (!needs_rebuild(out, "lib/ogl_beamformer_lib_base.h", "beamformer.meta"))
		return result;

	build_log_generate("Library Header");

	str8 base_header = os_read_entire_file(arena, "lib/ogl_beamformer_lib_base.h");

	MetaprogramContext m[1] = {{.stream = arena_stream(arena), .scratch = ctx->scratch}};

	meta_push_helper_library_header_base(m, ctx);

	arena_clear(m->scratch);
	/////////////////////////
	// NOTE(rnp): entities marked @Library
	{
		da_count  children;
		da_count *ids = meta_entity_extract_children(ctx, ctx->library_entity, &children, m->scratch);

		meta_entity_resolve_references(ctx, ids, children);

		for EachIndex((u64)children, it) {
			MetaEntity *e = ctx->entities.data + ids[it];
			switch (e->kind) {
			InvalidDefaultCase;

			case MetaEntityKind_Flags:{
				Temp temp;
				DeferLoop(temp = temp_begin(m->scratch), temp_end(temp))
				{
					str8 name = push_str8_from_parts(m->scratch, str8(""), str8(META_NAMESPACE_UPPER),
					                                 ctx->entity_names.data[ids[it]]);
					metagen_push_c_enum(m, name, 1, e->table.entries[0], e->table.entry_count);
				}
			}break;

			case MetaEntityKind_Struct:{
				meta_begin_scope(m, str8("typedef struct {")); {
					meta_push_struct_body(ctx, m, e, (MetaPushStructParameters){
						.layout_style        = MetaPushStructStyle_C,
						.union_style         = MetaPushStructStyle_C,
						.element_count_style = MetaPushStructStyle_C,
						.base_types          = (str8 *)meta_kind_base_c_types,
						.suffix              = str8(";"),
						.str_element_prefix  = str8(META_NAMESPACE_UPPER),
						.base_type_element_count_scales = (u8 *)meta_kind_elements,
					});
				} meta_end_scope(m, str8("} " META_NAMESPACE_UPPER), ctx->entity_names.data[ids[it]], str8(";\n"));
			}break;

			case MetaEntityKind_Union:{}break;

			}
		}

		arena_clear(m->scratch);
	}

	metagen_run_emit_set(m, ctx, ctx->emit_sets + MetaEmitLang_CLibrary, meta_kind_base_c_types);

	meta_push_line(m, str8("// END GENERATED CODE\n"));

	meta_push(m, base_header);
	result &= meta_write_and_reset(m, out);

	// NOTE(rnp): matlab compatible header
	{
		meta_push_helper_library_header_base(m, ctx);
		/////////////////////////
		// NOTE(rnp): entities marked @Library
		{
			da_count  children;
			da_count *ids = meta_entity_extract_children(ctx, ctx->library_entity, &children, m->scratch);

			meta_entity_resolve_references(ctx, ids, children);

			for EachIndex((u64)children, it) {
				MetaEntity *e = ctx->entities.data + ids[it];
				switch (e->kind) {
				InvalidDefaultCase;

				case MetaEntityKind_Union:{}break;

				case MetaEntityKind_Flags:{
					str8 enum_name = push_str8_from_parts(m->scratch, str8(""), str8(META_NAMESPACE_UPPER),
					                                      ctx->entity_names.data[ids[it]]);
					metagen_push_c_enum(m, enum_name, 1, e->table.entries[0], e->table.entry_count);
				}break;

				case MetaEntityKind_Struct:{
					meta_begin_scope(m, str8("typedef struct {"));
					{
						meta_push_struct_body(ctx, m, e, (MetaPushStructParameters){
							.layout_style        = MetaPushStructStyle_C,
							.union_style         = MetaPushStructStyle_MATLAB,
							.element_count_style = MetaPushStructStyle_C,
							.base_types          = (str8 *)meta_kind_base_c_types,
							.suffix              = str8(";"),
							.str_element_prefix  = str8(META_NAMESPACE_UPPER),
							.base_type_element_count_scales = (u8 *)meta_kind_elements,
						});
					} meta_end_scope(m, str8("} " META_NAMESPACE_UPPER), ctx->entity_names.data[ids[it]], str8(";\n"));
				}break;
				}
			}
		}

		arena_clear(m->scratch);

		metagen_run_emit_set(m, ctx, ctx->emit_sets + MetaEmitLang_CLibrary, meta_kind_base_c_types);

		meta_push_line(m, str8("// END GENERATED CODE\n"));

		meta_push(m, base_header);
		result &= meta_write_and_reset(m, OUTPUT("ogl_beamformer_lib_matlab.h"));
	}

	CommandList cpp = {0};
	cmd_append(m->scratch, &cpp, PREPROCESSOR, out, COMPILER_OUTPUT, OUTPUT("ogl_beamformer_lib_python_ffi.h"));
	result &= run_synchronous(m->scratch, &cpp);

	arena_clear(m->scratch);

	return result;
}

function b32
metagen_file_direct(Arena *arena, char *filename)
{
	MetaContext *ctx = meta_load_context(arena, filename);
	b32 result = ctx && metagen_emit_c_code(ctx, arena);
	return result;
}

BASE_IMPORT void
entry_point(i32 argc, char *argv[])
{
	u64 start_time = os_timer_count();
	g_argv0 = argv[0];

	b32 result  = 1;
	Arena *arena = arena_create(.commit_size = MB(8));

	check_rebuild_self(arena, argc, argv);
	arena_clear(arena);

	os_make_directory(OUTDIR);

	result &= metagen_file_direct(arena, "assets" OS_PATH_SEPARATOR "assets.meta");
	arena_clear(arena);

	result &= metagen_file_direct(arena, "beamformer_core.meta");
	arena_clear(arena);

	MetaContext *meta = meta_load_context(arena, "beamformer.meta");
	if (!meta) os_exit(1);

	Temp scratch;
	DeferLoop(scratch = temp_begin(arena), temp_end(scratch))
		result &= metagen_emit_c_code(meta, arena);
	DeferLoop(scratch = temp_begin(arena), temp_end(scratch))
		result &= metagen_emit_helper_library_header(meta, arena);
	DeferLoop(scratch = temp_begin(arena), temp_end(scratch))
		result &= metagen_emit_matlab_code(meta, arena);

	arena_clear(arena);

	parse_config(argc, argv);

	if (!build_raylib(arena))  os_exit(1);
	if (!build_glslang(arena)) os_exit(1);

	/////////////////
	// lib/tests
	result &= build_helper_library(arena);
	if (config.tests) result &= build_tests(arena);

	//////////////////
	// static portion
	result &= build_beamformer_main(arena);

	/////////////////////////
	// hot reloadable portion
	//
	// NOTE: this is built after main because on w32 we need to export
	// gl function pointers for the reloadable portion to import
	if (config.debug) result &= build_beamformer_as_library(arena);

	if (config.time) {
		f64 seconds = (f64)(os_timer_count() - start_time) / (f64)os_timer_frequency();
		build_log_info("took %0.03f [s]", seconds);
	}

	os_exit(result != 1);
}
