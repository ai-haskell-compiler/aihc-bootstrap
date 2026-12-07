#include "eval.h"

#include <setjmp.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* Memory for what the running program makes: values with their fields,
   byte strings. It is freed when nothing refers
   to it any more.

   The collector marks and sweeps, and never moves anything. It mostly
   does not know what a piece of memory is. To find what is in use it
   starts from the roots and treats every word it sees as a possible
   pointer: if the word is the address of something inside an allocated
   cell, that cell is in use, and its words are looked at in turn. A number
   that happens to look like an address keeps a cell alive for nothing,
   which is harmless. Values, which are most of what there is, are known:
   only their fields that can point here are looked at.

   The roots are the C stack (the machine calls itself through builtins,
   and C locals hold values), the registers, and what mark_roots in eval.c
   names: the machine's own stack and the values of top-level variables.

   What the interpreter makes while it reads the program (tokens,
   expressions, types) is not here: that is xmalloc, and stays for good.
   Memory from here may point to that memory; the other way round only
   through a root.

   The allocator: memory comes in chunks. A chunk is cut into cells of one
   size, and each size has a list of free cells. Anything larger than the
   largest size is a chunk of one cell. The chunks are kept sorted by
   address, so that the cell a word points into is found by bisection. */

enum {
    CELL_USED = 1,
    CELL_MARKED = 2,
    CELL_BYTES = 4,  /* holds no pointers: it is not looked into */
    CELL_VALUE = 8,  /* a Value: only some of its fields are looked at */
    CELL_OLD = 32,   /* has been through a collection: see "Generations" */
    CELL_PINNED = 64, /* the C stack points to it: it does not get old */
    CELL_REMEMBERED = 128 /* old, and may point to young cells */
};

typedef struct Block {
    char *base;
    size_t cell_size;
    size_t cell_count;
    unsigned char *state; /* CELL_... for each cell */
} Block;

static const size_t class_sizes[] = {
    16, 32, 48, 64, 96, 128, 192, 256, 384, 512, 768, 1024, 2048, 4096
};

#define CLASS_COUNT ((int)(sizeof(class_sizes) / sizeof(class_sizes[0])))

/* The smallest class for each size, in units of 16 bytes rounded up (so
   that it is also the class of a cell of a class's size). */
static const unsigned char class_of_units[257] = {
    0, 0, 1, 2, 3, 4, 4, 5, 5, 6, 6, 6, 6, 7, 7, 7,
    7, 8, 8, 8, 8, 8, 8, 8, 8, 9, 9, 9, 9, 9, 9, 9,
    9, 10, 10, 10, 10, 10, 10, 10, 10, 10, 10, 10, 10, 10, 10, 10,
    10, 11, 11, 11, 11, 11, 11, 11, 11, 11, 11, 11, 11, 11, 11, 11,
    11, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12,
    12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12,
    12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12,
    12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12,
    12, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13,
    13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13,
    13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13,
    13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13,
    13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13,
    13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13,
    13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13,
    13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13, 13,
    13
};
#define CHUNK_BYTES ((size_t)1024 * 1024)

static Block **chunks = NULL; /* sorted by base */
static const char **chunk_bases = NULL; /* the base of each, in the same order */
/* No chunk there has ever been starts below the one or ends above the
   other. */
static const char *lowest_base = NULL;
static const char *highest_end = NULL;
static int chunk_count = 0;
static int chunk_capacity = 0;

/* The free cells of each size. A free cell holds the next one in its first
   word, and where its state is in its second (every cell has two), so that
   allocating does not look for its chunk. */
static void *free_cells[CLASS_COUNT];

static void free_cell(int size_class, char *cell, unsigned char *state)
{
    void **words = (void **)cell;

    words[0] = free_cells[size_class];
    words[1] = state;
    free_cells[size_class] = cell;
}

static const char *stack_bottom = NULL; /* NULL: collecting is not on yet */
static size_t allocated = 0;            /* bytes handed out since the last collection */
/* A collection comes after `threshold` bytes; most are minor ones (see
   "Generations"), which look only at what was made since the last. */
static size_t threshold = (size_t)256 * 1024 * 1024;
static size_t minimum_major = (size_t)1024 * 1024 * 1024;
static size_t major_at = (size_t)1024 * 1024 * 1024;
static size_t growth = 2; /* see gc_collect */
static int minor_count = 0; /* since the last major collection */
static int minor_limit = 1000000;
#define MINOR_LIMIT minor_limit
static int report = 0;
/* Whether a freed cell is filled with a pattern, so that a cell that is
   used after it was freed is wrong at once (with AIHC_GC_EVERY): a value
   of no kind, or a pointer to nowhere. */
static int poison = 0;
static unsigned long collections = 0;

static void out_of_memory(void)
{
    die("out of memory");
}

/* The chunk that find_chunk found last. A cell mostly refers to cells that
   were made at about the same time, which are mostly in the same chunk. */
static Block *last_found = NULL;

/* The chunk the address is inside, or NULL. Marking asks this of every
   word it sees, so the search only looks at the bases, which are together
   in memory. */
static Block *find_chunk(const char *address)
{
    Block *chunk = last_found;
    int low = 0;
    int high = chunk_count;

    if (chunk != NULL && address >= chunk->base
        && address < chunk->base + chunk->cell_size * chunk->cell_count) {
        return chunk;
    }

    /* The first chunk that starts after the address: the one before it is
       the only one the address can be in. */
    while (low < high) {
        int middle = (low + high) / 2;

        if (chunk_bases[middle] <= address) {
            low = middle + 1;
        } else {
            high = middle;
        }
    }
    if (low == 0) {
        return NULL;
    }
    chunk = chunks[low - 1];
    if (address >= chunk->base + chunk->cell_size * chunk->cell_count) {
        return NULL;
    }
    last_found = chunk;
    return chunk;
}

/* A new chunk of `cell_count` cells, put in its place in the table. */
static Block *add_chunk(size_t cell_size, size_t cell_count)
{
    Block *chunk = malloc(sizeof(Block));
    int place = 0;

    if (chunk == NULL) {
        out_of_memory();
    }
    chunk->base = malloc(cell_size * cell_count);
    chunk->state = calloc(cell_count, 1);
    if (chunk->base == NULL || chunk->state == NULL) {
        out_of_memory();
    }
    chunk->cell_size = cell_size;
    chunk->cell_count = cell_count;
    if (lowest_base == NULL || chunk->base < lowest_base) {
        lowest_base = chunk->base;
    }
    if (chunk->base + cell_size * cell_count > highest_end) {
        highest_end = chunk->base + cell_size * cell_count;
    }
    if (chunk_count == chunk_capacity) {
        chunk_capacity = chunk_capacity * 2 + 256;
        chunks = realloc(chunks, (size_t)chunk_capacity * sizeof(Block *));
        chunk_bases = realloc(chunk_bases,
                              (size_t)chunk_capacity * sizeof(char *));
        if (chunks == NULL || chunk_bases == NULL) {
            out_of_memory();
        }
    }
    while (place < chunk_count && chunk_bases[place] < chunk->base) {
        place++;
    }
    memmove(chunks + place + 1, chunks + place,
            (size_t)(chunk_count - place) * sizeof(Block *));
    memmove(chunk_bases + place + 1, chunk_bases + place,
            (size_t)(chunk_count - place) * sizeof(char *));
    chunks[place] = chunk;
    chunk_bases[place] = chunk->base;
    chunk_count++;
    return chunk;
}

/* ---- Generations ----

   Most of what the machine makes is not used for long, and most of what is
   in use stays in use: while AIHC type checks, half a gigabyte of syntax
   trees and environments does not change. So a cell that has been through
   a collection is old, and most collections (minor ones) look only at the
   young cells: those the roots point to, and those that old cells point
   to. Every so often a major collection looks at everything.

   An old cell can only point to a young one if one was put into it after
   it got old. The places that change a cell that is already made say so
   (gc_written), and such a cell is remembered until the next collection.
   A cell that is still being made is in a C local: C code makes a value
   and then fills in its fields, which can allocate and collect in
   between. So a cell the C stack points to is pinned: it stays young
   through the collection, and needs nothing to be said when it is filled
   in. A cell that gets old while pointing to a pinned one is remembered
   by the collector itself. */

typedef struct Pending {
    char *cell;
    size_t size;
    unsigned char *state;
} Pending;

/* A list of cells, with their size and where their state is. */
typedef struct CellList {
    Pending *cells;
    size_t count;
    size_t capacity;
} CellList;

static void grow_cells(CellList *list)
{
    list->capacity = list->capacity * 2 + 4096;
    list->cells = realloc(list->cells, list->capacity * sizeof(Pending));
    if (list->cells == NULL) {
        out_of_memory();
    }
}

static inline void add_cell(CellList *list, char *cell, size_t size,
                            unsigned char *state)
{
    if (list->count == list->capacity) {
        grow_cells(list);
    }
    list->cells[list->count].cell = cell;
    list->cells[list->count].size = size;
    list->cells[list->count].state = state;
    list->count++;
}

/* Old cells that may point to young ones, and the list they were in
   before this collection (kept for its memory). */
static CellList remembered;
static CellList old_remembered;

/* The young cells: those made since the last collection, and those that
   stayed young through it. A minor sweep looks only at these. */
static CellList young_cells;

/* ---- Marking ---- */

/* Cells that are marked and whose words are still to be looked at. */
static CellList pending;

static int minor;          /* this collection does not look at old cells */
static int on_c_stack;     /* the words being marked are on the C stack */
static int points_to_pinned; /* the cell being looked into does */

void gc_mark(const void *pointer)
{
    Block *chunk;
    size_t index;
    unsigned char *state;

    /* Most words are not addresses at all: zero, a small number. */
    if ((const char *)pointer < lowest_base
        || (const char *)pointer >= highest_end) {
        return;
    }
    chunk = find_chunk(pointer);
    if (chunk == NULL) {
        return;
    }
    index = (size_t)((const char *)pointer - chunk->base) / chunk->cell_size;
    state = &chunk->state[index];
    if (!(*state & CELL_USED) || (minor && (*state & CELL_OLD))) {
        return;
    }
    if (on_c_stack && !(*state & CELL_OLD)) {
        *state |= CELL_PINNED;
    }
    if (*state & CELL_PINNED) {
        points_to_pinned = 1;
    }
    if (*state & CELL_MARKED) {
        return;
    }
    *state |= CELL_MARKED;
    if (*state & CELL_BYTES) {
        return;
    }
    add_cell(&pending, chunk->base + index * chunk->cell_size,
             chunk->cell_size, state);
}

/* A pointer was put into the cell at that address, which may be old. */
void gc_written(const void *address)
{
    Block *chunk = find_chunk(address);
    size_t index;
    unsigned char *state;

    if (chunk == NULL) {
        return;
    }
    index = (size_t)((const char *)address - chunk->base) / chunk->cell_size;
    state = &chunk->state[index];
    if ((*state & (CELL_OLD | CELL_REMEMBERED)) == CELL_OLD) {
        *state |= CELL_REMEMBERED;
        add_cell(&remembered, chunk->base + index * chunk->cell_size,
                 chunk->cell_size, state);
    }
}

/* Every word from `start` up to `end` is a possible pointer. */
void gc_mark_range(const void *start, const void *end)
{
    const char *p = start;
    /* Words are looked for where a pointer can be stored. */
    size_t misaligned = (size_t)p % sizeof(void *);

    if (misaligned != 0) {
        p += sizeof(void *) - misaligned;
    }
    for (; p + sizeof(void *) <= (const char *)end; p += sizeof(void *)) {
        void *word;

        memcpy(&word, p, sizeof(word));
        gc_mark(word);
    }
}

static void mark_from_roots(void)
{
    /* The registers may hold the only pointer to something. setjmp writes
       them into this buffer, which is on the stack and so is scanned. */
    jmp_buf registers;
    const char *top = (const char *)&registers;
    CellList list = old_remembered;
    size_t i;

    /* The remembered cells are looked into below, and remembered again if
       they still point to a young cell. */
    old_remembered = remembered;
    remembered = list;
    remembered.count = 0;
    for (i = 0; i < old_remembered.count; i++) {
        *old_remembered.cells[i].state &= (unsigned char)~CELL_REMEMBERED;
    }
    memset(&registers, 0, sizeof(registers));
    (void)setjmp(registers);
    mark_roots();
    on_c_stack = 1;
    if (top < stack_bottom) {
        gc_mark_range(top, stack_bottom);
    } else {
        gc_mark_range(stack_bottom, top + sizeof(registers));
    }
    on_c_stack = 0;
    if (minor) {
        for (i = 0; i < old_remembered.count; i++) {
            Pending *cell = &old_remembered.cells[i];

            add_cell(&pending, cell->cell, cell->size, cell->state);
        }
    }
    while (pending.count > 0) {
        Pending cell = pending.cells[--pending.count];

        points_to_pinned = 0;
        if (*cell.state & CELL_VALUE) {
            /* Slot `a` holds numbers, or points to what the interpreter
               made while it read the program; so do the builtins and
               constructors in slot `c`. Each kind uses a slot for one
               thing, and what it holds for another kind is left over,
               which only keeps something in use for longer. */
            const Value *value = (const Value *)cell.cell;

            /* The arrays of a value (`fields`, `arguments`) are a part of
               it: a value that is being filled in is in a C local, its
               arrays maybe not. Only the arrays: what else is in slot `b`
               is shared, and a cell that was marked before it was pinned
               would point to a young cell without being remembered. */
            on_c_stack = (*cell.state & CELL_PINNED) != 0
                && (value->kind == V_CON || value->kind == V_BUILTIN
                    || value->kind == V_PARTIAL_CON);
            gc_mark(value->b.fields);
            on_c_stack = 0;
            gc_mark(value->c.function);
            /* What is in the cell, after the value: the fields of a
               constructor (make_con), the arguments of a partial
               application, what a closure or a thunk captures. A thunk
               that is being evaluated has let go of that. */
            if (value->b.fields == (Value **)(value + 1)) {
                int count = 0;
                int i;

                switch (value->kind) {
                case V_CON:
                case V_PARTIAL:
                case V_BUILTIN:
                case V_PARTIAL_CON:
                    count = value->a.field_count;
                    break;
                case V_CLOSURE:
                case V_THUNK:
                    count = value->a.function != NULL
                        ? value->a.function->capture_count : 0;
                    break;
                default:
                    break;
                }
                for (i = 0; i < count; i++) {
                    gc_mark(value->b.fields[i]);
                }
            }
        } else {
            gc_mark_range(cell.cell, cell.cell + cell.size);
        }
        /* It is old, or will be after this collection, and the cell it
           points to stays young. */
        if (points_to_pinned && !(*cell.state & CELL_PINNED)
            && !(*cell.state & CELL_REMEMBERED)) {
            *cell.state |= CELL_REMEMBERED;
            add_cell(&remembered, cell.cell, cell.size, cell.state);
        }
    }
}

/* ---- Sweeping ---- */

/* What is left of a cell after a collection, if it is still in use: the
   marks are taken off, and it is old unless the C stack points to it. */
static int survives(unsigned char *state)
{
    if (!(*state & CELL_MARKED) && !(minor && (*state & CELL_OLD))) {
        return 0;
    }
    if (!(*state & CELL_PINNED)) {
        *state |= CELL_OLD;
    }
    *state &= (unsigned char)~(CELL_MARKED | CELL_PINNED);
    return 1;
}

static size_t old_in_use = 0; /* bytes in old cells after the last sweep */

static int size_class_of(size_t cell_size)
{
    if (cell_size > class_sizes[CLASS_COUNT - 1]) {
        return -1;
    }
    return class_of_units[(cell_size + 15) / 16];
}

/* Takes the chunks of large cells that are no longer in use out of the
   table, and frees them. */
static void free_large_chunks(void)
{
    int kept = 0;
    int i;

    for (i = 0; i < chunk_count; i++) {
        Block *chunk = chunks[i];

        if (chunk->cell_count == 1 && !(chunk->state[0] & CELL_USED)) {
            free(chunk->base);
            free(chunk->state);
            free(chunk);
            continue;
        }
        chunk_bases[kept] = chunk->base;
        chunks[kept++] = chunk;
    }
    chunk_count = kept;
}

/* A minor sweep: of the young cells, those that are not marked are
   freed, and the others get old unless they are pinned. Those that stay
   young are moved to the front of the list: its memory is kept, since
   giving back a block that large and asking for it again does not make
   the process any smaller on macOS. */
static size_t sweep_young(void)
{
    size_t young = 0;
    size_t kept = 0;
    int large_freed = 0;
    size_t i;

    for (i = 0; i < young_cells.count; i++) {
        Pending *cell = &young_cells.cells[i];
        int k;

        if (survives(cell->state)) {
            if (*cell->state & CELL_OLD) {
                if (*cell->state & CELL_VALUE) {
                    ((Value *)cell->cell)->old = 1;
                }
                old_in_use += cell->size;
            } else {
                young += cell->size;
                young_cells.cells[kept++] = *cell;
            }
            continue;
        }
        *cell->state = 0;
        k = size_class_of(cell->size);
        if (k < 0 || cell->size > class_sizes[CLASS_COUNT - 1]) {
            large_freed = 1;
            continue;
        }
        if (poison) {
            memset(cell->cell, 0xAB, cell->size);
        }
        free_cell(k, cell->cell, cell->state);
    }
    young_cells.count = kept;
    if (large_freed) {
        free_large_chunks();
    }
    return old_in_use + young;
}

/* A major sweep: every cell that is not marked is freed, and the free
   cells of each size are listed again. */
static size_t sweep_all(void)
{
    size_t young = 0;
    int i;
    int k;

    for (k = 0; k < CLASS_COUNT; k++) {
        free_cells[k] = NULL;
    }
    old_in_use = 0;
    young_cells.count = 0;
    for (i = 0; i < chunk_count; i++) {
        Block *chunk = chunks[i];
        int size_class = chunk->cell_count > 1
            ? size_class_of(chunk->cell_size) : -1;
        size_t index;

        for (index = 0; index < chunk->cell_count; index++) {
            unsigned char *state = &chunk->state[index];
            char *cell = chunk->base + index * chunk->cell_size;

            if ((*state & CELL_USED) && survives(state)) {
                if (*state & CELL_OLD) {
                    if ((*state & CELL_VALUE) && !((Value *)cell)->old) {
                        ((Value *)cell)->old = 1;
                    }
                    old_in_use += chunk->cell_size;
                } else {
                    young += chunk->cell_size;
                    add_cell(&young_cells, cell, chunk->cell_size, state);
                }
                continue;
            }
            *state = 0;
            if (size_class >= 0) {
                if (poison) {
                    memset(cell, 0xAB, chunk->cell_size);
                }
                free_cell(size_class, cell, state);
            }
        }
    }
    free_large_chunks();
    return old_in_use + young;
}

/* Frees what is no longer in use. Returns how many bytes are. */
static size_t sweep(void)
{
    size_t live;

    live = minor ? sweep_young() : sweep_all();
    last_found = NULL; /* it may have been freed */
    return live;
}

void gc_collect(void)
{
    size_t live;

    if (stack_bottom == NULL) {
        return;
    }
    /* A major collection when the old cells have grown `growth` times
       since the last one, and in any case every so often. */
    minor = old_in_use < major_at && minor_count < MINOR_LIMIT;
    mark_from_roots();
    live = sweep();
    collections++;
    if (report) {
        fprintf(stderr, "gc %lu%s: %lu MB in use, %lu MB old, %lu MB handed "
                        "out since the last\n",
                collections, minor ? "" : " (major)",
                (unsigned long)(live / (1024 * 1024)),
                (unsigned long)(old_in_use / (1024 * 1024)),
                (unsigned long)(allocated / (1024 * 1024)));
        /* A collection comes at no particular place, so the lines of many
           of them show where the program spends its time. */
        print_position();
    }
    allocated = 0;
    if (minor) {
        minor_count++;
    } else {
        minor_count = 0;
        major_at = growth * old_in_use > minimum_major
            ? growth * old_in_use : minimum_major;
    }
}

/* ---- Allocating ---- */

static void *allocate(size_t size, int flags)
{
    Block *chunk;
    char *cell;
    size_t index;
    int size_class;

    if (allocated >= threshold) {
        gc_collect();
    }
    if (size == 0) {
        size = 1;
    }
    size_class = size_class_of(size);
    if (size_class < 0) {
        /* Too large for a class: a chunk of its own, rounded up to whole
           words. */
        size = (size + sizeof(void *) - 1) / sizeof(void *) * sizeof(void *);
        chunk = add_chunk(size, 1);
        chunk->state[0] = (unsigned char)(CELL_USED | flags);
        add_cell(&young_cells, chunk->base, size, &chunk->state[0]);
        memset(chunk->base, 0, size);
        allocated += size;
        return chunk->base;
    }
    if (free_cells[size_class] == NULL) {
        /* A new chunk of this size, all of its cells free. */
        size_t count = CHUNK_BYTES / class_sizes[size_class];

        chunk = add_chunk(class_sizes[size_class], count);
        /* The last one is freed first, so that they are taken in order
           of address. */
        index = count;
        while (index > 0) {
            index--;
            free_cell(size_class, chunk->base + index * chunk->cell_size,
                      &chunk->state[index]);
        }
    }
    {
        void **words = free_cells[size_class];
        unsigned char *state = words[1];
        size_t cell_size = class_sizes[size_class];

        free_cells[size_class] = words[0];
        *state = (unsigned char)(CELL_USED | flags);
        cell = (char *)words;
        add_cell(&young_cells, cell, cell_size, state);
        memset(cell, 0, cell_size);
        allocated += cell_size;
    }
    return cell;
}

void *gc_alloc(size_t size)
{
    return allocate(size, 0);
}

void *gc_alloc_bytes(size_t size)
{
    return allocate(size, CELL_BYTES);
}

/* Most of what is allocated is a small value, so this has the common case
   of allocate without the steps a value never needs. */
Value *gc_alloc_value(int field_count)
{
    size_t size = sizeof(Value) + (size_t)field_count * sizeof(Value *);
    void **words;
    unsigned char *state;
    size_t cell_size;
    int size_class;

    if (size > 256 || allocated >= threshold) {
        return allocate(size, CELL_VALUE);
    }
    size_class = class_of_units[(size + 15) / 16];
    words = free_cells[size_class];
    if (words == NULL) {
        return allocate(size, CELL_VALUE);
    }
    state = words[1];
    cell_size = class_sizes[size_class];
    free_cells[size_class] = words[0];
    *state = (unsigned char)(CELL_USED | CELL_VALUE);
    add_cell(&young_cells, (char *)words, cell_size, state);
    /* Zeroed word by word: a value is four words, and most have two
       more or none. A call of memset costs more than they do. */
    words[0] = NULL;
    words[1] = NULL;
    words[2] = NULL;
    words[3] = NULL;
    if (field_count > 0) {
        words[4] = NULL;
        words[5] = NULL;
        if (field_count > 2) {
            memset(words + 6, 0, (size_t)(field_count - 2) * sizeof(void *));
        }
    }
    allocated += cell_size;
    return (Value *)words;
}

/* The memory made at least `size` bytes long, keeping what is in it. `old`
   may be NULL; then `bytes` says whether the new memory holds no
   pointers. */
void *gc_realloc(void *old, size_t size, int bytes)
{
    Block *chunk;
    size_t index;
    void *new;

    if (old == NULL) {
        return allocate(size, bytes ? CELL_BYTES : 0);
    }
    chunk = find_chunk(old);
    if (chunk == NULL) {
        die("gc_realloc was given memory that is not the collector's");
    }
    if (size <= chunk->cell_size) {
        return old;
    }
    index = (size_t)((char *)old - chunk->base) / chunk->cell_size;
    new = allocate(size, chunk->state[index] & CELL_BYTES);
    /* `old` is still in use: the caller holds it. */
    memcpy(new, old, chunk->cell_size);
    return new;
}

/* Turns collecting on. `bottom` is an address in the frame of the function
   that everything else is called from. The environment can ask for a
   report of every collection (AIHC_GC_REPORT); for collecting after every
   so many bytes (AIHC_GC_EVERY), with every fourth collection a major
   one and freed cells filled with a pattern, which finds mistakes sooner; and for how many times the old cells
   grow before a major collection (AIHC_GC_GROWTH, 2 by default). */
void gc_start(const void *bottom)
{
    const char *every = getenv("AIHC_GC_EVERY");
    const char *growth_text = getenv("AIHC_GC_GROWTH");

    stack_bottom = bottom;
    report = getenv("AIHC_GC_REPORT") != NULL;
    if (every != NULL) {
        threshold = (size_t)strtoul(every, NULL, 10);
        minor_limit = 3;
        poison = 1;
    }
    if (growth_text != NULL) {
        growth = (size_t)strtoul(growth_text, NULL, 10);
    }
}
