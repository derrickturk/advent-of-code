#include <stdbool.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>

struct hashy_node {
    int key;
    unsigned long count;
    struct hashy_node *next;
};

struct hashy_table {
    unsigned n_bins;
    struct hashy_node **bins;
};

typedef struct hashy_node hashy_node;
typedef struct hashy_table hashy_table;

hashy_table *make_hashy_table(unsigned n_bins);
hashy_node *increment_hashy_table(hashy_table *table, int id);
void free_hashy_table(hashy_table *table);
void walk_hashy_table(hashy_table *table, void *data,
  void (*callback)(hashy_node *, void *));

void print_node(hashy_node *node, void *);
void top3(hashy_node *node, void *);
void bottom3(hashy_node *node, void *);

int next_id(FILE *fp, bool *eof, bool *error);

int main(void)
{
    hashy_table *table = make_hashy_table(512);
    if (!table) {
        fputs("error allocating hashy table\n", stderr);
        return 1;
    }

    int ret = 0;
    bool eof = false, error = false;
    while (1) {
        int id = next_id(stdin, &eof, &error);

        if (eof) {
            break;
        }

        if (error) {
            fputs("invalid ID\n", stderr);
            continue;
        }

        if (!increment_hashy_table(table, id)) {
            fputs("error allocating hashy node\n", stderr);
            ret = 1;
            goto CLEANUP;
        }
    }

    hashy_node *top[3] = { NULL, NULL, NULL };
    walk_hashy_table(table, top, top3);
    if (!top[0] || !top[1] || !top[2]) {
        fputs("something terrible has happened\n", stderr);
        ret = 1;
        goto CLEANUP;
    }
    printf("%d\n", top[0]->key * top[1]->key * top[2]->key);

    hashy_node *bottom[3] = { NULL, NULL, NULL };
    walk_hashy_table(table, bottom, bottom3);
    if (!bottom[0] || !bottom[1] || !bottom[2]) {
        fputs("something terrible has happened\n", stderr);
        ret = 1;
        goto CLEANUP;
    }
    printf("%d\n", bottom[0]->key * bottom[1]->key * bottom[2]->key);

CLEANUP:
    free_hashy_table(table);

    return ret;
}

hashy_table *make_hashy_table(unsigned n_bins)
{
    hashy_node **bins = malloc(n_bins * sizeof(hashy_node *));
    if (!bins)
        return NULL;

    hashy_table *table = malloc(sizeof(hashy_table));
    if (!table) {
        free(bins);
        return NULL;
    }

    for (unsigned i = 0; i < n_bins; ++i)
        bins[i] = NULL;

    table->n_bins = n_bins;
    table->bins = bins;
    return table;
}

hashy_node *increment_hashy_table(hashy_table *table, int id)
{
    int hashy = id % table->n_bins;
    hashy_node *updated = table->bins[hashy];
    if (!updated) {
        updated = malloc(sizeof(hashy_node));
        if (!updated)
            return NULL;

        updated->next = NULL;
        updated->key = id;
        updated->count = 1;

        table->bins[hashy] = updated;
        return updated;
    }

    updated = table->bins[hashy];
    while (1) {
        if (updated->key == id) {
            ++updated->count;
            return updated;
        }

        if (updated->next == NULL) {
            hashy_node *new_node = malloc(sizeof(hashy_node));
            if (!new_node)
                return NULL;

            new_node->next = NULL;
            new_node->key = id;
            new_node->count = 1;
            updated->next = new_node;

            return new_node;
        }

        updated = updated->next;
    }
}

void free_hashy_table(hashy_table *table)
{
    for (unsigned i = 0; i < table->n_bins; ++i) {
        free(table->bins[i]);
    }
    free(table->bins);
    free(table);
}

void walk_hashy_table(hashy_table *table, void *data,
  void (*callback)(hashy_node *, void *))
{
    for (unsigned i = 0; i < table->n_bins; ++i) {
        hashy_node *current = table->bins[i];
        while (current) {
            callback(current, data);
            current = current->next;
        }
    }
}

void print_node(hashy_node *node, void *)
{
    printf("ID = %d; count = %lu\n", node->key, node->count);
}

void top3(hashy_node *node, void *data)
{
    hashy_node **top = data;

    for (int i = 0; i < 3; ++i) {
        if (!top[i]) {
            top[i] = node;
            return;
        }

        if (node->count > top[i]->count) {
            for (int j = 2; j > i; --j)
                top[j] = top[j - 1];
            top[i] = node;
            return;
        }
    }
}

void bottom3(hashy_node *node, void *data)
{
    hashy_node **bottom = data;

    for (int i = 0; i < 3; ++i) {
        if (!bottom[i]) {
            bottom[i] = node;
            return;
        }

        if (node->count < bottom[i]->count) {
            for (int j = 2; j > i; --j)
                bottom[j] = bottom[j - 1];
            bottom[i] = node;
            return;
        }
    }
}

int next_id(FILE *fp, bool *eof, bool *error)
{
    *eof = false;
    *error = false;
    int id;
    int ret = fscanf(fp, "%d\n", &id);

    if (ret == EOF) {
        *eof = true;
        return 0;
    }

    if (ret != 1) {
        *error = true;
        return 0;
    }

    return id;
}
