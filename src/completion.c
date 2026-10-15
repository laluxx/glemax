#include "completion.h"
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

static unsigned char fold(unsigned char c, bool ignore_case) {
    return ignore_case && c >= 'A' && c <= 'Z' ? c + ('a' - 'A') : c;
}

static size_t common_bytes(const char *a, size_t an, const char *b, size_t bn,
                           bool ignore_case) {
    size_t i = 0;
    while (i < an && i < bn && fold((unsigned char)a[i], ignore_case) ==
                              fold((unsigned char)b[i], ignore_case)) i++;
    return i;
}

static const monad_value_t *candidate_key(const monad_value_t *entry) {
    if (monad_value_kind(entry) == MONAD_VALUE_CONS)
        entry = monad_value_car_borrowed(entry);
    monad_value_kind_t kind = monad_value_kind(entry);
    return kind == MONAD_VALUE_STRING || kind == MONAD_VALUE_SYMBOL ? entry : NULL;
}

monad_status_t glemax_completion(
    monad_object_space_t *space, GlemaxCompletionAction action,
    monad_value_t *string, monad_value_t *collection, monad_value_t *predicate,
    bool ignore_case, monad_value_t **result, monad_error_t *error) {
    if (!result || !space || monad_value_kind(string) != MONAD_VALUE_STRING ||
        action < GLEMAX_COMPLETION_TRY || action > GLEMAX_COMPLETION_TEST) {
        if (error) *error = (monad_error_t){MONAD_ERROR_INVALID_ARGUMENT,
                                          "invalid completion arguments"};
        return MONAD_ERROR_INVALID_ARGUMENT;
    }
    *result = NULL;
    monad_status_t status = MONAD_OK;
    monad_value_t *nil = monad_value_nil(space);
    if (!predicate) predicate = nil;
    /* Pin the immutable input generation across predicate/programmed calls. */
    monad_value_retain(collection);
    monad_value_retain(predicate);
    if (monad_value_kind(collection) == MONAD_VALUE_PROCEDURE) {
        monad_value_t *tag = NULL;
        if (action == GLEMAX_COMPLETION_TEST)
            status = monad_value_intern_symbol(space, "lambda", &tag, error);
        else tag = action == GLEMAX_COMPLETION_ALL
                 ? monad_value_bool(space, true) : monad_value_nil(space);
        if (status == MONAD_OK) {
            monad_value_t *argv[] = {string, predicate, tag};
            status = monad_value_call(space, collection, 3, argv, result, error);
        }
        monad_value_release(tag);
        goto done;
    }

    const char *pattern = NULL, *best = NULL;
    size_t pattern_length = 0, best_length = 0, count = 0;
    const monad_value_t **matches = NULL;
    size_t capacity = 0;
    status = monad_value_bytes(string, &pattern, &pattern_length, error);
    if (status != MONAD_OK) goto done;
    for (const monad_value_t *tail = collection;
         monad_value_kind(tail) == MONAD_VALUE_CONS;
         tail = monad_value_cdr_borrowed(tail)) {
        const monad_value_t *entry = monad_value_car_borrowed(tail);
        const monad_value_t *key = candidate_key(entry);
        if (!key) continue;
        const char *text = NULL;
        size_t length = 0;
        status = monad_value_bytes(key, &text, &length, error);
        if (status != MONAD_OK) break;
        if (common_bytes(pattern, pattern_length, text, length, ignore_case) != pattern_length)
            continue;
        if (action == GLEMAX_COMPLETION_TEST && length != pattern_length) continue;
        if (monad_value_is_true(predicate)) {
            monad_value_t *answer = NULL;
            monad_value_t *argv[] = {(monad_value_t *)entry};
            status = monad_value_call(space, predicate, 1, argv, &answer, error);
            bool accept = status == MONAD_OK && monad_value_is_true(answer);
            monad_value_release(answer);
            if (status != MONAD_OK) break;
            if (!accept) continue;
        }
        if (action == GLEMAX_COMPLETION_TEST) {
            count = 1;
            break;
        }
        if (!count) { best = text; best_length = length; }
        else best_length = common_bytes(best, best_length, text, length, ignore_case);
        if (action == GLEMAX_COMPLETION_ALL) {
            if (count == capacity) {
                size_t next = capacity ? capacity * 2 : 32;
                if (next < capacity || next > SIZE_MAX / sizeof(*matches)) {
                    status = MONAD_ERROR_OUT_OF_MEMORY;
                    break;
                }
                const monad_value_t **grown = realloc(matches, next * sizeof(*matches));
                if (!grown) { status = MONAD_ERROR_OUT_OF_MEMORY; break; }
                matches = grown;
                capacity = next;
            }
            matches[count] = key;
        }
        count++;
    }
    if (status == MONAD_ERROR_OUT_OF_MEMORY && error)
        *error = (monad_error_t){status, "could not allocate completion candidates"};
    if (status == MONAD_OK && action == GLEMAX_COMPLETION_ALL) {
        *result = monad_value_nil(space);
        while (count && status == MONAD_OK) {
            const monad_value_t *key = matches[--count];
            monad_value_t *item = (monad_value_t *)key;
            monad_value_retain(item);
            if (monad_value_kind(key) == MONAD_VALUE_SYMBOL) {
                const char *text;
                size_t length;
                monad_value_release(item);
                item = NULL;
                status = monad_value_bytes(key, &text, &length, error);
                if (status == MONAD_OK)
                    status = monad_value_make_string(space, text, length, &item, error);
            }
            monad_value_t *cell = NULL;
            if (status == MONAD_OK)
                status = monad_value_cons(space, item, *result, &cell, error);
            monad_value_release(item);
            if (status == MONAD_OK) {
                monad_value_release(*result);
                *result = cell;
            }
        }
    } else if (status == MONAD_OK && action == GLEMAX_COMPLETION_TEST) {
        *result = monad_value_bool(space, count != 0);
    } else if (status == MONAD_OK && !count) {
        *result = monad_value_bool(space, false);
    } else if (status == MONAD_OK && count == 1 && best_length == pattern_length &&
               !memcmp(best, pattern, pattern_length)) {
        *result = monad_value_bool(space, true);
    } else if (status == MONAD_OK) {
        /* A byte prefix may end inside a shared UTF-8 leading sequence. */
        while (best_length && ((unsigned char)best[best_length] & 0xc0) == 0x80)
            best_length--;
        status = monad_value_make_string(space, best, best_length, result, error);
    }
    free(matches);
done:
    if (status != MONAD_OK) { monad_value_release(*result); *result = NULL; }
    monad_value_release(predicate);
    monad_value_release(collection);
    monad_value_release(nil);
    return status;
}
