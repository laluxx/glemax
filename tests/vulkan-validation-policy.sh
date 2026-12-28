#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
source="$root/../obsidian/src/graphics/vulkan_setup.c"

if ! grep -q '^#ifndef ENABLE_VALIDATION_LAYERS$' "$source" ||
   ! grep -q '^#define ENABLE_VALIDATION_LAYERS 0$' "$source"; then
    echo "FAIL: Vulkan validation is not opt-in for performance builds"
    exit 1
fi

echo "ok: Vulkan validation is opt-in and disabled by default"
