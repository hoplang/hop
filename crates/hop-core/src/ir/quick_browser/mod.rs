use std::cell::Cell;

use rquickjs::allocator::{Allocator, RustAllocator};
use rquickjs::{Context, FromJs, Runtime};

use crate::ir::flat_to_js::RUNTIME_SCRIPT;

thread_local! {
    static ALLOCATIONS: Cell<i64> = const { Cell::new(0) };
    static ALLOCATED_BYTES: Cell<i64> = const { Cell::new(0) };
    static REALLOCATIONS: Cell<i64> = const { Cell::new(0) };
}

struct Counting;

unsafe impl Allocator for Counting {
    fn alloc(&mut self, size: usize) -> *mut u8 {
        ALLOCATIONS.set(ALLOCATIONS.get() + 1);
        ALLOCATED_BYTES.set(ALLOCATED_BYTES.get() + size as i64);
        RustAllocator.alloc(size)
    }

    fn calloc(&mut self, count: usize, size: usize) -> *mut u8 {
        ALLOCATIONS.set(ALLOCATIONS.get() + 1);
        ALLOCATED_BYTES.set(ALLOCATED_BYTES.get() + (count * size) as i64);
        RustAllocator.calloc(count, size)
    }

    unsafe fn dealloc(&mut self, ptr: *mut u8) {
        unsafe { RustAllocator.dealloc(ptr) }
    }

    unsafe fn realloc(&mut self, ptr: *mut u8, new_size: usize) -> *mut u8 {
        REALLOCATIONS.set(REALLOCATIONS.get() + 1);
        unsafe { RustAllocator.realloc(ptr, new_size) }
    }

    unsafe fn usable_size(ptr: *mut u8) -> usize {
        unsafe { RustAllocator::usable_size(ptr) }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Usage {
    pub allocations: i64,
    pub allocated_bytes: i64,
    pub reallocations: i64,
    pub live_allocations: i64,
    pub live_bytes: i64,
    pub live_objects: i64,
    pub live_arrays: i64,
}

pub struct QuickBrowser {
    runtime: Runtime,
    context: Context,
}

impl QuickBrowser {
    pub fn new() -> QuickBrowser {
        let runtime = Runtime::new_with_alloc(Counting).expect("QuickJS starts");
        let context = Context::full(&runtime).expect("QuickJS makes a context");
        let browser = QuickBrowser { runtime, context };
        browser.eval::<()>(include_str!("fake_dom.js"));
        browser.eval::<()>(RUNTIME_SCRIPT);
        browser
    }

    pub fn compile(&self, page_js: &str) -> Usage {
        self.measure(&format!(
            "var PAGE = function (container, args) {{\n{page_js}\n}};"
        ))
    }

    pub fn mount(&self) -> Usage {
        self.measure("PAGE(fakeDom.container, {});")
    }

    pub fn measure(&self, source: &str) -> Usage {
        self.runtime.run_gc();
        let before = self.runtime.memory_usage();
        let allocations = ALLOCATIONS.get();
        let allocated_bytes = ALLOCATED_BYTES.get();
        let reallocations = REALLOCATIONS.get();
        self.eval::<()>(source);
        let allocations = ALLOCATIONS.get() - allocations;
        let allocated_bytes = ALLOCATED_BYTES.get() - allocated_bytes;
        let reallocations = REALLOCATIONS.get() - reallocations;
        self.runtime.run_gc();
        let after = self.runtime.memory_usage();
        Usage {
            allocations,
            allocated_bytes,
            reallocations,
            live_allocations: after.malloc_count - before.malloc_count,
            live_bytes: after.malloc_size - before.malloc_size,
            live_objects: after.obj_count - before.obj_count,
            live_arrays: after.array_count - before.array_count,
        }
    }

    pub fn eval<T: for<'js> FromJs<'js>>(&self, source: &str) -> T {
        self.context.with(|ctx| match ctx.eval::<T, _>(source) {
            Ok(value) => value,
            Err(error) => {
                let thrown = ctx.catch();
                let thrown = (thrown.as_exception())
                    .map(|exception| format!("{exception}"))
                    .unwrap_or_else(|| format!("{thrown:?}"));
                panic!("QuickJS failed: {error}: {thrown}")
            }
        })
    }
}
