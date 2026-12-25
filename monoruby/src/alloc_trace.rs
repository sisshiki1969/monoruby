//! Where objects were allocated (`ObjectSpace.trace_object_allocations`).
//!
//! While allocations are recorded nothing is compiled: the interpreter runs
//! in trace mode (`Store::trace_level`), and a stub in front of every
//! instruction notes in [`Places`] which one the running frame has reached.
//! `RValue::pack` then has the frame and the instruction of whatever it is
//! asked for, without a word from the caller. See `doc/gc.md` §6.12.

use crate::*;
use std::num::NonZeroU32;

/// The instruction a frame has reached.
#[derive(Clone, Copy, Default)]
#[repr(C)]
pub(crate) struct Place {
    cfp: u64,
    pc: u64,
}

///
/// The [`Place`]s of the frames, by the address of the frame.
///
/// One entry for the running frame would do if an instruction only
/// allocated before it ran any Ruby, but `"#{obj}"` calls `to_s` and makes
/// the String afterwards. A frame keeps its entry until one 64 KB further
/// down the stack (or on another one) takes it, and then its allocations
/// are only known by the pc its call saved, if any.
///
pub(crate) type Places = [Place; PLACES];
const PLACES: usize = 4096;

/// What of a frame's address picks its [`Place`], as a byte offset.
pub(crate) const PLACE_MASK: u64 = ((PLACES - 1) * std::mem::size_of::<Place>()) as u64;

pub(crate) fn new_places() -> Box<Places> {
    vec![Place::default(); PLACES]
        .into_boxed_slice()
        .try_into()
        .unwrap_or_else(|_| unreachable!())
}

/// Where an object was allocated. Nothing here is looked up before someone
/// asks for it (`object_space::alloc_site`).
#[derive(Clone, Copy, Default)]
pub(crate) struct AllocSite {
    /// The nearest frame of the program: its body, and the pc in it (not
    /// verified; 0: unknown).
    pub(crate) source: Option<FuncId>,
    /// The method that allocated, native ones among them. The method a
    /// block is written in counts as the block's.
    pub(crate) method: Option<FuncId>,
    pub(crate) pc: u64,
    /// The collections there had been, plus one. `None`: not recorded.
    generation: Option<NonZeroU32>,
}

impl AllocSite {
    pub(crate) fn generation(&self) -> usize {
        self.generation.map_or(0, |n| n.get() as usize - 1)
    }
}

/// An address inside a page of the heap, and a page's cells.
const PAGE: usize = alloc::ALLOC_SIZE;
const CELL: usize = std::mem::size_of::<RValue>();

///
/// The records, kept by the allocator.
///
/// One table of [`AllocSite`]s for each page of the heap that has a
/// recorded object, found through the address of the page. An entry is
/// cleared when a collection finds its object dead, so a cell is never
/// handed out again with the record of the one before.
///
#[derive(Default)]
pub(crate) struct AllocTrace {
    /// The places the interpreter notes, while allocations are recorded.
    places: Option<std::ptr::NonNull<Places>>,
    pages: HashMap<usize, Box<[AllocSite]>>,
    /// The page the last record went to.
    last: Option<(usize, std::ptr::NonNull<AllocSite>)>,
    /// The methods an allocation is not put down to: monoruby's own
    /// helpers (`Store::internal_helpers`), and out of how many methods
    /// of its own they were picked.
    helpers: HashSet<FuncId>,
    helpers_of: usize,
}

impl AllocTrace {
    /// Record from now on. *places* must stay where it is until
    /// [`Self::stop`].
    pub(crate) fn start(&mut self, places: std::ptr::NonNull<Places>, store: &Store) {
        self.places = Some(places);
        // Another file of `builtins/` can have been loaded since the last
        // time.
        let count = store.builtin_func_count();
        if self.helpers_of != count {
            self.helpers = store.internal_helpers();
            self.helpers_of = count;
        }
    }

    /// Record no more. What has been recorded stays.
    pub(crate) fn stop(&mut self) {
        self.places = None;
    }

    #[inline(always)]
    pub(crate) fn is_recording(&self) -> bool {
        self.places.is_some()
    }

    /// Forget what has been recorded.
    pub(crate) fn clear(&mut self) {
        self.pages.clear();
        self.last = None;
    }

    /// The cell at *cell* has been handed out, after *generation*
    /// collections.
    #[cold]
    #[inline(never)]
    pub(crate) fn record(&mut self, cell: usize, generation: usize) {
        let mut site = self.current_site();
        site.generation = NonZeroU32::new((generation as u32).saturating_add(1));
        let page = cell & !(PAGE - 1);
        let sites = match self.last {
            Some((last, sites)) if last == page => sites,
            _ => {
                let sites = self
                    .pages
                    .entry(page)
                    .or_insert_with(|| vec![AllocSite::default(); PAGE / CELL].into_boxed_slice());
                let sites = std::ptr::NonNull::new(sites.as_mut_ptr()).unwrap();
                self.last = Some((page, sites));
                sites
            }
        };
        // SAFETY: *cell* is in the page, whose table has an entry for every
        // cell that fits, and `last` is reset whenever a table is dropped.
        unsafe { sites.add((cell - page) / CELL).write(site) };
    }

    fn current_site(&self) -> AllocSite {
        let mut site = AllocSite::default();
        let Some(mut cfp) = builtins::fiddle::running_executor()
            // SAFETY: the executor running on this thread.
            .and_then(|vm| unsafe { vm.as_ref() }.try_cfp())
        else {
            return site;
        };
        let mut saved = 0;
        loop {
            let lfp = cfp.lfp();
            let native = lfp.meta().is_native();
            if site.method.is_none() {
                let func = if native {
                    lfp.func_id()
                } else {
                    cfp.outermost_lfp().func_id()
                };
                if !self.helpers.contains(&func) {
                    site.method = Some(func);
                }
            }
            if !native && !lfp.meta().is_internal_builtin() {
                site.source = Some(lfp.func_id());
                site.pc = self.place_of(cfp).unwrap_or(saved);
                return site;
            }
            // The first frame of a stack has nothing above it: the slot of
            // its caller's pc can be past the end of a fiber's stack.
            let Some(prev) = cfp.prev() else {
                return site;
            };
            saved = cfp.caller_pc_slot();
            cfp = prev;
        }
    }

    fn place_of(&self, cfp: Cfp) -> Option<u64> {
        let cfp = cfp.as_ptr() as u64;
        // SAFETY: `start`'s caller keeps the places, and only the stub of
        // the thread that holds the GVL, this one, writes them.
        let places = unsafe { self.places?.as_ref() };
        let place = &places[(cfp & PLACE_MASK) as usize / std::mem::size_of::<Place>()];
        (place.cfp == cfp).then_some(place.pc)
    }

    /// The record of the object at *cell*.
    pub(crate) fn get(&self, cell: usize) -> Option<AllocSite> {
        let page = cell & !(PAGE - 1);
        let site = self.pages.get(&page)?[(cell - page) / CELL];
        site.generation.map(|_| site)
    }

    ///
    /// A collection has marked what is alive: forget the others.
    /// *marks* gives, for a page, the index of its first cell among those
    /// that fit and the mark bits from there on.
    ///
    pub(crate) fn retain_marked<'a>(&mut self, marks: impl Fn(usize) -> (usize, &'a [u64])) {
        self.last = None;
        self.pages.retain(|page, sites| {
            let (first, bits) = marks(*page);
            let mut any = false;
            for (sites, bits) in sites[first..].chunks_mut(64).zip(bits) {
                if *bits == 0 {
                    sites.fill(AllocSite::default());
                    continue;
                }
                for (i, site) in sites.iter_mut().enumerate() {
                    if bits & (1 << i) == 0 {
                        *site = AllocSite::default();
                    } else {
                        any |= site.generation.is_some();
                    }
                }
            }
            any
        });
    }
}
