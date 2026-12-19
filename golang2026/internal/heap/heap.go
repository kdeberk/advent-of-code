package heap

type entry[T any] struct {
	score int
	value T
	key   string
}

type Heap[T any] struct {
	entries []*entry[T]
}

func NewHeap[T any]() *Heap[T] {
	return &Heap[T]{
		entries: []*entry[T]{},
	}
}

func (h *Heap[T]) Size() int {
	return len(h.entries)
}

func (h *Heap[T]) Pop() (T, int, bool) {
	if len(h.entries) == 0 {
		var zero T
		return zero, 0, false
	}

	e := h.entries[0]
	h.entries[0] = h.entries[len(h.entries)-1]
	h.entries = h.entries[:len(h.entries)-1]
	h.siftDown()

	return e.value, e.score, true
}

func (h *Heap[T]) Push(key string, v T, score int) {
	e := &entry[T]{score, v, key}
	h.entries = append(h.entries, e)
	h.siftUp(len(h.entries) - 1)
}

func (h *Heap[T]) siftDown() {
	idx := 0
	for {
		cIdx1 := 2*idx + 1
		cIdx2 := 2*idx + 2

		if h.Size() <= cIdx1 {
			break
		}

		best := h.bestIndex(cIdx1, idx)
		if cIdx2 < h.Size() {
			best = h.bestIndex(cIdx2, best)
		}

		if idx == best {
			break
		}

		h.swap(idx, best)
		idx = best
	}
}

func (h *Heap[T]) siftUp(idx int) {
	for 0 < idx {
		pIdx := (idx - 1) / 2
		if h.bestIndex(pIdx, idx) == pIdx {
			break
		}

		h.swap(idx, pIdx)
		idx = pIdx
	}
}

func (h *Heap[T]) bestIndex(idx, jdx int) int {
	if h.entries[idx].score <= h.entries[jdx].score {
		return idx
	}

	return jdx
}

func (h *Heap[T]) swap(idx, jdx int) {
	h.entries[idx], h.entries[jdx] = h.entries[jdx], h.entries[idx]
}
