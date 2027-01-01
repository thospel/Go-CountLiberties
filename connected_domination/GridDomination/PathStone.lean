import GridDomination.Exchange

/-!
# A stone that is not needed on a path
-/

namespace GridDomination

variable {c : Prop} {p m n : ℤ} {S : Finset Point}

/-- The points around the stone `v` of `exists_last_next_to_base`, where `t` is the next stone on the
path. Every one of them is next to the base, or next to `(p+1, 3)`, or next to `t`, or it is `(p, 5)` above
a path that runs above the row. -/
theorem around_path_stone {vx vy tx ty x y : ℤ}
    (nv : vy = 1 ∨ (c ∧ vx = 1) ∨ (vx ≤ p ∧ (vy = 2 ∨ vy = 4)) ∨ (vy = 3 ∧ 1 ≤ p ∧ vx = p + 1))
    (nt : ¬ (ty = 1 ∨ (c ∧ tx = 1) ∨ (tx ≤ p ∧ 2 ≤ ty ∧ ty ≤ 4) ∨ (ty = 3 ∧ 1 ≤ p ∧ tx = p + 1)))
    (vt : NextTo (vx, vy) (tx, ty)) (hp : 1 ≤ p) (iv : 1 ≤ vx ∧ 1 ≤ vy) (it : 1 ≤ tx ∧ 1 ≤ ty)
    (vb : ¬ (vx = p ∧ vy = 2)) (va : ¬ (vx = p + 1 ∧ vy = 3)) (fv : ¬ (vy = 3 ∧ vx ≤ p))
    (next : ((vx, vy) : Point) = (x, y) ∨ NextTo (vx, vy) (x, y)) (hx : 1 ≤ x) (hy : 1 ≤ y) :
    (y = 1 ∨ (c ∧ x = 1) ∨ (x ≤ p ∧ 2 ≤ y ∧ y ≤ 4) ∨ (y = 3 ∧ 1 ≤ p ∧ x = p + 1)) ∨
    ((p + 1 = x ∧ (3 = y ∨ 3 = y + 1 ∨ y = 3 + 1)) ∨ (3 = y ∧ (p + 1 = x + 1 ∨ x = p + 1 + 1))) ∨
    ((tx = x ∧ (ty = y ∨ ty = y + 1 ∨ y = ty + 1)) ∨ (ty = y ∧ (tx = x + 1 ∨ x = tx + 1))) ∨
    (vx = p ∧ vy = 4 ∧ tx = p + 1 ∧ ty = 4 ∧ x = p ∧ y = 5) := by
  simp only [NextTo, Prod.mk.injEq] at vt next
  simp only [not_or] at nt
  obtain ⟨t1, t2, t3, t4⟩ := nt
  rcases nv with h | ⟨hc, h⟩ | ⟨h, h' | h'⟩ | h
  · have t : tx = vx ∧ ty = 2 := by omega
    clear t2 t3 t4 va fv vb t1
    by_cases e : y = 1
    · exact Or.inl (Or.inl e)
    · exact Or.inr (Or.inr (Or.inl (by omega)))
  · have t2 : tx ≠ 1 := fun e => t2 ⟨hc, e⟩
    have t : tx = 2 ∧ ty = vy := by omega
    clear t1 t3 t4 va fv vb
    by_cases e : x = 1
    · exact Or.inl (Or.inr (Or.inl ⟨hc, e⟩))
    · exact Or.inr (Or.inr (Or.inl (by omega)))
  · clear next t2 t4 va fv
    exfalso
    have : tx ≤ p := by omega
    have : ¬ (2 ≤ ty ∧ ty ≤ 4) := fun e => t3 ⟨this, e⟩
    omega
  · have t : (tx = vx ∧ ty = 5) ∨ (vx = p ∧ tx = p + 1 ∧ ty = 4) := by
      clear next t2 t4 va fv vb
      have t3' : 2 ≤ ty → ty ≤ 4 → ¬ tx ≤ p := fun e e' e'' => t3 ⟨e'', e, e'⟩
      clear t3
      rcases vt with ⟨e, e' | e'⟩ | ⟨e, e' | e'⟩
      · exact absurd (by omega) (t3' (by omega) (by omega))
      · left; omega
      · exact absurd (by omega) (t3' (by omega) (by omega))
      · have := t3' (by omega) (by omega)
        right; omega
    clear t1 t2 t3 t4 vt va vb fv
    have near : (x = vx ∧ 3 ≤ y ∧ y ≤ 5) ∨ (y = 4 ∧ (x = vx + 1 ∨ vx = x + 1)) := by
      clear t; omega
    clear next
    by_cases e : x ≤ p ∧ y ≤ 4
    · exact Or.inl (Or.inr (Or.inr (Or.inl (by omega))))
    by_cases e' : x = p + 1 ∧ y = 4
    · exact Or.inr (Or.inl (by omega))
    by_cases e'' : vx = p ∧ tx = p + 1 ∧ x = p
    · exact Or.inr (Or.inr (Or.inr (by omega)))
    · exact Or.inr (Or.inr (Or.inl (by omega)))
  · exact absurd ⟨h.2.2, h.1⟩ va

/-- "Moving along a path" in the proof of lemma A. A stone `w` that is not next to the base is connected
to it by a path. On the path there is a stone `v` that can be removed if `(p+1, 3)` is added and `w` gets
another connection. The exception is a path that runs above the row. -/
theorem exists_stone_on_path (hp : 1 ≤ p) (inside : ∀ q ∈ S, Rect 1 m n q)
    (free : ∀ q ∈ S, ¬ Base c p q) (reached : ∀ q ∈ S, Reached (Base c p) S q)
    (a : ((p + 1, 3) : Point) ∉ S) (below : ((p, 2) : Point) ∉ S) {w : Point} (hw : w ∈ S)
    (far : ∀ q, Base c p q → ¬ NextTo q w) (w_ne : w ≠ (p + 1, 4)) :
    (∃ v ∈ S, v ≠ w ∧
      (∀ x y, Rect 1 m n (x, y) → (v = (x, y) ∨ NextTo v (x, y)) →
        Covered (Base c p) (insert (p + 1, 3) (S.erase v)) (x, y)) ∧
      ∀ B' : Point → Prop, (∀ q, Base c p q → B' q) → B' (p + 1, 3) → B' w →
        ∀ q ∈ S.erase v, Reached B' (S.erase v) q) ∨
    (((p, 4) : Point) ∈ S ∧ ((p + 1, 4) : Point) ∈ S ∧ ((p + 2, 4) : Point) ∈ S ∧
      ((p + 1, 5) : Point) ∉ S ∧ 5 ≤ n) := by
  obtain ⟨⟨vx, vy⟩, hv, ⟨u, hu, uv⟩, ⟨tx, ty⟩, vt, path, ht, tfar⟩ :=
    exists_last_next_to_base free hw (reached w hw) far
  have iv := inside _ hv
  have it := inside _ ht
  have nv := near_base hu uv iv.1 iv.2.2.1 (free _ hv)
  have nt : ¬ (ty = 1 ∨ (c ∧ tx = 1) ∨ (tx ≤ p ∧ 2 ≤ ty ∧ ty ≤ 4) ∨ (ty = 3 ∧ 1 ≤ p ∧ tx = p + 1)) := by
    intro h
    obtain ⟨q, hq, next⟩ := covered_near_base (S := ∅) it.1 h
    have hb : Base c p q := by simpa using hq
    rcases next with rfl | next
    · exact free _ ht hb
    · exact tfar q hb next
  have cb : ∀ x y, _ → _ → Covered (Base c p) (insert (p + 1, 3) (S.erase (vx, vy))) (x, y) :=
    fun x y => covered_near_base (c := c) (p := p) (S := insert (p + 1, 3) (S.erase (vx, vy)))
      (u := x) (v := y)
  have ca := covered_by (B := Base c p) (S := insert (p + 1, 3) (S.erase (vx, vy)))
    (x := p + 1) (y := 3) (by simp)
  have ct := covered_by (B := Base c p) (S := insert (p + 1, 3) (S.erase (vx, vy)))
    (x := tx) (y := ty) (by grind [NextTo])
  have rb : ∀ B' : Point → Prop, (∀ q, Base c p q → B' q) → ∀ x y,
      ((x, y) : Point) ∈ S.erase (vx, vy) → 1 ≤ x → _ → Reached B' (S.erase (vx, vy)) (x, y) :=
    fun B' sub x y hS hx near =>
      (reached_near_base (c := c) (p := p) hS hx near).trans (fun _ h => h) fun q hq => .base (sub q hq)
  have hvw : ((vx, vy) : Point) ≠ w := by
    rintro rfl; exact far u hu uv
  by_cases special : vx = p ∧ vy = 4 ∧ tx = p + 1 ∧ ty = 4 ∧ 5 ≤ n ∧ ((p + 1, 5) : Point) ∉ S
  · obtain ⟨rfl, rfl, rfl, rfl, hn, h5⟩ := special
    right
    refine ⟨hv, ht, ?_, h5, hn⟩
    rcases Relation.ReflTransGen.cases_head path with e | ⟨⟨sx, sy⟩, ⟨ts, hs, sfar⟩, _⟩
    · exact absurd e.symm w_ne
    · have above := sfar (vx, 3) (by simp [Base]; omega)
      have e : ((sx, sy) : Point) = (vx + 2, 4) := by
        simp only [NextTo] at ts above
        have : ¬ (sx = vx + 1 ∧ sy = 3) := by rintro ⟨rfl, rfl⟩; exact a hs
        have : ¬ (sx = vx + 1 ∧ sy = 5) := by rintro ⟨rfl, rfl⟩; exact h5 hs
        rw [Prod.mk.injEq]
        omega
      exact e ▸ hs
  · left
    have sp : vx = p → vy = 4 → tx = p + 1 → ty = 4 → 5 ≤ n → ((p + 1, 5) : Point) ∈ S := by
      intro h1 h2 h3 h4 h5
      by_contra h6
      exact special ⟨h1, h2, h3, h4, h5, h6⟩
    have vb : ¬ (vx = p ∧ vy = 2) := by rintro ⟨rfl, rfl⟩; exact below hv
    have fv : ¬ (vy = 3 ∧ vx ≤ p) := by
      rintro ⟨rfl, h⟩; exact free _ hv (Or.inr (Or.inr ⟨rfl, iv.1, h⟩))
    have va : ¬ (vx = p + 1 ∧ vy = 3) := by rintro ⟨rfl, rfl⟩; exact a hv
    refine ⟨(vx, vy), hv, hvw, ?_, ?_⟩
    · intro x y hq next
      rcases around_path_stone nv nt vt hp ⟨iv.1, iv.2.2.1⟩ ⟨it.1, it.2.2.1⟩ vb va fv next hq.1
        hq.2.2.1 with h | h | h | ⟨h1, h2, h3, h4, h5, h6⟩
      · exact cb x y hq.1 h
      · exact ca x y h
      · exact ct x y h
      · have h7 := hq.2.2.2
        refine covered_by (x := p + 1) (y := 5) ?_ x y (by omega)
        have := sp h1 h2 h3 h4 (by omega)
        refine Finset.mem_insert_of_mem (Finset.mem_erase.2 ⟨?_, this⟩)
        rw [Ne, Prod.mk.injEq]; omega
    · intro B' sub ha hw
      refine reached_erase_last reached sub ⟨u, hu, uv⟩ vt path ht tfar hw ?_
      rintro ⟨x, y⟩ hq next rt
      have iq := inside _ (Finset.mem_of_mem_erase hq)
      rcases around_path_stone nv nt vt hp ⟨iv.1, iv.2.2.1⟩ ⟨it.1, it.2.2.1⟩ vb va fv (Or.inr next)
        iq.1 iq.2.2.1 with h | h | h | ⟨h1, h2, h3, h4, h5, h6⟩
      · exact rb B' sub x y hq iq.1 h
      · exact reached_by (Reached.base ha) x y hq h
      · exact reached_by rt x y hq h
      · have h7 := iq.2.2.2
        have := sp h1 h2 h3 h4 (by omega)
        refine reached_by (reached_by rt (p + 1) 5 (Finset.mem_erase.2 ⟨?_, this⟩) (by omega)) x y hq
          (by omega)
        rw [Ne, Prod.mk.injEq]; omega

end GridDomination
