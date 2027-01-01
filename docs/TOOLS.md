# Command guide

[Русский](TOOLS.ru.md)


## APCOTX — Copy text

[`AP_CopyText.lsp`](../lisp/AP_CopyText.lsp)

Copy text values between TEXT, MTEXT, attributes and dimension overrides; keeps the target underline.

**Drawing impact:** Changes selected target objects; dimension value remains underlying.


## APROTMULT — Rotate in place

[`AP_RotateMulti.lsp`](../lisp/AP_RotateMulti.lsp)

Rotate objects around their own insertion point, centre or bounding-box centre; remember the angle.

**Drawing impact:** Changes selected geometry; locked layers are reported.


## APEMPTY — Find empty attributes

[`AP_ShowEmptyAttribs.lsp`](../lisp/AP_ShowEmptyAttribs.lsp)

Show empty attributes and a per-block tally. Show mode uses transient boxes; Mark and Clear change the temporary marker.

**Drawing impact:** Show is read-only for drawing contents; Mark/Clear may change attribute values.


## APPURGE — Clear attribute values

[`AP_PurgeAttribs.lsp`](../lisp/AP_PurgeAttribs.lsp)

Clear attribute values across the drawing by one or more wildcard tag masks, e.g. MARK*,REV*.

**Drawing impact:** Bulk destructive change after entering the mask; check a copy first. Not a replacement for AutoCAD PURGE.


## APSLA — Smart leader

[`AP_SmartLeader.lsp`](../lisp/AP_SmartLeader.lsp)

Create a leader and fit annotation text; configure arrow size, text style, and optional counters.

**Drawing impact:** Creates drawing objects, remembers tool options and creates a temporary DCL dialog file.


## APLAYOUTS — Layout manager

[`AP_CountLayouts.lsp`](../lisp/AP_CountLayouts.lsp)

List and count paper-space layouts, select several to rename sequentially or delete.

**Drawing impact:** Delete/Rename applies immediately in the dialog; closing it is not undo. Keep a backup. Load removes a matching obsolete layout-count reactor if present.


## APFIELDS — Refresh fields

[`AP_UpdateFields.lsp`](../lisp/AP_UpdateFields.lsp)

Update fields in Model, Layouts or Both; repeat until attribute-value snapshots settle or eight passes are reached.

**Drawing impact:** Can update fields across many layouts; inspect results, especially long or circular dependencies. No universal convergence guarantee.


## APSUM — Sum numbers

[`AP_SumText.lsp`](../lisp/AP_SumText.lsp)

Add numeric values by clicking text, MTEXT, attributes or dimensions; skip repeat picks; print or place the result.

**Drawing impact:** May modify a target text/attribute or create a label if requested; dimension measurement/text mode affects result.


## APROUND — Round numbers

[`AP_RoundNumbers.lsp`](../lisp/AP_RoundNumbers.lsp)

Round selected numeric TEXT, MTEXT and block attributes to decimal precision or positive step; skips compound strings.

**Drawing impact:** Changes textual values, not actual geometry or dimension objects.
