package com.serenity.state.manager

import com.serenity.state.models.*

/** What a transition of the floating and docked surfaces, the modal stack, focus or the chapter-ghost toggle damages:
  * the whole frame, or the one surface that alone changed. Part of [[DamageProducer.forTransition]].
  */
private[manager] object SurfaceDamage:

  /** Transitions that touch every visible glyph rather than any one buffer's rows.
    *
    * `uiSurfaces` changing covers a floating, pinned, modal or expanded surface appearing, moving, resizing or changing
    * content -- `Renderer`'s retired `overlaysMayCoverPanes` stand-down disabled row reuse outright whenever any such
    * surface was merely visible, because those layers draw shadows, blur and translucency that reach outside the
    * rectangles the scene reports. Reporting `Everything` only when this actually changes keeps that same safety (a
    * redraw whenever the overlay itself changes, wiping out any stale bleed) while letting ordinary content edits
    * elsewhere -- typing with the command runner open -- report their own precise row damage instead, which is the
    * whole point of `#1000`. `pinnedSurfaces` is a filtered/reordered projection of `uiSurfaces` (plus `layout`,
    * already covered by `paneChromeDamage`), so it needs no separate check. `focus` changing can retarget which
    * below-cursor surface `OverlayStackLayout.orderedBelowCursorSurfaces` selects, which above-cursor surface
    * collapses, or a panel's dim/active tint, without `uiSurfaces` itself changing (tabbing between two already-open
    * floating panels).
    *
    * [[uiSurfacesDamage]] carves out one narrower case: a transition that changes only the one surface identified by
    * some `SurfaceId`, whose presentation is the same kind (`Modal`/`Docked`/`Floating`) on both sides, and nothing
    * else about `uiSurfaces`, reports `Damage.Surface` scoped to that surface instead of `Everything` (#1100 stage 2
    * for the modal only; stage 3 extends it to docked/floating panels). This is safe for every presentation kind
    * because no panel reads back the pixels behind it: a panel is painted whole from its own state, and a frame leaves
    * one alone only when the pixels it paints onto are recorded as holding that same content (`PanelReuse.kept`).
    */
  def fullRender(before: AppState, after: AppState): Damage =
    if before.runtime.chapterGhostsVisible != after.runtime.chapterGhostsVisible ||
        before.persisted.focus != after.persisted.focus
    then Damage.Everything
    else
      val uiSurfacesChanged = before.runtime.uiSurfaces != after.runtime.uiSurfaces
      val modalStackChanged = before.runtime.modalStack != after.runtime.modalStack
      // The single-target narrow-damage carve-out only holds when exactly one domain changed in isolation -- the same
      // conservative rule `singleSurfaceOnlyContentChange` already applies within uiSurfaces itself. uiSurfaces and
      // modalStack changing in the same transition is exactly the "more than one thing changed" case that rules out,
      // so it reports Everything rather than naively combining two independently-narrow damages.
      (uiSurfacesChanged, modalStackChanged) match
        case (false, false) => Damage.Nothing
        case (true, false)  => uiSurfacesDamage(before, after)
        case (false, true)  => modalStackDamage(before, after)
        case (true, true)   => Damage.Everything

  /** `runtime.modalStack` (#814) lives outside `uiSurfaces`, so [[uiSurfacesDamage]] cannot see it change -- and unlike
    * every other surface transition, opening a second blocking dialog on top of an already-open one leaves
    * `persisted.focus` at `Focus.Modal` on both sides (it has no payload to distinguish which dialog), so the
    * `focus != focus` early-exit above cannot catch it either. This is that transition's own signal.
    */
  private def modalStackDamage(before: AppState, after: AppState): Damage =
    if before.runtime.modalStack == after.runtime.modalStack then Damage.Nothing
    else
      singleModalOnlyContentChange(before, after) match
        case Some(dialogId) => Damage.Surface(dialogId)
        case None           => Damage.Everything

  /** `Some(id)` when the modal stack differs only in the `modal` payload of the one dialog identified by `id` -- same
    * dialogs, same order, nothing opened or closed alongside it. Any broader difference reports `None`.
    */
  private def singleModalOnlyContentChange(before: AppState, after: AppState): Option[SurfaceId] =
    if before.runtime.modalStack.map(_.id) != after.runtime.modalStack.map(_.id) then None
    else
      val beforeById = before.runtime.modalStack.map(dialog => dialog.id -> dialog).toMap
      val afterById  = after.runtime.modalStack.map(dialog => dialog.id -> dialog).toMap
      beforeById.keySet.filter(id => beforeById(id) != afterById(id)).toList match
        case List(onlyChangedId) => Some(onlyChangedId)
        case _                   => None

  private def uiSurfacesDamage(before: AppState, after: AppState): Damage =
    if before.runtime.uiSurfaces == after.runtime.uiSurfaces then Damage.Nothing
    else
      singleSurfaceOnlyContentChange(before, after) match
        case Some(surfaceId) => Damage.Surface(surfaceId)
        case None            => Damage.Everything

  /** Whether `before`/`after` present the same *kind* of [[SurfacePresentation]] (ignoring the fields a non-marker kind
    * carries, e.g. a `Floating` surface's anchor/placement) -- the presentation-stability half of
    * [[singleSurfaceOnlyContentChange]]'s carve-out.
    */
  private def samePresentationKind(before: SurfacePresentation, after: SurfacePresentation): Boolean =
    (before, after) match
      case (SurfacePresentation.Docked, SurfacePresentation.Docked)           => true
      case (_: SurfacePresentation.Floating, _: SurfacePresentation.Floating) => true
      case _                                                                  => false

  /** `Some(id)` when `uiSurfaces` differs only in the fields of the one surface identified by `id`, and that surface
    * presents as the same [[SurfacePresentation]] kind on both sides of the transition -- i.e. it didn't appear,
    * disappear, or change which kind of layer it belongs to, and no other surface changed alongside it. Any broader
    * difference (a surface added/removed, more than one surface changed, or the changed surface's presentation kind
    * differs before/after) reports `None`, which [[uiSurfacesDamage]] then treats the same blunt way as before this
    * carve-out existed.
    */
  private def singleSurfaceOnlyContentChange(before: AppState, after: AppState): Option[SurfaceId] =
    val beforeById = before.runtime.uiSurfaces.map(surface => surface.id -> surface).toMap
    val afterById  = after.runtime.uiSurfaces.map(surface => surface.id -> surface).toMap
    if beforeById.keySet != afterById.keySet then None
    else
      beforeById.keySet.filter(id => beforeById(id) != afterById(id)).toList match
        case List(onlyChangedId) =>
          Option.when(
            samePresentationKind(beforeById(onlyChangedId).presentation, afterById(onlyChangedId).presentation)
          )(onlyChangedId)
        case _ => None
