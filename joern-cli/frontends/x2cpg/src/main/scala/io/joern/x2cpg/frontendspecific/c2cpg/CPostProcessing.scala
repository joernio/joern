package io.joern.x2cpg.frontendspecific.c2cpg

import io.shiftleft.semanticcpg.layers.{LayerCreator, LayerCreatorContext}

/** The passes that run on a CPG after the c2cpg frontend and the default overlays. The layer name is stored in the CPG,
  * so a CPG that was already post-processed, e.g., by `joern-parse`, does not get the passes applied a second time.
  */
class CPostProcessing extends LayerCreator {
  override val overlayName: String = CPostProcessing.overlayName
  override val description: String = "Post-processing passes of the c2cpg frontend"

  override def create(context: LayerCreatorContext): Unit = {
    new CppVirtualCallLinker(context.cpg).createAndApply()
  }
}

object CPostProcessing {
  val overlayName: String = "c2cpg-postprocessing"
}
