package io.joern.c2cpg.testfixtures

import io.joern.dataflowengineoss.testfixtures.SemanticTestCpg
import io.joern.x2cpg.frontendspecific.c2cpg.CPostProcessing
import io.joern.x2cpg.testfixtures.DefaultTestCpg
import io.shiftleft.semanticcpg.layers.LayerCreatorContext

class CDefaultTestCpg(val fileSuffix: String) extends DefaultTestCpg with C2CpgFrontend with SemanticTestCpg {

  override protected def applyPasses(): Unit = {
    super.applyPasses()
    applyOssDataFlow()
  }

  override protected def applyPostProcessingPasses(): Unit = {
    new CPostProcessing().run(new LayerCreatorContext(this))
  }
}
