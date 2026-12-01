import org.scalatest.prop.TableDrivenPropertyChecks.*

class NonRegressionSpec
    extends AllPuzzlesSpec(
      Table(
        ("day", "part", "result"),
        (1, 1, 147517440),
        (1, 2, 333520242),
      )
    )
