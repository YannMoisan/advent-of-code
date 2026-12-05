import org.scalatest.prop.TableDrivenPropertyChecks.*

class NonRegressionSpec
    extends AllPuzzlesSpec(
      Table(
        ("day", "part", "result"),
        (1, 1, 147517440),
        (1, 2, 333520242),
        (2, 1, 3937),
        (2, 2, 6397),
        (3, 1, 415),
        (3, 2, 2553),
        (4, 1, 8122),
        (4, 2, 1902),
        (5, 1, 21660),
        (5, 2, 41762945),
      )
    )
