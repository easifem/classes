!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: MdEncode shows the active edge, face and cell orders

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
TYPE(String) :: text
INTEGER(I4B) :: faceOrder(3, 2)

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B)

! Test 1: the title of the basis family, and blank rows without orders
BLOCK
  text = obj%MdEncode()
  CALL OK(HasText("| **baseInterpolation** | LAGR |"), "family row")
  CALL OK(HasText("| **edgeOrder** |  |"), "not set: edge row")
  CALL OK(HasText("| **faceOrder** |  |"), "not set: face row")
  CALL OK(HasText("| **cellOrder** |  |"), "not set: cell row")
END BLOCK

! Test 2: each row shows the active orders and no inactive zeros
BLOCK
  faceOrder(:, 1) = [2_I4B, 3_I4B, 4_I4B]
  faceOrder(:, 2) = [5_I4B, 6_I4B, 7_I4B]
  CALL obj%SetEdgeOrder(edgeOrder=[2_I4B, 3_I4B, 4_I4B], tEdge=3_I4B)
  CALL obj%SetFaceOrder(faceOrder=faceOrder, tFace=2_I4B)
  CALL obj%SetCellOrder(cellOrder=[4_I4B, 5_I4B], tCell=2_I4B)

  text = obj%MdEncode()
  CALL OK(HasText("| **edgeOrder** | 2, 3, 4 |"), "set: edge row")
  CALL OK(HasText("| **faceOrder** | (2, 3, 4), (5, 6, 7) |"), &
          "set: face row")
  CALL OK(HasText("| **cellOrder** | 4, 5 |"), "set: cell row")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! True if the encoded text contains `row`
FUNCTION HasText(row) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: row
  LOGICAL :: ans
  ans = INDEX(text%chars(), row) .GT. 0
END FUNCTION HasText

END PROGRAM main
