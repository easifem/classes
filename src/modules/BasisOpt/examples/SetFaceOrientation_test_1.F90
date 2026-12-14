!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetFaceOrientation activates edge reversal on a triangle
!
! A quartic Lagrange triangle has three interior nodes on each edge.
! Face orientation -1 on edge 2 makes Triangle_FixOrientOfNptrs reverse
! nodes 7 to 9. In a broken space SetFaceOrientation stores nothing, so
! the node list stays as it is.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
INTEGER(I4B) :: nptrs(15), orient(3, 3), ii

CALL e%SetQuietMode(math%yes)

orient = 1_I4B
orient(1, 2) = -1_I4B

! Test 1: orientation -1 on edge 2 reverses its interior nodes
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=4_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                    quadratureIsHomogeneous=math%yes, &
                    quadratureIsOrder=math%yes, quadratureOrder=[8_I4B])
  CALL obj%SetFaceOrientation(faceOrient=orient, tFace=3_I4B)
  nptrs = [(ii, ii=1, 15)]
  CALL obj%Triangle_FixOrientOfNptrs(nptrs=nptrs, tsize=15_I4B)
  CALL OK(ALL(nptrs(1:6) .EQ. [(ii, ii=1, 6)]), &
          "Vertices and edge 1 unchanged")
  CALL OK(ALL(nptrs(7:9) .EQ. [9_I4B, 8_I4B, 7_I4B]), &
          "Edge 2 interior nodes reversed")
  CALL OK(ALL(nptrs(10:15) .EQ. [(ii, ii=10, 15)]), &
          "Edge 3 and cell nodes unchanged")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: a broken space ignores face orientation
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=4_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                    quadratureIsHomogeneous=math%yes, &
                    quadratureIsOrder=math%yes, quadratureOrder=[8_I4B], &
                    isBrokenSpace=math%yes)
  CALL obj%SetFaceOrientation(faceOrient=orient, tFace=3_I4B)
  nptrs = [(ii, ii=1, 15)]
  CALL obj%Triangle_FixOrientOfNptrs(nptrs=nptrs, tsize=15_I4B)
  CALL OK(ALL(nptrs .EQ. [(ii, ii=1, 15)]), &
          "Broken space keeps the node order")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
