!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Quadrangle_FixOrientOfNptrs with a different order in x and y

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

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[6_I4B])

! Test 1: orders 2 and 4 put 1 node inside edges 1 and 3,
! and 3 nodes inside edges 2 and 4
BLOCK
  INTEGER(I4B) :: nptrs(15), orient(3, 4), ii

  CALL obj%SetAnisotropicOrder(anisoOrder=[2_I4B, 4_I4B])
  nptrs = [(ii, ii=1, 15)]
  orient = -1_I4B
  CALL obj%SetFaceOrientation(faceOrient=orient, tFace=4_I4B)
  CALL obj%Quadrangle_FixOrientOfNptrs(nptrs=nptrs, tsize=15_I4B)
  CALL OK(ALL(nptrs(1:5) .EQ. [1, 2, 3, 4, 5]), &
          "vertices and edge 1 are unchanged")
  CALL OK(ALL(nptrs(6:8) .EQ. [8, 7, 6]), "edge 2 is reversed")
  CALL OK(nptrs(9) .EQ. 9_I4B, "edge 3 is unchanged")
  CALL OK(ALL(nptrs(10:12) .EQ. [12, 11, 10]), "edge 4 is reversed")
  CALL OK(ALL(nptrs(13:15) .EQ. [13, 14, 15]), &
          "interior nodes are unchanged")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
