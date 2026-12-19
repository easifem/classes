!> author: Shion Shimizu
! date: 2026-12-19
! summary: Initiate of the parent computes the time matrices and dt
!
! The parent `Initiate` does the part that is common to all children.
! The test uses a linear Lagrange element in time on
! [t1, t2] = [1, 1.5], so h = dt = 0.5, Tn = [1, 0] and the matrices are
!
!- kt = h/6 [2, 1; 1, 2], kt_inv = [8, -4; -4, 8]
!- mt = [1/2, 1/2; -1/2, 1/2], mt_inv = [1, -1; 1, 1]
!
! The children `UStfemAlgorithm2_` and `VStfemAlgorithm2_` call the
! parent `Initiate`, so they store `dt` too. `Deallocate` sets `dt` to
! zero and `Display` shows it.

PROGRAM main
USE AbstractStfemAlgorithm2_Class, ONLY: AbstractStfemAlgorithm2_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
USE UStfemAlgorithm2_Class, ONLY: UStfemAlgorithm2_
USE VStfemAlgorithm2_Class, ONLY: VStfemAlgorithm2_
IMPLICIT NONE

REAL(DFP), PARAMETER :: times(2) = [1.0_DFP, 1.5_DFP]
REAL(DFP), PARAMETER :: h = 0.5_DFP
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(AbstractStfemAlgorithm2_) :: obj
TYPE(ElemShapeData_) :: elemsd, facetElemsd

CALL e%SetQuietMode(math%yes)
CALL GetTimeShapeData(1_I4B, elemsd, facetElemsd)

! Test 1: the parent computes the time matrices
BLOCK
  REAL(DFP) :: kt(2, 2), kt_inv(2, 2), mt(2, 2), mt_inv(2, 2)

  kt = h / 6.0_DFP * RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], &
                             [2, 2])
  kt_inv = RESHAPE([8.0_DFP, -4.0_DFP, -4.0_DFP, 8.0_DFP], [2, 2])
  mt = RESHAPE([0.5_DFP, -0.5_DFP, 0.5_DFP, 0.5_DFP], [2, 2])
  mt_inv = RESHAPE([1.0_DFP, 1.0_DFP, -1.0_DFP, 1.0_DFP], [2, 2])

  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)

  CALL OK(obj%IsInitiated(), "parent: initiated")
  CALL OK(obj%nrow .EQ. 2 .AND. obj%ncol .EQ. 2, "parent: nrow, ncol")
  CALL OK(ALL(ABS(obj%kt - kt) .LT. tol), "parent: kt")
  CALL OK(ALL(ABS(obj%kt_inv - kt_inv) .LT. tol), "parent: kt_inv")
  CALL OK(ALL(ABS(obj%mt - mt) .LT. tol), "parent: mt")
  CALL OK(ALL(ABS(obj%mt_inv - mt_inv) .LT. tol), "parent: mt_inv")
END BLOCK

! Test 2: the parent stores dt and shows it
BLOCK
  CALL OK(ABS(obj%dt - h) .LT. tol, "parent: dt")
  CALL OK(DisplayHas(obj, "dt: "), "parent: Display shows dt")
END BLOCK

! Test 3: Deallocate sets dt to zero
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(ABS(obj%dt) .LT. tol, "Deallocate: dt is zero")
END BLOCK

! Test 4: the children store dt
BLOCK
  TYPE(UStfemAlgorithm2_) :: uobj
  TYPE(VStfemAlgorithm2_) :: vobj

  CALL uobj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
  CALL vobj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
  CALL OK(ABS(uobj%dt - h) .LT. tol, "UStfem: dt")
  CALL OK(ABS(vobj%dt - h) .LT. tol, "VStfem: dt")
  CALL uobj%DEALLOCATE()
  CALL vobj%DEALLOCATE()
END BLOCK

CONTAINS

! True if the output of Display has a line that contains text
FUNCTION DisplayHas(algo, text) RESULT(ans)
  CLASS(AbstractStfemAlgorithm2_), INTENT(IN) :: algo
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL(LGT) :: ans

  CHARACTER(*), PARAMETER :: fname = "./Initiate_test_1_out.txt"
  TYPE(TxtFile_) :: afile
  TYPE(String), ALLOCATABLE :: lines(:)
  INTEGER(I4B) :: ii

  CALL afile%Initiate(filename=fname, status="REPLACE", action="WRITE")
  CALL afile%OPEN()
  CALL algo%Display("algorithm", unitno=afile%GetUnitNo())
  CALL afile%DEALLOCATE()

  CALL afile%Initiate(filename=fname, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%READ(val=lines)
  CALL afile%DEALLOCATE(Delete=math%yes)

  ans = .FALSE.
  IF (.NOT. ALLOCATED(lines)) RETURN
  DO ii = 1, SIZE(lines)
    IF (INDEX(lines(ii)%chars(), text) .GT. 0) ans = .TRUE.
  END DO
END FUNCTION DisplayHas

! Shape data of a Lagrange time element on times and of its facets
SUBROUTINE GetTimeShapeData(order, elemsd, facetElemsd)
  INTEGER(I4B), INTENT(IN) :: order
  TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd, facetElemsd

  TYPE(OneDimLagrangeFE_) :: fe
  TYPE(ElemShapeData_) :: geoelemsd
  TYPE(QuadraturePoint_) :: quad

  CALL fe%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                   order=order, quadratureIsOrder=.TRUE., &
                   quadratureOrder=2 * order + 2)
  CALL fe%GetGlobalTimeElemShapeData(elemsd=elemsd, times=times, &
                                     geoelemsd=geoelemsd, quad=quad)
  CALL fe%GetGlobalTimeFacetElemShapeData(elemsd=facetElemsd, &
                                          times=times, geoelemsd=geoelemsd)
  CALL fe%DEALLOCATE()
END SUBROUTINE GetTimeShapeData

END PROGRAM main
