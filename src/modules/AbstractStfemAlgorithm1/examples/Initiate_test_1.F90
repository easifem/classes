!> author: Shion Shimizu
! date: 2026-12-25
! summary: Initiate of the parent computes the time matrices and dt
!
! The parent `Initiate` does the part that is common to all children.
! The test uses a linear Lagrange element in time on
! [t1, t2] = [1, 1.5], so h = dt = 0.5, b = T(tn+) = [1, 0] and
!
!- kt = h/6 [2, 1; 1, 2], kt_inv = [8, -4; -4, 8]
!- mt = [1/2, 1/2; -1/2, 1/2], mt_inv = [1, -1; 1, 1]
!
! It also checks nrow, ncol, nips, the size of the quadrature arrays,
! the default scalingOpt "M", IsInitiated, Display and Deallocate. The
! children `UStfemAlgorithm1_` and `VStfemAlgorithm1_` call the parent
! `Initiate`, so they store the same matrices and dt.

PROGRAM main
USE AbstractStfemAlgorithm1_Class, ONLY: AbstractStfemAlgorithm1_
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
USE UStfemAlgorithm1_Class, ONLY: UStfemAlgorithm1_
USE VStfemAlgorithm1_Class, ONLY: VStfemAlgorithm1_
IMPLICIT NONE

REAL(DFP), PARAMETER :: times(2) = [1.0_DFP, 1.5_DFP]
REAL(DFP), PARAMETER :: h = 0.5_DFP
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(AbstractStfemAlgorithm1_) :: obj
TYPE(ElemShapeData_) :: elemsd, facetElemsd
REAL(DFP) :: kt(2, 2), kt_inv(2, 2), mt(2, 2), mt_inv(2, 2)

CALL e%SetQuietMode(math%yes)
CALL GetTimeShapeData(1_I4B, elemsd, facetElemsd)

kt = h / 6.0_DFP * RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2])
kt_inv = RESHAPE([8.0_DFP, -4.0_DFP, -4.0_DFP, 8.0_DFP], [2, 2])
mt = RESHAPE([0.5_DFP, -0.5_DFP, 0.5_DFP, 0.5_DFP], [2, 2])
mt_inv = RESHAPE([1.0_DFP, 1.0_DFP, -1.0_DFP, 1.0_DFP], [2, 2])

! Test 1: a new object is not initiated and Display stops early
BLOCK
  CALL OK(.NOT. obj%IsInitiated(), "new object: not initiated")
  CALL OK(.NOT. DisplayHas(obj, "dt: "), &
          "new object: Display does not show dt")
END BLOCK

! Test 2: the parent computes the time matrices
BLOCK
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)

  CALL OK(obj%IsInitiated(), "parent: initiated")
  CALL OK(obj%scalingOpt .EQ. "M", "parent: default scalingOpt is M")
  CALL OK(obj%nrow .EQ. 2 .AND. obj%ncol .EQ. 2, "parent: nrow, ncol")
  CALL OK(ALL(ABS(obj%kt - kt) .LT. tol), "parent: kt")
  CALL OK(ALL(ABS(obj%kt_inv - kt_inv) .LT. tol), "parent: kt_inv")
  CALL OK(ALL(ABS(obj%mt - mt) .LT. tol), "parent: mt")
  CALL OK(ALL(ABS(obj%mt_inv - mt_inv) .LT. tol), "parent: mt_inv")
END BLOCK

! Test 3: dt, nips and the quadrature arrays
BLOCK
  CALL OK(ABS(obj%dt - h) .LT. tol, "parent: dt")
  CALL OK(obj%nips .EQ. elemsd%nips, "parent: nips")
  CALL OK(ALL(SHAPE(obj%disQP) .EQ. [4, elemsd%nips]), &
          "parent: shape of disQP")
  CALL OK(ALL(SHAPE(obj%velQP) .EQ. [4, elemsd%nips]), &
          "parent: shape of velQP")
  CALL OK(ALL(SHAPE(obj%testQP) .EQ. [2, elemsd%nips]), &
          "parent: shape of testQP")
  CALL OK(DisplayHas(obj, "dt: "), "parent: Display shows dt")
  CALL OK(DisplayHas(obj, "scalingOpt: "), &
          "parent: Display shows scalingOpt")
END BLOCK

! Test 4: a lower case scalingOpt is stored in upper case
BLOCK
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                    scalingOpt="k")
  CALL OK(obj%scalingOpt .EQ. "K", "parent: k is stored as K")
END BLOCK

! Test 5: Deallocate resets the object
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "Deallocate: not initiated")
  CALL OK(obj%scalingOpt .EQ. "M", "Deallocate: scalingOpt is M")
  CALL OK(ABS(obj%dt) .LT. tol, "Deallocate: dt is zero")
  CALL OK(obj%nrow .EQ. 0 .AND. obj%ncol .EQ. 0 .AND. obj%nips .EQ. 0, &
          "Deallocate: nrow, ncol, nips are zero")
  CALL OK(.NOT. (ALLOCATED(obj%kt) .OR. ALLOCATED(obj%dis) .OR. &
                 ALLOCATED(obj%dis_zero) .OR. ALLOCATED(obj%disQP)), &
          "Deallocate: arrays are freed")
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "Deallocate: second call is safe")
END BLOCK

! Test 6: the children store the same matrices and dt
BLOCK
  TYPE(UStfemAlgorithm1_) :: uobj
  TYPE(VStfemAlgorithm1_) :: vobj

  CALL uobj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
  CALL vobj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
  CALL OK(ABS(uobj%dt - h) .LT. tol, "UStfem: dt")
  CALL OK(ABS(vobj%dt - h) .LT. tol, "VStfem: dt")
  CALL OK(ALL(ABS(uobj%kt - kt) .LT. tol) .AND. &
          ALL(ABS(uobj%mt - mt) .LT. tol), "UStfem: kt, mt")
  CALL OK(ALL(ABS(vobj%kt - kt) .LT. tol) .AND. &
          ALL(ABS(vobj%mt - mt) .LT. tol), "VStfem: kt, mt")
  CALL uobj%DEALLOCATE()
  CALL vobj%DEALLOCATE()
END BLOCK

CONTAINS

! True if the output of Display has a line that contains text
FUNCTION DisplayHas(algo, text) RESULT(ans)
  CLASS(AbstractStfemAlgorithm1_), INTENT(IN) :: algo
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
