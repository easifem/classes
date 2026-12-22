!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Append one column per time step to an extendable dataset
!
! - Three calls with real and with integer values give datasets with three
!   columns. The offset is the number of columns before the call.
! - Append with a rank-2 array adds columns to the same dataset.
! - The last column can be appended after the file is opened again.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "AppendColumn_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: nrow = 4
TYPE(HDF5File_) :: obj
REAL(DFP), ALLOCATABLE :: rvals(:, :)
INTEGER(I4B), ALLOCATABLE :: ivals(:, :)
INTEGER(I4B) :: offset, istep
LOGICAL :: isok, isOffset

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(filename=filename, mode="NEW")
CALL obj%OPEN()

! Test 1: three columns of real and integer values
isOffset = math%yes
DO istep = 1, 3
  CALL obj%AppendColumn("/history/load", Load(istep), offset)
  isOffset = isOffset .AND. offset .EQ. istep - 1
  CALL obj%AppendColumn("/history/iteration", Iteration(istep), offset)
  isOffset = isOffset .AND. offset .EQ. istep - 1
END DO
CALL OK(isOffset, "offset is the number of columns before the call")
CALL OK(obj%GetExtent("/history/load") .EQ. 3, "real: number of columns")

CALL obj%READ("/history/load", rvals)
CALL OK(IsLoad(rvals, 3), "real: values")

CALL obj%READ("/history/iteration", ivals)
isok = ALL(SHAPE(ivals) .EQ. [nrow, 3])
IF (isok) THEN
  DO istep = 1, 3
    isok = isok .AND. ALL(ivals(:, istep) .EQ. Iteration(istep))
  END DO
END IF
CALL OK(isok, "integer: values")

! Test 2: two more columns with Append, then one with AppendColumn
CALL obj%Append("/history/load", RESHAPE([Load(4), Load(5)], [nrow, 2]))
CALL obj%AppendColumn("/history/load", Load(6), offset)
CALL OK(offset .EQ. 5, "after Append: offset")
CALL obj%READ("/history/load", rvals)
CALL OK(IsLoad(rvals, 6), "after Append: values")
CALL obj%DEALLOCATE()

! Test 3: append after the file is opened again
CALL obj%Initiate(filename=filename, mode="OVERWRITE")
CALL obj%OPEN()
CALL obj%AppendColumn("/history/load", Load(7), offset)
CALL OK(offset .EQ. 6, "opened again: offset")
CALL obj%READ("/history/load", rvals)
CALL OK(IsLoad(rvals, 7), "opened again: values")
CALL obj%DEALLOCATE()
DEALLOCATE (rvals, ivals)

CONTAINS

! Column of the time step istep
PURE FUNCTION Load(istep) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: istep
  REAL(DFP) :: ans(nrow)
  INTEGER(I4B) :: ii
  ans = [(0.5_DFP * ii + 10.0_DFP * istep, ii=1, nrow)]
END FUNCTION Load

! Integer column of the time step istep
PURE FUNCTION Iteration(istep) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: istep
  INTEGER(I4B) :: ans(nrow)
  INTEGER(I4B) :: ii
  ans = [(ii - 100 * istep, ii=1, nrow)]
END FUNCTION Iteration

! True if vals has the columns Load(1), ..., Load(ncol)
PURE FUNCTION IsLoad(vals, ncol) RESULT(ans)
  REAL(DFP), INTENT(IN) :: vals(:, :)
  INTEGER(I4B), INTENT(IN) :: ncol
  LOGICAL :: ans
  INTEGER(I4B) :: ii
  ans = ALL(SHAPE(vals) .EQ. [nrow, ncol])
  IF (.NOT. ans) RETURN
  DO ii = 1, ncol
    ans = ans .AND. ALL(ABS(vals(:, ii) - Load(ii)) .LT. tol)
  END DO
END FUNCTION IsLoad

END PROGRAM main
