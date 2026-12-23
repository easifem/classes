!> author: Shion Shimizu
! date: 2026-12-23
! summary: Copy a rank-3 array into the values of all or listed elements
!
! A vector field at quadrature points with 1 or 3 components and one
! empty block. `SetElementValue` with a rank-3 array sets all elements
! or a list of elements. It reads the block of each element and skips
! the padding, so the padded array of `GetElementValue_` comes back
! unchanged.

PROGRAM main
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE FieldOpt_Class, ONLY: fieldopt => TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: MeshField_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, nq = 3, emptyElem = 2

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_), TARGET :: amesh
INTEGER(I4B) :: telements

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()

! Test 1: all elements; the padding of val is not read
BLOCK
  TYPE(MeshField_) :: obj
  REAL(DFP), ALLOCATABLE :: val(:, :, :)
  INTEGER(I4B) :: iel
  LOGICAL(LGT) :: isok

  CALL InitiateField(obj)
  ALLOCATE (val(4, nq + 1, telements))
  val = math%minus_one
  DO iel = 1, telements
    val(1:3, 1:nq, iel) = WantValues(iel, math%one)
  END DO
  CALL obj%SetElementValue(val=val)

  isok = .TRUE.
  DO iel = 1, telements
    isok = isok .AND. IsElementValue(obj, iel, math%one)
  END DO
  CALL OK(isok, "SetElementValue: all elements")

  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: a list of local elements changes only these elements
BLOCK
  TYPE(MeshField_) :: obj
  REAL(DFP) :: val(3, nq, 2)
  INTEGER(I4B) :: iel
  LOGICAL(LGT) :: isok

  CALL InitiateField(obj)
  CALL SetValues(obj, math%one)
  val(:, :, 1) = WantValues(4, math%two)
  val(:, :, 2) = WantValues(1, math%two)
  CALL obj%SetElementValue(val=val, globalElement=[4, 1], islocal=math%yes)

  CALL OK(IsElementValue(obj, 4, math%two) .AND. &
          IsElementValue(obj, 1, math%two), &
          "SetElementValue: list of local elements")

  isok = .TRUE.
  iel_loop: DO iel = 1, telements
    IF (iel .EQ. 1 .OR. iel .EQ. 4) CYCLE iel_loop
    isok = isok .AND. IsElementValue(obj, iel, math%one)
  END DO iel_loop
  CALL OK(isok, "SetElementValue: other elements unchanged")

  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: a list of global elements
BLOCK
  TYPE(MeshField_) :: obj
  REAL(DFP) :: val(3, nq, 1)

  CALL InitiateField(obj)
  CALL SetValues(obj, math%one)
  val(:, :, 1) = WantValues(6, math%three)
  CALL obj%SetElementValue(val=val, &
                           globalElement=[amesh%GetGlobalElemNumber(6)])

  CALL OK(IsElementValue(obj, 6, math%three) .AND. &
          IsElementValue(obj, 5, math%one), &
          "SetElementValue: list of global elements")

  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: round trip with GetElementValue_ into a second field
BLOCK
  TYPE(MeshField_) :: obj, obj2
  REAL(DFP), ALLOCATABLE :: val(:, :, :)
  INTEGER(I4B) :: nrow, ncol, n, iel
  LOGICAL(LGT) :: isok

  CALL InitiateField(obj)
  CALL InitiateField(obj2)
  CALL SetValues(obj, 5.0_DFP)
  ALLOCATE (val(3, nq, telements))

  CALL obj%GetElementValue_(ans=val, nrow=nrow, ncol=ncol, n=n)
  CALL obj2%SetElementValue(val=val)

  isok = n .EQ. telements
  DO iel = 1, telements
    isok = isok .AND. IsElementValue(obj2, iel, 5.0_DFP)
  END DO
  CALL OK(isok, "SetElementValue: round trip with GetElementValue_")

  CALL obj%DEALLOCATE()
  CALL obj2%DEALLOCATE()
END BLOCK

CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()

CONTAINS

!> Rows of element iel: 1 for odd iel, 3 for even iel

PURE FUNCTION ElemRows(iel) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: iel
  INTEGER(I4B) :: ans

  ans = MERGE(1, 3, MOD(iel, 2) .EQ. 1)
END FUNCTION ElemRows

!> Points of element iel: none for emptyElem, otherwise nq

PURE FUNCTION ElemCols(iel) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: iel
  INTEGER(I4B) :: ans

  ans = MERGE(0, nq, iel .EQ. emptyElem)
END FUNCTION ElemCols

!> Values of element iel times scale: 100 iel + 10 i + j at component i
! and point j

PURE FUNCTION WantValues(iel, scale) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: iel
  REAL(DFP), INTENT(IN) :: scale
  REAL(DFP) :: ans(3, nq)

  INTEGER(I4B) :: ii, jj

  ans = scale * RESHAPE([((REAL(100 * iel + 10 * ii + jj, DFP), ii=1, 3), &
                          jj=1, nq)], [3, nq])
END FUNCTION WantValues

!> Field with ElemRows(iel) components at ElemCols(iel) points, all zero

SUBROUTINE InitiateField(obj)
  TYPE(MeshField_), INTENT(INOUT) :: obj

  INTEGER(I4B), ALLOCATABLE :: elemShape(:, :)
  INTEGER(I4B) :: iel

  ALLOCATE (elemShape(2, telements))
  DO iel = 1, telements
    elemShape(:, iel) = [ElemRows(iel), ElemCols(iel)]
  END DO
  CALL obj%Initiate(name="internal", fieldType=fieldopt%normal, &
                    engine=engineopt%native_serial, &
                    defineOn=fevaropt%quadrature, varType=fevaropt%space, &
                    RANK=fevaropt%vector, elemShape=elemShape, mesh=amesh)
END SUBROUTINE InitiateField

!> Set WantValues(iel, scale) in all elements, one element at a time

SUBROUTINE SetValues(obj, scale)
  TYPE(MeshField_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: scale

  INTEGER(I4B) :: iel

  DO iel = 1, telements
    CALL obj%SetElementValue(globalElement=iel, islocal=math%yes, &
                             val=WantValues(iel, scale))
  END DO
END SUBROUTINE SetValues

!> True if element iel has its shape and the values of
! WantValues(iel, scale)

FUNCTION IsElementValue(obj, iel, scale) RESULT(ans)
  TYPE(MeshField_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: iel
  REAL(DFP), INTENT(IN) :: scale
  LOGICAL(LGT) :: ans

  REAL(DFP) :: val(3, nq), want(3, nq)
  INTEGER(I4B) :: nrow, ncol

  CALL obj%GetElementValue_(globalElement=iel, islocal=math%yes, ans=val, &
                            nrow=nrow, ncol=ncol)
  want = WantValues(iel, scale)
  ans = nrow .EQ. ElemRows(iel) .AND. ncol .EQ. ElemCols(iel)
  IF (ans) ans = ALL(val(1:nrow, 1:ncol) .EQ. want(1:nrow, 1:ncol))
END FUNCTION IsElementValue
END PROGRAM main
