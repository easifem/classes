!> author: Shion Shimizu
! date: 2026-12-23
! summary: Copy the values of all or listed elements into a rank-3 array
!
! A vector field at quadrature points with 1 or 3 components and one
! empty block. `GetElementValue_` with a rank-3 array copies all
! elements, a list of local elements, or a list of global elements. It
! pads the blocks with zeros. A constant field has one block.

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
TYPE(MeshField_) :: obj
INTEGER(I4B) :: telements

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()

CALL InitiateField(obj)

! Test 1: all elements, padded with zeros
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :)
  INTEGER(I4B) :: nrow, ncol, n, k
  LOGICAL(LGT) :: isok

  ALLOCATE (ans(4, nq + 1, telements + 1))
  ans = math%minus_one
  CALL obj%GetElementValue_(ans=ans, nrow=nrow, ncol=ncol, n=n)

  CALL OK(n .EQ. telements .AND. nrow .EQ. 3 .AND. ncol .EQ. nq, &
          "GetElementValue_: n, nrow, ncol of all elements")

  isok = .TRUE.
  DO k = 1, telements
    isok = isok .AND. ALL(ans(:, :, k) .EQ. Padded(k, 4, nq + 1))
  END DO
  CALL OK(isok, "GetElementValue_: blocks padded with zeros")
  CALL OK(ALL(ans(:, :, telements + 1) .EQ. math%minus_one), &
          "GetElementValue_: writes only ans(:, :, 1:n)")
END BLOCK

! Test 2: a list of local elements, in any order
BLOCK
  REAL(DFP) :: ans(3, nq, 3)
  INTEGER(I4B) :: nrow, ncol, n

  ans = math%minus_one
  CALL obj%GetElementValue_(ans=ans, nrow=nrow, ncol=ncol, n=n, &
                            globalElement=[3, 1, emptyElem], &
                            islocal=math%yes)

  CALL OK(n .EQ. 3 .AND. nrow .EQ. 3 .AND. ncol .EQ. nq, &
          "GetElementValue_: n, nrow, ncol of a list")
  CALL OK(ALL(ans(:, :, 1) .EQ. Padded(3, 3, nq)) .AND. &
          ALL(ans(:, :, 2) .EQ. Padded(1, 3, nq)), &
          "GetElementValue_: list of local elements")
  CALL OK(ALL(ans(:, :, 3) .EQ. math%zero), &
          "GetElementValue_: an empty block gives zeros")
END BLOCK

! Test 3: a list of global elements
BLOCK
  REAL(DFP) :: ans(3, nq, 1)
  INTEGER(I4B) :: nrow, ncol, n

  CALL obj%GetElementValue_(ans=ans, nrow=nrow, ncol=ncol, n=n, &
                            globalElement=[amesh%GetGlobalElemNumber(4)])

  CALL OK(n .EQ. 1 .AND. ALL(ans(:, :, 1) .EQ. Padded(4, 3, nq)), &
          "GetElementValue_: list of global elements")
END BLOCK

! Test 4: a constant field has one block
BLOCK
  TYPE(MeshField_) :: cfield
  REAL(DFP) :: ans(2, 2, 2)
  INTEGER(I4B) :: nrow, ncol, n

  CALL cfield%Initiate(name="constant", fieldType=fieldopt%constant, &
                       engine=engineopt%native_serial, &
                       defineOn=fevaropt%quadrature, &
                       varType=fevaropt%constant, RANK=fevaropt%vector, &
                       elemShape=RESHAPE([2], [1, 1]), mesh=amesh)
  CALL cfield%SetElementValue(globalElement=1, islocal=math%yes, &
                              val=RESHAPE([7.0_DFP, 8.0_DFP], [2, 1]))

  ans = math%minus_one
  CALL cfield%GetElementValue_(ans=ans, nrow=nrow, ncol=ncol, n=n)
  CALL OK(n .EQ. 1 .AND. nrow .EQ. 2 .AND. ncol .EQ. 1, &
          "GetElementValue_: constant field, one block")
  CALL OK(ALL(ans(:, 1, 1) .EQ. [7.0_DFP, 8.0_DFP]) .AND. &
          ALL(ans(:, 2, 1) .EQ. math%zero) .AND. &
          ALL(ans(:, :, 2) .EQ. math%minus_one), &
          "GetElementValue_: constant field, values")

  CALL cfield%DEALLOCATE()
END BLOCK

CALL obj%DEALLOCATE()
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

!> Values of element iel: 100 iel + 10 i + j at component i and point j

PURE FUNCTION WantValues(iel) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: iel
  REAL(DFP) :: ans(3, nq)

  INTEGER(I4B) :: ii, jj

  ans = RESHAPE([((REAL(100 * iel + 10 * ii + jj, DFP), ii=1, 3), &
                  jj=1, nq)], [3, nq])
END FUNCTION WantValues

!> Block of element iel in an array of shape (m1, m2), zero elsewhere

PURE FUNCTION Padded(iel, m1, m2) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: iel
  INTEGER(I4B), INTENT(IN) :: m1
  INTEGER(I4B), INTENT(IN) :: m2
  REAL(DFP) :: ans(m1, m2)

  REAL(DFP) :: want(3, nq)
  INTEGER(I4B) :: nr, nc

  want = WantValues(iel)
  nr = ElemRows(iel)
  nc = ElemCols(iel)
  ans = math%zero
  ans(1:nr, 1:nc) = want(1:nr, 1:nc)
END FUNCTION Padded

!> Field with ElemRows(iel) components at ElemCols(iel) points, values of
! WantValues

SUBROUTINE InitiateField(field)
  TYPE(MeshField_), INTENT(INOUT) :: field

  INTEGER(I4B), ALLOCATABLE :: elemShape(:, :)
  INTEGER(I4B) :: iel

  ALLOCATE (elemShape(2, telements))
  DO iel = 1, telements
    elemShape(:, iel) = [ElemRows(iel), ElemCols(iel)]
  END DO
  CALL field%Initiate(name="internal", fieldType=fieldopt%normal, &
                      engine=engineopt%native_serial, &
                      defineOn=fevaropt%quadrature, &
                      varType=fevaropt%space, RANK=fevaropt%vector, &
                      elemShape=elemShape, mesh=amesh)

  DO iel = 1, telements
    CALL field%SetElementValue(globalElement=iel, islocal=math%yes, &
                               val=WantValues(iel))
  END DO
END SUBROUTINE InitiateField
END PROGRAM main
