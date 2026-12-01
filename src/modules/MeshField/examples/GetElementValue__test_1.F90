!> author: Shion Shimizu
! date: 2026-12-01
! summary: Copy the values of an element into a rank-2 array
!
! A vector field at quadrature points with 1 or 3 components. The values
! set with SetElementValue come back with GetElementValue_, in the same
! order as Get gives them in an FEVariable_ (component first).

PROGRAM main
USE BaseType, ONLY: FEVariable_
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
INTEGER(I4B), PARAMETER :: nsd = 2, nq = 3

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_), TARGET :: amesh
INTEGER(I4B) :: telements

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()

! Test 1: round trip and the order of Get
BLOCK
  TYPE(MeshField_) :: obj
  TYPE(FEVariable_) :: fevar
  INTEGER(I4B), ALLOCATABLE :: elemShape(:, :)
  INTEGER(I4B) :: iel, nrow, ncol
  REAL(DFP) :: ans(3, nq)
  LOGICAL(LGT) :: isok, isok2

  ALLOCATE (elemShape(2, telements))
  DO iel = 1, telements
    elemShape(:, iel) = [MERGE(1, 3, MOD(iel, 2) .EQ. 1), nq]
  END DO
  CALL obj%Initiate(name="internal", fieldType=fieldopt%normal, &
                    engine=engineopt%native_serial, &
                    defineOn=fevaropt%quadrature, varType=fevaropt%space, &
                    RANK=fevaropt%vector, elemShape=elemShape, mesh=amesh)

  CALL SetValues(obj)

  isok = .TRUE.
  isok2 = .TRUE.
  DO iel = 1, telements
    isok = isok .AND. IsElementValue(obj, iel, elemShape(1, iel))
    CALL obj%GetElementValue_(globalElement=iel, islocal=math%yes, &
                              ans=ans, nrow=nrow, ncol=ncol)
    CALL obj%Get(globalElement=iel, islocal=math%yes, fevar=fevar)
    isok2 = isok2 .AND. ALL(fevar%val(1:nrow * ncol) .EQ. &
                            RESHAPE(ans(1:nrow, 1:ncol), [nrow * ncol]))
  END DO
  CALL OK(isok, "GetElementValue_: values and shape of each element")
  CALL OK(isok2, "GetElementValue_: same order as Get")

  ! the global number of local element 2
  CALL obj%GetElementValue_(globalElement=amesh%GetGlobalElemNumber(2), &
                            ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ans(3, nq) .EQ. REAL(200 + 30 + nq, DFP), &
          "GetElementValue_: global element number")

  CALL obj%DEALLOCATE()
END BLOCK

CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()

CONTAINS

!> Values of element iel: 100 iel + 10 i + j at component i and point j

PURE FUNCTION WantValues(iel) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: iel
  REAL(DFP) :: ans(3, nq)

  INTEGER(I4B) :: ii, jj

  ans = RESHAPE([((REAL(100 * iel + 10 * ii + jj, DFP), ii=1, 3), &
                  jj=1, nq)], [3, nq])
END FUNCTION WantValues

!> Set the values of WantValues in all elements

SUBROUTINE SetValues(obj)
  TYPE(MeshField_), INTENT(INOUT) :: obj

  INTEGER(I4B) :: iel

  DO iel = 1, telements
    CALL obj%SetElementValue(globalElement=iel, islocal=math%yes, &
                             val=WantValues(iel))
  END DO
END SUBROUTINE SetValues

!> True if element iel has nrowWant components at nq points with the
! values of WantValues

FUNCTION IsElementValue(obj, iel, nrowWant) RESULT(ans)
  TYPE(MeshField_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: iel
  INTEGER(I4B), INTENT(IN) :: nrowWant
  LOGICAL(LGT) :: ans

  REAL(DFP) :: val(3, nq), want(3, nq)
  INTEGER(I4B) :: nrow, ncol

  CALL obj%GetElementValue_(globalElement=iel, islocal=math%yes, ans=val, &
                            nrow=nrow, ncol=ncol)
  want = WantValues(iel)
  ans = nrow .EQ. nrowWant .AND. ncol .EQ. nq
  IF (ans) ans = ALL(val(1:nrow, 1:ncol) .EQ. want(1:nrow, 1:ncol))
END FUNCTION IsElementValue
END PROGRAM main
