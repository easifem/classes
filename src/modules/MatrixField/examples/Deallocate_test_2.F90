!> author: Vikas Sharma, Ph. D.
! date: 2026-12-04
! summary: Deallocate with the generic MatrixFieldDeallocate
!
! MatrixFieldDeallocate has three forms.
!
!- MatrixFieldDeallocate(obj) deallocates a matrix field.
!- MatrixFieldDeallocate(obj%pmat) deallocates a preconditioner and
!  resets its components to their default values.
!- MatrixFieldDeallocate(mats) deallocates the matrix field of every
!  pointer in a vector of matrix field pointers, then the vector.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE MatrixField_Class, ONLY: MatrixField_
USE MatrixField_Class, ONLY: MatrixFieldAllocate
USE MatrixField_Class, ONLY: MatrixFieldDeallocate
USE MatrixField_Class, ONLY: MatrixFieldPointer_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "MatrixField_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MatrixField_), TARGET :: obj, obj2

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")

! Test 1: deallocate a matrix field
BLOCK
  CALL obj%Initiate(obj2=u)
  CALL MatrixFieldDeallocate(obj)
  CALL OK(.NOT. obj%IsInitiated(), "matrix field: IsInitiated is false")
  CALL OK(.NOT. ALLOCATED(obj%mat%A), "matrix field: mat%A")
END BLOCK

! Test 2: deallocate a preconditioner
BLOCK
  obj%pmat%isInitiated = math%yes
  obj%pmat%nrow = 6
  obj%pmat%droptol = 1.0E-4_DFP
  ALLOCATE (obj%pmat%A(4), obj%pmat%JA(4))
  CALL MatrixFieldDeallocate(obj%pmat)
  CALL OK(.NOT. obj%pmat%isInitiated, "pmat: isInitiated is false")
  CALL OK(obj%pmat%nrow .EQ. 0, "pmat: nrow = 0")
  CALL OK(obj%pmat%droptol .EQ. 0.0_DFP, "pmat: droptol = 0")
  CALL OK(.NOT. ALLOCATED(obj%pmat%A), "pmat: A")
  CALL OK(.NOT. ALLOCATED(obj%pmat%JA), "pmat: JA")
END BLOCK

! Test 3: deallocate a vector of matrix field pointers
BLOCK
  TYPE(MatrixFieldPointer_), ALLOCATABLE :: mats(:)

  CALL obj%Initiate(obj2=u)
  CALL obj2%Initiate(obj2=u)
  CALL MatrixFieldAllocate(mats, newsize=3)
  mats(1)%ptr => obj
  mats(2)%ptr => obj2
  CALL MatrixFieldDeallocate(mats)
  CALL OK(.NOT. ALLOCATED(mats), "pointers: vector is deallocated")
  CALL OK(.NOT. obj%IsInitiated(), "pointers: obj is deallocated")
  CALL OK(.NOT. obj2%IsInitiated(), "pointers: obj2 is deallocated")
END BLOCK

! Test 4: a vector that is not allocated is left unchanged
BLOCK
  TYPE(MatrixFieldPointer_), ALLOCATABLE :: mats(:)

  CALL MatrixFieldDeallocate(mats)
  CALL OK(.NOT. ALLOCATED(mats), "pointers: not allocated")
END BLOCK

CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
