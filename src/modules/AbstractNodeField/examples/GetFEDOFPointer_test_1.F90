!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Get the FEDOF and TimeFEDOF pointers of a node field
!
! x is a ScalarField_ made with one FEDOF (no fedofs array, no
! TimeFEDOF).
!
!- GetFEDOFPointer() returns the pointer to fedof.
!- GetFEDOFPointer(indx) returns fedofs(indx) if fedofs is allocated,
!  otherwise the pointer to fedof.
!- GetFEDOFPointer(indx=[1]) returns a copy of the array fedofs; its
!  size is zero if fedofs is not allocated.
!- GetTimeFEDOFPointer works in the same way for the TimeFEDOF.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE FEDomain_Class, ONLY: FEDomain_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
USE TimeFEDOF_Class, ONLY: TimeFEDOFPointer_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "AbstractNodeField_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: x, y
CLASS(FEDOF_), POINTER :: ptr
CLASS(TimeFEDOF_), POINTER :: tptr
TYPE(FEDOFPointer_), ALLOCATABLE :: ptrs(:)
TYPE(TimeFEDOFPointer_), ALLOCATABLE :: tptrs(:)

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL x%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")

! Test 1: single FEDOF pointer
BLOCK
  ptr => x%GetFEDOFPointer()
  CALL OK(ASSOCIATED(ptr, fedof), "GetFEDOFPointer: fedof")

  ptr => x%GetFEDOFPointer(indx=1)
  CALL OK(ASSOCIATED(ptr, fedof), &
          "GetFEDOFPointer(indx): fedof when fedofs is not allocated")
  NULLIFY (ptr)
END BLOCK

! Test 2: vector of FEDOF pointers
BLOCK
  ptrs = x%GetFEDOFPointer(indx=[1])
  CALL OK(SIZE(ptrs) .EQ. 0, &
          "GetFEDOFPointer([1]): size 0 when fedofs is not allocated")
  DEALLOCATE (ptrs)
END BLOCK

! Test 3: TimeFEDOF pointers of a field without TimeFEDOF
BLOCK
  tptr => x%GetTimeFEDOFPointer()
  CALL OK(.NOT. ASSOCIATED(tptr), "GetTimeFEDOFPointer: not associated")

  tptrs = x%GetTimeFEDOFPointer(indx=[1])
  CALL OK(SIZE(tptrs) .EQ. 0, "GetTimeFEDOFPointer([1]): size 0")
  DEALLOCATE (tptrs)
END BLOCK

! Test 4: a copy made by Initiate shares the FEDOF
BLOCK
  CALL y%Initiate(obj2=x)
  ptr => y%GetFEDOFPointer()
  CALL OK(ASSOCIATED(ptr, fedof), "GetFEDOFPointer: copy shares fedof")
  NULLIFY (ptr)
  CALL y%DEALLOCATE()
END BLOCK

CALL x%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
