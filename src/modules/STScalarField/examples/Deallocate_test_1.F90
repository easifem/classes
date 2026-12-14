!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a space-time scalar field and a vector of pointers
!
!- obj%DEALLOCATE() sets timeCompo to zero, frees idofs and the node
!  field data; the field can be initiated again,
!- STScalarFieldDeallocate(vec) deallocates each associated field of
!  a vector of STScalarFieldPointer_, then the vector.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE STScalarField_Class, ONLY: STScalarField_
USE STScalarField_Class, ONLY: STScalarFieldDeallocate
USE STScalarField_Class, ONLY: STScalarFieldPointer_
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "STScalarField_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(TimeFEDOF_), TARGET :: timefedof
TYPE(STScalarField_), TARGET :: u, v

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(tomlName="u", filename=tomlFileName, &
                      fedof=fedof, geofedof=geofedof, &
                      timefedof=timefedof, dom=dom)

! Test 1: Deallocate one field
BLOCK
  CALL u%DEALLOCATE()
  CALL OK(.NOT. u%IsInitiated(), "Deallocate: not initiated")
  CALL OK(u%timeCompo .EQ. 0, "Deallocate: timeCompo = 0")
  CALL OK(.NOT. ALLOCATED(u%idofs), "Deallocate: idofs freed")
END BLOCK

! Test 2: the field can be initiated again
BLOCK
  CALL u%Initiate(NAME="u", engine="NATIVE_SERIAL", fedof=fedof, &
                  geofedof=geofedof, timefedof=timefedof)
  CALL OK(u%IsInitiated() .AND. u%SIZE() .EQ. 12, &
          "Initiate after Deallocate")
END BLOCK

! Test 3: Deallocate a vector of pointers
BLOCK
  TYPE(STScalarFieldPointer_), ALLOCATABLE :: vec(:)
  CALL v%Initiate(NAME="v", engine="NATIVE_SERIAL", fedof=fedof, &
                  geofedof=geofedof, timefedof=timefedof)
  ALLOCATE (vec(3))
  vec(1)%ptr => u
  vec(3)%ptr => v
  CALL STScalarFieldDeallocate(vec)
  CALL OK(.NOT. ALLOCATED(vec), "vector: deallocated")
  CALL OK(.NOT. u%IsInitiated(), "vector: field 1 deallocated")
  CALL OK(.NOT. v%IsInitiated(), "vector: field 3 deallocated")
END BLOCK

! Test 4: a vector that is not allocated is left as it is
BLOCK
  TYPE(STScalarFieldPointer_), ALLOCATABLE :: vec(:)
  CALL STScalarFieldDeallocate(vec)
  CALL OK(.NOT. ALLOCATED(vec), "vector not allocated: no change")
END BLOCK

CALL timefedof%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
