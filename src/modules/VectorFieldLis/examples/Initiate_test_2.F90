!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a LIS vector field as a copy of a native field
!
! Initiate(obj2) (obj_Initiate1) copies the data of obj2 and creates a
! new LIS vector. When obj2 is a native VectorField_, its values are
! copied from realVec into the LIS vector, and the engine of the new
! field is set to LIS_OMP.
!
! n is a native VectorField_ with 12 values (6 nodes, spaceCompo = 2).
!
! The tests check:
!
! - the copy has the engine LIS_OMP and its own LIS vector,
! - spaceCompo and Size are copied,
! - the values of n are in the LIS vector of the copy,
! - changing the copy does not change n.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE lis, ONLY: LIS_FALSE
USE lis, ONLY: lis_vector_is_null
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE Test_Method, ONLY: OK
USE VectorField_Class, ONLY: VectorField_
USE VectorFieldLis_Class, ONLY: VectorFieldLis_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "VectorFieldLis_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LisOmpEngine_) :: lisEngine
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(VectorFieldLis_) :: u, w
TYPE(VectorField_) :: n
REAL(DFP) :: want(12), found(12)
INTEGER(I4B) :: ii, tsize

CALL e%SetQuietMode(math%yes)
CALL lisEngine%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
! u sets up fedof and geofedof from the toml file
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL n%Initiate(NAME="n", engine="NATIVE_SERIAL", spaceCompo=2, &
                fedof=fedof, geofedof=geofedof)
want = [(REAL(ii, DFP), ii=1, 12)]
CALL n%SetMultiple(istart=1, iend=12, stride=1, VALUE=want)

CALL w%Initiate(obj2=n)

! Test 1: engine and LIS vector of the copy
BLOCK
  CALL OK(w%GetEngineName() .EQ. "LIS_OMP", "Initiate(native): engine")
  CALL OK(lis_vector_is_null(w%lis_ptr) .EQ. LIS_FALSE, &
          "Initiate(native): LIS vector created")
END BLOCK

! Test 2: spaceCompo and Size
BLOCK
  CALL OK(w%spaceCompo .EQ. 2, "Initiate(native): spaceCompo")
  CALL OK(w%SIZE() .EQ. 12, "Initiate(native): Size")
END BLOCK

! Test 3: the values of n are copied into the LIS vector
BLOCK
  CALL w%GetMultiple(istart=1, iend=12, stride=1, VALUE=found, &
                     tsize=tsize)
  CALL OK(ALL(ABS(found - want) .LT. tol), "Initiate(native): values")
END BLOCK

! Test 4: the copy is independent of n
BLOCK
  CALL w%SetAll(VALUE=0.0_DFP)
  CALL n%GetMultiple(istart=1, iend=12, stride=1, VALUE=found, &
                     tsize=tsize)
  CALL OK(ALL(ABS(found - want) .LT. tol), "Initiate(native): n unchanged")
END BLOCK

CALL w%DEALLOCATE()
CALL n%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lisEngine%DEALLOCATE()
END PROGRAM main
