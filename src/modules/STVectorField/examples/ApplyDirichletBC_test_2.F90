!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: ApplyDirichletBC(times) on a field without Dirichlet BCs
!
! A field initiated by Initiate (arguments, no toml table) has no
! Dirichlet boundary condition. ApplyDirichletBC(times) must then do
! nothing: all values keep their value.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE STVectorField_Class, ONLY: STVectorField_
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "STVectorField_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(TimeFEDOF_), TARGET :: timefedof
TYPE(STVectorField_) :: u, v
REAL(DFP) :: found(24)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(tomlName="u", filename=tomlFileName, &
                      fedof=fedof, geofedof=geofedof, &
                      timefedof=timefedof, dom=dom)

CALL v%Initiate(name="v", engine="NATIVE_SERIAL", spaceCompo=2, &
                fedof=fedof, geofedof=geofedof, timefedof=timefedof)

! Test 1: no Dirichlet BC, values unchanged
BLOCK
  CALL v%Set(VALUE=5.0_DFP)
  CALL v%ApplyDirichletBC(times=[0.0_DFP, 1.0_DFP])
  CALL v%GetMultiple(istart=1, iend=24, stride=1, VALUE=found, &
                     tsize=tsize)
  CALL OK(tsize .EQ. 24, "no dbc: size")
  CALL OK(ALL(ABS(found - 5.0_DFP) .LT. tol), "no dbc: values unchanged")
END BLOCK

CALL v%DEALLOCATE()
CALL u%DEALLOCATE()
CALL timefedof%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
