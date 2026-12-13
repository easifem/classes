!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the values of selected nodes in DOF format and FEVariable
!
!- Get(VALUE(:, :, :), storageFMT=DOF_FMT, globalNode(:), islocal) gives
!  VALUE(j, s, t), the value of node globalNode(j), space component s
!  and time component t; (dim1, dim2, dim3) = (SIZE(globalNode),
!  spaceCompo, timeCompo),
!- Get(VALUE(:, :), nrow, ncol, globalNode, islocal) gives the
!  space-time matrix of one node,
!- Get(VALUE=fevar, globalNode(:), islocal) gives a FEVariable of shape
!  (spaceCompo, SIZE(globalNode), timeCompo).
!
! The test values are f(s, t, i) = 100 s + 10 t + i.

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: I4B
USE STVectorField_Class, ONLY: STVectorField_
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "STVectorField_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: nodes(3) = [6, 4, 1]
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(TimeFEDOF_), TARGET :: timefedof
TYPE(STVectorField_) :: u
TYPE(FEVariable_) :: fevar
REAL(DFP) :: v3(2, 2, 6), d3(3, 2, 2), mat(2, 2), want(12)
INTEGER(I4B) :: ii, jj, kk, dim1, dim2, dim3, nrow, ncol

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(tomlName="u", filename=tomlFileName, &
                      fedof=fedof, geofedof=geofedof, &
                      timefedof=timefedof, dom=dom)

DO kk = 1, 6
  DO jj = 1, 2
    DO ii = 1, 2
      v3(ii, jj, kk) = f(ii, jj, kk)
    END DO
  END DO
END DO
CALL u%Set(VALUE=v3)

! Test 1: selected nodes in DOF format
BLOCK
  d3 = 0.0_DFP
  CALL u%Get(VALUE=d3, storageFMT=DOF_FMT, globalNode=nodes, &
             islocal=math%yes, dim1=dim1, dim2=dim2, dim3=dim3)
  CALL OK(dim1 .EQ. 3 .AND. dim2 .EQ. 2 .AND. dim3 .EQ. 2, &
          "Get nodes, DOF: dims")
  ! d3(j, s, t) = v3(s, t, nodes(j))
  CALL OK(ALL(ABS(d3 - RESHAPE(v3(:, :, nodes), [3, 2, 2], &
                               order=[2, 3, 1])) .LT. tol), &
          "Get nodes, DOF: values")
END BLOCK

! Test 2: space-time matrix of one node
BLOCK
  mat = 0.0_DFP
  CALL u%Get(VALUE=mat, nrow=nrow, ncol=ncol, globalNode=4, &
             islocal=math%yes)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "Get node: nrow, ncol")
  CALL OK(ALL(ABS(mat - v3(:, :, 4)) .LT. tol), "Get node: values")
END BLOCK

! Test 3: FEVariable, shape (spaceCompo, nodes, timeCompo)
BLOCK
  CALL u%Get(VALUE=fevar, globalNode=nodes, islocal=math%yes)
  CALL OK(ALL(fevar%s(1:3) .EQ. [2, 3, 2]), "Get FEVariable: shape")
  ! v3(s, t, nodes(j)) -> (s, j, t)
  want = RESHAPE(RESHAPE(v3(:, :, nodes), [2, 3, 2], &
                         order=[1, 3, 2]), [12])
  CALL OK(ALL(ABS(fevar%val(1:12) - want) .LT. tol), &
          "Get FEVariable: values")
END BLOCK

CALL u%DEALLOCATE()
CALL timefedof%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

PURE FUNCTION f(sc, tc, nd) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: sc, tc, nd
  REAL(DFP) :: ans
  ans = 100.0_DFP * sc + 10.0_DFP * tc + nd
END FUNCTION f

END PROGRAM main
