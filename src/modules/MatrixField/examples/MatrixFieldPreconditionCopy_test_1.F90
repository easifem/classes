!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Copy the preconditioner when a matrix field is copied
!
! MatrixFieldPreconditionCopy is not public. Initiate(obj2) calls it when
! obj2 is a MatrixField_, so this test calls Initiate.
!
! The matrix field obj is initiated from the scalar field u (6 x 6), and
! its preconditioner `pmat` is filled by hand. The copy obj2 then has the
! same scalar components and arrays in `pmat`. A copy of a field without
! a preconditioner has no preconditioner either.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE MatrixField_Class, ONLY: MatrixField_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "MatrixField_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MatrixField_) :: obj, obj2

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL obj%Initiate(obj2=u)

obj%isPmatInitiated = math%yes
obj%pmat%isInitiated = math%yes
obj%pmat%pmatName = 2
obj%pmat%nnz = 4
obj%pmat%nrow = 6
obj%pmat%ncol = 6
obj%pmat%lfil = 3
obj%pmat%mbloc = 5
obj%pmat%alpha = 0.25_DFP
obj%pmat%droptol = 1.0E-3_DFP
obj%pmat%permtol = 0.5_DFP
obj%pmat%A = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
obj%pmat%JA = [5, 6, 7, 8]
obj%pmat%IA = [1, 2]
obj%pmat%JU = [3, 4, 5]
obj%pmat%IPERM = [2, 1]
obj%pmat%LEVS = [0, 1, 2]

CALL obj2%Initiate(obj2=obj)

! Test 1: scalar components
CALL OK(obj2%isPmatInitiated, "isPmatInitiated")
CALL OK(obj2%pmat%isInitiated, "pmat%isInitiated")
CALL OK(obj2%pmat%pmatName .EQ. 2, "pmatName")
CALL OK(obj2%pmat%nnz .EQ. 4, "nnz")
CALL OK(obj2%pmat%nrow .EQ. 6 .AND. obj2%pmat%ncol .EQ. 6, "nrow, ncol")
CALL OK(obj2%pmat%lfil .EQ. 3 .AND. obj2%pmat%mbloc .EQ. 5, "lfil, mbloc")
CALL OK(ABS(obj2%pmat%alpha - 0.25_DFP) .LT. tol .AND. &
        ABS(obj2%pmat%droptol - 1.0E-3_DFP) .LT. tol .AND. &
        ABS(obj2%pmat%permtol - 0.5_DFP) .LT. tol, &
        "alpha, droptol, permtol")

! Test 2: arrays
CALL OK(ALL(ABS(obj2%pmat%A - obj%pmat%A) .LT. tol), "A")
CALL OK(ALL(obj2%pmat%JA .EQ. obj%pmat%JA), "JA")
CALL OK(ALL(obj2%pmat%IA .EQ. obj%pmat%IA), "IA")
CALL OK(ALL(obj2%pmat%JU .EQ. obj%pmat%JU), "JU")
CALL OK(ALL(obj2%pmat%IPERM .EQ. obj%pmat%IPERM), "IPERM")
CALL OK(ALL(obj2%pmat%LEVS .EQ. obj%pmat%LEVS), "LEVS")

! Test 3: a copy of a field without preconditioner has empty arrays
BLOCK
  TYPE(MatrixField_) :: obj3, obj4

  CALL obj3%Initiate(obj2=u)
  CALL obj4%Initiate(obj2=obj3)
  CALL OK(.NOT. obj4%isPmatInitiated, "no pmat: isPmatInitiated")
  CALL OK(.NOT. obj4%pmat%isInitiated, "no pmat: pmat%isInitiated")
  CALL OK(obj4%pmat%nnz .EQ. 0, "no pmat: nnz = 0")
  CALL obj4%DEALLOCATE()
  CALL obj3%DEALLOCATE()
END BLOCK

CALL obj2%DEALLOCATE()
CALL obj%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
