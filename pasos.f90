program pasos

implicit none 

integer :: icount 	! Es el contador
real 	:: x0 		! Es la aproximacion inicial
real	:: Dx 		! Son los pasos para avanzar
real 	:: eps 		! Es la tolerancia

! Archivo de entrada
open(100, file = "input_data.inp")
	read(100,*)
	read(100,*) x0, Dx, eps
close(100) 		! close es una buena practica de programacion

! Inicializacion del contador
icount = 0

do while(Dx > eps)		 
	x0 = x0 + Dx 		! La accion es caminar
	if(f(x0) > 0.0)then 	! Asumimos que la funcion tiene un valor inicial menor que cero
		x0 = x0 - Dx	! Nos regresamos
		Dx = Dx/2.0	! Recortamos los pasos a la mitad
	else
		icount = icount + 1
		! el primer espacio del write indica donde se escribe, mientras que, el segundo indica el tipo de formato
		! por ejemplo, el lugar de escritura puede venir de un open(),
		write(*,20)icount, x0
	end if
end do

20 format(1I4, 1F15.8)

contains

	function f(x)
		
		real :: f		! Funcion
		real :: x		! Argumento de la funcion

		f = x**2 - 5.0	

	end function f

end program pasos
