      PROGRAM main
      IMPLICIT NONE
      INTEGER n, nbins, i, idx, idum, opcion
      INTEGER counts(1000)
      REAL x_raw, val, min_val, max_val, width, center
      REAL rannr
      EXTERNAL rannr
      CHARACTER*20 filename

      idum = 12345
      filename = 'datos_hist.txt'

 10   WRITE(*,*) '-------------------------------------------'
      WRITE(*,*) 'Seleccione el Rango a Generar:'
      WRITE(*,*) '1. Rango (0, 1]   (Uniform Deviates)'
      WRITE(*,*) '2. Rango [1, 100] (Discrete Uniform)'
      WRITE(*,*) '-------------------------------------------'
      READ(*,*) opcion

      IF (opcion.NE.1 .AND. opcion.NE.2) THEN
          WRITE(*,*) 'Opcion invalida. Intente de nuevo.'
          GOTO 10
      END IF

      WRITE(*,*) 'Ingrese la cantidad de numeros (datos) N:'
      READ(*,*) n

      WRITE(*,*) 'Ingrese la cantidad de bins (max 1000):'
      READ(*,*) nbins

      IF (nbins .GT. 1000) THEN
          WRITE(*,*) 'Error: Maximo 1000 bins permitidos.'
          STOP
      END IF

      DO i = 1, nbins
          counts(i) = 0
      END DO

      IF (opcion .EQ. 1) THEN
          min_val = 0.0
          max_val = 1.0
      ELSE
          min_val = 1.0
          max_val = 100.0
      END IF
      
      width = (max_val - min_val) / REAL(nbins)

      WRITE(*,*) 'Generando y clasificando ', n, ' numeros...'
      
      DO i = 1, n
         x_raw = rannr(idum)

         IF (opcion .EQ. 1) THEN
             val = 1.0 - x_raw
         ELSE
             val = 1.0 + (99.0 * x_raw)
         END IF

         idx = INT((val - min_val) / width) + 1
         
         IF (idx .GT. nbins) idx = nbins
         
         counts(idx) = counts(idx) + 1
      END DO

      OPEN(10, FILE=filename, STATUS='UNKNOWN')
      
      WRITE(10, *) 'Centro_Bin   Frecuencia_Absoluta'
      
      DO i = 1, nbins
         center = min_val + (REAL(i) - 0.5) * width
         WRITE(10, *) center, counts(i)
      END DO

      CLOSE(10)
      WRITE(*,*) '-------------------------------------------'
      WRITE(*,*) 'Archivo generado: ', filename
      WRITE(*,*) 'Listo para graficar.'
      END

      FUNCTION rannr(idum)  
      IMPLICIT NONE
      INTEGER*4 K4B
      PARAMETER (K4B=4) 
      INTEGER*4 idum
      REAL rannr
      INTEGER*4 IA,IM,IQ,IR
      PARAMETER (IA=16807,IM=2147483647,IQ=127773,IR=2836)
      REAL am
      INTEGER*4 ix, iy, k
      SAVE ix, iy, am
      DATA ix/-1/, iy/-1/

      if (idum .ne. 0 .or. iy .lt. 0) then 
         am=nearest(1.0,-1.0)/IM
         iy=ior(ieor(888889999,abs(idum)),1)
         ix=ieor(777755555,abs(idum))
         idum=0                 
      end if
      ix=ieor(ix,ishft(ix,13))  
      ix=ieor(ix,ishft(ix,-17))
      ix=ieor(ix,ishft(ix,5))
      k=iy/IQ                   
      iy=IA*(iy-k*IQ)-IR*k      
      if (iy .lt. 0) iy=iy+IM
      rannr=am*ior(iand(IM,ieor(ix,iy)),1) 
      END