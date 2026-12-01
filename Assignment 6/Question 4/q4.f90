program q4
 implicit none

 integer :: n,b,q,k,a(0:63),i,decimal,ios
 character(len=36) :: digits

 digits='0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ'

 open(10,file='in_a6q4.txt',status='old')
 open(20,file='out_a6q4.txt',status='replace')

 do
  read(10,*,iostat=ios) n,b

  if(ios/=0) exit

  if(n<=0.or.b<=1) then
   write(20,*) 'Invalid input'
   cycle
  end if

  q=n
  k=0

  do while(q/=0)

   a(k)=mod(q,b)
   q=q/b
   k=k+1

  end do

  write(20,*) 'Decimal = ',n,' Base = ',b
  write(20,'(a)',advance='no') 'Base expansion = '

  do i=k-1,0,-1

   if(b<=36) then
    write(20,'(a)',advance='no') digits(a(i)+1:a(i)+1)
   else
    write(20,'(i12)',advance='no') a(i)
   end if

  end do

  write(20,*)
  decimal=0

  do i=k-1,0,-1
   decimal=decimal*b+a(i)
  end do

  write(20,*) 'Converted back to decimal = ',decimal

  if(decimal==n) write(20,*) 'Verification successful'
  write(20,*)
 end do

 close(10)
 close(20)

end program
