#!/bin/csh
#
echo "Running test for gcr00.m"
fpm test  -- Data/gcr00/gcr00.m >& out.log
foreach file ( `ls -1 Out/gcr00` )
    if ( $file != "gcr00.m" ) then
	echo "Differences for $file"
	diff -iEbwBy --width=164 --strip-trailing-cr --suppress-common-lines $file Out/gcr00/$file 
	echo "End Differences"
	rm $file
    endif
    echo
end
#
# exit
#
echo "Running test for gcr.m"
fpm test  -- Data/gcr/gcr.m >& out.log
foreach file ( `ls -1 Out/gcr` )
    if ( $file != "gcr.m" ) then
	echo "Differences for $file"
	diff -iEbwBy --width=164 --strip-trailing-cr --suppress-common-lines $file Out/gcr/$file
	echo "End Differences"
	rm $file
	echo
    endif
end
#
# exit
#
echo "Running test for spe.m"
fpm test  -- Data/spe/spe.m >& out.log
foreach file ( `ls -1 Out/spe` )
    if ( $file != "spe.m" ) then
	echo "Differences for $file"
	diff -iEbwBy --width=164 --strip-trailing-cr --suppress-common-lines $file Out/spe/$file
	echo "End Differences"
	rm $file
	echo
    endif
end
