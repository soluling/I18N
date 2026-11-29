del *.zip
zip -R Android *.md *.ntp *.kts *.properties *.bat -x Old/*

cd Driving\app\src
zip -R ..\..\..\Android *.kt *.xml *.png
cd ..\..\..

cd Ota\app\src
zip -R ..\..\..\Android *.kt *.xml *.png
cd ..\..\..
