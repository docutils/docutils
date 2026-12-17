Potentially dangerous features (security holes):

.. include:: /etc/passwd
.. include:: innocent.txt
   :parser: parser.module.with.side.effects
.. raw:: html
   :file: /etc/passwd
.. raw:: html
   :url: file:///etc/passwd
.. raw:: html

   <script>
       that does something really nasty
   </script>
.. csv-table:: :file: /etc/passwd
.. csv-table:: :url: file:///etc/passwd
.. figure:: picture.png
   :figwidth: image

   This image is read by PIL to determine its width.
