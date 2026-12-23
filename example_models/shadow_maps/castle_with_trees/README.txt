This is a scene for showing off shadow maps.

You can open with castle-model-viewer
(https://castle-engine.io/castle-model-viewer) every X3D and VRML file here.
To see the final scene open castle_with_trees_final.x3dv.

castle_with_trees_processed.x3dv was obtained by
exporting Blender's castle_with_trees.blend to VRML,
then precessed with Pascal code, then by hand.
TODO: This workflow doesn't exist now, with latest Blender and CGE.
Upgrade to use glTF for castle_with_trees.gltf (and keep light source
hand-crafted in xxx_final.x3dv).

------------------------------------------------------------------------------
Credits:

Castle wall and towers from
http://opengameart.org/content/low-poly-castle-pieces
(GNU GPL 2.0, GNU GPL 3.0, CC-BY-SA 3.0)

Tree from
http://opengameart.org/content/old-oak-tree
(GNU GPL 2.0, GNU GPL 3.0, CC-BY-SA 3.0)

oaktree.blend contains the same tree remade in Blender by Michalis.

I preserved the geometry and texture mapping (actually, Blender Wavefront OBJ importer did :) ). It's split into two Blender objects (main part and leaves), so you can simply hide/remove leaves object if you want a leafless version.

Note: if you want to render from Blender, you'll probably want to set Alpha=0 on leaves material to make them honor texture transparent regions for leaves. Currently it is set to =1, to make VRML exporter behave Ok.

oaktree.wrl is the above Blender model exported to VRML 97 by my script (very slightly modified version of Blender's "VRML 97 Export" script). See https://castle-engine.io/blender .

Texture dryleaves.jpg from
http://opengameart.org/content/ground-textures-dryleavesjpg
(CC0 (Public Domain))

Texture 04pavInform256.png from
http://opengameart.org/content/even-grey-stone-tile-floor-256px
(GNU LGPL 2.0, GNU LGPL 3.0, CC-BY 3.0)

Programming and modeling of the final scene here by Michalis Kamburelis.
