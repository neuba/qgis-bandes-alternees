# -*- coding: utf-8 -*-
def classFactory(iface):
    from .extension import ExtensionBandes
    return ExtensionBandes(iface)
