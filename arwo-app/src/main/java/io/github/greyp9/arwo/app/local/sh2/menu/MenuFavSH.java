package io.github.greyp9.arwo.app.local.sh2.menu;

import io.github.greyp9.arwo.app.core.state.AppUserState;
import io.github.greyp9.arwo.core.app.App;
import io.github.greyp9.arwo.core.menu2.model.MenuItem;
import io.github.greyp9.arwo.core.resource.PathU;
import io.github.greyp9.arwo.core.xed.cursor.XedCursor;
import io.github.greyp9.arwo.core.xed.model.Xed;
import io.github.greyp9.arwo.core.xed.nav.XedNav;
import io.github.greyp9.arwo.core.xml.ElementU;
import io.github.greyp9.arwo.core.xsd.instance.TypeInstance;
import org.w3c.dom.Element;

import java.io.IOException;
import java.util.ArrayList;
import java.util.Collection;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

public final class MenuFavSH {
    private final String baseURI;
    private final String context;
    private final AppUserState userState;

    public MenuFavSH(final String baseURI, final String context, final AppUserState userState) {
        this.baseURI = baseURI;
        this.context = context;
        this.userState = userState;
    }

    public MenuItem toMenuItem() throws IOException {
        // enumerate commands from store
        final Xed xed = userState.getDocumentState().getSession(App.Servlet.FAVORITES).getXed();
        final Xed xedUI = userState.getXedFactory().getXedUI(xed, userState.getLocus().getLocale());
        final XedNav nav = new XedNav(xedUI);
        final XedCursor cursorFavorites = nav.findX("/app:favorites/app:lshFavorites");  // i18n xpath
        final XedCursor cursorFavorite = nav.find("lshFavorite", cursorFavorites);  // i18n xpath
        final TypeInstance typeInstance = cursorFavorite.getTypeInstance();
        final XedCursor parentConcrete = cursorFavorite.getParentConcrete();
        final Collection<Element> children = parentConcrete.getChildren(typeInstance);
        // convert to menu model
        final Map<String, List<String>> contextToCommands = new LinkedHashMap<>();
        for (Element child : children) {
            if (Boolean.parseBoolean(ElementU.getAttribute(child, App.Settings.ENABLED))) {
                final String k = ElementU.getAttribute(child, App.Settings.CONTEXT);
                final String v = ElementU.getAttribute(child, App.Settings.NAME);
                contextToCommands.computeIfAbsent(k, key -> new ArrayList<>()).add(v);
            }
        }
        // generate menu (L1 open based on context)
        final List<MenuItem> menuItemsL1 = new ArrayList<>();
        for (Map.Entry<String, List<String>> entry : contextToCommands.entrySet()) {
            final String contextL1 = entry.getKey();
            final List<MenuItem> menuItemsL2 = new ArrayList<>();
            for (String command : entry.getValue()) {
                menuItemsL2.add(new MenuItem(command, App.Target.SESSION, App.Action.SELECT_FAV, contextL1, command));
            }
            final String href = PathU.toDir(baseURI, contextL1);
            final MenuItem menuL1 = new MenuItem(contextL1, null, App.Action.HREF_ABS, href, null, menuItemsL2);
            menuL1.setOpen(contextL1.equals(context));
            menuItemsL1.add(menuL1);
        }
        return new MenuItem("Favorites", App.Target.USER_STATE, App.Action.MENU2, MENU_STATE_BASE, null, menuItemsL1);
    }

    private static final String MENU_STATE_BASE = "/menu2/sh/favorites";
}
