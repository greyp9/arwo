package io.github.greyp9.arwo.kube.view;

import com.google.gson.JsonElement;
import io.github.greyp9.arwo.app.core.state.AppUserState;
import io.github.greyp9.arwo.app.core.view.fixup.AppHtmlView;
import io.github.greyp9.arwo.core.alert.Alert;
import io.github.greyp9.arwo.core.cache.ResourceCache;
import io.github.greyp9.arwo.core.html.Html;
import io.github.greyp9.arwo.core.http.Http;
import io.github.greyp9.arwo.core.http.HttpResponse;
import io.github.greyp9.arwo.core.http.servlet.ServletHttpRequest;
import io.github.greyp9.arwo.core.menu2.model.MenuItem;
import io.github.greyp9.arwo.core.menu2.view.MenuHtml;
import io.github.greyp9.arwo.core.resource.PathU;
import io.github.greyp9.arwo.core.value.Value;
import io.github.greyp9.arwo.core.xpath.XPather;
import io.github.greyp9.arwo.kube.connection.KubeConnectionResource;
import io.github.greyp9.arwo.kube.core.JsonNav;
import io.github.greyp9.arwo.kube.core.JsonU;
import io.kubernetes.client.openapi.ApiException;
import io.kubernetes.client.openapi.apis.CoreV1Api;
import io.kubernetes.client.openapi.models.V1Pod;
import org.w3c.dom.Element;

import java.io.IOException;

public final class KubePodDescribeView extends KubeView {
    private final String namespace;
    private final String podName;
    private final String path;

    public KubePodDescribeView(final ServletHttpRequest httpRequest, final AppUserState userState,
                               final KubeConnectionResource resource,
                               final String namespace, final String podName, final String path) {
        super(httpRequest, userState, resource);
        this.namespace = namespace;
        this.podName = podName;
        this.path = path;
    }

    @Override
    protected HttpResponse addContentTo(final Element html) throws IOException {
        final Element content = new XPather(html.getOwnerDocument(), null).getElement(Html.XPath.CONTENT);
        new AppHtmlView(getHttpRequest(), getUserState(), null)
                .withMenuNoBundle(content, getMenuNav(getContextJsonElement()), false, MenuHtml.HOTKEY_V);
        final ResourceCache cache = getUserState().getCacheBlob();
        final String cacheKey = String.join(Http.Token.SLASH, namespace, podName);
        final Object cachedValue = cache.getObject(cacheKey, this::getJsonElement);
        final JsonElement jsonElement = Value.asOptional(cachedValue, JsonElement.class).orElse(null);
        return (jsonElement == null) ? null
                : JsonNav.toHttpResponse(jsonElement, Value.split(Http.Token.SLASH, path), content);
    }

    private JsonElement getContextJsonElement() {
        final ResourceCache cache = getUserState().getCacheBlob();
        final String cacheKey = String.join(Http.Token.SLASH, namespace, podName);
        final Object cachedValue = cache.getObject(cacheKey, this::getJsonElement);
        return Value.asOptional(cachedValue, JsonElement.class).orElse(null);
    }

    private MenuItem getMenuNav(final JsonElement jsonElement) {
        return (jsonElement == null) ? null : getMenuNavNN(jsonElement);
    }

    private MenuItem getMenuNavNN(final JsonElement jsonElement) {
        final String base = PathU.toDir(getHttpRequest().getBaseURI(),
                getResource().getName(), "pods", namespace, podName, "describe");
        final KubeDocMenuFactory kubeDocMenuFactory = new KubeDocMenuFactory(base, jsonElement);
        return kubeDocMenuFactory.create();
    }

    private JsonElement getJsonElement() {
        final KubeConnectionResource resource = getResource();
        final CoreV1Api api = resource.getConnection().getCoreV1Api();
        try {
            final V1Pod v1Pod = api.readNamespacedPod(podName, namespace, null);
            return JsonU.toJsonTree(v1Pod);
        } catch (final ApiException e) {
            getUserState().getAlerts().add(new Alert(Alert.Severity.ERR, e.getMessage()));
            return null;
        }
    }
}
