package io.github.greyp9.arwo.core.file.find.test;

import io.github.greyp9.arwo.core.file.find.FindInFolderQuery;
import io.github.greyp9.arwo.core.lang.SystemU;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

import java.io.File;
import java.util.Collection;

public class FindInFolderTest {

    @Test
    void testFilterOR() {
        final File folder = new File(SystemU.userDir(), "src/main/resources/io/github/greyp9/arwo/xsd/app");
        final Collection<File> foundAll = new FindInFolderQuery(folder, "*", false).getFound();
        final int expectedAll = 3;
        Assertions.assertEquals(expectedAll, foundAll.size());
        final Collection<File> foundXsd = new FindInFolderQuery(folder, "*.xsd", false).getFound();
        Assertions.assertEquals(1, foundXsd.size());
        final Collection<File> foundXslt = new FindInFolderQuery(folder, "*.xslt", false).getFound();
        Assertions.assertEquals(1, foundXslt.size());
        final Collection<File> foundOR = new FindInFolderQuery(folder, "*.(xsd|xslt)", false).getFound();
        Assertions.assertEquals(2, foundOR.size());
        Assertions.assertTrue(foundOR.containsAll(foundXsd));
        Assertions.assertTrue(foundOR.containsAll(foundXslt));
    }
}
