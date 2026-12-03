/*
 * This file is part of the PDF Split And Merge source code
 * Created on 16/lug/2014
 * Copyright 2017 by Sober Lemur S.r.l. (info@soberlemur.com).
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Affero General Public License as
 * published by the Free Software Foundation, either version 3 of the
 * License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU Affero General Public License
 * along with this program.  If not, see <http://www.gnu.org/licenses/>.
 */
package org.pdfsam.ui.components.io;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.api.io.TempDir;
import org.pdfsam.core.support.params.SingleOutputTaskParametersBuilder;
import org.pdfsam.test.JavaFxThreadExtension;
import org.pdfsam.ui.components.support.FXValidationSupport.ValidationState;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.function.Consumer;

import static org.hamcrest.Matchers.equalTo;
import static org.hamcrest.Matchers.hasProperty;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoMoreInteractions;
import static org.mockito.hamcrest.MockitoHamcrest.argThat;

/**
 * @author Andrea Vacondio
 */
@ExtendWith({ JavaFxThreadExtension.class })
public class BrowsablePdfOutputFieldTest {
    private SingleOutputTaskParametersBuilder<?> builder;
    private Consumer<String> onError;

    @BeforeEach
    public void setUp() {
        onError = mock(Consumer.class);
        builder = mock(SingleOutputTaskParametersBuilder.class);
    }

    @Test
    public void valid(@TempDir Path folder) throws IOException {
        var victim = new BrowsablePdfOutputField("ToolId");
        File value = Files.createFile(folder.resolve("test.pdf")).toFile();
        victim.getTextField().setText(value.getAbsolutePath());
        victim.apply(builder, onError);
        verify(builder).output(argThat(hasProperty("destination", equalTo(value))));
        verify(onError, never()).accept(anyString());
    }

    @Test
    public void invalid() {
        var victim = new BrowsablePdfOutputField("ToolId");
        victim.enforceValidation(true, true);
        victim.getTextField().setText("ChuckNorris");
        victim.apply(builder, onError);
        verify(builder, never()).output(any());
        verify(onError).accept(anyString());
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    public void invalidOutputPathAndRecovery(@TempDir Path folder) {
        var victim = new BrowsablePdfOutputField("ToolId");
        var field = victim.getTextField();
        field.setText(folder.toAbsolutePath() + "\\merged:test.pdf");
        field.validate();
        assertEquals(ValidationState.INVALID, field.getValidationState());
        assertTrue(field.getParent().getStyleClass().contains("invalid"));
        assertTrue(field.getErrorMessage().contains("<:>"));

        victim.apply(builder, onError);
        verify(builder, never()).output(any());
        verify(onError).accept(field.getErrorMessage());

        var valid = folder.resolve("merged.pdf").toFile();
        field.setText(valid.getAbsolutePath());
        field.validate();
        assertEquals(ValidationState.VALID, field.getValidationState());
        assertFalse(field.getParent().getStyleClass().contains("invalid"));
        assertFalse(field.getErrorMessage().contains("<:>"));

        victim.apply(builder, onError);
        verify(builder).output(argThat(hasProperty("destination", equalTo(valid))));
        verifyNoMoreInteractions(onError);
    }
}
