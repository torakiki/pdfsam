/*
 * This file is part of the PDF Split And Merge source code
 * Created on 10/set/2014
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
package org.pdfsam.tools.rotate;

import javafx.scene.Scene;
import javafx.scene.control.ComboBox;
import javafx.stage.Stage;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.pdfsam.model.ui.ComboItem;
import org.pdfsam.test.ClearEventStudioExtension;
import org.pdfsam.tools.rotate.RotateOptionsPane.RotationMode;
import org.sejda.model.pdf.page.PredefinedSetOfPages;
import org.sejda.model.rotation.Rotation;
import org.testfx.api.FxRobot;
import org.testfx.framework.junit5.ApplicationExtension;
import org.testfx.framework.junit5.Start;
import org.testfx.util.WaitForAsyncUtils;

import java.util.HashMap;
import java.util.Map;
import java.util.function.Consumer;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;

/**
 * @author Andrea Vacondio
 *
 */
@ExtendWith({ ApplicationExtension.class, ClearEventStudioExtension.class })
public class RotateOptionsPaneTest   {

    private RotateOptionsPane victim;

    private FxRobot robot;

    @Start
    public void start(Stage stage) {
        victim = new RotateOptionsPane();
        Scene scene = new Scene(victim);
        stage.setScene(scene);
        stage.show();
    }

    @Test
    public void validSteps() {
        RotateParametersBuilder builder = mock(RotateParametersBuilder.class);
        Consumer<String> onError = mock(Consumer.class);
        victim.apply(builder, onError);
        verify(builder).rotation(eq(Rotation.DEGREES_90));
        verify(builder).rotationType(eq(PredefinedSetOfPages.ALL_PAGES));
        verify(onError, never()).accept(anyString());
    }

    @Test
    public void onSaveWorkspace() {
        Map<String, String> data = new HashMap<>();
        victim.saveStateTo(data);
        assertEquals(Rotation.DEGREES_90.toString(), data.get("rotation"));
        assertEquals(PredefinedSetOfPages.ALL_PAGES.toString(), data.get("rotationType"));
    }

    @Test
    public void restoreStateFrom() {
        ComboBox<ComboItem<RotationMode>> rotationType = robot.lookup("#rotationType").queryComboBox();
        ComboBox<ComboItem<Rotation>> rotation = robot.lookup("#rotation").queryComboBox();
        Map<String, String> data = new HashMap<>();
        data.put("rotation", Rotation.DEGREES_270.toString());
        data.put("rotationType", PredefinedSetOfPages.EVEN_PAGES.toString());
        WaitForAsyncUtils.waitForAsyncFx(2000, () -> victim.restoreStateFrom(data));
        assertEquals(Rotation.DEGREES_270, rotation.getSelectionModel().getSelectedItem().key());
        assertEquals(RotationMode.EVEN_PAGES, rotationType.getSelectionModel().getSelectedItem().key());
    }

    @Test
    public void applyOddClockwiseEvenCounterclockwise() {
        var builder = mock(RotateParametersBuilder.class);
        Consumer<String> onError = mock(Consumer.class);
        selectRotationMode(RotationMode.ODD_CLOCKWISE_EVEN_COUNTERCLOCKWISE);
        WaitForAsyncUtils.waitForAsyncFx(2000, () -> victim.apply(builder, onError));
        verify(builder).alternatingRotation(Rotation.DEGREES_90, Rotation.DEGREES_270);
        verify(onError, never()).accept(anyString());
    }

    @Test
    public void applyOddCounterclockwiseEvenClockwise() {
        var builder = mock(RotateParametersBuilder.class);
        Consumer<String> onError = mock(Consumer.class);
        selectRotationMode(RotationMode.ODD_COUNTERCLOCKWISE_EVEN_CLOCKWISE);
        WaitForAsyncUtils.waitForAsyncFx(2000, () -> victim.apply(builder, onError));
        verify(builder).alternatingRotation(Rotation.DEGREES_270, Rotation.DEGREES_90);
        verify(onError, never()).accept(anyString());
    }

    @Test
    public void rotationAngleUnavailableForAlternatingModes() {
        ComboBox<ComboItem<Rotation>> rotation = robot.lookup("#rotation").queryComboBox();
        selectRotationMode(RotationMode.ODD_CLOCKWISE_EVEN_COUNTERCLOCKWISE);
        assertTrue(rotation.isDisabled());
        assertFalse(rotation.isVisible());
        selectRotationMode(RotationMode.ODD_COUNTERCLOCKWISE_EVEN_CLOCKWISE);
        assertTrue(rotation.isDisabled());
        assertFalse(rotation.isVisible());
        selectRotationMode(RotationMode.ALL_PAGES);
        assertFalse(rotation.isDisabled());
        assertTrue(rotation.isVisible());
    }

    @Test
    public void saveAlternatingRotationMode() {
        selectRotationMode(RotationMode.ODD_CLOCKWISE_EVEN_COUNTERCLOCKWISE);
        Map<String, String> data = new HashMap<>();
        victim.saveStateTo(data);
        assertEquals(RotationMode.ODD_CLOCKWISE_EVEN_COUNTERCLOCKWISE.name(), data.get("rotationType"));
    }

    @Test
    public void restoreAlternatingRotationMode() {
        ComboBox<ComboItem<RotationMode>> rotationType = robot.lookup("#rotationType").queryComboBox();
        ComboBox<ComboItem<Rotation>> rotation = robot.lookup("#rotation").queryComboBox();
        Map<String, String> data = new HashMap<>();
        data.put("rotationType", RotationMode.ODD_CLOCKWISE_EVEN_COUNTERCLOCKWISE.name());
        WaitForAsyncUtils.waitForAsyncFx(2000, () -> victim.restoreStateFrom(data));
        assertEquals(RotationMode.ODD_CLOCKWISE_EVEN_COUNTERCLOCKWISE, rotationType.getValue().key());
        assertTrue(rotation.isDisabled());
        assertFalse(rotation.isVisible());
    }

    @Test
    public void resetAlternatingRotationMode() {
        ComboBox<ComboItem<RotationMode>> rotationType = robot.lookup("#rotationType").queryComboBox();
        ComboBox<ComboItem<Rotation>> rotation = robot.lookup("#rotation").queryComboBox();
        selectRotationMode(RotationMode.ODD_CLOCKWISE_EVEN_COUNTERCLOCKWISE);
        WaitForAsyncUtils.waitForAsyncFx(2000, () -> victim.resetView());
        assertEquals(RotationMode.ALL_PAGES, rotationType.getValue().key());
        assertFalse(rotation.isDisabled());
        assertTrue(rotation.isVisible());
    }

    @Test
    public void reset() {
        ComboBox<ComboItem<RotationMode>> rotationType = robot.lookup("#rotationType").queryComboBox();
        ComboBox<ComboItem<Rotation>> rotation = robot.lookup("#rotation").queryComboBox();
        Map<String, String> data = new HashMap<>();
        data.put("rotation", Rotation.DEGREES_270.toString());
        data.put("rotationType", PredefinedSetOfPages.EVEN_PAGES.toString());
        WaitForAsyncUtils.waitForAsyncFx(2000, () -> victim.restoreStateFrom(data));
        assertEquals(Rotation.DEGREES_270, rotation.getSelectionModel().getSelectedItem().key());
        assertEquals(RotationMode.EVEN_PAGES, rotationType.getSelectionModel().getSelectedItem().key());
        WaitForAsyncUtils.waitForAsyncFx(2000, () -> victim.resetView());
        assertEquals(Rotation.DEGREES_90, rotation.getSelectionModel().getSelectedItem().key());
        assertEquals(RotationMode.ALL_PAGES, rotationType.getSelectionModel().getSelectedItem().key());
    }

    private void selectRotationMode(RotationMode mode) {
        ComboBox<ComboItem<RotationMode>> rotationType = robot.lookup("#rotationType").queryComboBox();
        WaitForAsyncUtils.waitForAsyncFx(2000, () -> rotationType.getSelectionModel().select(
                rotationType.getItems().stream().filter(i -> i.key() == mode).findFirst().orElseThrow()));
    }
}
