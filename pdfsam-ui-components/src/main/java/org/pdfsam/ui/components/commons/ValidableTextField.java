/*
 * This file is part of the PDF Split And Merge source code
 * Created on 23/ott/2013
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
package org.pdfsam.ui.components.commons;

import javafx.animation.Animation.Status;
import javafx.animation.KeyFrame;
import javafx.animation.Timeline;
import javafx.beans.property.ReadOnlyObjectProperty;
import javafx.geometry.Point2D;
import javafx.scene.AccessibleAttribute;
import javafx.scene.Scene;
import javafx.scene.control.TextField;
import javafx.scene.control.Tooltip;
import javafx.scene.input.KeyCode;
import javafx.scene.input.KeyCodeCombination;
import javafx.scene.input.KeyCombination;
import javafx.stage.Window;
import javafx.util.Duration;
import org.pdfsam.core.support.validation.Validator;
import org.pdfsam.ui.components.support.FXValidationSupport;
import org.pdfsam.ui.components.support.Style;

import static org.apache.commons.lang3.StringUtils.isNotBlank;
import static org.sejda.commons.util.RequireUtils.requireNotBlank;
import static org.sejda.commons.util.RequireUtils.requireNotNullArg;

/**
 * {@link TextField} triggering validation when Enter key is pressed or when focus is lost. A {@link FXValidationSupport.ValidationState} property is exposed to bind to the validation state. Default
 * implementation behaves as any value in the field is always valid, a different {@link Validator} can be set to achieve custom validation.
 *
 * @author Andrea Vacondio
 *
 */
public class ValidableTextField extends TextField {
    private static final KeyCombination ENTER_COMBO = new KeyCodeCombination(KeyCode.ENTER);

    private final FXValidationSupport<String> validationSupport = new FXValidationSupport<>();
    private ErrorTooltipManager errorTooltipManager;

    public ValidableTextField() {
        this("");
    }

    public ValidableTextField(String text) {
        super(text);
        this.getStyleClass().add("validable-field");
        focusedProperty().addListener((o, oldVal, newVal) -> {
            if (!newVal) {
                validate();
            }
        });

        textProperty().addListener((o, oldVal, newVal) -> validationSupport.makeNotValidated());
        validationSupport.validationStateProperty().addListener(o -> {
            if (validationSupport.validationStateProperty().get() == FXValidationSupport.ValidationState.INVALID
                    && errorTooltipManager != null) {
                errorTooltipManager.showTooltip();
                setAccessibleText(errorTooltipManager.tooltip.getText());
                notifyAccessibleAttributeChanged(AccessibleAttribute.TEXT);
            } else {
                if (errorTooltipManager != null) {
                    errorTooltipManager.hideTooltip();
                }
                setAccessibleText(null);
            }
        });
    }

    public final FXValidationSupport.ValidationState getValidationState() {
        return validationSupport.validationStateProperty().get();
    }

    public final ReadOnlyObjectProperty<FXValidationSupport.ValidationState> validProperty() {
        return validationSupport.validationStateProperty();
    }

    /**
     * the field is marked with the class "invalid" when the validation status is invalid to give the user visual feedback.
     */
    public void setEnableInvalidStyle(final boolean active) {
        validationSupport.validationStateProperty().addListener(o -> {
            if (active) {
                if (validationSupport.validationStateProperty().get() == FXValidationSupport.ValidationState.INVALID) {
                    getStyleClass().addAll(Style.INVALID.css());
                } else {
                    getStyleClass().removeAll(Style.INVALID.css());
                }
            }
        });
    }

    /**
     * Set the error message to display as a tooltip if the status is invalid
     */
    public void setErrorMessage(String message) {
        if (errorTooltipManager != null) {
            if (errorTooltipManager.tooltip.getText().equals(message)) {
                return;
            }
            errorTooltipManager.hideTooltip();
        }
        if (isNotBlank(message)) {
            this.errorTooltipManager = new ErrorTooltipManager(message);
        } else {
            this.errorTooltipManager = null;
        }
    }

    /**
     * @return the configured validation error message, or null if no message is set
     */
    public String getErrorMessage() {
        return errorTooltipManager == null ? null : errorTooltipManager.tooltip.getText();
    }

    public void setOnEnterValidation(final boolean active) {
        setOnKeyReleased(t -> {
            if (active && ENTER_COMBO.match(t)) {
                validate();
            }
        });
    }

    /**
     * Sets the validator for this field. It doesn't trigger a validation.
     *
     * @param validator
     * @see FXValidationSupport#setValidator(org.pdfsam.core.support.validation.Validator)
     */
    public void setValidator(Validator<String> validator) {
        requireNotNullArg(validator, "Validator cannot be null for ValidableTextField");
        validationSupport.setValidator(validator);
    }

    /**
     * Triggers a validation programmatically
     */
    public void validate() {
        validationSupport.validate(getText());
    }

    /**
     * Manages the show/hide of the error tooltip
     *
     * @author Andrea Vacondio
     *
     */
    private final class ErrorTooltipManager {

        private static final String ERROR_TOOLTIP_CLASS = "error-tooltip";

        private final Tooltip tooltip;
        private boolean active = false;

        private final Timeline activationTimer = new Timeline();
        private final Timeline hideTimer = new Timeline();

        private ErrorTooltipManager(String message) {
            requireNotBlank(message, "Tooltip message cannot be blank");
            this.tooltip = new Tooltip(message);
            this.tooltip.getStyleClass().add(ERROR_TOOLTIP_CLASS);
            hideTimer.getKeyFrames().add(new KeyFrame(new Duration(5000)));
            hideTimer.setOnFinished(e -> {
                tooltip.hide();
                ErrorTooltipManager.this.active = false;
            });
            activationTimer.getKeyFrames().add(new KeyFrame(new Duration(250)));
            activationTimer.setOnFinished(e -> {
                if (!ErrorTooltipManager.this.active) {
                    Scene scene = getScene();
                    if (scene != null) {
                        Window owner = scene.getWindow();
                        if (owner != null && owner.isShowing() && ValidableTextField.this.isVisible()) {

                            Point2D where = getDisplayCoordiantes(owner, scene);

                            tooltip.show(ValidableTextField.this, where.getX(), where.getY());
                            ErrorTooltipManager.this.active = true;
                            hideTimer.playFromStart();
                        }
                    }
                }
            });
        }

        private void showTooltip() {
            if (activationTimer.getStatus() != Status.RUNNING) {
                activationTimer.stop();
                activationTimer.playFromStart();
            }
        }

        private void hideTooltip() {
            activationTimer.stop();
            hideTimer.stop();
            if (tooltip.isShowing()) {
                tooltip.hide();
            }
            active = false;
        }

        private Point2D getDisplayCoordiantes(Window owner, Scene scene) {
            Point2D nodeCoord = ValidableTextField.this.localToScene(0.0, ValidableTextField.this.getHeight());
            double anchorX = Math.round(owner.getX() + scene.getX() + nodeCoord.getX());
            double anchorY = Math.round(owner.getY() + scene.getY() + nodeCoord.getY() + 1);
            return new Point2D(anchorX, anchorY);
        }
    }
}
